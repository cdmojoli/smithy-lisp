(defpackage #:smithy/codegen
  (:use #:cl)
  (:import-from #:alexandria
                #:make-keyword)
  (:local-nicknames
   (#:shape #:smithy/shapes)
   (#:trait #:smithy/traits)
   (#:util #:smithy/utils)
   (#:spec #:smithy/spec)
   (#:sdk #:smithy/sdk))
  (:export #:codegen-shape))
(in-package #:smithy/codegen)

(defgeneric codegen-shape (shape-id shape)
  (:method (shape-id shape)
    (when shape
      (error "Can't codegen: ~A" (type-of shape)))))

(defmethod codegen-shape (shape-id (shape shape:primitive-type))
  `(sdk:define-type ,(util:shape-id->symbol shape-id)
       ',(shape:shape-lisp-type shape)
     ,@(and (trait:media-type shape)
            `(:media-type ,(trait:media-type shape)))))

(defmethod codegen-shape (shape-id (shape shape:list))
  (let* ((ref (shape:list-member shape))
         (member-type
           (spec:shape-id->type (shape:reference-target ref)))
         (shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-list ,shape-name :member ',member-type)))

(defmethod codegen-shape (shape-id (shape shape:map))
  (let* ((shape-name (util:shape-id->symbol shape-id))
         (key-ref (shape:map-key shape))
         (value-ref (shape:map-value shape))
         (key-type (spec:shape-id->type (shape:reference-target key-ref)))
         (value-type (and value-ref
                          (spec:shape-id->type (shape:reference-target value-ref)))))
    `(sdk:define-map ,shape-name :key ',key-type :value ',value-type)))

(defmethod codegen-shape (shape-id (shape shape:enum))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-enum ,shape-name (,@(mapcar (lambda (mixin)
                                          (spec:shape-id->type (shape:reference-target mixin)))
                                        (shape:mixins shape)))
       ,@(mapcar (lambda (member)
                   (let ((enum (util:shape-name->symbol (shape:member-name member))))
                     `(,(make-keyword enum)
                       ,(cdr (assoc 'smithy/traits/type-refinement::enum-value
                                    (shape:traits member))))))
                 (shape:members shape)))))

(defmethod codegen-shape (shape-id (shape shape:structure))
  (multiple-value-bind (shape-name namespace)
      (util:parse-shape-id shape-id)
    (declare (ignore namespace))
    (let ((shape-class-name (util:shape-name->symbol shape-name)))
      `(,(cond
           ((trait:input shape) 'sdk:define-input)
           ((trait:output shape) 'sdk:define-output)
           ((trait:error shape) 'sdk:define-error)
           (t 'sdk:define-structure))
        ,shape-class-name
        (,@(mapcar (lambda (mixin)
                     (spec:shape-id->type (shape:reference-target mixin)))
                   (shape:mixins shape)))
        (,@(mapcar (lambda (member)
                     (let* ((member-name (shape:member-name member))
                            (column-name (util:shape-name->symbol member-name)))
                       `(,column-name
                         :type ,(spec:shape-id->type (shape:reference-target member))
                         :initarg ,(make-keyword column-name)
                         :initform ,(if (or (trait:required member)
                                            (and (trait:input shape)
                                                 (trait:http-label member)))
                                        `(error "~S is required" ,(make-keyword column-name))
                                        nil)
                         :member-name ,member-name
                         ,@(and (trait:input shape)
                                (trait:http-label member)
                                `(:http-label ,(trait:http-label member)))
                         ,@(and (trait:http-header member)
                                `(:http-header ,(trait:http-header member)))
                         ,@(and (trait:http-payload member)
                                '(:http-payload t))
                         ,@(and (trait:http-prefix-headers member)
                                `(:http-prefix-headers ,(trait:http-prefix-headers member)))
                         ,@(and (trait:http-query member)
                                `(:http-query ,(trait:http-query member)))
                         ,@(and (trait:http-query-params member)
                                '(:http-query-params t))
                         ,@(and (trait:output shape)
                                (trait:http-response-code member)
                                '(:http-response-code t)))))
                   (shape:members shape)))
        (:shape-name ,shape-name)
        ,@(and (trait:error shape)
               `((:error-code ,(or (trait:http-error shape)
                                   (cond
                                     ((equal (trait:error shape) "server") 500)
                                     ((equal (trait:error shape) "client") 400)
                                     (t (error "Can't determine the response error code")))))))))))

(defmethod codegen-shape (shape-id (shape shape:union))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-union ,shape-name (,@(mapcar (lambda (mixin)
                                                (spec:shape-id->type (shape:reference-target mixin)))
                                              (shape:mixins shape)))
       ,@(mapcar (lambda (member)
                   (let ((column-name (util:shape-name->symbol (shape:member-name member))))
                     `(,column-name ,(spec:shape-id->type (shape:reference-target member)))))
                 (shape:members shape)))))

(defmethod codegen-shape (shape-id (shape shape:service))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-service ,shape-name
       :version ,(shape:service-version shape))))

(defmethod codegen-shape (shape-id (shape shape:aws-service))
  (let ((shape-name (util:shape-id->symbol shape-id))
        (auth (cond
                ((trait:aws-sigv4 shape)
                 `(:sigv4 ,(trait:aws-sigv4-name (trait:aws-sigv4 shape))))
                ((trait:aws-sigv4a shape)
                 `(:sigv4a ,(trait:aws-sigv4a-name (trait:aws-sigv4a shape))))))
        (protocol (cond
                    ((trait:rest-json1 shape) :rest-json1)
                    ((trait:aws-json-1.0 shape) :aws-json-1.0)
                    ((trait:aws-json-1.1 shape) :aws-json-1.1)
                    ((trait:rest-xml shape) :rest-xml)
                    ((trait:aws-query shape) :aws-query)
                    ((trait:ec2-query shape) :ec2-query))))
    `(sdk:define-service ,shape-name
       :version ,(shape:service-version shape)
       :sdk-id ,(shape:aws-service-sdk-id shape)
       :cloud-formation-name ,(shape:aws-service-cloud-formation-name shape)
       :arn-namespace ,(shape:aws-service-arn-namespace shape)
       :cloud-trail-event-source ,(shape:aws-service-cloud-trail-event-source shape)
       :doc-id ,(shape:aws-service-doc-id shape)
       :endpoint-prefix ,(shape:aws-service-endpoint-prefix shape)
       ,@(and auth
              `(:auth '(,@auth)))
       ,@(and protocol
              `(:protocol ,protocol)))))

(defmethod codegen-shape (shape-id (shape shape:operation))
  (let ((shape-name (util:shape-id->symbol shape-id))
        (http (trait:http shape))
        (http-checksum (trait:http-checksum shape)))
    `(sdk:define-operation ,shape-name
       :input ,(spec:shape-id->type (shape:reference-target (shape:operation-input shape)))
       :output ,(spec:shape-id->type (shape:reference-target (shape:operation-output shape)))
       :errors ,(mapcar (lambda (error)
                          (spec:shape-id->type (shape:reference-target error)))
                        (shape:operation-errors shape))
       ,@(and http
              `(:method ,(trait:http-method http)
                 :uri ,(trait:http-uri http)
                 ,@(and (trait:http-code http)
                        `(:code ,(trait:http-code http)))))
       ,@(and (trait:http-checksum-required shape)
              '(:checksum-required t))
       ,@(and (trait:http-checksum shape)
              (append
               (and (trait:http-checksum-request-algorithm-member http-checksum)
                    `(:request-algorithm-member
                      ,(trait:http-checksum-request-algorithm-member http-checksum)))
               (and (trait:http-checksum-request-checksum-required http-checksum)
                    '(:request-checksum-required t))

               (and (trait:http-checksum-request-validation-mode-member http-checksum)
                    `(:request-validation-mode-member
                      ,(trait:http-checksum-request-validation-mode-member http-checksum)))

               (and (trait:http-checksum-response-algorithms http-checksum)
                    `(:response-algorithms
                      '(,@(trait:http-checksum-response-algorithms http-checksum)))))))))
