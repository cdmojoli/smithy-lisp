(defpackage #:smithy/codegen
  (:use #:cl)
  (:import-from #:alexandria
                #:make-keyword)
  (:local-nicknames
   (#:shape #:smithy/shapes)
   (#:util #:smithy/utils)
   (#:spec #:smithy/spec)
   (#:sdk #:smithy/sdk))
  (:export #:codegen-shape))
(in-package #:smithy/codegen)

(defgeneric codegen-shape (shape-id shape)
  (:method (shape-id shape)
    (warn "Can't codegen: ~A" (type-of shape))))

(defmethod codegen-shape (shape-id (shape shape:primitive-type))
  `(deftype ,(util:shape-id->symbol shape-id) ()
     ',(shape:shape-lisp-type shape)))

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
    (let ((shape-class-name (util:shape-name->symbol shape-name)))
      `(sdk:define-structure ,shape-class-name (,@(mapcar (lambda (mixin)
                                                            (spec:shape-id->type (shape:reference-target mixin)))
                                                          (shape:mixins shape)))
         (,@(mapcar (lambda (member)
                      (let* ((member-name (shape:member-name member))
                             (column-name (util:shape-name->symbol member-name)))
                        `(,column-name
                          :type ,(spec:shape-id->type (shape:reference-target member))
                          :initarg ,(make-keyword column-name)
                          :initform nil
                          :member-name ,member-name)))
                    (shape:members shape)))
         (:shape-name ,shape-name)))))

(defmethod codegen-shape (shape-id (shape shape:union))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-union ,shape-name (,@(mapcar (lambda (mixin)
                                                (spec:shape-id->type (shape:reference-target mixin)))
                                              (shape:mixins shape)))
       ,@(mapcar (lambda (member)
                   (let ((column-name (util:shape-name->symbol (shape:member-name member))))
                     `(,column-name ,(spec:shape-id->type (shape:reference-target member)))))
                 (shape:members shape)))))
