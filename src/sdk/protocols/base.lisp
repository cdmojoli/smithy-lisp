(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms
                #:mappend
                #:starts-with-subseq)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:operation #:smithy/sdk/operation)
   (#:service #:smithy/sdk/service)
   (#:util #:smithy/sdk/utils)
   (#:http #:smithy/sdk/http))
  (:export #:protocol
           #:protocol-metaclass
           #:find-protocol
           #:send-request
           #:make-request
           #:parse-response
           #:serialize-input
           #:serialize-data-as
           #:define-serialize-rule
           #:find-error-shape
           #:additional-headers
           #:decode-payload
           #:encode-payload
           #:deserialize-output-headers
           #:deserialize-output-payload))
(in-package #:smithy/sdk/protocols/base)

(defvar *protocols* (make-hash-table :test 'eq))

(defclass protocol-metaclass (standard-class)
  ((protocol-id :initarg :protocol-id)))

(defmethod initialize-instance :after ((protocol-class protocol-metaclass)
                                       &rest initargs &key protocol-id &allow-other-keys)
  (declare (ignore initargs))
  (setf (gethash (first protocol-id) *protocols*)
        protocol-class))

(defun find-protocol (protocol-id)
  (gethash protocol-id *protocols*))

(defclass protocol () ())

(defmethod c2mop:validate-superclass ((class protocol-metaclass) (super standard-class))
  t)

(defgeneric additional-headers (protocol service operation input)
  (:method (protocol service operation input)
    nil))

(defgeneric make-request (protocol service operation input)
  (:method (protocol service operation input)
    ;; http endpoint may contain queries
    (let ((path-uri (and (operation:operation-uri operation)
                         (quri:uri (util:apply-uri-pattern (operation:operation-uri operation)
                                                           (shape:http-label-values input))))))
      (http:make-request
       :service-name (service:service-name service)
       :method (operation:operation-method operation)
       :host-prefix (operation:operation-host-prefix operation
                                                     (shape:http-label-values input))
       :path-info (if path-uri
                      (quri:uri-path path-uri)
                      "/")
       :query (append (and path-uri
                           (quri:uri-query-params path-uri))
                      (shape:http-query-values input))
       :headers (append
                 (additional-headers protocol service operation input)
                 (shape:http-header-values input))
       :payload (encode-payload
                 protocol
                 (serialize-input
                  protocol
                  service input))))))

(defgeneric decode-payload (protocol content-type payload))

(defgeneric encode-payload (protocol payload))

(defgeneric find-error-shape (protocol operation status headers parsed-payload))

(defgeneric send-request (protocol request))

(defgeneric serialize-input (protocol service input))

(defgeneric serialize-data-as (protocol smithy-type data &optional target-type))

(defgeneric parse-response (protocol operation response)
  (:method (protocol operation response)
    (let* ((status (http:response-status response))
           (headers (http:response-headers response))
           (payload (http:response-payload response))
           (parsed-payload (decode-payload protocol (gethash "content-type" headers) payload)))
      (cond
        ((<= 200 status 299)
         (let* ((output-class-name (operation:operation-output operation))
                (output-class (find-class output-class-name)))
           (apply #'make-instance output-class-name
                  (append (deserialize-output-headers protocol output-class headers)
                          (deserialize-output-payload protocol output-class parsed-payload)))))
        (t
         (let* ((error-class-name (find-error-shape protocol operation status headers parsed-payload))
                (error-class (find-class error-class-name)))
           (error
            (shape:make-error-condition
             (apply #'make-instance error-class-name
                    (append (deserialize-output-headers protocol error-class headers)
                            ;; TODO: AWS's restXml protocol wraps the error response with ErrorResponse.
                            (deserialize-output-payload protocol error-class parsed-payload)))))))))))

(defun operation:invoke-operation (operation input)
  (let* ((service (service:operation-service (operation:operation-name operation)))
         (protocol-class (find-protocol (service:service-protocol service))))
    (unless protocol-class
      (error "Unknown protocol: ~A" (service:service-protocol service)))
    (let ((protocol (make-instance (class-name protocol-class))))
      (parse-response protocol
                      operation
                      (send-request
                       protocol
                       (make-request protocol
                                     service
                                     operation
                                     input))))))

(defmacro define-serialize-rule ((protocol-class smithy-types) (data &optional target-type) &body body)
  (with-gensyms (protocol ignore)
    `(progn
       ,@(mapcar (lambda (smithy-type)
                   `(defmethod serialize-data-as (,(if (consp protocol-class) protocol-class `(,protocol ,protocol-class)) (smithy-type (eql ',smithy-type)) ,data &optional ,(or target-type ignore))
                      ,@(unless target-type `((declare (ignore ,ignore))))
                      ,@body))
                 (ensure-cons smithy-types)))))

(defgeneric deserialize-output-headers (protocol output-class headers)
  (:method (protocol output-class headers)
    (check-type headers hash-table)
    (let ((header-slots (shape:http-header-slots output-class)))
      (cond
        ((null header-slots) nil)
        ((consp header-slots)
         (mappend (lambda (slot)
                    (list (first (c2mop:slot-definition-initargs slot))
                          (gethash (string-downcase (shape:member-http-header slot)) headers)))
                  header-slots))
        (t
         ;; Make an alist as a map
         (let* ((header-prefix-slot header-slots)
                (header-prefix
                  (string-downcase
                   (shape:member-http-prefix-headers header-prefix-slot))))
           (list (first (c2mop:slot-definition-initargs header-prefix-slot))
                 (loop for header-name being the hash-keys of headers
                       when (starts-with-subseq header-prefix header-name)
                         collect (cons
                                  (subseq header-name (length header-prefix))
                                  (gethash header-name headers))))))))))

(defgeneric deserialize-output-payload (protocol output-class parsed-payload))
