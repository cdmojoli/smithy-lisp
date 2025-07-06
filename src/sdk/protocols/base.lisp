(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:operation #:smithy/sdk/operation)
   (#:service #:smithy/sdk/service)
   (#:util #:smithy/sdk/utils)
   (#:http #:smithy/sdk/http)
   (#:assoc #:assoc-utils))
  (:export #:protocol
           #:protocol-metaclass
           #:find-protocol
           #:send-request
           #:parse-response
           #:serialize-input
           #:serialize-data-as
           #:define-serialize-rule
           #:deserialize-output-headers
           #:deserialize-output-payload))
(in-package #:smithy/sdk/protocols/base)

(defvar *protocols* (make-hash-table :test 'eq))

(defclass protocol-metaclass (standard-class)
  ((protocol-id :initarg :protocol-id)))

(defmethod initialize-instance :after ((protocol-class protocol-metaclass)
                                       &rest initargs &key protocol-id &allow-other-keys)
  (declare (ignore initargs))
  (setf (gethash protocol-id *protocols*)
        protocol-class))

(defun find-protocol (protocol-id)
  (find-class (gethash protocol-id *protocols*)))

(defclass protocol () ())

(defmethod c2mop:validate-superclass ((class protocol-metaclass) (super standard-class))
  t)

(defgeneric make-request (protocol service operation input)
  (:method (protocol service operation input)
    (declare (ignorable protocol))
    (http:make-request
     :method (operation:operation-method operation)
     ;; TODO: Prepend endpoint-host-prefix (and hostLabel)
     :host-prefix nil
     :path-info (util:apply-uri-pattern (operation:operation-uri operation)
                                        (shape:http-label-values input))
     :query (shape:http-query-values input)
     :headers (shape:http-header-values input)
     :payload (serialize-input protocol service input))))

(defgeneric parse-response (protocol operation response)
  (:method (protocol operation response)
    (let ((status (http:response-status response))
          (headers (http:response-headers response))
          (payload (http:response-payload response)))
      (cond
        ;; NOTE: It may be better to have a function to dispatch with the operation and a status code.
        ((<= 200 status 299)
         (let* ((output-class-name (operation:operation-output operation))
                (output-class (find-class output-class-name)))
           (apply #'make-instance output-class-name
                  (append (deserialize-output-headers protocol output-class headers)
                          (deserialize-output-payload protocol output-class payload)))))
        (t
         (let* ((error-class-name (or (assoc:aget (operation:operation-errors operation) status)
                                      (error "Undefined error class for ~A" status)))
                (error-class (find-class error-class-name)))
           (error
            (shape:make-error-condition
             (apply #'make-instance error-class-name
                    (append (deserialize-output-headers protocol error-class headers)
                            (deserialize-output-payload protocol error-class payload)))))))))))

(defgeneric send-request (protocol request))

(defun operation:invoke-operation (operation input)
  (let* ((service (service:operation-service operation))
         (protocol (find-protocol (service:service-protocol service))))
    (parse-response protocol
                    operation
                    (send-request
                     protocol
                     (make-request protocol
                                   service
                                   operation
                                   input)))))

(defgeneric serialize-input (protocol service input))

(defgeneric serialize-data-as (protocol smithy-type data &optional target-type))

(defmacro define-serialize-rule ((protocol-class smithy-types) (data &optional target-type) &body body)
  (with-gensyms (protocol ignore)
    `(progn
       ,@(mapcar (lambda (smithy-type)
                   `(defmethod serialize-data-as (,(if (consp protocol-class) protocol-class `(,protocol ,protocol-class)) (smithy-type (eql ',smithy-type)) ,data &optional ,(or target-type ignore))
                      ,@(unless target-type `((declare (ignore ,ignore))))
                      ,@body))
                 (ensure-cons smithy-types)))))

(defgeneric deserialize-output-headers (protocol output-class headers))
(defgeneric deserialize-output-payload (protocol output-class payload))
