(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:operation #:smithy/sdk/operation)
   (#:service #:smithy/sdk/service)
   (#:assoc #:assoc-utils))
  (:export #:protocol
           #:protocol-metaclass
           #:find-protocol
           #:serialize-input
           #:serialize-data-as
           #:define-serialize-rule
           #:deserialize-output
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

(defgeneric serialize-input (service operation input))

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

(defgeneric deserialize-output (service operation status headers payload)
  (:method (service operation status headers payload)
    (let ((protocol (find-protocol (service:service-protocol service))))
      (cond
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
