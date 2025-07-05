(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes))
  (:export #:protocol
           #:serialize-input
           #:serialize-data-as
           #:define-serialize-rule
           #:deserialize-output
           #:deserialize-output-headers
           #:deserialize-output-payload))
(in-package #:smithy/sdk/protocols/base)

(defclass protocol () ())

(defun serialize-input (protocol input)
  (serialize-data-as protocol 'shape:smithy-input input))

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

(defun deserialize-output (protocol output-class-name headers payload)
  (let ((output-class (find-class output-class-name)))
    (apply #'make-instance output-class-name
           (append (deserialize-output-headers protocol output-class headers)
                   (deserialize-output-payload protocol output-class payload)))))
