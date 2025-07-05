(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes))
  (:export #:protocol
           #:serialize-input
           #:serialize-payload
           #:serialize-data-as
           #:define-serialize-rule))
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
