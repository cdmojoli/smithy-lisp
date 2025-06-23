(defpackage #:smithy/shapes/operation
  (:use #:cl)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:operation
           #:operation-input
           #:operation-output
           #:operation-errors))
(in-package #:smithy/shapes/operation)

(defclass operation (base:shape)
  ((input :type base:reference
          :initarg :input
          :accessor operation-input)
   (output :type base:reference
           :initarg :output
           :accessor operation-output)
   (errors :type list
           :initarg :errors
           :initform '()
           :accessor operation-errors)))
