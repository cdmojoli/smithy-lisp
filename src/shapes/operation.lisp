(defpackage #:smithy/shapes/operation
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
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

(defmethod base:shape-dependencies ((shape operation))
  (append (base:shape-dependencies (operation-input shape))
          (base:shape-dependencies (operation-output shape))
          (mappend #'base:shape-dependencies
                   (operation-errors shape))))
