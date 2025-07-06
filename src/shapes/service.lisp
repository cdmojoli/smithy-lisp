(defpackage #:smithy/shapes/service
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:service
           #:service-version
           #:service-operations
           #:service-errors))
(in-package #:smithy/shapes/service)

(defclass service (base:shape)
  ((version :initarg :version
            :initform nil
            :accessor service-version)
   (operations :initarg :operations
               :initform '()
               :accessor service-operations)
   (errors :initarg :errors
           :initform '()
           :accessor service-errors)))

(defmethod base:shape-dependencies ((shape service))
  (append (mappend #'base:shape-dependencies
                   (service-operations shape))
          (mappend #'base:shape-dependencies
                   (service-errors shape))))
