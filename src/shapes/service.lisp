(defpackage #:smithy/shapes/service
  (:use #:cl)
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
