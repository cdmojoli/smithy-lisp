(defpackage #:smithy/shapes/collection-types
  (:use #:cl)
  (:shadow #:list
           #:map)
  (:local-nicknames
   (#:base #:smithy/shapes/base)
   (#:primitive #:smithy/shapes/primitive-types))
  (:export #:collection-type
           #:list
           #:map
           #:list-member
           #:map-key
           #:map-value))
(in-package #:smithy/shapes/collection-types)

(defclass collection-type (base:shape) ())

(defclass list (collection-type)
  ((member :initarg :member
           :initform (error ":member is required")
           :accessor list-member)))

(defclass map (collection-type)
  ((key :type primitive:primitive-type
        :initarg :key
        :initform (error ":key is required")
        :accessor map-key)
   (value :initarg :value
          :accessor map-value)))
