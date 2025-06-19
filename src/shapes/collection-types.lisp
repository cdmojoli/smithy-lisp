(defpackage #:smithy/shapes/collection-types
  (:use #:cl)
  (:shadow #:list
           #:map)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:collection-type
           #:list
           #:map
           #:list-member
           #:map-key
           #:map-value))
(in-package #:smithy/shapes/collection-types)

(defclass collection-type (base:shape) ()
  (:default-initargs :lisp-type 'cl:list))

(defclass list (collection-type)
  ((member :type base:reference
           :initarg :member
           :initform (error ":member is required")
           :accessor list-member)))

(defclass map (collection-type)
  ((key :type base:reference
        :initarg :key
        :initform (error ":key is required")
        :accessor map-key)
   (value :type (or base:reference null)
          :initarg :value
          :accessor map-value)))
