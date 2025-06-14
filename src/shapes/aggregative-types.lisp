(defpackage #:smithy/shapes/aggregative-types
  (:use #:cl)
  (:shadow #:structure
           #:union)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:aggregative-type
           #:members
           #:mixins
           #:enum
           #:string-enum
           #:int-enum
           #:structure
           #:union
           #:aggregative-type-member
           #:member-name
           #:member-target))
(in-package #:smithy/shapes/aggregative-types)

(defclass aggregative-type (base:shape)
  ((members :initarg :members
            :initform '()
            :accessor members)
   (mixins :initarg :mixins
           :initform '()
           :accessor mixins)))

(defclass enum (aggregative-type) ())
(defclass string-enum (base-enum) ())
(defclass int-enum (base-enum) ())

(defclass structure (aggregative-type) ())

(defclass union (aggregative-type) ())

(defclass aggregative-type-member (shape)
  ((name :initarg :name
         :initform (error ":name is required")
         :accessor member-name)
   (target :initarg :target
           :initform base:unit
           :accessor member-target)))
