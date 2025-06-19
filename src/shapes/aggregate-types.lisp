(defpackage #:smithy/shapes/aggregate-types
  (:use #:cl)
  (:shadow #:structure
           #:union)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:aggregate-type
           #:members
           #:mixins
           #:enum
           #:string-enum
           #:int-enum
           #:structure
           #:union
           #:aggregate-type-member
           #:member-name))
(in-package #:smithy/shapes/aggregate-types)

(defclass aggregate-type (base:shape)
  ((members :initarg :members
            :initform '()
            :accessor members)
   (mixins :initarg :mixins
           :initform '()
           :accessor mixins)))

(defclass enum (aggregate-type) ()
  (:default-initargs :lisp-type 'cl:keyword))
(defclass string-enum (enum) ())
(defclass int-enum (enum) ())

(defclass structure (aggregate-type) ())

(defclass union (aggregate-type) ())

(defclass aggregate-type-member (base:reference)
  ((name :initarg :name
         :initform (error ":name is required")
         :accessor member-name)))
