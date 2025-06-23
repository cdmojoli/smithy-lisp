(defpackage #:smithy/shapes/aggregate-types
  (:use #:cl)
  (:shadow #:structure
           #:union)
  (:import-from #:alexandria
                #:mappend)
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

(defmethod base:shape-dependencies ((shape aggregate-type))
  (append (mappend #'base:shape-dependencies (members shape))
          (mappend #'base:shape-dependencies (mixins shape))))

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
