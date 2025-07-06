(defpackage #:smithy/shapes/base
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits))
  (:import-from #:smithy/traits
                #:traits)
  (:export #:shape
           #:traits
           #:reference
           #:reference-target
           #:make-reference
           #:unit
           #:trait
           #:trait-shape
           #:shape-dependencies))
(in-package #:smithy/shapes/base)

(defclass shape (trait:with-traits) ())

(defvar unit 'unit)
(deftype unit () '(eql unit))

(defclass reference (shape)
  ((target :type string
           :initarg :target
           :accessor reference-target)))

(defun make-reference (&key target traits raw-traits)
  (make-instance 'reference
                 :target target
                 :traits traits
                 :raw-traits raw-traits))

(defclass trait (shape)
  ((shape :initarg :shape
          :accessor trait-shape)))

(defgeneric shape-dependencies (shape)
  (:method ((shape t)) nil)
  (:method ((shape reference))
    (list (reference-target shape))))
