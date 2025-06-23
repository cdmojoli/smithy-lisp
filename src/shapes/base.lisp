(defpackage #:smithy/shapes/base
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits))
  (:import-from #:smithy/traits
                #:traits)
  (:export #:shape
           #:shape-lisp-type
           #:traits
           #:reference
           #:reference-target
           #:make-reference
           #:unit
           #:trait
           #:trait-shape
           #:shape-dependencies))
(in-package #:smithy/shapes/base)

(defclass shape (trait:with-traits)
  ((lisp-type :initarg :lisp-type
              :initform nil
              :reader shape-lisp-type)))

(defvar unit 'unit)
(deftype unit () '(eql unit))

(defclass reference (shape)
  ((target :type string
           :initarg :target
           :accessor reference-target)))

(defun make-reference (&key target traits)
  (make-instance 'reference
                 :target target
                 :traits traits))

(defclass trait (shape)
  ((shape :initarg :shape
          :accessor trait-shape)))

(defgeneric shape-dependencies (shape)
  (:method ((shape t)) nil)
  (:method ((shape reference))
    (list (reference-target shape))))
