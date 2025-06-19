(defpackage #:smithy/shapes/base
  (:use #:cl)
  (:export #:shape
           #:traits
           #:reference
           #:reference-target
           #:make-reference
           #:unit
           #:trait
           #:trait-shape))
(in-package #:smithy/shapes/base)

(defclass shape ()
  ((traits :initarg :traits
           :initform '()
           :accessor traits)))

(defvar unit 'unit)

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
