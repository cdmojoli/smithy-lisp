(defpackage #:smithy/shapes/base
  (:use #:cl)
  (:export #:shape
           #:traits
           #:unit))
(in-package #:smithy/shapes/base)

(defclass shape ()
  ((traits :initarg :traits
           :initform '()
           :accessor traits)))

(defvar unit 'unit)
