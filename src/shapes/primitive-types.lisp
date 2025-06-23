(defpackage #:smithy/shapes/primitive-types
  (:use #:cl)
  (:shadow #:string
           #:boolean
           #:byte
           #:integer
           #:float)
  (:local-nicknames
   (#:base #:smithy/shapes/base))
  (:export #:primitive-type
           #:string
           #:boolean
           #:timestamp
           #:blob
           #:document
           #:byte
           #:short
           #:integer
           #:big-integer
           #:long
           #:float
           #:double
           #:big-decimal
           #:primitive-boolean
           #:primitive-byte
           #:primitive-short
           #:primitive-integer
           #:primitive-long
           #:primitive-float
           #:primitive-double))
(in-package #:smithy/shapes/primitive-types)

(defclass primitive-type (base:shape) ())

(defclass string (primitive-type) ()
  (:default-initargs :lisp-type 'cl:string))
(defclass boolean (primitive-type) ()
  (:default-initargs :lisp-type 'cl:boolean))
(defclass timestamp (primitive-type) ()
  (:default-initargs :lisp-type 'cl:string))
(defclass blob (primitive-type) ()
  (:default-initargs :lisp-type '(cl:vector (cl:unsigned-byte 8))))
(defclass document (primitive-type) ()
  (:default-initargs :lisp-type 'cl:t))
(defclass byte (primitive-type) ()
  (:default-initargs :lisp-type 'cl:fixnum))
(defclass short (primitive-type) ()
  (:default-initargs :lisp-type 'cl:fixnum))
(defclass integer (primitive-type) ()
  (:default-initargs :lisp-type 'cl:integer))
(defclass big-integer (primitive-type) ()
  (:default-initargs :lisp-type 'cl:integer))
(defclass long (primitive-type) ()
  (:default-initargs :lisp-type 'cl:integer))
(defclass float (primitive-type) ()
  (:default-initargs :lisp-type 'cl:single-float))
(defclass double (primitive-type) ()
  (:default-initargs :lisp-type 'cl:double-float))
(defclass big-decimal (primitive-type) ()
  (:default-initargs :lisp-type 'cl:double-float))

;; Prelude
(defclass primitive-boolean (boolean) ())
(defclass primitive-byte (byte) ())
(defclass primitive-short (short) ())
(defclass primitive-integer (integer) ())
(defclass primitive-long (long) ())
(defclass primitive-float (float) ())
(defclass primitive-double (double) ())
