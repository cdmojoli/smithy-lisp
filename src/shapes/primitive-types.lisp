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
           #:big-decimal))
(in-package #:smithy/shapes/primitive-types)

(defclass primitive-type (base:shape) ())

(defclass string (primitive-type) ())
(defclass boolean (primitive-type) ())
(defclass timestamp (primitive-type) ())
(defclass blob (primitive-type) ())
(defclass document (primitive-type) ())
(defclass byte (primitive-type) ())
(defclass short (primitive-type) ())
(defclass integer (primitive-type) ())
(defclass big-integer (primitive-type) ())
(defclass long (primitive-type) ())
(defclass float (primitive-type) ())
(defclass double (primitive-type) ())
(defclass big-decimal (primitive-type) ())
