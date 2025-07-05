(defpackage #:smithy/shapes/primitive-types
  (:use #:cl)
  (:shadowing-import-from #:smithy/sdk/smithy-types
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
                          #:big-decimal)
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

;; Prelude
(defclass primitive-boolean (boolean) ())
(defclass primitive-byte (byte) ())
(defclass primitive-short (short) ())
(defclass primitive-integer (integer) ())
(defclass primitive-long (long) ())
(defclass primitive-float (float) ())
(defclass primitive-double (double) ())
