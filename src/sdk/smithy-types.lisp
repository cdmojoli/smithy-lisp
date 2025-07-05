(defpackage #:smithy/sdk/smithy-types
  (:use #:cl)
  (:shadow #:string
           #:boolean
           #:byte
           #:integer
           #:float
           #:map
           #:list)
  (:export #:lisp-type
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
           #:map
           #:list
           #:enum))
(in-package #:smithy/sdk/smithy-types)

(defvar *smithy-type-map*
  (make-hash-table :test 'eq))

(defun lisp-type (smithy-type)
  (values (gethash smithy-type *smithy-type-map*)))

(defmacro define-smithy-type (name lisp-type)
  `(setf (gethash ',name *smithy-type-map*) ',lisp-type))

(define-smithy-type string cl:string)
(define-smithy-type boolean cl:boolean)
(define-smithy-type timestamp local-time:timestamp)
(define-smithy-type blob (cl:vector (cl:unsigned-byte 8)))
(define-smithy-type document cl:t)
(define-smithy-type byte cl:fixnum)
(define-smithy-type short cl:fixnum)
(define-smithy-type integer cl:fixnum)
(define-smithy-type big-integer cl:integer)
(define-smithy-type long cl:integer)
(define-smithy-type float cl:single-float)
(define-smithy-type double cl:double-float)
(define-smithy-type big-decimal cl:double-float)
(define-smithy-type map cl:list)
(define-smithy-type list cl:list)
(define-smithy-type enum cl:keyword)
