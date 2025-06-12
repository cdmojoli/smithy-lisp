(defpackage #:smithy/simple-types
  (:use #:cl
        #:smithy/conditions)
  (:shadow #:integer
           #:byte
           #:float)
  (:import-from #:local-time
                #:timestamp)
  (:import-from #:alexandria
                #:symbolicate
                #:ensure-cons
                #:make-keyword)
  (:export #:timestamp
           #:string
           #:boolean

           #:blob
           #:document
           #:timestamp
           #:byte
           #:short
           #:integer
           #:big-integer
           #:long
           #:float
           #:double
           #:unit
           #:unknown
           #:define-enum
           #:define-int-enum))
(in-package #:smithy/simple-types)

(deftype blob ()
  '(vector (unsigned-byte 8)))

(deftype document () t)

(deftype byte () 'cl:fixnum)
(deftype short () 'cl:fixnum)
(deftype integer () 'cl:fixnum)
(deftype big-integer () 'cl:integer)
(deftype long () 'cl:integer)
(deftype float () 'cl:single-float)
(deftype double () 'cl:double-float)
(deftype big-decimal () 'cl:double-float)

(defparameter unit 'unit)
(defun unit-p (value)
  (eq value unit))
(deftype unit () '(eql unit))

(defstruct (unknown (:constructor unknown (value))
                    (:copier nil))
  value)
(defmethod print-object ((unknown unknown) stream)
  (format stream "(~S ~S)"
          'unknown
          (unknown-value unknown)))

(defgeneric enum-type (enum-name))

(defun check-enum-mixin-types (name enum-type mixins)
  (when mixins
    (let ((mixin-enum-types (mapcar #'enum-type mixins)))
      (unless (apply #'eq enum-type mixin-enum-types)
        (error 'enum-mixins-type-mismatch
               :enum-name name
               :mixins mixins)))))

(defmacro define-enum (name (&rest mixins) &rest values)
  (check-enum-mixin-types name 'string mixins)
  `(progn
     (deftype ,name () '(or (member ,@values) ,@mixins))
     (defun ,(symbolicate name :-value) (value)
       (case value
         ,@(mapcar (lambda (val)
                     `(,val ,(string-downcase val)))
            values)
         (otherwise
          (or ,@(mapcar (lambda (mixin)
                          `(,(symbolicate mixin :-value) value))
                        mixins)))))
     (defun ,name (value)
       (or (,(symbolicate name :-value) value)
           (progn
             (warn 'unknown-enum-value
                   :enum-name ',name
                   :value value)
             (unknown value))))
     (defmethod enum-type ((enum (eql ',name))) 'string)
     ',name))

(defmacro define-int-enum (name (&rest mixins) &rest value-ints)
  (check-enum-mixin-types name 'integer mixins)
  `(progn
     (deftype ,name ()
       '(or (member ,@(mapcar #'second value-ints))
            ,@mixins))
     (defun ,(symbolicate name :-value) (value)
       (case value
         ,@value-ints
         (otherwise
          (or ,@(mapcar (lambda (mixin)
                          `(,(symbolicate mixin :-value) value))
                        mixins)))))
     (defun ,name (value)
       (or (,(symbolicate name :-value) value)
           (progn
             (warn 'unknown-enum-value
                   :enum-name ',name
                   :value value)
             (unknown value))))
     (defmethod enum-type ((enum (eql ',name))) 'integer)
     ',name))
