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
           #:defenum))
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

(defmacro define-string-enum (name value &rest more-values)
  (let ((values (cons value more-values)))
    `(progn
       (deftype ,name () '(member ,@values))
       (defun ,(symbolicate :parse- name) (value)
         (check-type value string)
         (cond
           ,@(loop for val in values
                   collect `((string= value ,(string-downcase val)) ,val))
           (t
            (warn 'unknown-enum
                  :enum-name ',name
                  :value value)
            (unknown value))))
       ',name)))

(defmacro define-int-enum (name value &rest more-values)
  (let ((len (1+ (length more-values))))
    `(progn
       (deftype ,name () '(cl:integer 0 ,(1- len)))
       (defun ,(symbolicate :parse- name) (value)
         (check-type value (cl:integer 0))
         (if (typep value ',name)
             (aref ,(make-array len :initial-contents (cons value more-values))
                   value)
             (progn
               (warn 'unknown-enum
                     :enum-name ',name
                     :value value)
               nil)))
       ',name)))

(defmacro defenum (name-and-options value &rest more-values)
  (destructuring-bind (name &key (type 'string))
      (ensure-cons name-and-options)
    (ecase type
      (string `(define-string-enum ,name ,value ,@more-values))
      (cl:integer `(define-int-enum ,name ,value ,@more-values)))))
