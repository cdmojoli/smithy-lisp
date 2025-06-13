(defpackage #:smithy/simple-types
  (:use #:cl
        #:smithy/conditions)
  (:shadow #:integer
           #:byte
           #:float)
  (:import-from #:local-time
                #:timestamp)
  (:import-from #:alexandria
                #:ensure-car
                #:mappend)
  (:import-from #:ppcre)
  (:export #:timestamp
           #:string
           #:boolean

           #:define-string
           #:valid-string-p
           #:define-number
           #:valid-number-p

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
           #:big-decimal
           #:unit
           #:unknown
           #:enum
           #:define-enum
           #:enum-value
           #:define-int-enum))
(in-package #:smithy/simple-types)

(defgeneric valid-string-p (name value)
  (:method (name value)
    (declare (ignore name))
    (stringp value)))

(defmacro define-string (name &rest args &key min max pattern)
  `(progn
     ,@(when args
         `((defmethod valid-string-p ((name (eql ',name)) value)
             (and
              (stringp value)
              ,@(when (or min max)
                  `((< ,@(and min `(,min))
                       (length value)
                       ,@(and max `(,max)))))
              ,@(when pattern
                  `((ppcre:scan ,pattern value)))))))
     (deftype ,name () 'cl:string)))

(defgeneric valid-number-p (name value)
  (:method (name value)
    (declare (ignore name))
    (numberp value)))

(defmacro define-number (name (&optional (base-type 'number)) &rest args &key min max)
  `(progn
     ,@(when args
         `((defmethod valid-number-p ((name (eql ',name)) value)
             (and (typep value ',base-type)
                  (< ,@(and min `(,min)) value ,@(and max `(,max)))))))
     (deftype ,name () ',base-type)))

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

(deftype identifier () '(and symbol (not null)))

(defclass enum ()
  ((options :initarg :options
            :initform nil
            :reader enum-options)
   (mixins :initarg :mixins
           :initform nil)))

(defclass string-enum (enum) ())
(defclass integer-enum (enum) ())

(defmethod initialize-instance :before ((enum enum) &rest initargs
                                        &key mixins options &allow-other-keys)
  (declare (ignore initargs))
  (let* ((mixin-objects (mapcar #'find-enum mixins))
         (parent-options (mappend #'enum-options mixin-objects)))
    (loop for option in options
          do (assert (not (find option parent-options))))))

(defvar *enum* (make-hash-table :test 'eq))

(defun find-enum (name &optional (errorp t))
  (check-type name identifier)
  (multiple-value-bind (object found)
      (gethash name *enum*)
    (when (and (not found)
               errorp)
      (error "Unknown enum ~S" name))
    object))

(defun (setf find-enum) (enum name)
  (check-type enum enum)
  (setf (gethash name *enum*) enum))

(defun enum-type (enum-name)
  (let ((enum (find-enum enum-name)))
    (etypecase enum
      (string-enum 'string)
      (integer-enum 'integer))))
(defgeneric enum-value* (enum key))
(defun enum-value (enum key)
  (or (enum-value* enum key)
      (unknown key)))
(defgeneric enum* (enum value))
(defun enum (enum value)
  (or (enum* enum value)
      (unknown value)))

(defun check-enum-mixin-types (name enum-type mixins)
  (when mixins
    (assert (every (lambda (mixin)
                     (typep mixin 'identifier))
                   mixins))
    (let ((mixin-enum-types (mapcar #'enum-type mixins)))
      (unless (every (lambda (mixin)
                       (eq mixin enum-type))
                     mixin-enum-types)
        (error 'enum-mixins-type-mismatch
               :enum-name name
               :mixins mixins)))))

(defun check-enum-members (enum-type members)
  (unless (every (lambda (member)
                   (and (consp member)
                        (= 2 (length member))
                        (typep (car member) 'identifier)
                        (typep (second member) enum-type)))
                 members)
    (error "Malformed ~S enum form: ~S" enum-type members)))

(defmacro define-enum (name (&rest mixins) &body members)
  (let* ((values-pairs (loop for member in members
                             for enum = (ensure-car member)
                             collect (list enum
                                           (if (and (consp member)
                                                    (cdr member))
                                               (second member)
                                               (string-downcase enum)))))
         (enum-options (mapcar #'car values-pairs)))
    `(progn
       (deftype ,name () '(or (member ,@enum-options) ,@mixins))

       (check-enum-mixin-types ',name 'string '(,@mixins))
       (setf (find-enum ',name)
             (make-instance 'string-enum
                            :name ',name
                            :options '(,@enum-options)
                            :mixins '(,@mixins)))

       (defmethod enum-value* ((enum-name (eql ',name)) enum)
         (check-type enum-name identifier)
         (check-type enum identifier)
         (case enum
           ,@values-pairs
           (otherwise
            (or ,@(mapcar (lambda (mixin)
                            `(enum-value* ',mixin enum))
                          mixins)))))
       (defmethod enum* ((enum (eql ',name)) value)
         (check-type value string)
         (cond
           ,@(loop for (enum value) in values-pairs
                   collect `((string= value ,value) ,enum))
           (t
            (or ,@(mapcar (lambda (mixin)
                            `(enum* ',mixin value))
                          mixins)))))

       (defun ,name (value)
         (enum ',name value))

       ',name)))

(defmacro define-int-enum (name (&rest mixins) &body members)
  (check-enum-members 'integer members)
  `(progn
     (deftype ,name ()
       '(or (member ,@(mapcar #'second members))
            ,@mixins))

     (check-enum-mixin-types ',name 'integer '(,@mixins))
     (setf (find-enum ',name)
           (make-instance 'integer-enum
                          :name ',name
                          :options '(,@(mapcar #'first members))
                          :mixins '(,@mixins)))

     (defmethod enum-value* ((enum-name (eql ',name)) enum)
       (check-type enum-name identifier)
       (check-type enum identifier)
       (case enum
         ,@members
         (otherwise
          (or ,@(mapcar (lambda (mixin)
                          `(enum-value* ',mixin enum))
                        mixins)))))

     (defmethod enum* ((enum (eql ',name)) value)
       (check-type value integer)
       (cond
         ,@(loop for (enum value) in members
                 collect `((= value ,value) ,enum))
         (t
          (or ,@(mapcar (lambda (mixin)
                          `(enum* ',mixin value))
                        mixins)))))

     (defun ,name (value)
       (enum ',name value))

     ',name))
