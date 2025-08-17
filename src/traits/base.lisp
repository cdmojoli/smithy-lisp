(defpackage #:smithy/traits/base
  (:use #:cl)
  (:import-from #:alexandria
                #:make-keyword
                #:symbolicate
                #:mappend
                #:ensure-car
                #:with-gensyms)
  (:local-nicknames
   (#:assoc #:assoc-utils))
  (:export #:trait
           #:raw-traits
           #:trait-name
           #:with-traits
           #:traits
           #:define-trait
           #:define-simple-trait
           #:find-trait
           #:read-trait-value
           #:define-type-converter))
(in-package #:smithy/traits/base)

(defvar *traits* (make-hash-table :test 'equal))

(defclass trait ()
  ((name :initarg :name
         :reader trait-name)
   (converter :initarg :converter
              :reader trait-converter)))

(defclass with-traits ()
  ((traits :initarg :traits
           :initform '()
           :accessor traits)
   (raw-traits :initarg :raw-traits
               :accessor raw-traits)))

(defvar *type-converters* (make-hash-table :test 'eq))

(defun always-true (v)
  (declare (ignore v))
  t)

(defun type-converter (type)
  (cond
    ((eq type 'boolean) 'always-true)
    ((or (eq type 'string)
         (eq type 't)
         (eq type 'list)
         (subtypep type 'number))
     'identity)
    (t
     (or (gethash type *type-converters*)
         (error "Unsupported type: ~A" type)))))

(defmacro define-type-converter (type lambda-list &body body)
  (with-gensyms (args)
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       ,(if lambda-list
            `(defun ,type ,lambda-list ,@body)
            `(defun ,type (&rest ,args)
               (declare (ignore ,args))
               ,@body))
       (setf (gethash ',type *type-converters*) ',type)
       ',type)))

(defun normalize-trait-name (trait-name)
  (check-type trait-name string)
  (if (find #\# trait-name)
      trait-name
      (format nil "smithy.api#~A" trait-name)))

(defmacro define-trait ((fn trait-name &optional (class 'trait) vectorp conc-name) &body members)
  (check-type fn symbol)
  (let ((fn (ensure-car fn))
        (trait-name (normalize-trait-name trait-name)))
    `(progn
       (defstruct (,fn ,@(and conc-name
                          `((:conc-name ,conc-name))))
         ,@(mapcar #'first members))
       (setf (gethash ,trait-name *traits*)
             (make-instance ',class
                            :name ',fn
                            :converter ,(let ((converter-form
                                                `(lambda (obj)
                                                   (,(symbolicate :make- fn)
                                                    ,@(mappend (lambda (member)
                                                                 (destructuring-bind (name attr-name type &key required)
                                                                     member
                                                                   ;; TODO: Check if the value exists in obj.
                                                                   (declare (ignore required))
                                                                   `(,(make-keyword name)
                                                                     (funcall ',(type-converter (ensure-car type))
                                                                              (assoc:aget obj ,attr-name)))))
                                                               members)))))
                                          (if vectorp
                                              `(lambda (obj)
                                                 (map 'list ,converter-form obj))
                                              converter-form))))
       (defun ,fn (object)
         (let ((trait (assoc ',fn (traits object))))
           (values (cdr trait)
                   (not (null trait)))))
       ',fn)))

(defmacro define-simple-trait ((fn trait-name &optional (class 'trait)) type)
  (let ((trait-name (normalize-trait-name trait-name)))
    `(progn
       (setf (gethash ,trait-name *traits*)
             (make-instance ',class
                            :name ',fn
                            :converter ',(type-converter type)))
       (defun ,fn (object)
         (let ((trait (assoc ',fn (traits object))))
           (values (cdr trait)
                   (not (null trait)))))
       ',fn)))

(defun find-trait (trait-name)
  (check-type trait-name string)
  (gethash trait-name *traits*))

(defun read-trait-value (trait object)
  (check-type trait (or trait string))
  (let ((trait (if (stringp trait)
                   (or (find-trait trait)
                       (error "Undefined trait: ~A" trait))
                   trait)))
    (values (funcall (slot-value trait 'converter) object)
            trait)))
