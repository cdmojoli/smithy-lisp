(defpackage #:smithy/traits/base
  (:use #:cl)
  (:import-from #:alexandria
                #:make-keyword
                #:symbolicate
                #:mappend
                #:ensure-car
                #:with-gensyms)
  (:export #:trait
           #:define-trait
           #:define-simple-trait
           #:set-trait
           #:compile-trait
           #:define-type-converter))
(in-package #:smithy/traits/base)

(defvar *traits* (make-hash-table :test 'equal))

(defclass trait ()
  ((name :initarg :name
         :reader trait-name)
   (converter :initarg :converter
              :reader trait-converter)))

(defvar *class-traits* (make-hash-table :test 'eq))

(defvar *type-converters* (make-hash-table :test 'eq))

(defun always-true () t)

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
    `(progn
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

(defmacro define-trait ((fn trait-name &optional (class 'trait)) &body members)
  (check-type fn symbol)
  (let ((trait-name (normalize-trait-name trait-name)))
    `(progn
       (defstruct ,fn
         ,@(mapcar #'first members))
       (setf (gethash ,trait-name *traits*)
             (make-instance ',class
                            :name ',fn
                            :converter (lambda (obj)
                                         (,(symbolicate :make- fn)
                                          ,@(mappend (lambda (member)
                                                       (destructuring-bind (name attr-name type &key required)
                                                           member
                                                         ;; TODO: Check if the value exists in obj.
                                                         (declare (ignore required))
                                                         `(,(make-keyword name)
                                                           (funcall ',(type-converter (ensure-car type))
                                                                    (gethash ,attr-name obj)))))
                                                     members)))))
       (defun ,fn (class-name)
         (getf (gethash class-name *class-traits*) ',fn))
       ',fn)))

(defmacro define-simple-trait ((fn trait-name &optional (class 'trait)) type)
  (let ((trait-name (normalize-trait-name trait-name)))
    `(progn
       (setf (gethash ,trait-name *traits*)
             (make-instance ',class
                            :name ',fn
                            :converter ',(type-converter type)))
       (defun ,fn (class-name)
         (getf (gethash class-name *class-traits*) ',fn))
       ',fn)))

(defun set-trait (class-name trait-name value)
  (check-type class-name symbol)
  (check-type trait-name string)
  (let ((trait (or (gethash trait-name *traits*)
                   (error "Undefined trait: ~A" trait-name))))
    (setf (getf (gethash class-name *class-traits*)
                (trait-name trait))
          (funcall (trait-converter trait) value))))

(defun compile-trait (class-name trait-name object)
  (check-type class-name symbol)
  (check-type trait-name string)
  (check-type object hash-table)
  `(set-trait ',class-name
              ,trait-name
              ,(funcall (trait-converter (or (gethash trait-name *traits*)
                                             (error "Undefined trait: ~A" trait-name)))
                        object)))
