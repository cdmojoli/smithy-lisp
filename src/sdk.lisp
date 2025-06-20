(defpackage #:smithy/sdk
  (:use #:cl)
  (:import-from #:alexandria
                #:xor
                #:symbolicate
                #:make-keyword)
  (:local-nicknames
   (#:shape #:smithy/shapes))
  (:export #:enum
           #:enum-value
           #:define-enum
           #:define-union))
(in-package #:smithy/sdk)

(defgeneric enum (id value))
(defgeneric enum-value (id enum))

(defmacro define-enum (name (&rest mixins) &body members)
  `(progn
     (deftype ,name ()
       ',(if mixins
             `(or ,@mixins
                  (member ,@(mapcar #'car members)))
             `(member ,@(mapcar #'car members))))
     (defmethod enum ((id (eql ',name)) value)
       (cond
         ,@(mapcar (lambda (member)
                     `((string= value ,(second member)) ,(first member)))
                   members)
         (t (or ,@(mapcar (lambda (mixin)
                            `(enum ',mixin value))
                          mixins)
                nil))))
     (defmethod enum-value ((id (eql ',name)) enum)
       (case enum
         ,@members
         (otherwise
          (or ,@(mapcar (lambda (mixin)
                          `(enum-value ',mixin enum))
                        mixins)
              nil))))))

(defmacro define-union (name (&rest mixins) &body members)
  `(progn
     (defclass ,name (,@mixins)
       (,@(mapcar (lambda (member)
                    `(,(first member)
                      :initarg ,(make-keyword (first member))
                      :type ,(second member)))
                  members)))
     (defmethod print-object ((obj ,name) stream)
       (format stream "(~A~{ ~S~})"
               ',name
               (cond
                 ,@(mapcar (lambda (member)
                             `((slot-boundp obj ',(first member))
                               (list ,(make-keyword (first member))
                                     (slot-value obj ',(first member)))))
                           members))))
     (defun ,name (&rest args &key ,@(mapcar (lambda (member)
                                               `(,(first member) nil ,(symbolicate (first member) :-specified-p)))
                                             members))
       (declare (ignore ,@(mapcar #'car members)))
       (assert (xor ,@(mapcar (lambda (member)
                                (symbolicate (first member) :-specified-p))
                              members)))
       (make-instance ',name (first args) (or (second args) shape:unit)))))
