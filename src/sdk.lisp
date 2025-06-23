(defpackage #:smithy/sdk
  (:use #:cl)
  (:import-from #:alexandria
                #:xor
                #:symbolicate
                #:make-keyword)
  (:export #:define-type
           #:define-list
           #:define-map
           #:enum
           #:enum-value
           #:define-enum
           #:define-union
           #:define-structure
           #:define-input
           #:define-output
           #:smithy-structure
           #:smithy-input
           #:smithy-output
           #:define-service
           #:define-operation))
(in-package #:smithy/sdk)

(defmacro define-type (name lisp-type)
  `(deftype ,name () ,lisp-type))

(defmacro define-list (name &key member)
  `(progn
     (deftype ,name () 'list)
     (defun ,name (members)
       ;; TODO: Custom condition
       ,(if member
            `(assert (every (lambda (member)
                              (typep member ,member))
                            members))
            `(check-type members list))
       members)
     ',name))

(defmacro define-map (name &key key value)
  `(progn
     (deftype ,name () 'list)
     (defun ,name (alist)
       ;; TODO: Custom condition
       (assert (every (lambda (kv)
                        ,(if (or key value)
                             `(and ,@(and key
                                          `((typep (car kv) ,key)))
                                   ,@(and value
                                          `((typep (cdr kv) ,value))))
                             `(check-type kv cons)))
                      alist))
       alist)
     ',name))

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
       (make-instance ',name (first args) (second args)))))

(defclass smithy-structure-metaclass (standard-class)
  ((shape-name :initarg :shape-name)))
(defclass smithy-structure () ())

(defclass structure-member-class (c2mop:standard-direct-slot-definition)
  ((member-name :initarg :member-name)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-structure-metaclass) &key &allow-other-keys)
  'structure-member-class)

(defmethod c2mop:validate-superclass ((class smithy-structure-metaclass) (super standard-class))
  t)

(defmacro define-structure ((name shape-name) superclasses &body direct-slots)
  `(defclass ,name (,@superclasses smithy-structure)
     ,direct-slots
     (:metaclass smithy-structure-metaclass)
     (:shape-name ,shape-name)))

(defclass smithy-input-metaclass (smithy-structure-metaclass) ())
(defclass smithy-input (smithy-structure) ())

(defclass input-member-class (structure-member-class)
  ((http-label :initarg :http-label
               :initform nil)
   (http-query :initarg :http-query
               :initform nil)
   (http-query-params :initarg :http-query-params
                      :initform nil)
   (http-header :initarg :http-header
                :initform nil)
   (http-prefix-headers :initarg :http-prefix-headers
                        :initform nil)
   (http-payload :initarg :http-payload
                 :initform nil)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-input-metaclass) &key &allow-other-keys)
  'input-member-class)

(defmacro define-input (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-input)
     ,direct-slots
     (:metaclass smithy-input-metaclass)
     ,@options))

(defclass smithy-output-metaclass (smithy-input-metaclass) ())
(defclass smithy-output (smithy-structure) ())

(defclass output-member-class (input-member-class)
  ((http-response-code :initarg :http-response-code
                       :initform nil)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-output-metaclass) &key &allow-other-keys)
  'output-member-class)

(defmacro define-output (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-output)
     ,direct-slots
     (:metaclass smithy-output-metaclass)
     ,@options))

(defclass service ()
  ((name :initarg :name)
   (version :initarg :version)
   (sdk-id :initarg :sdk-id)
   (cloud-formation-name :initarg :cloud-formation-name)
   (arn-namespace :initarg :arn-namespace)
   (cloud-trail-event-source :initarg :cloud-trail-event-source)
   (doc-id :initarg :doc-id)
   (endpoint-prefix :initarg :endpoint-prefix)))

(defmacro define-service (name &rest args &key version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix)
  (declare (ignore version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix))
  `(progn
     (defparameter *service*
       (make-instance 'service
                      :name ',name
                      ,@args))
     ',name))

(defvar *operations* (make-hash-table :test 'eq))

(defclass operation ()
  ((input :initarg :input)
   (output :initarg :output)
   (errors :initarg :errors
           :initform '())
   (method :initarg :method)
   (uri :initarg :uri)
   (code :initarg :code
         :initform 200)))

(defmacro define-operation (name &key input output errors method uri code)
  `(progn
     (setf (gethash ',name *operations*)
           (make-instance 'operation
                          :input ,input
                          :output ,output
                          :errors ,errors
                          :method ,method
                          :uri ,uri
                          :code ,code))
     ;; TODO: defun
     ',name))
