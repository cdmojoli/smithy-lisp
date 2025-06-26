(defpackage #:smithy/sdk
  (:use #:cl)
  (:import-from #:alexandria
                #:xor
                #:symbolicate
                #:make-keyword
                #:mappend
                #:ensure-car)
  (:local-nicknames
   (#:uri #:smithy/uri)
   (#:serialize #:smithy/serialization))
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
           #:define-error
           #:smithy-structure
           #:smithy-input
           #:smithy-output
           #:define-service
           #:define-operation))
(in-package #:smithy/sdk)

(defmacro define-type (name lisp-type &key media-type)
  `(progn
     (deftype ,name () ,lisp-type)
     (setf (get ',name :lisp-type) ,lisp-type)
     ,@(when media-type
         `((setf (get ',name :media-type) ,media-type)))))

(defmacro define-list (name &key member)
  `(progn
     (deftype ,name () 'list)
     (setf (get ',name :lisp-name) '(list ,member))
     (defun ,name (members) ;; TODO: Custom condition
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
     (setf (get ',name :lisp-name) '(map ,key ,value))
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
     (setf (get ',name :lisp-type) 'enum)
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
  ((member-name :initarg :member-name)
   (target-type :initarg :target-type)
   (required :initarg :required
             :initform nil)))

(defmethod initialize-instance ((member structure-member-class) &rest args
                                &key name initargs initform required
                                &allow-other-keys)
  (unless initargs
    (setf (getf args :initargs) (list (make-keyword name))))
  (unless initform
    (setf (getf args :initform)
          (if required
              `(error "~S is required" ,(first (getf args :initargs)))
              nil)))
  (apply #'call-next-method member args))

(defmethod c2mop:direct-slot-definition-class ((class smithy-structure-metaclass) &key &allow-other-keys)
  'structure-member-class)

(defmethod c2mop:validate-superclass ((class smithy-structure-metaclass) (super standard-class))
  t)

(defmacro define-structure (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-structure)
     ,direct-slots
     (:metaclass smithy-structure-metaclass)
     ,@options))

(defclass interface-member-class (structure-member-class)
  ((http-query :initarg :http-query
               :initform nil)
   (http-query-params :initarg :http-query-params
                      :initform nil)
   (http-header :initarg :http-header
                :initform nil)
   (http-prefix-headers :initarg :http-prefix-headers
                        :initform nil)
   (http-payload :initarg :http-payload
                 :initform nil)))

(defun get-value-by-type (value type)
  (cond
    ((subtypep type '(or string integer float boolean))
     value)
    (t
     (let ((lisp-type (get type :lisp-type)))
       (cond
         ((and lisp-type
               (subtypep lisp-type '(or string integer float boolean)))
          value)
         ((eq lisp-type 'enum)
          (or (enum-value type value)
              (error "Invalid value for ~S: ~S" type value)))
         ((consp lisp-type)
          (ecase (car lisp-type)
            (list (mapcar (lambda (v) (get-value-by-type v (cdr lisp-type))) value))
            (map value)))
         (t
          value))))))

(defun member-slot-type (member-slot)
  (let ((type (slot-value member-slot 'target-type)))
    (cond
      ((subtypep type '(or string integer float boolean))
       type)
      (t
       (or (ensure-car (get type :lisp-type))
           type)))))

(defun slot-simple-value (object member-slot)
  (get-value-by-type (slot-value object (c2mop:slot-definition-name member-slot))
                     (slot-value member-slot 'target-type)))

(defclass smithy-input-metaclass (smithy-structure-metaclass) ())
(defclass smithy-input (smithy-structure) ())

(defclass input-member-class (interface-member-class)
  ((http-label :initarg :http-label
               :initform nil)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-input-metaclass) &key &allow-other-keys)
  'input-member-class)

(defmacro define-input (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-input)
     ,direct-slots
     (:metaclass smithy-input-metaclass)
     ,@options))

(defun interface-slots (interface-class)
  (let ((superclasses
          (remove-if (lambda (super)
                       (member (class-name super) '(smithy-input smithy-output smithy-error)
                               :test 'eq))
                     (c2mop:class-direct-superclasses interface-class))))
    (append (c2mop:class-direct-slots interface-class)
            (when superclasses
              (mappend #'interface-slots superclasses)))))

(defclass smithy-output-metaclass (smithy-input-metaclass) ())
(defclass smithy-output (smithy-structure) ())

(defclass output-member-class (interface-member-class)
  ((http-response-code :initarg :http-response-code
                       :initform nil)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-output-metaclass) &key &allow-other-keys)
  'output-member-class)

(defmacro define-output (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-output)
     ,direct-slots
     (:metaclass smithy-output-metaclass)
     ,@options))

(defclass smithy-error-metaclass (smithy-input-metaclass)
  ((error-code :initarg :error-code)))
(defclass smithy-error (smithy-structure) ())

(defclass error-member-class (interface-member-class) ())

(defmethod c2mop:direct-slot-definition-class ((class smithy-error-metaclass) &key &allow-other-keys)
  'error-member-class)

(defmacro define-error (name superclasses direct-slots &rest options)
  `(defclass ,name (,@superclasses smithy-error)
     ,direct-slots
     (:metaclass smithy-error-metaclass)
     ,@options))

(defclass service ()
  ((name :initarg :name)
   (version :initarg :version)
   (sdk-id :initarg :sdk-id)
   (cloud-formation-name :initarg :cloud-formation-name)
   (arn-namespace :initarg :arn-namespace)
   (cloud-trail-event-source :initarg :cloud-trail-event-source)
   (doc-id :initarg :doc-id)
   (endpoint-prefix :initarg :endpoint-prefix)
   (auth :initarg :auth)
   (protocol :initarg :protocol)))

(defmacro define-service (name &rest args &key version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix auth protocol)
  (declare (ignore version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix auth protocol))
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
   (method :initarg :method
           :initform nil)
   (uri :initarg :uri
        :initform nil)
   (code :initarg :code
         :initform 200)
   (checksum-required :initarg :checksum-required
                      :initform nil)
   (request-algorithm-member :initarg :request-algorithm-member)
   (request-checksum-required :initarg :request-checksum-required)
   (request-validation-mode-member :initarg :request-validation-mode-member)
   (response-algorithms :initarg :response-algorithms)))

(defun build-request-operation (operation input)
  (let* ((input-class (find-class (slot-value operation 'input)))
         (slots (interface-slots input-class))
         (http-label-slots (remove-if-not (lambda (slot)
                                            (slot-value slot 'http-label))
                                          slots))
         (http-query-slots (remove-if-not (lambda (slot)
                                            (slot-value slot 'http-query))
                                          slots))
         (http-query-params-slot (find-if (lambda (slot)
                                            (slot-value slot 'http-query-params))
                                          slots))
         (http-header-slots (remove-if-not (lambda (slot)
                                             (slot-value slot 'http-header))
                                           slots))
         (http-prefix-headers-slot (find-if (lambda (slot)
                                              (slot-value slot 'http-prefix-headers))
                                            slots)))
    (with-slots (method uri) operation
      (values
       method
       (quri:make-uri :defaults
                      (uri:apply-uri-pattern uri (mapcar (lambda (slot)
                                                           (cons
                                                            (slot-value slot 'member-name)
                                                            (slot-value input (c2mop:slot-definition-name slot))))
                                                         http-label-slots))
                      :query
                      (if http-query-params-slot
                          (mappend
                           (lambda (kv)
                             (if (listp (cdr kv))
                                 (mapcar (lambda (v) (cons (car kv) v)) (cdr kv))
                                 (list kv)))
                           (slot-value input (c2mop:slot-definition-name http-query-params-slot)))
                          (remove-if-not #'cdr
                                         (mappend (lambda (slot)
                                                    (let ((value (serialize:to-string
                                                                  (slot-simple-value input slot)
                                                                  (member-slot-type slot))))
                                                      (typecase value
                                                        (list
                                                         (mapcar (lambda (v)
                                                                   (cons
                                                                    (slot-value slot 'http-query)
                                                                    v))
                                                                 value))
                                                        (otherwise
                                                         (list (cons
                                                                (slot-value slot 'http-query)
                                                                value))))))
                                                  http-query-slots))))
       (if http-prefix-headers-slot
           (let ((header-prefix (slot-value http-prefix-headers-slot 'http-prefix-headers))
                 (value
                   (slot-value input (c2mop:slot-definition-name http-prefix-headers-slot))))
             (mapcar (lambda (kv)
                       (cons (format nil "~(~A~A~)" header-prefix (car kv))
                             (cdr kv)))
                     value))
           (remove-if-not #'cdr
                          (mapcar (lambda (slot)
                                    (let ((value (serialize:to-string
                                                  (slot-simple-value input slot)
                                                  (member-slot-type slot))))
                                      (cons (slot-value slot 'http-header)
                                            (typecase value
                                              (list
                                               (format nil "~{~A~^, ~}" value))
                                              (otherwise
                                               value)))))
                                  http-header-slots)))))))

(defmacro define-operation (name &key input output errors method uri code
                                   checksum-required
                                   request-algorithm-member
                                   request-checksum-required
                                   request-validation-mode-member
                                   response-algorithms)
  (let ((input-slots (interface-slots (find-class input))))
    `(progn
       (setf (gethash ',name *operations*)
             (make-instance 'operation
                            :input ',input
                            :output ',output
                            :errors ',errors
                            :method ,method
                            :uri ,uri
                            :code ,code
                            :checksum-required ,checksum-required
                            :request-algorithm-member ,request-algorithm-member
                            :request-checksum-required ,request-checksum-required
                            :request-validation-mode-member ,request-validation-mode-member
                            :response-algorithms ,response-algorithms))
       (defun ,name (&rest args
                     &key ,@(mapcar #'c2mop:slot-definition-name input-slots))
         (declare (ignore ,@(mapcar #'c2mop:slot-definition-name input-slots)))
         (build-request-operation (gethash ',name *operations*)
                                  (apply #'make-instance ',input args)))
       ',name)))
