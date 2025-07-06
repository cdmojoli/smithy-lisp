(defpackage #:smithy/sdk/shapes
  (:use #:cl)
  (:import-from #:alexandria
                #:xor
                #:symbolicate
                #:make-keyword
                #:mappend
                #:ensure-car
                #:disjoin)
  (:local-nicknames
   (#:type #:smithy/sdk/smithy-types)
   (#:util #:smithy/sdk/utils))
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
           #:smithy-union
           #:define-service

           #:interface-slots
           #:structure-slots
           #:http-label-values
           #:http-query-values
           #:http-header-slots
           #:http-header-values
           #:http-payload-slots
           #:structure-shape-name
           #:service-xml-namespace
           #:shape-xml-namespace
           #:member-name
           #:member-target-type
           #:member-smithy-type
           #:member-required-p
           #:member-json-name
           #:member-xml-name
           #:member-xml-attribute-p
           #:member-xml-flattened-p
           #:member-xml-namespace
           #:member-timestamp-format
           #:member-http-header
           #:member-http-prefix-headers
           #:service-protocol
           #:service-endpoint-prefix))
(in-package #:smithy/sdk/shapes)

(defmacro define-type (name smithy-type &key media-type xml-namespace)
  (let ((lisp-type (type:lisp-type smithy-type)))
    `(progn
       (deftype ,name () ',lisp-type)
       (setf (get ',name :smithy-type) ',smithy-type)
       ,@(when media-type
           `((setf (get ',name :media-type) ,media-type)))
       ,@(when xml-namespace
           `((setf (get ',name :xml-namespace) ,xml-namespace))))))

(defmacro define-list (name &key member xml-namespace)
  `(progn
     (deftype ,name () 'list)
     (setf (get ',name :smithy-type) '(type:list ,member))
     ,@(when xml-namespace
         `((setf (get ',name :xml-namespace) ,xml-namespace)))
     (defun ,name (members) ;; TODO: Custom condition
       ,(if member
            `(assert (every (lambda (member)
                              (typep member ,member))
                            members))
            `(check-type members list))
       members)
     ',name))

(defmacro define-map (name &key key value xml-namespace)
  `(progn
     (deftype ,name () 'list) ;; alist
     (setf (get ',name :smithy-type) '(type:map ,key ,value))
     ,@(when xml-namespace
         `((setf (get ',name :xml-namespace) ,xml-namespace)))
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
     (setf (get ',name :smithy-type) 'type:enum)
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

(defclass smithy-structure-metaclass (standard-class)
  ((shape-name :initarg :shape-name)))
(defclass smithy-structure ()
  ((xml-name :initarg :xml-name
             :initform nil
             :accessor shape-xml-name)
   (xml-namespace :initarg :xml-namespace
                  :initform nil
                  :accessor shape-xml-namespace)))

(defun structure-shape-name (structure)
  (slot-value (class-of structure) 'shape-name))

(defclass structure-member-class (c2mop:standard-direct-slot-definition)
  ((member-name :initarg :member-name
                :accessor member-name)
   (target-type :initarg :target-type
                :accessor member-target-type)
   (required :initarg :required
             :initform nil
             :accessor member-required-p)
   (json-name :initarg :json-name
              :initform nil
              :accessor member-json-name)
   (xml-name :initarg :xml-name
             :initform nil
             :accessor member-xml-name)
   (xml-attribute :initarg :xml-attribute
                  :initform nil
                  :accessor member-xml-attribute-p)
   (xml-flattened :initarg :xml-flattened
                  :initform nil
                  :accessor member-xml-flattened-p)
   (xml-namespace :initarg :xml-namespace
                  :initform nil
                  :accessor member-xml-namespace)
   (timestamp-format :initarg :timestamp-format
                     :initform nil
                     :accessor member-timestamp-format)))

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
  `(progn
     (setf (get ',name :smithy-type) 'smithy-structure)
     (defclass ,name (,@superclasses smithy-structure)
       ,direct-slots
       (:metaclass smithy-structure-metaclass)
       ,@options)))

(defun structure-slots (structure-class)
  (let ((superclasses
          (remove 'smithy-structure
                  (c2mop:class-direct-superclasses structure-class)
                  :key #'class-name
                  :test 'eq)))
    (append (c2mop:class-direct-slots structure-class)
            (when superclasses
              (mappend #'structure-slots superclasses)))))

(defclass interface-member-class (structure-member-class)
  ((http-header :initarg :http-header
                :initform nil
                :accessor member-http-header)
   (http-prefix-headers :initarg :http-prefix-headers
                        :initform nil
                        :accessor member-http-prefix-headers)
   (http-payload :initarg :http-payload
                 :initform nil
                 :accessor member-http-payload)))

(defun member-smithy-type (member-slot)
  (let ((type (member-target-type member-slot)))
    (or (get type :smithy-type)
        type)))

(defclass smithy-input-metaclass (smithy-structure-metaclass) ())
(defclass smithy-input (smithy-structure) ())

(defclass input-member-class (interface-member-class)
  ((http-query :initarg :http-query
               :initform nil
               :accessor input-member-http-query)
   (http-query-params :initarg :http-query-params
                      :initform nil
                      :accessor input-member-http-query-params)
   (http-label :initarg :http-label
               :initform nil
               :accessor input-member-http-label)
   (host-label :initarg :host-label
               :initform nil
               :accessor input-member-host-label)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-input-metaclass) &key &allow-other-keys)
  'input-member-class)

(defmacro define-input (name superclasses direct-slots &rest options)
  `(progn
     (setf (get ',name :smithy-type) 'smithy-input)
     (defclass ,name (,@superclasses smithy-input)
       ,direct-slots
       (:metaclass smithy-input-metaclass)
       ,@options)))

(defclass smithy-output-metaclass (smithy-input-metaclass) ())
(defclass smithy-output (smithy-structure) ())

(defclass output-member-class (interface-member-class)
  ((http-response-code :initarg :http-response-code
                       :initform nil
                       :accessor output-http-response-code)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-output-metaclass) &key &allow-other-keys)
  'output-member-class)

(defmacro define-output (name superclasses direct-slots &rest options)
  `(progn
     (setf (get ',name :smithy-type) 'smithy-output)
     (defclass ,name (,@superclasses smithy-output)
       ,direct-slots
       (:metaclass smithy-output-metaclass)
       ,@options)))

(defclass smithy-error-metaclass (smithy-structure-metaclass)
  ((error-code :initarg :error-code)))
(defclass smithy-error (smithy-structure) ())

(defclass error-member-class (interface-member-class) ())

(defmethod c2mop:direct-slot-definition-class ((class smithy-error-metaclass) &key &allow-other-keys)
  'error-member-class)

(defmacro define-error (name superclasses direct-slots &rest options)
  `(progn
     (setf (get ',name :smithy-type) 'smithy-error)
     (defclass ,(symbolicate :% name) (,@(mapcar (lambda (class)
                                                   (symbolicate :% class))
                                                 superclasses)
                                       smithy-error)
       ,direct-slots
       (:metaclass smithy-error-metaclass)
       ,@options)
     (define-condition ,name (,@superclasses smithy-error)
       (,@(mapcar (lambda (slot-definition)
                    (let ((slot-name (car slot-definition)))
                      `(,slot-name :initarg ,(make-keyword slot-name))))
                  direct-slots)))))

(defclass smithy-union (smithy-structure) ())

(defmacro define-union (name (&rest mixins) members &rest options)
  `(progn
     (setf (get ',name :smithy-type) 'smithy-union)
     (defclass ,name (,@mixins smithy-union)
       ,members
       (:metaclass smithy-structure-metaclass)
       ,@options)
     (defun ,name (&rest args &key ,@(mapcar (lambda (member)
                                               `(,(first member) nil ,(symbolicate (first member) :-specified-p)))
                                             members))
       (declare (ignore ,@(mapcar #'car members)))
       (assert (xor ,@(mapcar (lambda (member)
                                (symbolicate (first member) :-specified-p))
                              members)))
       (make-instance ',name (first args) (second args)))))

(defun interface-slots (interface-class)
  (let ((superclasses
          (remove-if (lambda (super)
                       (member (class-name super) '(smithy-input smithy-output)
                               :test 'eq))
                     (c2mop:class-direct-superclasses interface-class))))
    (append (c2mop:class-direct-slots interface-class)
            (when superclasses
              (mappend #'interface-slots superclasses)))))

(defun http-label-values (input)
  (check-type input smithy-input)
  (mapcar (lambda (slot)
            (cons
             (member-name slot)
             (slot-value input (c2mop:slot-definition-name slot))))
          (remove-if-not
           #'input-member-http-label
           (interface-slots (class-of input)))))

(defun map->query-params (alist)
  "Convert a map to an alist as query params that has multiple values.
The map's values must be strings or lists of strings."
  (mappend (lambda (kv)
             (if (listp (cdr kv))
                 (mapcar (lambda (v) (cons (car kv) v)) (cdr kv))
                 (list kv)))
           alist))

(defun http-query-values (interface)
  (check-type interface smithy-input)
  (let* ((slots (interface-slots (class-of interface)))
         (http-query-params-slot (find-if #'input-member-http-query-params
                                          slots))
         (http-query-slots (unless http-query-params-slot
                             (remove-if-not #'input-member-http-query
                                            slots))))
    (cond
      (http-query-params-slot
       (map->query-params
        (slot-value interface (c2mop:slot-definition-name http-query-params-slot))))
      (t
       (mappend (lambda (slot)
                  (let* ((value (slot-value interface (c2mop:slot-definition-name slot)))
                         (value (if (eq (member-smithy-type slot) 'type:enum)
                                    (enum-value (member-target-type slot) value)
                                    value))
                         (value (util:to-string value (member-smithy-type slot))))
                    (when value
                      (typecase value
                        ;; list is a list as map won't come here.
                        (list
                         (mapcar (lambda (v)
                                   (cons
                                    (input-member-http-query slot)
                                    v))
                                 value))
                        (otherwise
                         (list (cons
                                (input-member-http-query slot)
                                value)))))))
                http-query-slots)))))

(defun http-header-slots (interface)
  (let ((slots (interface-slots (class-of interface))))
    (or (find-if #'member-http-prefix-headers
                 slots)
        (remove-if-not #'member-http-header
                       slots))))

(defun http-header-values (interface)
  (check-type interface (or smithy-input smithy-output))
  (let ((http-header-slots (http-header-slots interface)))
    (cond
      ((listp http-header-slots)
       (mappend (lambda (slot)
                  (let* ((value (slot-value interface (c2mop:slot-definition-name slot)))
                         (value (if (eq (member-smithy-type slot) 'type:enum)
                                    (enum-value (member-target-type slot) value)
                                    value))
                         (value (util:to-string value (member-smithy-type slot))))
                    (when value
                      (list
                       (cons (member-http-header slot)
                             (typecase value
                               (cons (format nil "~{~A~^, ~}" value))
                               (otherwise
                                value)))))))
                http-header-slots))
      (t
       (let* ((http-prefix-headers-slot http-header-slots)
              (header-prefix (member-http-prefix-headers http-prefix-headers-slot))
              (value
                (slot-value interface (c2mop:slot-definition-name http-prefix-headers-slot))))
         (mapcar (lambda (kv)
                   (cons (format nil "~(~A~A~)" header-prefix (car kv))
                         (cdr kv)))
                 value))))))

(defun http-payload-slots (interface)
  (check-type interface (or smithy-input smithy-output))
  (or (find-if #'member-http-payload
               (c2mop:class-direct-slots (class-of interface)))
      (remove-if (etypecase interface
                   (smithy-input
                    (disjoin #'input-member-http-label
                             #'input-member-http-query
                             #'input-member-http-query-params
                             #'input-member-host-label
                             #'member-http-prefix-headers
                             #'member-http-header))
                   (smithy-output
                    (disjoin #'member-http-prefix-headers
                             #'member-http-header)))
                 (interface-slots (class-of interface)))))

(defclass service ()
  ((name :initarg :name)
   (version :initarg :version)
   (sdk-id :initarg :sdk-id)
   (cloud-formation-name :initarg :cloud-formation-name)
   (arn-namespace :initarg :arn-namespace)
   (cloud-trail-event-source :initarg :cloud-trail-event-source)
   (doc-id :initarg :doc-id)
   (endpoint-prefix :initarg :endpoint-prefix
                    :accessor service-endpoint-prefix)
   (auth :initarg :auth)
   (protocol :initarg :protocol
             :accessor service-protocol)
   (xml-namespace :initarg :xml-namespace
                  :initform nil
                  :accessor service-xml-namespace)))

(defmacro define-service (name &rest args &key version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix auth protocol xml-namespace)
  (declare (ignore version sdk-id cloud-formation-name arn-namespace cloud-trail-event-source doc-id endpoint-prefix auth protocol xml-namespace))
  `(progn
     (defparameter ,(intern (string '#:*service*))
       (make-instance 'service
                      :name ',name
                      ,@args))
     ',name))
