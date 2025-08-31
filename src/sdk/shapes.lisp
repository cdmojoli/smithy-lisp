(defpackage #:smithy/sdk/shapes
  (:use #:cl)
  (:import-from #:alexandria
                #:xor
                #:symbolicate
                #:make-keyword
                #:mappend
                #:ensure-car
                #:ensure-list
                #:conjoin
                #:disjoin)
  (:import-from #:assoc-utils)
  (:local-nicknames
   (#:type #:smithy/sdk/smithy-types)
   (#:error #:smithy/sdk/errors)
   (#:util #:smithy/sdk/utils))
  (:export #:define-type
           #:define-list
           #:define-map
           #:enum
           #:enum-value
           #:define-enum
           #:define-union
           #:define-structure
           #:define-interface
           #:define-input
           #:define-output
           #:define-error
           #:smithy-structure
           #:smithy-input
           #:smithy-output
           #:smithy-union
           #:smithy-error

           #:xml-name
           #:xml-namespace
           #:error-name
           #:error-code
           #:make-error-condition
           #:interface-slots
           #:structure-slots
           #:http-label-values
           #:host-label-values
           #:http-query-values
           #:http-header-slots
           #:http-header-values
           #:http-payload-slots
           #:interface-streaming-p
           #:structure-shape-name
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
           #:member-http-prefix-headers))
(in-package #:smithy/sdk/shapes)

(defmacro define-type (name smithy-type &key streaming media-type xml-namespace timestamp-format)
  (let ((lisp-type (type:lisp-type smithy-type)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (deftype ,name () ',lisp-type)
       (setf (get ',name :smithy-type) ',smithy-type)
       ,@(when media-type
           `((setf (get ',name :media-type) ,media-type)))
       ,@(when streaming
           `((setf (get ',name :streaming) t)))
       ,@(when xml-namespace
           `((setf (get ',name :xml-namespace) ,xml-namespace)))
       ,@(when timestamp-format
           `((setf (get ',name :timestamp-format) ,timestamp-format))))))

(defmacro define-list (name &key member xml-name xml-namespace)
  (multiple-value-bind (member-type member-xml-name)
      (destructuring-bind (member-type &key xml-name)
          (ensure-list member)
        (values member-type xml-name))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (deftype ,name () 'list)
       (setf (get ',name :smithy-type) '(type:list ,member-type))
       ,@(when xml-name
           `((setf (get ',name :xml-name) ,xml-name)))
       ,@(when member-xml-name
           `((setf (get ',name :member-xml-name) ',member-xml-name)))
       ,@(when xml-namespace
           `((setf (get ',name :xml-namespace) ,xml-namespace)))
       (defun ,name (members) ;; TODO: Custom condition
         (check-type members list)
         members)
       ',name)))

(defmacro define-map (name &key key value xml-namespace)
  (multiple-value-bind (key-type key-xml-name)
      (destructuring-bind (key-type &key xml-name)
          (ensure-list key)
        (values key-type xml-name))
    (multiple-value-bind (value-type value-xml-name)
        (destructuring-bind (value-type &key xml-name)
            (ensure-list value)
          (values value-type xml-name))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (deftype ,name () 'list) ;; alist
         (setf (get ',name :smithy-type) '(type:map ,key-type ,value-type))
         ,@(when key-xml-name
             `((setf (get ',name :key-xml-name) ,key-xml-name)))
         ,@(when value-xml-name
             `((setf (get ',name :value-xml-name) ,value-xml-name)))
         ,@(when xml-namespace
             `((setf (get ',name :xml-namespace) ,xml-namespace)))
         (defun ,name (alist)
           ;; TODO: Custom condition
           (assert (and (listp alist)
                        (every (lambda (kv)
                                 (check-type kv cons))
                               alist)))
           alist)
         ',name))))

(defgeneric enum (id value))
(defgeneric enum-value (id enum))

(defmacro define-enum (name (&rest mixins) &body members)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (deftype ,name ()
       ',(if mixins
             `(or ,@mixins
                  (member ,@(mapcar #'car members)))
             `(member ,@(mapcar #'car members))))
     (setf (get ',name :smithy-type) 'type:enum)
     (defmethod enum ((id (eql ',name)) value)
       (cond
         ,@(mapcar (lambda (member)
                     `((equal value ,(second member)) ,(first member)))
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
  ((shape-name :initarg :shape-name)
   (xml-name :initarg :xml-name
             :initform nil)
   (xml-namespace :initarg :xml-namespace
                  :initform nil)))
(defclass smithy-structure () ())

(defun structure-shape-name (structure)
  (first
   (etypecase structure
     (smithy-structure-metaclass
      (slot-value structure 'shape-name))
     (smithy-structure
      (slot-value (class-of structure) 'shape-name)))))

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
                     :reader %member-timestamp-format)))

(defun member-timestamp-format (slot)
  (or (%member-timestamp-format slot)
      (get (member-target-type slot) :timestamp-format)))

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
  `(eval-when (:compile-toplevel :load-toplevel :execute)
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

(defclass smithy-interface-metaclass (smithy-structure-metaclass) ())
(defclass smithy-interface (smithy-structure) ())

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

(defmethod c2mop:direct-slot-definition-class ((class smithy-interface-metaclass) &key &allow-other-keys)
  'interface-member-class)

(defmacro define-interface (name superclasses direct-slots &rest options)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (get ',name :smithy-type) 'smithy-structure)
     (defclass ,name (,@superclasses smithy-interface)
       ,direct-slots
       (:metaclass smithy-interface-metaclass)
       ,@options)))

(defun member-smithy-type (member-slot)
  (let ((type (member-target-type member-slot)))
    (or (get type :smithy-type)
        type)))

(defclass smithy-input-metaclass (smithy-interface-metaclass) ())
(defclass smithy-input (smithy-interface) ())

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
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (get ',name :smithy-type) 'smithy-structure)
     (defclass ,name (,@superclasses smithy-input)
       ,direct-slots
       (:metaclass smithy-input-metaclass)
       ,@options)))

(defclass smithy-output-metaclass (smithy-interface-metaclass) ())
(defclass smithy-output (smithy-interface) ())

(defclass output-member-class (interface-member-class)
  ((http-response-code :initarg :http-response-code
                       :initform nil
                       :accessor output-http-response-code)))

(defmethod c2mop:direct-slot-definition-class ((class smithy-output-metaclass) &key &allow-other-keys)
  'output-member-class)

(defmacro define-output (name superclasses direct-slots &rest options)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (get ',name :smithy-type) 'smithy-structure)
     (defclass ,name (,@superclasses smithy-output)
       ,direct-slots
       (:metaclass smithy-output-metaclass)
       ,@options)))

(defclass smithy-error-metaclass (smithy-structure-metaclass)
  ((error-name :initarg :error-name
               :reader error-name)
   (error-code :initarg :error-code
               :reader error-code)
   (condition-class :initarg :condition-class
                    :reader error-condition-class)))
(defclass smithy-error (smithy-structure) ())

(defclass error-member-class (interface-member-class) ())

(defmethod c2mop:direct-slot-definition-class ((class smithy-error-metaclass) &key &allow-other-keys)
  'error-member-class)

(defmacro define-error (name superclasses direct-slots &rest options)
  (let ((base-class (cdr (find :base-class options :key #'car))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (get ',name :smithy-type) 'smithy-error)
       (setf (get ',name :error-shape) ',(symbolicate :% name))
       (defclass ,(symbolicate :% name) (,@(mapcar (lambda (class)
                                                     (symbolicate :% class))
                                                   superclasses)
                                         smithy-error)
         ,direct-slots
         (:metaclass smithy-error-metaclass)
         (:condition-class ,name)
         ,@(remove :base-class options :key #'car))
       (define-condition ,name (,@superclasses ,@base-class)
         (,@(mapcar (lambda (slot-definition)
                      (let ((slot-name (car slot-definition)))
                        `(,slot-name :initarg ,(make-keyword slot-name))))
                    direct-slots))))))

(defun make-error-condition (error-class params &key status headers body operation-name)
  (apply #'make-condition (first (error-condition-class error-class))
         :%operation-name operation-name
         :%body body
         :%headers headers
         :%status status
         (mappend (lambda (slot)
                    (assert (member-name slot))
                    (let ((value (or (assoc-utils:aget params (member-name slot))
                                     (and (consp body)
                                          (ignore-errors
                                           (cdr (assoc (member-name slot) body :test 'equalp)))))))
                      (when value
                        (list
                         (first (c2mop:slot-definition-initargs slot))
                         value))))
                  (interface-slots error-class))))

(defclass smithy-union (smithy-structure) ())

(defmacro define-union (name (&rest mixins) members &rest options)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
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

(defun xml-name (value)
  (typecase value
    (smithy-structure
     (first (slot-value (class-of value) 'xml-name)))
    (smithy-structure-metaclass
     (first (slot-value value 'xml-name)))
    (otherwise
     (get (type-of value) :xml-name))))

(defun xml-namespace (value)
  (typecase value
    (smithy-structure
     (first (slot-value (class-of value) 'xml-namespace)))
    (otherwise
     (get (type-of value) :xml-namespace))))

(defun interface-slots (interface-class)
  (let ((superclasses
          (remove-if (lambda (super)
                       (member (class-name super) '(smithy-input smithy-output smithy-interface smithy-structure)
                               :test 'eq))
                     (c2mop:class-direct-superclasses interface-class))))
    (append (c2mop:class-direct-slots interface-class)
            (when superclasses
              (mappend #'interface-slots superclasses)))))

(defun http-label-values (input)
  (etypecase input
    (smithy-input
     (mapcar (lambda (slot)
               (unless (slot-boundp input (c2mop:slot-definition-name slot))
                 (error 'error:missing-http-label
                        :label-name (c2mop:slot-definition-name slot)))
               (cons
                (member-name slot)
                (let ((value (slot-value input (c2mop:slot-definition-name slot))))
                  ;; https://smithy.io/2.0/spec/http-bindings.html#id8
                  (case (member-smithy-type slot)
                    (type:boolean
                     (if value "true" "false"))
                    (type:timestamp
                     (let ((format (or (member-timestamp-format slot) "date-time")))
                       (cond
                         ((string= format "date-time")
                          (local-time:format-timestring nil (local-time:unix-to-timestamp value)
                                                        :format '((:year 4) #\- (:month 2) #\- (:day 2) #\T (:hour 2) #\: (:min 2) #\: (:sec 2) :gmt-offset-or-z)
                                                        :timezone local-time:+gmt-zone+))
                         ((string= format "http-date")
                          (local-time:format-timestring nil (local-time:unix-to-timestamp value)
                                                        :format '(:short-weekday ", " (:day 2) #\Space :short-month #\Space (:year 4) #\Space (:hour 2) #\: (:min 2) #\: (:sec 2) #\Space "GMT")
                                                        :timezone local-time:+gmt-zone+))
                         ((string= format "epoch-seconds")
                          value)
                         (t
                          (warn "Invalid timestamp format: ~A" format)
                          value))))
                    (otherwise
                     value)))))
             (remove-if-not
              (conjoin (lambda (slot)
                         (typep slot 'input-member-class))
                       #'input-member-http-label)
              (interface-slots (class-of input)))))
    (smithy-structure nil)))

(defun host-label-values (input)
  (etypecase input
    (smithy-input
     (mapcar (lambda (slot)
               (unless (slot-boundp input (c2mop:slot-definition-name slot))
                 (error 'error:missing-http-label
                        :label-name (c2mop:slot-definition-name slot)))
               (cons
                (member-name slot)
                (slot-value input (c2mop:slot-definition-name slot))))
             (remove-if-not
              (conjoin (lambda (slot)
                         (typep slot 'input-member-class))
                       #'input-member-host-label)
              (interface-slots (class-of input)))))
    (smithy-structure nil)))

(defun map->query-params (alist)
  "Convert a map to an alist as query params that has multiple values.
The map's values must be strings or lists of strings."
  (mappend (lambda (kv)
             (if (listp (cdr kv))
                 (mapcar (lambda (v) (cons (car kv) v)) (cdr kv))
                 (list kv)))
           alist))

(defun serialize-slot-value (slot value)
  (let ((*timestamp-format* "http-date")
        (*quote-string* nil))
    (declare (special *timestamp-format*
                      *quote-string*))
    (labels ((serialize-list (member-type values)
               (let ((*quote-string* t))
                 (declare (special *quote-string*))
                 (map 'vector
                      (lambda (v)
                        (serialize-value member-type v))
                      values)))
             (serialize-map (key-type value-type value)
               (mapcar (lambda (kv)
                         (cons
                          (serialize-value key-type (car kv))
                          (serialize-value value-type (cdr kv))))
                       value))
             (serialize-enum (enum-type value)
               (or (enum-value enum-type value)
                   (error "Invalid enum for ~A: ~S" enum-type value)))
             (serialize-value (member-type value)
               (if (eq (get member-type :smithy-type) 'type:enum)
                   (serialize-enum member-type value)
                   (serialize-simple-value (or (get member-type :smithy-type)
                                               member-type)
                                           value)))
             (serialize-simple-value (member-type value)
               (ecase member-type
                 (type:enum
                  (error "Must not come here"))
                 (type:timestamp
                  (let ((format (get member-type :timestamp-format *timestamp-format*)))
                    (cond
                      ((string= format "date-time")
                       (local-time:format-timestring nil (local-time:unix-to-timestamp value)
                                                     :format '((:year 4) #\- (:month 2) #\- (:day 2) #\T (:hour 2) #\: (:min 2) #\: (:sec 2) :gmt-offset-or-z)
                                                     :timezone local-time:+gmt-zone+))
                      ((string= format "http-date")
                       (local-time:format-timestring nil (local-time:unix-to-timestamp value)
                                                     :format '(:short-weekday ", " (:day 2) #\Space :short-month #\Space (:year 4) #\Space (:hour 2) #\: (:min 2) #\: (:sec 2) #\Space "GMT")
                                                     :timezone local-time:+gmt-zone+))
                      ((string= format "epoch-seconds")
                       value)
                      (t
                       (warn "Invalid timestamp format: ~A" format)
                       value))))
                 (type:document value)
                 ((type:byte type:short type:integer type:big-integer type:long)
                  (write-to-string value))
                 ((type:float type:double type:big-decimal)
                  (format nil "~F" value))
                 (type:string
                  (let ((v (util:to-string value member-type)))
                    (if (and *quote-string*
                             (position-if (lambda (char)
                                            (or (char= #\, char)
                                                (char= #\" char)))
                                          v))
                        (prin1-to-string v)
                        v)))
                 (type:boolean
                  (util:to-string value member-type))))
             (serialize (slot value)
               (case (ensure-car (member-smithy-type slot))
                 (type:list
                  (let ((member-type (second (member-smithy-type slot))))
                    (serialize-list member-type value)))
                 (type:map
                  (destructuring-bind (key-type value-type)
                      (rest (member-smithy-type slot))
                    (serialize-map key-type value-type value)))
                 (type:enum
                  (serialize-enum (member-target-type slot) value))
                 (otherwise
                  (let ((*timestamp-format* (or (member-timestamp-format slot)
                                                *timestamp-format*)))
                    (declare (special *timestamp-format*))
                    (serialize-value (member-target-type slot) value))))))
      (serialize slot value))))

(defun http-query-values (interface)
  (etypecase interface
    (smithy-input
     (let* ((slots (interface-slots (class-of interface)))
            (http-query-params-slot (find-if (conjoin (lambda (slot)
                                                        (typep slot 'input-member-class))
                                                      #'input-member-http-query-params)
                                             slots))
            (http-query-slots (remove-if-not (conjoin (lambda (slot)
                                                        (typep slot 'input-member-class))
                                                      #'input-member-http-query)
                                             slots)))
       (append
        (and http-query-params-slot
             (when (slot-boundp interface (c2mop:slot-definition-name http-query-params-slot))
               (map->query-params
                (slot-value interface (c2mop:slot-definition-name http-query-params-slot)))))
        (mappend (lambda (slot)
                   (when (slot-boundp interface (c2mop:slot-definition-name slot))
                     (let* ((value (slot-value interface (c2mop:slot-definition-name slot)))
                            (value (serialize-slot-value slot value)))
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
                                   value))))))))
                 http-query-slots))))
    (smithy-structure nil)))

(defun http-header-slots (interface)
  (let ((metaclass (etypecase interface
                     (smithy-interface (class-of interface))
                     (smithy-interface-metaclass interface)
                     ((or smithy-structure
                          smithy-structure-metaclass)
                      (return-from http-header-slots nil)))))
    (remove-if-not (disjoin #'member-http-prefix-headers #'member-http-header)
                   (remove-if-not (lambda (slot)
                                    (typep slot 'interface-member-class))
                                  (interface-slots metaclass)))))

(defun serialize-header-value (slot value)
  (let ((value (serialize-slot-value slot value)))
    (etypecase value
      (string value)
      (integer (write-to-string value))
      (float (format nil "~F" value))
      (vector
       (format nil "~{~A~^, ~}" (coerce value 'list))))))

(defun http-header-values (interface)
  (etypecase interface
    (smithy-interface
     (let ((http-header-slots (http-header-slots interface)))
       (loop for slot in http-header-slots
             for value = (and (slot-boundp interface (c2mop:slot-definition-name slot))
                              (slot-value interface (c2mop:slot-definition-name slot)))
             if (not (slot-boundp interface (c2mop:slot-definition-name slot)))
               append nil
             else
               if (member-http-prefix-headers slot)
                 append
                 (progn
                   (check-type value assoc-utils:alist)
                   (let ((header-prefix (member-http-prefix-headers slot)))
                     (mapcar (lambda (kv)
                               (cons (format nil "~(~A~A~)" header-prefix (car kv))
                                     (cdr kv)))
                             value))) into prefix-headers
             else
               append
               (let ((value (serialize-header-value slot value)))
                 (when value
                   (list
                    (cons (member-http-header slot) value))))
               into headers
             finally
                (return
                  (let ((header-keys (mapcar #'car headers)))
                    (nconc headers
                           (delete-if (lambda (header)
                                        (member (car header) header-keys
                                                :test 'equal))
                                      prefix-headers)))))))
    (smithy-structure nil)))

(defun interface-streaming-p (interface)
  (let* ((metaclass (etypecase interface
                     (smithy-interface (class-of interface))
                     (smithy-interface-metaclass interface)
                     ((or smithy-structure
                          smithy-structure-metaclass)
                      (return-from interface-streaming-p nil))))
         (payload-slot (find-if #'member-http-payload
                                (c2mop:class-direct-slots metaclass))))
    (and payload-slot
         (get (member-target-type payload-slot) :streaming))))

(defun http-payload-slots (interface)
  (let ((metaclass (etypecase interface
                     (smithy-interface (class-of interface))
                     (smithy-interface-metaclass interface)
                     (smithy-structure
                      (return-from http-payload-slots
                        (c2mop:class-direct-slots (class-of interface))))
                     (smithy-structure-metaclass
                      (return-from http-payload-slots
                        (c2mop:class-direct-slots interface))))))
    (or (find-if #'member-http-payload
                 (c2mop:class-direct-slots metaclass))
        (remove-if (etypecase interface
                     (smithy-input
                      (disjoin
                       #'member-xml-attribute-p
                       (conjoin
                        (lambda (slot)
                          (typep slot 'interface-member-class))
                        (disjoin
                         (conjoin
                          (lambda (slot)
                            (typep slot 'input-member-class))
                          (disjoin
                           #'input-member-http-label
                           #'input-member-http-query
                           #'input-member-http-query-params))
                         #'member-http-prefix-headers
                         #'member-http-header))))
                     (smithy-interface-metaclass
                      (disjoin #'member-http-prefix-headers
                               #'member-http-header
                               #'member-xml-attribute-p))
                     (smithy-interface
                      (disjoin #'member-http-prefix-headers
                               #'member-http-header
                               #'member-xml-attribute-p)))
                   (interface-slots metaclass)))))
