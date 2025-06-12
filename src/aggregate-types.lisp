(uiop:define-package #:smithy/aggregate-types
  (:use #:cl)
  (:import-from #:closer-mop)
  (:import-from #:alexandria
                #:symbolicate
                #:make-keyword
                #:remove-from-plist
                #:mappend)
  (:local-nicknames
   (#:type #:smithy/simple-types)
   (#:c #:smithy/conditions))
  (:export #:define-list
           #:define-map
           #:define-struct
           #:define-union))
(in-package #:smithy/aggregate-types)

(defclass smithy-list ()
  ((values :initarg :values)))

(defmethod print-object ((smithy-list smithy-list) stream)
  (format stream "(~S ~{~S~^ ~})"
          (class-name (class-of smithy-list))
          (slot-value smithy-list 'values)))

(defgeneric validate-list-members (list)
  (:method ((smithy-list smithy-list))
    (with-slots (values) smithy-list
      (check-type values list)
      (let* ((class (class-of smithy-list))
             (member-type (first (slot-value class 'member))))
        (every (lambda (v)
                 (or (typep v member-type)
                     (error 'c:list-member-type-error
                            :list-type (class-name class)
                            :value v
                            :expected-type member-type
                            :actual-type (type-of v))))
               values)))))

(defmethod initialize-instance :after ((smithy-list smithy-list) &key)
  (validate-list-members smithy-list))

(defclass smithy-list-metaclass (c2mop:standard-class)
  ((member :initarg :member)))

(defmethod c2mop:validate-superclass ((class smithy-list-metaclass) (superclass standard-class))
  t)

(defmacro define-list (name &key member)
  `(progn
     (defclass ,name (smithy-list)
       ()
       (:metaclass smithy-list-metaclass)
       (:member ,member))
     (defun ,name (&rest values)
       (make-instance ',name :values values))
     ',name))

(defclass smithy-map ()
  ((hash :initarg :hash
         :initform (make-hash-table :test 'equal))))

(defclass smithy-map-metaclass (c2mop:standard-class)
  ((key :initarg :key
        :initform (error ":key is required"))
   (value :initarg :value
          :initform '(t))))

(defmethod c2mop:validate-superclass ((class smithy-map-metaclass) (superclass standard-class))
  t)

(defmacro define-map (name &key key value)
  (assert (and key (symbolp key)))
  (assert (symbolp value))
  `(progn
     (defclass ,name (smithy-map) ()
       (:metaclass smithy-map-metaclass)
       (:key key)
       (:value value))
     (defun ,name (&optional (hash (make-hash-table :test 'equal)))
       (make-instance ',name :hash hash))
     ',name))

(defclass smithy-structure ()
  ())

(defgeneric validate-structure-members-with-class (class object)
  (:method (class object)
    (declare (ignore class object))
    t))

(defgeneric validate-structure-members (structure)
  (:method ((structure smithy-structure))
    (validate-structure-members-with-class (type-of structure) structure)))

(defclass smithy-structure-member-slot (c2mop:standard-direct-slot-definition)
  ((data-type :initarg :data-type)
   (required :initarg :required
             :initform nil)))

(defgeneric validate-with-slot (slot value boundp)
  (:method ((slot smithy-structure-member-slot) value boundp)
    (with-slots (data-type required) slot
      (when (and (not boundp)
                 required)
        (error "required"))
      (when (and boundp
                 (not (typep value data-type)))
        (error "type mismatch")))
    t))

(defclass smithy-structure-metaclass (c2mop:standard-class) ())

(defmethod c2mop:validate-superclass ((class smithy-structure-metaclass) (superclass c2mop:standard-class))
  t)

(defmethod c2mop:direct-slot-definition-class ((class smithy-structure-metaclass) &rest initargs)
  (declare (ignore initargs))
  'smithy-structure-member-slot)

(defmethod initialize-instance :around ((structure-class smithy-structure-metaclass) &rest initargs &key direct-superclasses &allow-other-keys)
  (declare (ignore initargs))
  (let* ((structure-class (call-next-method))
         (member-slots (c2mop:class-direct-slots structure-class))
         (generic-function
            (ensure-generic-function 'validate-structure-members-with-class
                                     :lambda-list '(class structure))))
    (add-method
     generic-function
     (make-instance 'standard-method
                    :lambda-list '(class structure)
                    :qualifiers '()
                    :specializers (list (c2mop:intern-eql-specializer (class-name structure-class)) structure-class)
                    :function
                    (lambda (args &rest ignore)
                      (declare (ignore ignore))
                      (let ((structure (second args)))
                        (loop for slot in member-slots
                              for slot-name = (c2mop:slot-definition-name slot)
                              do (validate-with-slot
                                  slot
                                  (and (slot-boundp structure slot-name)
                                       (slot-value structure slot-name))
                                  (slot-boundp structure slot-name)))
                        (loop for super in direct-superclasses
                              do (validate-structure-members-with-class (class-name super) structure)))
                      t)))
    structure-class))

(defmacro define-struct (name (&rest mixins) &rest members)
  (let ((no-default '#:no-default))
    `(progn
       (defclass ,name (,@mixins smithy-structure)
         (,@(loop for (name . keys) in members
                  collect
                  (destructuring-bind (&rest args &key type initarg &allow-other-keys)
                      keys
                    (list* name
                           :data-type type
                           :initarg (or initarg
                                        (make-keyword name))
                           (remove-from-plist args :default)))))
         (:metaclass smithy-structure-metaclass)
         (:default-initargs
          ,@(mappend (lambda (member)
                       (let ((default (getf (cdr member) :default no-default)))
                         (if (eq default no-default)
                             nil
                             (list (make-keyword (car member)) default))))
                     members)))
       (defmethod initialize-instance :after ((structure ,name) &rest initargs)
         (declare (ignore initargs))
         (validate-structure-members structure))
       ',name)))

(defclass smithy-union ()
  ((key :initarg :key)
   (value :initarg :value)))

(defmethod print-object ((union smithy-union) stream)
  (with-slots (key value) union
    (format stream "(~S ~S ~S)"
            (type-of union)
            key value)))

(defmacro define-union (name (&rest mixins) &rest members)
  `(progn
     (defclass ,name (,@mixins smithy-union) ())
     (defun ,(symbolicate name :-value) (key value)
       (declare (ignorable key value))
       (cond
         ,@(loop for (name type) in members
                 collect `((eq key ,(make-keyword name))
                           (check-type value ,type)
                           value))))
     (defun ,name (key value)
       (make-instance ',name
                      :key key
                      :value
                      (or (,(symbolicate name :-value) key value)
                          ,@(mapcar (lambda (mixin)
                                      `(,(symbolicate mixin :-value) key value))
                                    mixins)
                          (progn
                            (warn 'c:unknown-union
                                  :union-name ',name
                                  :key key
                                  :value value)
                            (type:unknown value)))))))
