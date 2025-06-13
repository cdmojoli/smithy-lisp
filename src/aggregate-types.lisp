(uiop:define-package #:smithy/aggregate-types
  (:use #:cl)
  (:shadow #:union)
  (:import-from #:closer-mop)
  (:import-from #:alexandria
                #:symbolicate
                #:make-keyword
                #:remove-from-plist
                #:mappend
                #:ensure-list)
  (:local-nicknames
   (#:type #:smithy/simple-types)
   (#:c #:smithy/conditions))
  (:export #:define-list
           #:define-map
           #:define-structure
           #:union
           #:define-union))
(in-package #:smithy/aggregate-types)

(defclass smithy-list ()
  ((values :initarg :values)))

(defmethod print-object ((smithy-list smithy-list) stream)
  (format stream "(~S~{ ~S~})"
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

(defgeneric validate-structure-members (structure)
  (:method ((structure smithy-structure))
    (dolist (member (structure-members (class-of structure)))
      (let ((member-name (c2mop:slot-definition-name member)))
        (multiple-value-bind (ok value set-default)
            (validate-with-member (class-name (class-of structure))
                                  member
                                  (and (slot-boundp structure member-name)
                                       (slot-value structure member-name))
                                  (slot-boundp structure member-name))
          (when (and ok set-default)
            (setf (slot-value structure member-name) value)))))
    t))

(defclass smithy-structure-member-slot (c2mop:standard-direct-slot-definition)
  ((data-type :initarg :data-type
              :reader structure-member-type)
   (default :initarg :default
            :reader structure-member-default)
   (required :initarg :required
             :initform nil
             :reader structure-member-required-p)))

(defgeneric validate-with-member (structure-name member value boundp)
  (:method (structure-name (member smithy-structure-member-slot) value boundp)
    (with-slots (data-type required) member
      (block skip
        (let* (set-default
               (value
                 (cond
                   ((not boundp)
                    (cond
                      ((slot-boundp member 'default)
                       (setf set-default t)
                       (slot-value member 'default))
                      (required
                       (error 'c:structure-member-missing
                              :structure-name structure-name
                              :member-name (c2mop:slot-definition-name member)))
                      (t
                       ;; Not bound, not required, and no default -- Skip
                       (return-from skip t))))
                   (t
                    value))))
          (unless (typep value data-type)
            (error 'c:structure-member-type-error
                   :structure-name structure-name
                   :member-name (c2mop:slot-definition-name member)
                   :value value
                   :expected-type data-type
                   :actual-type (type-of value)))
          (values t value set-default))))))

(defclass smithy-structure-metaclass (c2mop:standard-class) ())

(defgeneric structure-direct-members (class)
  (:method ((class (eql (find-class 'smithy-structure))))
    nil)
  (:method ((class smithy-structure-metaclass))
    (c2mop:class-direct-slots class)))

(defgeneric structure-members (class)
  (:method (class)
    nil)
  (:method ((class smithy-structure-metaclass))
    (append (mappend #'structure-members
                     (c2mop:class-direct-superclasses class))
            (ensure-list (structure-direct-members class)))))

(defmethod c2mop:validate-superclass ((class smithy-structure-metaclass) (superclass c2mop:standard-class))
  t)

(defmethod c2mop:direct-slot-definition-class ((class smithy-structure-metaclass) &rest initargs)
  (declare (ignore initargs))
  'smithy-structure-member-slot)

(defmacro define-structure (name (&rest mixins) &rest members)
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
                         (remove-from-plist args :type)))))
       (:metaclass smithy-structure-metaclass))
     (defmethod initialize-instance :after ((structure ,name) &rest initargs)
       (declare (ignore initargs))
       (validate-structure-members structure))
     ',name))

(defclass union ()
  ((key :initarg :key)
   (value :initarg :value)))

(defmethod print-object ((union union) stream)
  (with-slots (key value) union
    (format stream "(~S ~S ~S)"
            (type-of union)
            key value)))

(defmacro define-union (name (&rest mixins) &rest members)
  `(progn
     (defclass ,name (,@mixins union) ())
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
