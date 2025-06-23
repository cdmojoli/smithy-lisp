(defpackage #:smithy/spec
  (:use #:cl)
  (:import-from #:kebab)
  (:import-from #:closer-mop)
  (:local-nicknames
   (#:util #:smithy/utils)
   (#:trait #:smithy/traits)
   (#:shape #:smithy/shapes))
  (:export #:*spec*
           #:read-spec
           #:shape-id->type))
(in-package #:smithy/spec)

(defparameter *spec* nil)

(defun read-traits (traits-hash)
  (loop for trait-name being the hash-key of traits-hash
          using (hash-value trait-info)
        for trait = (trait:find-trait trait-name)
        if trait
          collect (cons (trait:trait-name trait)
                        (trait:read-trait-value trait-name trait-info))
        else
          do (warn "Unsupported trait: ~A" trait-name)))

(defun read-shape-members (members-hash)
  (loop for member-name being the hash-key of members-hash
          using (hash-value member-info)
        collect (util:with-hash-values ((target "target")
                                        (traits "traits")) member-info
                  (make-instance 'shape:aggregate-type-member
                                 :name member-name
                                 :target target
                                 :traits (and traits
                                              (read-traits traits))))))

(defun read-reference (hash)
  (check-type hash hash-table)
  (util:with-hash-values ((target "target")
                          (traits "traits"))
                         hash
    (check-type target string)
    (check-type traits (or null hash-table))
    (shape:make-reference :target target
                          :traits (and traits
                                       (read-traits traits)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *shape-type-map*
    (let (shape-classes)
      (do-external-symbols (symb (find-package :smithy/shapes) shape-classes)
        (cond
          ((not (find-class symb nil)))
          ((not (subtypep symb 'shape:shape)))
          ((eq symb 'shape:aggregate-type-member))
          ((eq symb 'shape:string-enum)
           (push (cons "enum" symb) shape-classes))
          ((and (not (eq symb 'shape:service))
                (c2mop:class-direct-subclasses (find-class symb))))
          (t
           (push (cons (kebab:to-camel-case (symbol-name symb)) symb)
                 shape-classes)))))))

(defun read-shape (shape-hash)
  (check-type shape-hash hash-table)
  (let* ((type (gethash "type" shape-hash))
         (shape-class (cdr (assoc type *shape-type-map* :test 'equal))))
    (unless shape-class
      (warn "Unsupported shape type: ~A" type)
      (return-from read-shape))
    (let ((shape-obj
            (cond
              ((subtypep shape-class 'shape:primitive-type)
               (make-instance shape-class))
              ((subtypep shape-class 'shape:aggregate-type)
               (util:with-hash-values ((members "members")
                                       (mixins "mixins"))
                                      shape-hash
                 (check-type members hash-table)
                 (check-type mixins (or vector null))

                 (make-instance shape-class
                                :members (read-shape-members members)
                                :mixins (map 'list #'read-reference mixins))))
              ((eq shape-class 'shape:list)
               (util:with-hash-values ((member "member"))
                                      shape-hash
                 (check-type member hash-table)
                 (make-instance 'shape:list
                                :member (read-reference member))))
              ((eq shape-class 'shape:map)
               (util:with-hash-values ((key "key")
                                       (value "value"))
                                      shape-hash
                 (check-type key hash-table)
                 (check-type value (or hash-table null))
                 (apply #'make-instance 'shape:map
                        :key (read-reference key)
                        (and value
                             (list :value (read-reference value))))))
              ((eq shape-class 'shape:operation)
               (util:with-hash-values ((input "input")
                                       (output "output")
                                       (errors "errors"))
                                      shape-hash
                 (check-type input hash-table)
                 (check-type output hash-table)
                 (check-type errors (or null vector))
                 (make-instance 'shape:operation
                                :input (read-reference input)
                                :output (read-reference output)
                                :errors (map 'list #'read-reference errors))))
              ((eq shape-class 'shape:service)
               (util:with-hash-values ((version "version")
                                       (operations "operations")
                                       (errors "errors")
                                       (traits "traits"))
                                      shape-hash
                 (check-type version (or string null))
                 (check-type operations (or vector null))
                 (check-type errors (or vector null))
                 (make-instance 'shape:service
                                :version version
                                :operations (map 'list #'read-reference operations)
                                :errors (map 'list #'read-reference errors)
                                :traits (and traits
                                             (read-traits traits)))))
              (t
               ;; Shouldn't be here
               (error "Unknown class: ~S" shape-class)))))
      (setf (shape:traits shape-obj)
            (and (gethash "traits" shape-hash)
                 (read-traits (gethash "traits" shape-hash))))
      shape-obj)))

(defun read-spec (object)
  (check-type object hash-table)
  (util:with-hash-values ((shapes "shapes"))
                         object
    (loop for shape-name being the hash-key of shapes
            using (hash-value shape-info)
          collect (list shape-name (read-shape shape-info)))))

(defun shape-id->type (shape-id)
  (multiple-value-bind (shape-name namespace)
      (util:parse-shape-id shape-id)
    (cond
      ((equal namespace "smithy.api")
       (multiple-value-bind (type visibility)
           (intern (string-upcase (kebab:to-lisp-case shape-name)) '#:smithy/shapes)
         (unless (eq visibility :external)
           (error "Failed to convert shape-id to type: ~S" shape-id))
         type))
      (t
       (let ((shape (second (assoc shape-id *spec* :test 'equal))))
         (cond
           (shape
            (or (shape:shape-lisp-type shape)
                (util:shape-name->symbol shape-name)))
           ((equal namespace "smithy.api")
            (let ((shape-class-name (cdr (assoc shape-name *shape-type-map* :test 'equal))))
              (or (and shape-class-name
                       (shape:shape-lisp-type (find-class shape-class-name)))
                  (error "Unsupported shape-id: ~S" shape-id))))))))))
