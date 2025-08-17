(defpackage #:smithy/spec
  (:use #:cl)
  (:import-from #:kebab)
  (:local-nicknames
   (#:util #:smithy/utils)
   (#:trait #:smithy/traits)
   (#:shape #:smithy/shapes)
   (#:assoc #:assoc-utils))
  (:export #:*spec*
           #:read-spec
           #:shape-id->type))
(in-package #:smithy/spec)

(defparameter *spec* nil)

(defun read-traits (traits)
  (loop for (trait-name . trait-info) in traits
        for trait = (trait:find-trait trait-name)
        if trait
          collect (cons (trait:trait-name trait)
                        (trait:read-trait-value trait-name trait-info))
        else
          do (warn "Unsupported trait: ~A" trait-name)))

(defun read-shape-members (members)
  (loop for (member-name . member-info) in members
        collect (assoc:with-keys ((target "target")
                                  (traits "traits")) member-info
                  (make-instance 'shape:aggregate-type-member
                                 :name member-name
                                 :target target
                                 :traits (and traits
                                              (read-traits traits))
                                 :raw-traits traits))))

(defun read-reference (object)
  (check-type object assoc:alist)
  (assoc:with-keys ((target "target")
                    (traits "traits")) object
    (check-type target string)
    (check-type traits assoc:alist)
    (shape:make-reference :target target
                          :traits (and traits
                                       (read-traits traits))
                          :raw-traits traits)))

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
          (t
           (push (cons (kebab:to-pascal-case (symbol-name symb)) symb)
                 shape-classes)))))))

(defun read-shape (shape)
  (check-type shape assoc:alist)
  (let* ((type (assoc:aget shape "type"))
         (shape-class (cdr (assoc type *shape-type-map* :test 'string-equal))))
    (unless shape-class
      (warn "Unsupported shape type: ~A" type)
      (return-from read-shape))
    (let ((shape-obj
            (cond
              ((subtypep shape-class 'shape:primitive-type)
               (make-instance shape-class))
              ((subtypep shape-class 'shape:aggregate-type)
               (assoc:with-keys ((members "members")
                                 (mixins "mixins")) shape
                 (check-type members assoc:alist)
                 (check-type mixins (or vector null))

                 (make-instance shape-class
                                :members (read-shape-members members)
                                :mixins (map 'list #'read-reference mixins))))
              ((eq shape-class 'shape:list)
               (assoc:with-keys ((member "member")) shape
                 (check-type member assoc:alist)
                 (make-instance 'shape:list
                                :member (read-reference member))))
              ((eq shape-class 'shape:map)
               (assoc:with-keys ((key "key")
                                 (value "value")) shape
                 (check-type key assoc:alist)
                 (check-type value assoc:alist)
                 (apply #'make-instance 'shape:map
                        :key (read-reference key)
                        (and value
                             (list :value (read-reference value))))))
              ((eq shape-class 'shape:operation)
               (assoc:with-keys ((input "input")
                                 (output "output")
                                 (errors "errors")) shape
                 (check-type input assoc:alist)
                 (check-type output assoc:alist)
                 (check-type errors (or null vector))
                 (make-instance 'shape:operation
                                :input (read-reference input)
                                :output (read-reference output)
                                :errors (map 'list #'read-reference errors))))
              ((eq shape-class 'shape:service)
               (assoc:with-keys ((version "version")
                                 (operations "operations")
                                 (errors "errors")
                                 (traits "traits")) shape
                 (check-type version (or string null))
                 (check-type operations (or vector null))
                 (check-type errors (or vector null))
                 (make-instance 'shape:service
                                :version version
                                :operations (map 'list #'read-reference operations)
                                :errors (map 'list #'read-reference errors)
                                :traits (and traits
                                             (read-traits traits))
                                :raw-traits traits)))
              (t
               ;; Shouldn't be here
               (error "Unknown class: ~S" shape-class)))))
      (setf (shape:traits shape-obj)
            (and (assoc:aget shape "traits")
                 (read-traits (assoc:aget shape "traits"))))
      shape-obj)))

(defun read-spec (object &key test)
  (check-type object list)
  (assoc:with-keys ((shapes "shapes")) object
    (loop for (shape-name . shape-info) in shapes
          when (or (null test)
                   (funcall test shape-name))
            collect (list shape-name (read-shape shape-info)))))

(defun shape-id->type (shape-id)
  (multiple-value-bind (shape-name namespace)
      (util:parse-shape-id shape-id)
    (cond
      ((equal shape-id "smithy.api#Unit")
       'null)
      (t
       (if (equal namespace "smithy.api")
           (let ((shape (second (assoc shape-id *spec* :test 'equal))))
             (cond
               (shape
                (util:shape-name->symbol shape-name))
               (t
                (let ((shape-class-name (cdr (assoc shape-name *shape-type-map* :test 'equal))))
                  (or shape-class-name
                      (error "Unsupported shape-id: ~S" shape-id))))))
           (util:shape-name->symbol shape-name))))))
