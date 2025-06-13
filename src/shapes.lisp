(defpackage #:smithy/shapes
  (:use #:cl)
  (:import-from #:alexandria
                #:once-only
                #:make-keyword)
  (:local-nicknames
   (#:sp #:smithy/simple-types)
   (#:ag #:smithy/aggregate-types))
  (:export #:compile-shape))
(in-package #:smithy/shapes)

(defvar *reference* (make-hash-table :test 'equal))

(defmacro define-reference (name type)
  (check-type name string)
  (check-type type symbol)
  `(setf (gethash ,name *reference*) ',type))

(define-reference "smithy.api#String" sp:string)
(define-reference "smithy.api#Integer" sp:integer)
(define-reference "smithy.api#Unit" sp:unit)

(defun find-reference (identifier)
  (values (gethash identifier *reference*)))

(defun target (object)
  "Return the target reference from a shape reference, that is a hash-table which has a key 'target'."
  (check-type object hash-table)
  (find-reference (gethash "target" object)))

(defmacro with-hash-values ((&rest bindings) object &body body)
  (once-only (object)
    `(let (,@(mapcar (lambda (binding)
                       `(,(first binding) (gethash ,(second binding) ,object)))
                     bindings))
       ,@body)))

(defun list-compile (name object)
  (with-hash-values ((member "member")) object
    `(ag:define-list ,name :member ,(target member))))

(defun map-compile (name object)
  (with-hash-values ((key "key")
                   (value "value")) object
    `(ag:define-map ,name
       :key ,(target key)
       ,@(and value
              `(:value ,(target value))))))

(defun structure-compile (name object)
  (with-hash-values ((members "members")
                   (mixins "mixins")) object
    `(ag:define-structure ,name
         (,@(and mixins
                 (mapcar #'target mixins)))
         ,@(loop for member-name being the hash-key of members
                   using (hash-value member-spec)
                 collect
                 (list* (intern-identifier member-name) :type (target member-spec)
                        (with-hash-values ((traits "traits")) member-spec
                          (when traits
                            (append
                             (when (gethash "smithy.api#required" traits)
                               (list :required t))
                             (when (gethash "smithy.api#default" traits)
                               (list :default (gethash "smithy.api#default" traits)))))))))))

(defun union-compile (name object)
  (with-hash-values ((members "members")
                   (mixins "mixins")) object
    `(ag:define-union ,name
         (,@(and mixins
                 (mapcar #'target mixins)))
         ,@(loop for member-name being the hash-key of members
                   using (hash-value member-spec)
                 collect
                 (list member-name (target member-spec))))))

(defun enum-compile (name type object)
  (with-hash-values ((members "members")
                   (mixins "mixins")) object
    `(,(ecase type
         (string 'sp:define-enum)
         (integer 'sp:define-int-enum))
      ,name
      (,@(and mixins
              (mapcar #'target mixins)))
      ,@(loop for member-name being the hash-key of members
                using (hash-value member-spec)
              collect (with-hash-values ((traits "traits")) member-spec
                        (let ((enum (make-keyword (string-upcase member-name)))
                              (enum-value
                                (and traits
                                     (gethash "smithy.api#enumValue" traits))))
                          (if enum-value
                              (list enum enum-value)
                              enum)))))))

(defun string-enum-compile (name object)
  (enum-compile name 'string object))

(defun int-enum-compile (name object)
  (enum-compile name 'integer object))

(defvar *shape-type* (make-hash-table :test 'equal))

(defmacro define-shape-type (type compile-function)
  (check-type type string)
  `(setf (gethash ,type *shape-type*) ,compile-function))

(defmacro define-simple-shape-type (type-id target-type)
  `(define-shape-type ,type-id
       (lambda (name object)
         (declare (ignore object))
         `(deftype ,name () ',,target-type))))

(define-simple-shape-type "blob" 'sp:blob)
(define-simple-shape-type "boolean" 'sp:boolean)
(define-simple-shape-type "document" 'sp:document)
(define-simple-shape-type "string" 'sp:string)
(define-simple-shape-type "byte" 'sp:byte)
(define-simple-shape-type "short" 'sp:short)
(define-simple-shape-type "integer" 'sp:integer)
(define-simple-shape-type "long" 'sp:long)
(define-simple-shape-type "double" 'sp:double)
(define-simple-shape-type "bigInteger" 'sp:big-integer)
(define-simple-shape-type "bigDecimal" 'sp:big-decimal)
(define-simple-shape-type "timestamp" 'sp:timestamp)

(define-shape-type "list" 'list-compile)
(define-shape-type "map" 'map-compile)
(define-shape-type "structure" 'structure-compile)
(define-shape-type "union" 'union-compile)
(define-shape-type "enum" 'string-enum-compile)
(define-shape-type "intEnum" 'int-enum-compile)

(defun parse-smithy-identifier (identifier)
  (check-type identifier string)
  (destructuring-bind (namespace &optional symbol)
      (split-sequence:split-sequence #\# identifier :count 2)
    (if symbol
        (values (string-upcase (kebab:to-lisp-case symbol)) namespace)
        (values (string-upcase (kebab:to-lisp-case namespace)) nil))))

(defun namespace-package (namespace)
  (check-type namespace string)
  ;; TODO
  *package*)

(defun intern-identifier (identifier)
  (multiple-value-bind (symbol-name namespace)
      (parse-smithy-identifier identifier)
    (intern symbol-name
            (if namespace
                (namespace-package namespace)
                *package*))))

(defun find-compile-function (type)
  (or (gethash type *shape-type*)
      (warn "No compile function for ~S" type)))

(defun compile-shape (identifier object)
  (check-type identifier string)
  (let ((name (intern-identifier identifier))
        (compile-function (find-compile-function (gethash "type" object))))
    (when compile-function
      `(progn
         ,(funcall compile-function
                   name
                   object)
         (define-reference ,identifier ,name)))))
