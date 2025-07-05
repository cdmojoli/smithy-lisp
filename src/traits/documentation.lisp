(defpackage #:smithy/traits/documentation
  (:use #:cl)
  (:shadow #:documentation)
  (:local-nicknames
   (#:trait #:smithy/traits/base)
   (#:assoc #:assoc-utils))
  (:export #:deprecated
           #:documentation
           #:examples
           #:external-documentation
           #:internal
           #:recommended
           #:sensitive
           #:since
           #:tags
           #:title
           #:unstable))
(in-package #:smithy/traits/documentation)

(defclass documentation-trait (trait:trait) ())

(trait:define-trait (deprecated "deprecated" documentation-trait)
  (message "message" string)
  (since "since" string))

(trait:define-simple-trait (documentation "documentation" documentation-trait) string)

(defstruct error-example
  shape-id
  content)

(trait:define-type-converter error-example (object)
  (when object
    (make-error-example
     :shape-id (assoc:aget object "shapeId")
     :content (assoc:aget object "content"))))

(trait:define-trait (example "examples" documentation-trait t)
  (title "title" string)
  (documentation "documentation" string)
  (input "input" t)
  (output "output" t)
  (error "error" error-example)
  (allow-constraint-errors "allowConstraintErrors" boolean))

(trait:define-simple-trait (external-documentation "externalDocumentation" documentation-trait) t)

(trait:define-simple-trait (internal "internal" documentation-trait) boolean)
(trait:define-trait (recommended "recommended" documentation-trait)
  (reason "reason" string))
(trait:define-simple-trait (sensitive "sensitive" documentation-trait) boolean)
(trait:define-simple-trait (since "since" documentation-trait) string)
(trait:define-simple-trait (tags "tags" documentation-trait) list)
(trait:define-simple-trait (title "title" documentation-trait) string)
(trait:define-simple-trait (unstable "unstable" documentation-trait) boolean)
