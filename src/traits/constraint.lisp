(defpackage #:smithy/traits/constraint
  (:use #:cl)
  (:shadow #:length)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:id-ref
           #:length
           #:pattern
           #:private
           #:range
           #:unique-items))
(in-package #:smithy/traits/constraint)

(defclass constraint-trait (trait:trait) ())

(trait:define-trait (id-ref "idRef" constraint-trait)
  (fail-when-missing "failWhenMissing" boolean)
  (selector "selector" string)
  (error-message "errorMessage" string))

(trait:define-trait (length "length" constraint-trait)
  (min "min" (integer 0))
  (max "max" (integer 0)))

(trait:define-simple-trait (pattern "pattern" constraint-trait) string)
(trait:define-simple-trait (private "private" constraint-trait) boolean)

(trait:define-trait (range "range")
  (min "min" double-float)
  (max "max" double-float))

(trait:define-simple-trait (unique-items "uniqueItems") boolean)
