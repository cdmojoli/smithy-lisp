(defpackage #:smithy/traits/type-refinement
  (:use #:cl)
  (:shadow #:error)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:default
           #:added-default
           #:required
           #:client-optional
           #:enum-value
           #:error
           #:input
           #:output
           #:sparse
           #:mixin))
(in-package #:smithy/traits/type-refinement)

(defclass type-refinement-trait (trait:trait) ())

(trait:define-simple-trait (default "default" type-refinement-trait) t)
(trait:define-simple-trait (added-default "addedDefault" type-refinement-trait) boolean)
(trait:define-simple-trait (required "required" type-refinement-trait) boolean)
(trait:define-simple-trait (client-optional "clientOptional" type-refinement-trait) boolean)
(trait:define-simple-trait (enum-value "enumValue" type-refinement-trait) t)
(trait:define-simple-trait (error "error" type-refinement-trait) string)
(trait:define-simple-trait (input "input" type-refinement-trait) boolean)
(trait:define-simple-trait (output "output" type-refinement-trait) boolean)
(trait:define-simple-trait (sparse "sparse" type-refinement-trait) boolean)
(trait:define-simple-trait (mixin "mixin" type-refinement-trait) boolean)
