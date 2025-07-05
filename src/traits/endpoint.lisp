(defpackage #:smithy/traits/endpoint
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:endpoint
           #:endpoint-host-prefix
           #:host-label))
(in-package #:smithy/traits/endpoint)

(defclass endpoint-trait (trait:trait) ())

(trait:define-trait (endpoint "endpoint" endpoint-trait)
  (host-prefix "hostPrefix" string :required t))

(trait:define-simple-trait (host-label "hostLabel" endpoint-trait) boolean)
