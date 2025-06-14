(defpackage #:smithy/traits/behavior
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base)))
(in-package #:smithy/traits/behavior)

(defclass behavior-trait (trait:trait) ())

;; Idempotency

(trait:define-simple-trait (idempotent "idempotent" behavior-trait) boolean)
(trait:define-simple-trait (readonly "readonly" behavior-trait) boolean)
(trait:define-trait (retryable "retryable" behavior-trait)
  (throttling "throttling" boolean))

;; Pagination

(trait:define-trait (paginated "paginated" behavior-trait)
  (input-token "inputToken" string)
  (output-token "outputToken" string)
  (items "items" string)
  (page-size "pageSize" string))

;; Compression

(trait:define-trait (request-compression "requestCompression" behavior-trait)
  (encodings "encodings" list))
