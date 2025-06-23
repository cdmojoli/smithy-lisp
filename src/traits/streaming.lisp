(defpackage #:smithy/traits/streaming
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:streaming
           #:event-payload
           #:requires-length))
(in-package #:smithy/traits/streaming)

;; TODO: Use stream for streaming blob

(defclass streaming-trait (trait:trait) ())

(trait:define-simple-trait (streaming "streaming" streaming-trait) boolean)
(trait:define-simple-trait (event-payload "eventPayload" streaming-trait) boolean)
(trait:define-simple-trait (requires-length "requiresLength" streaming-trait) boolean)
