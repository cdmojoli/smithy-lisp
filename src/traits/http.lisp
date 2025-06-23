(defpackage #:smithy/traits/http
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:http
           #:http-method
           #:http-uri
           #:http-code
           #:http-error
           #:http-header
           #:http-label
           #:http-payload
           #:http-prefix-headers
           #:http-query
           #:http-query-params
           #:http-response-code
           #:cors
           #:http-checksum-required))
(in-package #:smithy/traits/http)

(defclass http-trait (trait:trait) ())

(trait:define-trait (http "http" http-trait)
  (method "method" string :required t)
  (uri "uri" string :required t)
  (code "code" integer))

(trait:define-simple-trait (http-error "httpError" http-trait) integer)
(trait:define-simple-trait (http-header "httpHeader" http-trait) string)
(trait:define-simple-trait (http-label "httpLabel" http-trait) boolean)
(trait:define-simple-trait (http-payload "httpPayload" http-trait) boolean)
(trait:define-simple-trait (http-prefix-headers "httpPrefixHeaders" http-trait) string)
(trait:define-simple-trait (http-query "httpQuery" http-trait) string)
(trait:define-simple-trait (http-query-params "httpQueryParams" http-trait) boolean)
(trait:define-simple-trait (http-response-code "httpResponseCode" http-trait) boolean)
(trait:define-trait (cors "cors" http-trait)
  (origin "origin" string)
  (max-age "maxAge" integer)
  (additional-allowed-headers "additionalAllowedHeaders" list)
  (additional-exposed-headers "additionalExposedHeaders" list))
(trait:define-simple-trait (http-checksum-required "httpChecksumRequired" http-trait) boolean)
