(defpackage #:smithy/traits/test
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:http-request-tests
           #:http-response-tests
           #:http-request-test-id
           #:http-request-test-protocol
           #:http-request-test-method
           #:http-request-test-uri
           #:http-request-test-host
           #:http-request-test-resolved-host
           #:http-request-test-auth-scheme
           #:http-request-test-query-params
           #:http-request-test-forbid-query-params
           #:http-request-test-require-query-params
           #:http-request-test-headers
           #:http-request-test-forbid-headers
           #:http-request-test-require-headers
           #:http-request-test-body
           #:http-request-test-body-media-type
           #:http-request-test-params
           #:http-request-test-vendor-params
           #:http-request-test-vendor-params-shape
           #:http-request-test-documentation
           #:http-request-test-tags
           #:http-request-test-applies-to
           #:http-response-test-id
           #:http-response-test-protocol
           #:http-response-test-code
           #:http-response-test-auth-scheme
           #:http-response-test-headers
           #:http-response-test-forbid-headers
           #:http-response-test-require-headers
           #:http-response-test-body
           #:http-response-test-body-media-type
           #:http-response-test-params
           #:http-response-test-vendor-params
           #:http-response-test-vendor-params-shape
           #:http-response-test-documentation
           #:http-response-test-tags
           #:http-response-test-applies-to))
(in-package #:smithy/traits/test)

(defclass test-trait (trait:trait) ())

(trait:define-trait (http-request-tests "smithy.test#httpRequestTests" test-trait t http-request-test-)
  (id "id" string :required t)
  (protocol "protocol" string :required t)
  (method "method" string :required t)
  (uri "uri" string :required t)
  (host "host" string)
  ;; expected
  (resolved-host "resolvedHost" string)
  (auth-scheme "authScheme" string)
  ;; expected
  (query-params "queryParams" list)
  ;; not expected
  (forbid-query-params "forbidQueryParams" list)
  ;; expected
  (require-query-params "requireQueryParams" list)
  ;; expected
  (headers "headers" list)
  ;; not expected
  (forbid-headers "forbidHeaders" list)
  ;; expected
  (require-headers "requireHeaders" list)
  ;; expected
  (body "body" string)
  ;; expected
  (body-media-type "bodyMediaType" string)
  (params "params" t)
  (vendor-params "vendorParams" t)
  (vendor-params-shape "vendorParamsShape" string)
  (documentation "documentation" string)
  (tags "tags" list)
  (applies-to "appliesTo" string))

(trait:define-trait (http-response-tests "smithy.test#httpResponseTests" test-trait t http-response-test-)
  (id "id" string :required t)
  (protocol "protocol" string :required t)
  (code "code" integer :required t)
  (auth-scheme "authScheme" string)
  ;; expected
  (headers "headers" list)
  ;; not expected
  (forbid-headers "forbidHeaders" list)
  ;; expected
  (require-headers "requireHeaders" list)
  ;; expected
  (body "body" string)
  ;; expected
  (body-media-type "bodyMediaType" string)
  (params "params" t)
  (vendor-params "vendorParams" t)
  (vendor-params-shape "vendorParamsShape" string)
  (documentation "documentation" string)
  (tags "tags" list)
  (applies-to "appliesTo" string))
