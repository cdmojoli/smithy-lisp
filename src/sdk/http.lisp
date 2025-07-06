(defpackage #:smithy/sdk/http
  (:use #:cl)
  (:export #:request
           #:request-method
           #:request-host-prefix
           #:request-path-info
           #:request-query
           #:request-headers
           #:request-payload
           #:response
           #:response-status
           #:response-headers
           #:response-payload
           #:make-request
           #:make-response))
(in-package #:smithy/sdk/http)

(defstruct request
  method
  host-prefix
  path-info
  query
  headers
  payload)

(defstruct response
  status
  headers
  payload)
