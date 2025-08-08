(defpackage #:smithy/sdk/http
  (:use #:cl)
  (:export #:request
           #:request-service-name
           #:request-method
           #:request-host-prefix
           #:request-path-info
           #:request-query
           #:request-headers
           #:request-payload
           #:request-streaming-p
           #:response
           #:response-status
           #:response-headers
           #:response-payload
           #:make-request
           #:make-response))
(in-package #:smithy/sdk/http)

(defstruct request
  service-name
  method
  host-prefix
  path-info
  query
  headers
  payload
  streaming-p)

(defstruct response
  status
  headers
  payload)
