(defpackage #:smithy/sdk/http
  (:use #:cl)
  (:export #:request
           #:request-method
           #:request-uri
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
  uri
  headers
  payload)

(defstruct response
  status
  headers
  payload)
