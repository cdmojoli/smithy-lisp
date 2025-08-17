(defpackage #:smithy/sdk/test
  (:use #:cl))
(in-package #:smithy/sdk/test)

(defstruct vendor-params)

(defstruct (error-code-params (:include vendor-params))
  (code nil :type string)
  (type nil :type (or string null)))

(defstruct )

(defstruct request-input
  (host nil :type (or string null))
  params
  vendor-params)

(defstruct request-expect
  method
  resolved-host
  (uri nil :type (or string null))
  query-params
  forbid-query-params
  required-query-params
  headers
  forbid-headers
  require-headers
  body
  body-media-type)

(defstruct request-test
  params
  host
  uri

  method
  resolved-host
  query-params
  forbid-query-params
  required-query-params
  headers
  forbid-headers
  require-headers
  body
  body-media-type)

(defun run-request-test (test)
  )

#|
(define-request-test foo-bar (list-buckets-v2)
  :input (:host "www.example.com"
          :uri "/"
          :params '( .... ))
:expected
(:method 
|#
(defmacro define-request-test ((name operation) &key input expected))
