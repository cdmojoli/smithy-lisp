(defpackage #:smithy/traits/http
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:http
           #:http-method
           #:http-uri
           #:http-code))
(in-package #:smithy/traits/http)

(trait:define-trait (http "http")
  (method "method" string :required t)
  (uri "uri" string :required t)
  (code "code" integer))
