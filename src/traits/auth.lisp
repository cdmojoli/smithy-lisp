(defpackage #:smithy/traits/auth
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:http-basic-auth
           #:http-digest-auth
           #:http-bearer-auth
           #:http-api-key-auth
           #:optional-auth
           #:auth))
(in-package #:smithy/traits/auth)

(defclass auth-trait (trait:trait) ())

(trait:define-simple-trait (http-basic-auth "httpBasicAuth" auth-trait) boolean)
(trait:define-simple-trait (http-digest-auth "httpDigestAuth" auth-trait) boolean)
(trait:define-simple-trait (http-bearer-auth "httpBearerAuth" auth-trait) boolean)

(trait:define-trait (http-api-key-auth "httpApiKeyAuth" auth-trait)
  (name "name" string :required t)
  (in "in" string :required t)
  (scheme "scheme" string))

(trait:define-simple-trait (optional-auth "optionalAuth" auth-trait) boolean)

(trait:define-simple-trait (auth "auth" auth-trait) list)
