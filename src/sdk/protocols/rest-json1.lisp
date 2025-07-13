(defpackage #:smithy/sdk/protocols/rest-json1
  (:use #:cl)
  (:local-nicknames
   (#:json #:smithy/sdk/protocols/json)
   (#:base #:smithy/sdk/protocols/base))
  (:export #:rest-json1))
(in-package #:smithy/sdk/protocols/rest-json1)

(defclass rest-json1 (json:json)
  ()
  (:metaclass base:protocol-metaclass)
  (:protocol-id :rest-json1))
