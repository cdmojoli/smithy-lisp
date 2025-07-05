(defpackage #:smithy/traits/serialization
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:json-name
           #:media-type
           #:timestamp-format
           #:xml-name
           #:xml-flattened
           #:xml-attribute
           #:xml-namespace
           #:xml-namespace-uri
           #:xml-namespace-prefix))
(in-package #:smithy/traits/serialization)

(defclass serialization-trait (trait:trait) ())

(trait:define-simple-trait (json-name "jsonName" serialization-trait) string)
(trait:define-simple-trait (media-type "mediaType" serialization-trait) string)
(trait:define-simple-trait (timestamp-format "timestampFormat" serialization-trait) string)

(trait:define-simple-trait (xml-name "xmlName" serialization-trait) string)
(trait:define-simple-trait (xml-flattened "xmlFlattened" serialization-trait) boolean)
(trait:define-simple-trait (xml-attribute "xmlAttribute" serialization-trait) boolean)

(trait:define-trait (xml-namespace "xmlNamespace" serialization-trait)
  (uri "uri" string :required t)
  (prefix "prefix" string))
