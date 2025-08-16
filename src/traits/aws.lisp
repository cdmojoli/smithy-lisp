(defpackage #:smithy/traits/aws
  (:use #:cl)
  (:local-nicknames
   (#:trait #:smithy/traits/base))
  (:export #:aws-service
           #:aws-service-sdk-id
           #:aws-service-cloud-formation-name
           #:aws-service-arn-namespace
           #:aws-service-cloud-trail-event-source
           #:aws-service-doc-id
           #:aws-service-endpoint-prefix
           #:http-checksum
           #:http-checksum-request-algorithm-member
           #:http-checksum-request-checksum-required
           #:http-checksum-request-validation-mode-member
           #:http-checksum-response-algorithms
           #:aws-sigv4
           #:aws-sigv4-name
           #:aws-sigv4a
           #:aws-sigv4a-name
           #:unsigned-payload
           #:rest-json1
           #:aws-json-1.0
           #:aws-json-1.1
           #:rest-xml
           #:aws-query
           #:aws-query-error
           #:aws-query-error-code
           #:aws-query-error-http-response-code
           #:aws-query-compatible
           #:ec2-query
           #:ec2-query-name
           #:aws-s3-unwrapped-xml-output))
(in-package #:smithy/traits/aws)

(defclass aws-trait (trait:trait) ())

(trait:define-trait (aws-service "aws.api#service" aws-trait)
  (sdk-id "sdkId" string)
  (cloud-formation-name "cloudFormationName" string)
  (arn-namespace "arnNamespace" string)
  (cloud-trail-event-source "cloudTrailEventSource" string)
  (doc-id "docId" string)
  (endpoint-prefix "endpointPrefix" string))

(defclass aws-protocols-trait (aws-trait) ())

(trait:define-trait (http-checksum "aws.protocols#httpChecksum" aws-protocols-trait)
  (request-algorithm-member "requestAlgorithmMember" string)
  (request-checksum-required "requestChecksumRequired" boolean)
  (request-validation-mode-member "requestValidationModeMember" string)
  (response-algorithms "responseAlgorithms" list))

(defclass aws-auth-trait (aws-trait) ())

(trait:define-trait (aws-sigv4 "aws.auth#sigv4" aws-auth-trait)
  (name "name" string :required t))
(trait:define-trait (aws-sigv4a "aws.auth#sigv4a" aws-auth-trait)
  (name "name" string :required t))

(trait:define-simple-trait (unsigned-payload "aws.auth#unsignedPayload" aws-auth-trait) boolean)

(defclass aws-protocols-trait (aws-trait) ())

(trait:define-trait (rest-json1 "aws.protocols#restJson1" aws-protocols-trait)
  (http "http" list)
  (event-stream-http "eventStreamHttp" list))

(trait:define-trait (aws-json-1.0 "aws.protocols#awsJson1_0" aws-protocols-trait)
  (http "http" list)
  (event-stream-http "eventStreamHttp" list))

(trait:define-trait (aws-json-1.1 "aws.protocols#awsJson1_1" aws-protocols-trait)
  (http "http" list)
  (event-stream-http "eventStreamHttp" list))

(trait:define-trait (rest-xml "aws.protocols#restXml" aws-protocols-trait)
  (http "http" list)
  (event-stream-http "eventStreamHttp" list)
  (no-error-wrapping "noErrorWrapping" boolean))

(trait:define-simple-trait (aws-query "aws.protocols#awsQuery" aws-protocols-trait) boolean)

(trait:define-trait (aws-query-error "aws.protocols#awsQueryError" aws-protocols-trait)
  (code "code" string :required t)
  (http-response-code "httpResponseCode" integer :required t))

(trait:define-simple-trait (aws-query-compatible "aws.protocols#awsQueryCompatible" aws-protocols-trait) boolean)

(trait:define-simple-trait (ec2-query "aws.protocols#ec2Query" aws-protocols-trait) boolean)
(trait:define-simple-trait (ec2-query-name "aws.protocols#ec2QueryName" aws-protocols-trait) string)

(trait:define-simple-trait (aws-s3-unwrapped-xml-output "aws.customizations#s3UnwrappedXmlOutput" aws-trait) boolean)
