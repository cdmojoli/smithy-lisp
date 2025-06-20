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
           #:aws-service-endpoint-prefix))
(in-package #:smithy/traits/aws)

(defclass aws-trait (trait:trait) ())

(trait:define-trait (aws-service "aws.api#service" aws-trait)
  (sdk-id "sdkId" string)
  (cloud-formation-name "cloudFormationName" string)
  (arn-namespace "arnNamespace" string)
  (cloud-trail-event-source "cloudTrailEventSource" string)
  (doc-id "docId" string)
  (endpoint-prefix "endpointPrefix" string))
