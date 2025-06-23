(defpackage #:smithy/shapes/service
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:base #:smithy/shapes/base)
   (#:trait #:smithy/traits))
  (:export #:service
           #:service-version
           #:service-operations
           #:service-errors

           #:aws-service
           #:aws-service-sdk-id
           #:aws-service-cloud-formation-name
           #:aws-service-arn-namespace
           #:aws-service-cloud-trail-event-source
           #:aws-service-doc-id
           #:aws-service-endpoint-prefix))
(in-package #:smithy/shapes/service)

(defclass service (base:shape)
  ((version :initarg :version
            :initform nil
            :accessor service-version)
   (operations :initarg :operations
               :initform '()
               :accessor service-operations)
   (errors :initarg :errors
           :initform '()
           :accessor service-errors)))

(defmethod make-instance ((class (eql (find-class 'service))) &rest initargs &key traits &allow-other-keys)
  (cond
    ((assoc 'trait:aws-service traits)
     (let ((aws-service (cdr (assoc 'trait:aws-service traits))))
       (apply #'make-instance 'aws-service
              :sdk-id (trait:aws-service-sdk-id aws-service)
              :cloud-formation-name (trait:aws-service-cloud-formation-name aws-service)
              :arn-namespace (trait:aws-service-arn-namespace aws-service)
              :cloud-trail-event-source (trait:aws-service-cloud-trail-event-source aws-service)
              :doc-id (trait:aws-service-doc-id aws-service)
              :endpoint-prefix (trait:aws-service-endpoint-prefix aws-service)
              initargs)))
    (t
     (call-next-method))))

(defmethod base:shape-dependencies ((shape service))
  (append (mappend #'base:shape-dependencies
                   (service-operations shape))
          (mappend #'base:shape-dependencies
                   (service-errors shape))))

(defclass aws-service (service)
  ((sdk-id :initarg :sdk-id
           :initform (error ":sdk-id is required")
           :accessor aws-service-sdk-id)
   (cloud-formation-name :initarg :cloud-formation-name
                         :accessor aws-service-cloud-formation-name)
   (arn-namespace :initarg :arn-namespace
                  :accessor aws-service-arn-namespace)
   (cloud-trail-event-source :initarg :cloud-trail-event-source
                             :accessor aws-service-cloud-trail-event-source)
   (doc-id :initarg :doc-id
           :accessor aws-service-doc-id)
   (endpoint-prefix :initarg :endpoint-prefix
                    :accessor aws-service-endpoint-prefix)

   ;; TODO
   (auth :initarg :auth)
   (protocols :initarg :protocols)))
