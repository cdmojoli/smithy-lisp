(defpackage #:smithy/sdk/service
  (:use #:cl)
  (:import-from #:alexandria
                #:starts-with-subseq
                #:mappend
                #:make-keyword)
  (:local-nicknames
   (#:operation #:smithy/sdk/operation)
   (#:assoc #:assoc-utils))
  (:export #:define-service
           #:package-services
           #:service-operations
           #:service-name
           #:service-version
           #:service-shape-name
           #:operation-service
           #:service-protocol
           #:service-protocol-name
           #:service-protocol-args
           #:aws-service
           #:aws-service-arn-namespace))
(in-package #:smithy/sdk/service)

(defclass service ()
  ((name :initarg :name
         :reader service-name)
   (shape-name :initarg :shape-name
               :reader service-shape-name)
   (version :initarg :version
            :reader service-version)
   (title :initarg :title)
   (operations :initarg :operations
               :accessor service-operations)
   (errors :initarg :errors
           :accessor service-errors)
   (xml-namespace :initarg :xml-namespace
                  :initform nil
                  :accessor service-xml-namespace)
   (protocol-name :initarg :protocol-name
                  :initform nil
                  :accessor service-protocol-name)
   (protocol-args :initarg :protocol-args
                  :initform nil
                  :accessor service-protocol-args)
   (protocol :initform nil
             :accessor service-protocol)))

(defvar *custom-service-classes*
  (make-hash-table :test 'equal))

(defmacro define-custom-service-trait (trait-smithy-id service-class-name)
  `(setf (gethash ,trait-smithy-id *custom-service-classes*)
         ',service-class-name))

(defun make-service (&rest initargs &key traits &allow-other-keys)
  (apply #'make-instance
         (loop for (trait-smithy-id . nil) in traits
               when (gethash trait-smithy-id *custom-service-classes*)
                 do (return (gethash trait-smithy-id *custom-service-classes*))
               finally
                  (return 'service))
         initargs))

(defvar *package-services* (make-hash-table :test 'eq))

(defun package-services (package)
  (values (gethash package *package-services*)))

(defun operation-service (operation)
  (let* ((operation-name (operation:operation-name operation))
         (services (package-services (symbol-package operation-name))))
    (or (cond
          ((null services) nil)
          ((null (rest services))
           (first services))
          (t
           (find-if (lambda (service)
                      (find operation-name
                            (service-operations service)))
                    services)))
        (error "No service is connected to this operation: ~A" operation))))

(defmacro define-service (name &rest args &key shape-name version title operations errors traits xml-namespace)
  (declare (ignore shape-name version title operations errors traits xml-namespace))
  `(progn
     (push (make-service :name ',name ,@args)
           (gethash *package* *package-services*))
     ',name))

(define-custom-service-trait "aws.api#service" aws-service)

(defclass aws-service (service)
  ((arn-namespace :initarg :arn-namespace
                  :reader aws-service-arn-namespace)
   (sdk-id :initarg :sdk-id)
   (endpoint-prefix :initarg :endpoint-prefix
                    :accessor aws-service-endpoint-prefix)
   (auth :initarg :auth)))

(defmethod initialize-instance ((class aws-service) &rest initargs &key traits &allow-other-keys)
  (assoc:with-keys ((service "aws.api#service"))
      traits
    (let ((auth (find-if (lambda (trait)
                           (starts-with-subseq "aws.auth#" (car trait)))
                         traits))
          (protocol (find-if (lambda (trait)
                               (starts-with-subseq "aws.protocols#" (car trait)))
                             traits)))
      (assoc:with-keys ((sdk-id "sdkId")
                        (arn-namespace "arnNamespace")
                        (endpoint-prefix "endpointPrefix"))
          service
        (apply #'call-next-method class
               :arn-namespace arn-namespace
               :sdk-id sdk-id
               :endpoint-prefix endpoint-prefix
               :auth (and auth
                          `(,(cond
                               ((string= (first auth) "aws.auth#sigv4")
                                :sigv4)
                               ((string= (first auth) "aws.auth#sigv4a")
                                :sigv4a))
                            ,(assoc:aget (cdr auth) "name")))
               :protocol-name
               (and protocol
                    (cond
                      ((string= (car protocol) "aws.protocols#restJson1")
                       :rest-json1)
                      ((string= (car protocol) "aws.protocols#awsJson1_0")
                       :aws-json1-0)
                      ((string= (car protocol) "aws.protocols#awsJson1_1")
                       :aws-json1-1)
                      ((string= (car protocol) "aws.protocols#restXml")
                       :rest-xml)
                      ((string= (car protocol) "aws.protocols#awsQuery")
                       :aws-query)
                      ((string= (car protocol) "aws.protocols#ec2Query")
                       :ec2-query)))
               :protocol-args (mappend (lambda (kv)
                                         (list (make-keyword (string-upcase (kebab:to-lisp-case (car kv))))
                                               (cdr kv)))
                                       (cdr protocol))
               initargs)))))
