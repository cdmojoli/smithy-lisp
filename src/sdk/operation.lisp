(defpackage #:smithy/sdk/operation
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:util #:smithy/sdk/utils))
  (:export #:define-operation))
(in-package #:smithy/sdk/operation)

(defvar *operations* (make-hash-table :test 'eq))

(defclass operation ()
  ((input :initarg :input)
   (output :initarg :output)
   (errors :initarg :errors
           :initform '())
   (method :initarg :method
           :initform nil)
   (uri :initarg :uri
        :initform nil)
   (code :initarg :code
         :initform 200)
   (checksum-required :initarg :checksum-required
                      :initform nil)
   (request-algorithm-member :initarg :request-algorithm-member
                             :initform nil)
   (request-checksum-required :initarg :request-checksum-required
                              :initform nil)
   (request-validation-mode-member :initarg :request-validation-mode-member
                                   :initform nil)
   (response-algorithms :initarg :response-algorithms
                        :initform nil)
   (endpoint-prefix :initarg :endpoint-prefix
                    :initform nil)
   (endpoint-host-prefix :initarg :endpoint-host-prefix
                         :initform nil)
   (protocol :initarg :protocol
             :initform nil)))

(defun build-request-operation (operation input)
  (with-slots (method uri) operation
    (values
     method
     ;; TODO: Prepend endpoint-host-prefix (and hostLabel)
     (slot-value operation 'endpoint-prefix)
     (slot-value operation 'protocol)
     (quri:make-uri :defaults
                    (util:apply-uri-pattern uri (shape:http-label-values input))
                    :query (shape:http-query-values input))
     (shape:http-header-values input))))

(defmacro define-operation (name &key input output errors method uri code
                                   checksum-required
                                   request-algorithm-member
                                   request-checksum-required
                                   request-validation-mode-member
                                   response-algorithms
                                   endpoint-host-prefix)
  (let ((input-slots (shape:interface-slots (find-class input))))
    `(progn
       (setf (gethash ',name *operations*)
             (make-instance 'operation
                            :input ',input
                            :output ',output
                            :errors ',(mapcar (lambda (error-class-name)
                                                (cons (shape:error-code error-class-name)
                                                      error-class-name))
                                              errors)
                            :method ,method
                            :uri ,uri
                            :code ,code
                            :checksum-required ,checksum-required
                            :request-algorithm-member ,request-algorithm-member
                            :request-checksum-required ,request-checksum-required
                            :request-validation-mode-member ,request-validation-mode-member
                            :response-algorithms ,response-algorithms
                            :endpoint-prefix (shape:service-endpoint-prefix ,(intern (string '#:*service*)))
                            :endpoint-host-prefix ,endpoint-host-prefix
                            :protocol (shape:service-protocol ,(intern (string '#:*service*)))))
       (defun ,name (&rest args
                     &key ,@(mapcar #'c2mop:slot-definition-name input-slots))
         (declare (ignore ,@(mapcar #'c2mop:slot-definition-name input-slots)))

         (build-request-operation (gethash ',name *operations*)
                                  (apply #'make-instance ',input args)))
       ',name)))
