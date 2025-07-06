(defpackage #:smithy/sdk/operation
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:util #:smithy/sdk/utils))
  (:export #:define-operation
           #:operation-input
           #:operation-output
           #:operation-errors
           #:operation-method
           #:operation-uri
           #:operation-code))
(in-package #:smithy/sdk/operation)

(defvar *operations* (make-hash-table :test 'eq))

(defclass operation ()
  ((input :initarg :input
          :reader operation-input)
   (output :initarg :output
           :reader operation-output)
   (errors :initarg :errors
           :initform '()
           :reader operation-errors)
   (method :initarg :method
           :initform nil
           :reader operation-method)
   (uri :initarg :uri
        :initform nil
        :reader operation-uri)
   (code :initarg :code
         :initform 200
         :reader operation-code)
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
   (endpoint-host-prefix :initarg :endpoint-host-prefix
                         :initform nil)))

(defmethod initialize-instance :after ((operation operation) &rest initargs &key errors &allow-other-keys)
  (declare (ignore initargs))
  (when errors
    (setf (slot-value operation 'errors)
          (mapcar (lambda (error)
                    (cons (shape:error-code (find-class (get error :error-shape)))
                          error))
                  errors))))

(defun build-request-operation (operation input)
  (with-slots (method uri) operation
    (values
     method
     ;; TODO: Prepend endpoint-host-prefix (and hostLabel)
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
                            :errors ',errors
                            :method ,method
                            :uri ,uri
                            :code ,code
                            :checksum-required ,checksum-required
                            :request-algorithm-member ,request-algorithm-member
                            :request-checksum-required ,request-checksum-required
                            :request-validation-mode-member ,request-validation-mode-member
                            :response-algorithms ,response-algorithms
                            :endpoint-host-prefix ,endpoint-host-prefix))
       (defun ,name (&rest args
                     &key ,@(mapcar #'c2mop:slot-definition-name input-slots))
         (declare (ignore ,@(mapcar #'c2mop:slot-definition-name input-slots)))

         (build-request-operation (gethash ',name *operations*)
                                  (apply #'make-instance ',input args)))
       ',name)))
