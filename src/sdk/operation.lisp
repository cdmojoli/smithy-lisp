(defpackage #:smithy/sdk/operation
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:util #:smithy/sdk/utils))
  (:export #:find-operation
           #:define-operation
           #:invoke-operation
           #:operation
           #:operation-name
           #:operation-shape-name
           #:operation-input
           #:operation-output
           #:operation-errors
           #:operation-method
           #:operation-uri
           #:operation-code
           #:operation-request-compression
           #:operation-checksum-required
           #:operation-request-checksum-algorithm-member
           #:operation-request-checksum-required
           #:operation-request-checksum-validation-mode-member
           #:operation-response-checksum-algorithms
           #:operation-host-prefix
           #:operation-request-tests
           #:operation-response-tests))
(in-package #:smithy/sdk/operation)

(defvar *operations* (make-hash-table :test 'eq))

(defun find-operation (operation-name)
  (check-type operation-name symbol)
  (or (gethash operation-name *operations*)
      (error "Operation '~A' not found" operation-name)))

(defclass operation ()
  ((name :initarg :name
         :reader operation-name)
   (shape-name :initarg :shape-name
               :reader operation-shape-name)
   (input :initarg :input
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
   (request-compression :initarg :request-compression
                        :initform nil
                        :reader operation-request-compression)
   (checksum-required :initarg :checksum-required
                      :initform nil
                      :reader operation-checksum-required)
   (request-checksum-algorithm-member :initarg :request-checksum-algorithm-member
                                      :initform nil
                                      :reader operation-request-checksum-algorithm-member)
   (request-checksum-required :initarg :request-checksum-required
                              :initform nil
                              :reader operation-request-checksum-required)
   (request-checksum-validation-mode-member :initarg :request-checksum-validation-mode-member
                                            :initform nil
                                            :reader operation-request-checksum-validation-mode-member)
   (response-checksum-algorithms :initarg :response-checksum-algorithms
                                 :initform nil
                                 :reader operation-response-checksum-algorithms)
   (endpoint-host-prefix :initarg :endpoint-host-prefix
                         :initform nil)
   (request-tests :initarg :request-tests
                  :initform nil
                  :reader operation-request-tests)
   (response-tests :initarg :response-tests
                   :initform nil
                   :reader operation-response-tests)))

(defmethod initialize-instance :after ((operation operation) &rest initargs &key errors &allow-other-keys)
  (declare (ignore initargs))
  (when errors
    (setf (slot-value operation 'errors)
          (mapcar (lambda (error)
                    (unless (get error :error-shape)
                      (error "~S isn't defined or not an error shape." error))
                    (cons (first (shape:error-code (find-class (get error :error-shape))))
                          error))
                  errors))))

(declaim (ftype (function (operation (or shape:smithy-input null))) invoke-operation))

(defmacro define-operation (name &key input output errors
                                   shape-name
                                   method uri code
                                   request-compression
                                   checksum-required
                                   request-algorithm-member
                                   request-checksum-required
                                   request-validation-mode-member
                                   response-algorithms
                                   endpoint-host-prefix
                                   request-tests response-tests)
  (let* ((input (and (not (eq input 'cl:null))
                     input))
         (output (and (not (eq output 'cl:null))
                      output))
         (input-slots (and input
                          (shape:interface-slots (find-class input)))))
    `(progn
       (setf (gethash ',name *operations*)
             (make-instance 'operation
                            :name ',name
                            :shape-name ,shape-name
                            :input ',input
                            :output ',output
                            :errors ',errors
                            :method ,method
                            :uri ,uri
                            :code ,code
                            :request-compression ,request-compression
                            :checksum-required ,checksum-required
                            :request-checksum-algorithm-member ,request-algorithm-member
                            :request-checksum-required ,request-checksum-required
                            :request-checksum-validation-mode-member ,request-validation-mode-member
                            :response-checksum-algorithms ,response-algorithms
                            :endpoint-host-prefix ,endpoint-host-prefix
                            :request-tests ',request-tests
                            :response-tests ',response-tests))
       (defun ,name ,(if input
                         `(&rest args
                                 &key ,@(mapcar #'c2mop:slot-definition-name input-slots))
                         ())
         ,@(and input
                `((declare (ignore ,@(mapcar #'c2mop:slot-definition-name input-slots)))))

         (invoke-operation (gethash ',name *operations*)
                           ,(if input
                                `(apply #'make-instance ',input args)
                                nil)))
       ',name)))

(defun operation-host-prefix (operation labels)
  (let ((host-prefix (slot-value operation 'endpoint-host-prefix)))
    (when host-prefix
      (util:apply-uri-pattern host-prefix labels))))
