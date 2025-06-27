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
   (request-algorithm-member :initarg :request-algorithm-member)
   (request-checksum-required :initarg :request-checksum-required)
   (request-validation-mode-member :initarg :request-validation-mode-member)
   (response-algorithms :initarg :response-algorithms)))

(defun build-request-operation (operation input)
  (let* ((input-class (find-class (slot-value operation 'input)))
         (slots (shape:interface-slots input-class))
         (http-label-slots (remove-if-not #'shape:input-member-http-label
                                          slots))
         (http-query-slots (remove-if-not #'shape:member-http-query
                                          slots))
         (http-query-params-slot (find-if #'shape:member-http-query-params
                                          slots))
         (http-header-slots (remove-if-not #'shape:member-http-header
                                           slots))
         (http-prefix-headers-slot (find-if #'shape:member-http-prefix-headers
                                            slots)))
    (with-slots (method uri) operation
      (values
       method
       (quri:make-uri :defaults
                      (util:apply-uri-pattern uri (mapcar (lambda (slot)
                                                            (cons
                                                             (shape:member-name slot)
                                                             (slot-value input (c2mop:slot-definition-name slot))))
                                                          http-label-slots))
                      :query
                      (if http-query-params-slot
                          (mappend
                           (lambda (kv)
                             (if (listp (cdr kv))
                                 (mapcar (lambda (v) (cons (car kv) v)) (cdr kv))
                                 (list kv)))
                           (slot-value input (c2mop:slot-definition-name http-query-params-slot)))
                          (remove-if-not #'cdr
                                         (mappend (lambda (slot)
                                                    (let ((value (util:to-string
                                                                  (shape:slot-simple-value input slot)
                                                                  (shape:member-slot-type slot))))
                                                      (typecase value
                                                        (list
                                                         (mapcar (lambda (v)
                                                                   (cons
                                                                    (shape:member-http-query slot)
                                                                    v))
                                                                 value))
                                                        (otherwise
                                                         (list (cons
                                                                (shape:member-http-query slot)
                                                                value))))))
                                                  http-query-slots))))
       (if http-prefix-headers-slot
           (let ((header-prefix (shape:member-http-prefix-headers http-prefix-headers-slot))
                 (value
                   (slot-value input (c2mop:slot-definition-name http-prefix-headers-slot))))
             (mapcar (lambda (kv)
                       (cons (format nil "~(~A~A~)" header-prefix (car kv))
                             (cdr kv)))
                     value))
           (remove-if-not #'cdr
                          (mapcar (lambda (slot)
                                    (let ((value (util:to-string
                                                  (shape:slot-simple-value input slot)
                                                  (shape:member-slot-type slot))))
                                      (cons (slot-value slot 'http-header)
                                            (typecase value
                                              (list
                                               (format nil "~{~A~^, ~}" value))
                                              (otherwise
                                               value)))))
                                  http-header-slots)))))))

(defmacro define-operation (name &key input output errors method uri code
                                   checksum-required
                                   request-algorithm-member
                                   request-checksum-required
                                   request-validation-mode-member
                                   response-algorithms)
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
                            :response-algorithms ,response-algorithms))
       (defun ,name (&rest args
                     &key ,@(mapcar #'c2mop:slot-definition-name input-slots))
         (declare (ignore ,@(mapcar #'c2mop:slot-definition-name input-slots)))
         (build-request-operation (gethash ',name *operations*)
                                  (apply #'make-instance ',input args)))
       ',name)))
