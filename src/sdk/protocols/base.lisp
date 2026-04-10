(defpackage #:smithy/sdk/protocols/base
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-cons
                #:with-gensyms
                #:mappend
                #:starts-with-subseq
                #:hash-table-alist
                #:compose)
  (:import-from #:assoc-utils
                #:aget)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:operation #:smithy/sdk/operation)
   (#:service #:smithy/sdk/service)
   (#:util #:smithy/sdk/utils)
   (#:http #:smithy/sdk/http)
   (#:checksum #:smithy/checksum))
  (:export #:protocol
           #:protocol-metaclass
           #:find-protocol
           #:send-request
           #:make-request
           #:make-request-with-protocol
           #:parse-response
           #:serialize-input
           #:serialize-data-as
           #:define-serialize-rule
           #:find-error-shape
           #:additional-headers
           #:decode-payload
           #:encode-payload
           #:deserialize-output-headers
           #:deserialize-output-payload))
(in-package #:smithy/sdk/protocols/base)

(defvar *protocols* (make-hash-table :test 'eq))

(defclass protocol-metaclass (standard-class)
  ((protocol-id :initarg :protocol-id)))

(defmethod initialize-instance :after ((protocol-class protocol-metaclass)
                                       &rest initargs &key protocol-id &allow-other-keys)
  (declare (ignore initargs))
  (setf (gethash (first protocol-id) *protocols*)
        protocol-class))

(defun find-protocol (protocol-id)
  (gethash protocol-id *protocols*))

(defclass protocol () ())

(defmethod c2mop:validate-superclass ((class protocol-metaclass) (super standard-class))
  t)

(defgeneric additional-headers (protocol service operation input)
  (:method (protocol service operation input)
    nil))

(defgeneric make-request-with-protocol (protocol service operation input)
  (:method (protocol service operation input)
    ;; http endpoint may contain queries
    (let* ((path-uri (and (operation:operation-uri operation)
                          (quri:uri (util:apply-uri-pattern (operation:operation-uri operation)
                                                            (and input
                                                                 (shape:http-label-values input))))))
           (headers
             (and input
                  (shape:http-header-values input)))
           (additional-headers
             (and input
                  (additional-headers protocol service operation input))))
      (when (find "content-type"
                  headers
                  :test #'string=
                  :key (compose #'string-downcase #'car))
        (setf additional-headers
              (remove "content-type"
                      headers
                      :test #'string=
                      :key (compose #'string-downcase #'car))))
      (let* ((headers (append additional-headers
                              headers))
             (content-type (cdr
                            (assoc "content-type" headers
                                   :test #'string=
                                   :key #'string-downcase)))
             (payload (encode-payload
                       protocol
                       content-type
                       (and input
                            (serialize-input protocol
                                             service
                                             operation
                                             input)))))
        (http:make-request
         :service-name (service:service-name service)
         :method (operation:operation-method operation)
         :host-prefix (operation:operation-host-prefix operation
                                                       (and input
                                                            (shape:host-label-values input)))
         :path-info (if path-uri
                        (quri:uri-path path-uri)
                        "/")
         :query (append (and path-uri
                             (quri:uri-query-params path-uri))
                        (shape:http-query-values input))
         :headers (append headers
                          (and payload
                               `((:content-length . ,(write-to-string (length payload)))
                                 ,@(and (or (operation:operation-checksum-required operation)
                                            (operation:operation-request-checksum-required operation))
                                        `((:content-md5 . ,(checksum:content-md5 payload)))))))
         :payload payload)))))

(defgeneric decode-payload (protocol content-type payload))

(defgeneric encode-payload (protocol content-type payload))

(defgeneric find-error-shape (protocol operation status headers parsed-payload)
  (:method (protocol operation status headers parsed-payload)
    nil))

(defgeneric send-request (protocol request))

(defgeneric serialize-input (protocol service operation input))

(defgeneric serialize-data-as (protocol smithy-type data &optional target-type))

(defgeneric parse-response (protocol operation response)
  (:method (protocol operation response)
    (let ((status (http:response-status response))
          (headers (http:response-headers response))
          (payload (http:response-payload response)))
      (cond
        ((<= 200 status 299)
         (when (operation:operation-output operation)
           (let ((parsed-payload (decode-payload protocol (gethash "content-type" headers) payload)))
             (cond
               ((streamp parsed-payload)
                parsed-payload)
               (t
                (let* ((output-class-name (operation:operation-output operation))
                       (output-class (find-class output-class-name)))
                  (append (deserialize-output-headers protocol output-class headers)
                          (deserialize-output-payload protocol output-class parsed-payload))))))))
        (t
         (let* ((parsed-payload (decode-payload protocol (gethash "content-type" headers) payload))
                (error-class-name (find-error-shape protocol operation status headers parsed-payload))
                (error-shape-class-name (and error-class-name
                                             (get error-class-name :error-shape)))
                (error-shape-class (and error-shape-class-name
                                        (find-class error-shape-class-name))))
           (cond
             (error-shape-class
              (error
               (shape:make-error-condition
                error-shape-class
                (append (deserialize-output-headers protocol error-shape-class headers)
                        (deserialize-output-payload protocol error-shape-class parsed-payload))
                :operation-name (operation:operation-shape-name operation)
                :status status
                :headers headers
                :body parsed-payload)))
             (t
              (error "Error returned for ~A (Code: ~A)

=== Headers ===
~S

=== Body ===
~S"
                     (operation:operation-name operation)
                     status
                     (hash-table-alist headers)
                     parsed-payload)))))))))

(defun ensure-service-protocol (service)
  (or (service:service-protocol service)
      (setf (service:service-protocol service)
            (let ((protocol-class (find-protocol (service:service-protocol-name service))))
              (unless protocol-class
                (error "Unknown protocol: ~A" (service:service-protocol-name service)))
              (apply #'make-instance (class-name protocol-class)
                     (service:service-protocol-args service))))))

(defun make-request (operation input)
  (etypecase operation
    (symbol (make-request (operation:find-operation operation) input))
    (operation:operation
     (let* ((service (service:operation-service operation))
            (protocol (ensure-service-protocol service)))
       (make-request-with-protocol protocol
                                   service
                                   operation
                                   input)))))

(defun operation:invoke-operation (operation input)
  (check-type operation operation:operation)
  (let* ((service (service:operation-service operation))
         (protocol (ensure-service-protocol service)))
    (parse-response protocol
                    operation
                    (send-request
                     protocol
                     (make-request-with-protocol protocol
                                                 service
                                                 operation
                                                 input)))))

(defmacro define-serialize-rule ((protocol-class smithy-types) (data &optional target-type) &body body)
  (with-gensyms (protocol ignore)
    `(progn
       ,@(mapcar (lambda (smithy-type)
                   `(defmethod serialize-data-as (,(if (consp protocol-class) protocol-class `(,protocol ,protocol-class)) (smithy-type (eql ',smithy-type)) ,data &optional ,(or target-type ignore))
                      ,@(unless target-type `((declare (ignore ,ignore))))
                      ,@body))
                 (ensure-cons smithy-types)))))

(defgeneric deserialize-output-headers (protocol output-class headers)
  (:method (protocol output-class headers)
    (check-type headers hash-table)
    (let ((header-slots (shape:http-header-slots output-class)))
      (cond
        ((null header-slots) nil)
        ((consp header-slots)
         (mapcar (lambda (slot)
                   (cons
                    (shape:member-name slot)
                    (gethash (string-downcase (shape:member-http-header slot)) headers)))
                 header-slots))
        (t
         ;; Make an alist as a map
         (let* ((header-prefix-slot header-slots)
                (header-prefix
                  (string-downcase
                   (shape:member-http-prefix-headers header-prefix-slot))))
           `((,(shape:member-name header-prefix-slot)
              .
              ,(loop for header-name being the hash-keys of headers
                     when (starts-with-subseq header-prefix header-name)
                       collect (cons
                                (subseq header-name (length header-prefix))
                                (gethash header-name headers)))))))))))

(defgeneric deserialize-output-payload (protocol output-class parsed-payload))
