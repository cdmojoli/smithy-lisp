(defpackage #:smithy/sdk/protocols/json
  (:use #:cl)
  (:import-from #:smithy/sdk/protocols/base
                #:define-serialize-rule
                #:serialize-input
                #:serialize-data-as
                #:protocol
                #:encode-payload
                #:decode-payload
                #:deserialize-output-headers
                #:deserialize-output-payload)
  (:import-from #:alexandria
                #:mappend
                #:ensure-car)
  (:local-nicknames
   (#:json #:smithy/json)
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types)
   (#:assoc #:assoc-utils))
  (:export #:json
           #:parse-payload-as-json))
(in-package #:smithy/sdk/protocols/json)

(defclass json (protocol) ())

(define-serialize-rule (json type:blob) (value)
  (etypecase value
    (string (base64:string-to-base64-string value))
    ((vector (unsigned-byte 8)) (base64:usb8-array-to-base64-string value))))

(define-serialize-rule (json type:boolean) (value)
  (check-type value boolean)
  (if value
      'yason:true
      'yason:false))

(define-serialize-rule (json (type:byte type:short type:integer type:big-integer type:long)) (value)
  (check-type value integer)
  value)

(define-serialize-rule (json (type:float type:double type:big-decimal)) (value)
  (check-type value float)
  value)

(define-serialize-rule (json type:string) (value)
  (etypecase value
    (string value)
    (symbol (symbol-value value))))

(defvar *timestamp-format* "epoch-seconds")

(define-serialize-rule (json type:timestamp) (value subtype)
  (let ((timestamp
          (etypecase value
            ((integer 0)
             (local-time:unix-to-timestamp value))
            (local-time:timestamp
             value)
            (string (local-time:parse-timestring value))))
        (format
          (or (get subtype :timestamp-format) *timestamp-format*)))
    (cond
      ((string= format "date-time")
       (local-time:format-timestring nil timestamp
                                     :format '((:year 4) #\- (:month 2) #\- (:day 2) #\T (:hour 2) #\: (:min 2) #\: (:sec 2) :gmt-offset-or-z)
                                     :timezone local-time:+gmt-zone+))
      ((string= format "http-date")
       (local-time:format-timestring nil timestamp
                                     :format '(:short-weekday ", " (:day 2) #\Space :short-month #\Space (:year 4) #\Space (:hour 2) #\: (:min 2) #\: (:sec 2) #\Space "GMT")
                                     :timezone local-time:+gmt-zone+))
      ((string= format "epoch-seconds")
       (local-time:timestamp-to-unix timestamp)))))

(define-serialize-rule (json type:document) (value)
  value)

(defmethod serialize-data-as ((json json) (smithy-type (eql 'type:list)) value &optional subtype)
  (let* ((member-type (second (or (get subtype :smithy-type)
                                  subtype)))
         (smithy-type (or (get member-type :smithy-type)
                          member-type)))
    (assert member-type)
    (map 'vector
         (lambda (v)
           (serialize-data-as json (ensure-car smithy-type) v member-type))
         value)))

(defmethod serialize-data-as ((json json) (smithy-type (eql 'type:map)) value &optional subtype)
  (destructuring-bind (key-type value-type)
      (rest (or (get subtype :smithy-type)
                subtype))
    (mapcar (lambda (kv)
              (cons
               (serialize-data-as json
                                  (ensure-car (or (get key-type :smithy-type)
                                                  key-type))
                                  (car kv)
                                  key-type)
               (serialize-data-as json
                                  (ensure-car (or (get value-type :smithy-type)
                                                  value-type))
                                  (cdr kv)
                                  value-type)))
            value)))

(define-serialize-rule (json type:enum) (value subtype)
  (or (shape:enum-value subtype value)
      (error "Invalid enum for ~A: ~S" subtype value)))

(defun serialize-json-member-slot (json structure slot)
  (when (slot-boundp structure (c2mop:slot-definition-name slot))
    (list
     (cons (or (shape:member-json-name slot)
               (shape:member-name slot))
           (let ((*timestamp-format* (or (shape:member-timestamp-format slot)
                                         *timestamp-format*)))
             (serialize-data-as json
                                (ensure-car (shape:member-smithy-type slot))
                                (slot-value structure (c2mop:slot-definition-name slot))
                                (shape:member-target-type slot)))))))

(define-serialize-rule ((json json) shape:smithy-structure) (value)
  (check-type value shape:smithy-structure)
  (mappend (lambda (slot)
             (serialize-json-member-slot json value slot))
           (shape:structure-slots (class-of value))))

(defmethod serialize-input ((json json) service operation input)
  (declare (ignore service operation))
  (let ((slots (shape:http-payload-slots input)))
    (cond
      ((listp slots)
       (mappend (lambda (slot)
                  (serialize-json-member-slot json input slot))
                slots))
      (t
       (let ((slot slots))
         (when (slot-boundp input (c2mop:slot-definition-name slot))
           (if (eq (shape:member-smithy-type slot) 'type:blob)
               (slot-value input (c2mop:slot-definition-name slot))
               (serialize-data-as json
                                  (shape:member-smithy-type slot)
                                  (slot-value input (c2mop:slot-definition-name slot))
                                  (shape:member-target-type slot)))))))))

(define-serialize-rule ((json json) shape:smithy-union) (value)
  (loop for slot in (shape:structure-slots (class-of value))
        when (slot-boundp value (c2mop:slot-definition-name slot))
          do (return (serialize-json-member-slot json
                                                 value
                                                 slot))))

(defmethod additional-headers ((json json) service operation input)
  (declare (ignore service operation input))
  '((:content-type . "application/json")))

(defmethod encode-payload :around ((json json) content-type payload)
  ;; Convert JSON payloads from strings to (ARRAY (UNSIGNED-BYTE 8))
  ;; to ensure content-length counts number of bytes (and not number
  ;; of characters).
  (babel:string-to-octets (call-next-method) :encoding :utf-8))

(defmethod encode-payload ((json json) content-type payload)
  (cond
    ((ppcre:scan "(?i)^application/json(?:\\s|;|$)" content-type)
     (json:encode payload))
    (content-type
     (or payload ""))
    (t
     nil)))

(defmethod parse-payload-as-json (payload)
  (json:parse
   (etypecase payload
     ((vector (unsigned-byte 8))
      (babel:octets-to-string payload))
     (string payload))))

(defmethod decode-payload ((json json) content-type payload)
  (cond
    ((equal content-type "application/json")
     (parse-payload-as-json payload))
    (t payload)))

(defmethod deserialize-output-payload ((json json) output-class payload)
  (let ((not-found '#:not-found))
    (labels ((make-object-initarg-with-slot (slot value)
               `((,(shape:member-name slot)
                   .
                   ,(case (ensure-car (shape:member-smithy-type slot))
                      ((shape:smithy-structure shape:smithy-union)
                       (let ((target-class (find-class (shape:member-target-type slot))))
                         (make-object-initargs (shape:structure-slots target-class)
                                               value)))
                      (otherwise
                       value)))))
             (make-object-initargs (slots payload)
               (cond
                 ((null slots) nil)
                 ((consp slots)
                  (mappend (lambda (slot)
                             (let ((value (assoc:aget payload
                                                      (or (shape:member-json-name slot)
                                                          (shape:member-name slot))
                                                      not-found)))
                               (unless (eq not-found value)
                                 (make-object-initarg-with-slot slot value))))
                           slots))
                 (t
                  (make-object-initarg-with-slot slots payload)))))
      (make-object-initargs (shape:http-payload-slots output-class)
                            payload))))
