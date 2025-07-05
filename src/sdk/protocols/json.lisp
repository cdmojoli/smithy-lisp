(defpackage #:smithy/sdk/protocols/json
  (:use #:cl)
  (:import-from #:smithy/sdk/protocols/base
                #:define-serialize-rule
                #:serialize-data-as
                #:protocol)
  (:import-from #:alexandria
                #:mappend)
  (:local-nicknames
   (#:json #:smithy/json)
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types))
  (:export #:json))
(in-package #:smithy/sdk/protocols/json)

(defclass json (protocol) ())

(define-serialize-rule (json type:blob) (value)
  (etypecase value
    (string (base64:string-to-base64-string value))
    ((vector (unsigned-byte 8)) (base64:usb8-array-to-base64-string value))))

(define-serialize-rule (json type:boolean) (value)
  (check-type value boolean)
  (if value
      'json:true
      'json:false))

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

(define-serialize-rule (json type:timestamp) (value)
  (etypecase value
    ((integer 0) value)
    (local-time:timestamp (local-time:timestamp-to-unix value))
    (string (local-time:timestamp-to-unix (local-time:parse-timestring value)))))

(define-serialize-rule (json type:document) (value)
  value)

(define-serialize-rule (json type:list) (value)
  (coerce value 'vector))

(define-serialize-rule (json type:map) (value)
  (check-type value list)
  value)

(define-serialize-rule (json type:enum) (value subtype)
  (or (shape:enum-value subtype value)
      (error "Invalid enum for ~A: ~S" subtype value)))

(defun serialize-json-member-slot (json structure slot)
  (when (slot-boundp structure (c2mop:slot-definition-name slot))
    (list
     (cons (or (shape:member-json-name slot)
               (shape:member-name slot))
           (serialize-data-as json
                              (shape:member-smithy-type slot)
                              (slot-value structure (c2mop:slot-definition-name slot))
                              (shape:member-target-type slot))))))

(define-serialize-rule ((json json) shape:smithy-structure) (value)
  (check-type value shape:smithy-structure)
  (mappend (lambda (slot)
             (serialize-json-member-slot json value slot))
           (shape:structure-slots (class-of value))))

(define-serialize-rule ((json json) shape:smithy-input) (input)
  (let ((slots (shape:http-payload-slots input)))
    (cond
      ((consp slots)
       (mappend (lambda (slot)
                  (serialize-json-member-slot json input slot))
                slots))
      (t
       (let ((slot (first slots)))
         (serialize-data-as json
                            (shape:member-smithy-type slot)
                            (slot-value input (c2mop:slot-definition-name slot))
                            (shape:member-target-type slot)))))))

(define-serialize-rule ((json json) shape:smithy-union) (value)
  (loop for slot in (shape:structure-slots (class-of value))
        when (slot-boundp value (c2mop:slot-definition-name slot))
          do (return (list (serialize-json-member-slot json
                                                       value
                                                       slot)))))
