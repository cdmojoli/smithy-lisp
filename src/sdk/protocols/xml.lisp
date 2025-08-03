(defpackage #:smithy/sdk/protocols/xml
  (:use #:cl)
  (:import-from #:smithy/sdk/protocols/base
                #:define-serialize-rule
                #:serialize-data-as
                #:serialize-input
                #:protocol
                #:encode-payload)
  (:import-from #:alexandria
                #:mappend
                #:ensure-list
                #:ensure-car)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types)
   (#:xmle #:xml-emitter))
  (:export #:xml))
(in-package #:smithy/sdk/protocols/xml)

(defclass xml (protocol) ())

(defstruct (xml-tag
            (:constructor make-xml-tag (name body &key attributes namespace prefix
                                        &aux
                                          (body (ensure-list body))))
            (:copier nil)
            (:predicate nil))
  name
  body
  attributes
  namespace
  prefix)

(define-serialize-rule (xml type:blob) (value)
  (etypecase value
    (string (base64:string-to-base64-string value))
    ((vector (unsigned-byte 8)) (base64:usb8-array-to-base64-string value))))

(define-serialize-rule (xml type:boolean) (value)
  (check-type value boolean)
  (if value
      "true"
      "false"))

(define-serialize-rule (xml type:string) (value)
  (etypecase value
    (string value)
    (symbol (symbol-value value))))

(define-serialize-rule (xml (type:byte type:short type:integer type:big-integer type:long)) (value)
  (check-type value integer)
  (write-to-string value))

(define-serialize-rule (xml (type:float type:double type:big-decimal)) (value)
  (check-type value float)
  (format nil "~F" value))

(define-serialize-rule (xml type:timestamp) (value)
  (etypecase value
    ((integer 0) (local-time:format-rfc3339-timestring nil (local-time:unix-to-timestamp value)))
    (local-time:timestamp (local-time:format-rfc3339-timestring nil value))
    (string value)))

(define-serialize-rule (xml type:document) (value)
  value)

(define-serialize-rule (xml type:enum) (value subtype)
  (or (shape:enum-value subtype value)
      (error "Invalid enum for ~A: ~S" subtype value)))

(defun serialize-xml-member-slot (xml structure slot)
  (when (and (slot-boundp structure (c2mop:slot-definition-name slot))
             (not (shape:member-xml-attribute-p slot)))
    (let ((xml-tag-name (or (shape:member-xml-name slot)
                            (shape:member-name slot))))
      (destructuring-bind (&key uri prefix) (shape:member-xml-namespace slot)
        (let ((smithy-type (shape:member-smithy-type slot)))
          (case (ensure-car smithy-type)
            (type:list
             (let* ((member-smithy-type (second smithy-type))
                    (member-type (get member-smithy-type :smithy-type)))
               (if (shape:member-xml-flattened-p slot)
                   (mapcar (lambda (data)
                             (make-xml-tag xml-tag-name
                                           (serialize-data-as xml member-type data)
                                           :namespace uri
                                           :prefix prefix))
                           (slot-value structure (c2mop:slot-definition-name slot)))
                   (list
                    (make-xml-tag xml-tag-name
                                  (mapcar (lambda (data)
                                            (make-xml-tag "member"
                                                          (serialize-data-as xml member-type data)))
                                          (slot-value structure (c2mop:slot-definition-name slot)))
                                  :namespace uri
                                  :prefix prefix)))))
            (type:map
             (let ((key-type (get (second smithy-type) :smithy-type))
                   (value-type (get (third smithy-type) :smithy-type)))
               (if (shape:member-xml-flattened-p slot)
                   (mapcar (lambda (data)
                             (make-xml-tag xml-tag-name
                                           (list
                                            (make-xml-tag "key"
                                                          (serialize-data-as xml key-type (car data)))
                                            (make-xml-tag "value"
                                                          (serialize-data-as xml value-type (car data))))
                                           :namespace uri
                                           :prefix prefix))
                           (slot-value structure (c2mop:slot-definition-name slot)))
                   (list
                    (make-xml-tag xml-tag-name
                                  (mapcar (lambda (data)
                                            (make-xml-tag "entry"
                                                          (list
                                                           (make-xml-tag "key"
                                                                         (serialize-data-as xml key-type (car data)))
                                                           (make-xml-tag "value"
                                                                         (serialize-data-as xml value-type (car data))))))
                                          (slot-value structure (c2mop:slot-definition-name slot)))
                                  :namespace uri
                                  :prefix prefix)))))
            (otherwise
             (list
              (make-xml-tag xml-tag-name
                            (serialize-data-as xml
                                               (shape:member-smithy-type slot)
                                               (slot-value structure (c2mop:slot-definition-name slot))
                                               (shape:member-target-type slot))
                            :namespace uri
                            :prefix prefix)))))))))

(define-serialize-rule ((xml xml) shape:smithy-structure) (value)
  (check-type value shape:smithy-structure)
  (let* ((xml-tag-name (or (shape:member-xml-name value)
                           (shape:member-name value)))
         (slots (shape:structure-slots (class-of value)))
         (attribute-slots (remove-if-not #'shape:member-xml-attribute-p slots))
         (body-slots (if attribute-slots
                         (remove-if #'shape:member-xml-attribute-p slots)
                         slots)))
    (destructuring-bind (&key uri prefix) (shape:member-xml-namespace value)
      (make-xml-tag xml-tag-name
                    (mappend (lambda (slot)
                               (serialize-xml-member-slot xml value slot))
                             body-slots)
                    :attributes
                    (mapcar (lambda (slot)
                              (let ((smithy-type (shape:member-smithy-type slot)))
                                (cons (or (shape:member-xml-name slot)
                                          (shape:member-name slot))
                                      (serialize-data-as xml
                                                         (ensure-car smithy-type)
                                                         (slot-value value (c2mop:slot-definition-name slot))
                                                         (shape:member-target-type slot)))))
                            attribute-slots)
                    :namespace uri
                    :prefix prefix))))

(defmethod encode-payload ((xml xml) payload)
  (labels ((to-xml (elem)
             (etypecase elem
               (xml-tag
                (xmle:with-tag ((xml-tag-name payload)
                                (append
                                 (mapcar (lambda (kv)
                                           (list (car kv) (cdr kv)))
                                         (xml-tag-attributes payload))
                                 (when (xml-tag-namespace payload)
                                   (list (format nil "xmlns~@[:~A~]"
                                                 (xml-tag-prefix payload))
                                         (xml-tag-namespace payload)))))
                  (map nil #'to-xml
                       (ensure-list (xml-tag-body payload)))))
               (string
                (xml-emitter:xml-out elem)))))
    (to-xml payload)))

(defmethod serialize-input ((xml xml) service input)
  (declare (ignore service))
  (encode-payload
   xml
   (serialize-data-as xml
                      'shape:smithy-structure
                      input)))

(define-serialize-rule ((xml xml) shape:smithy-union) (value)
  (let ((xml-tag-name (or (shape:member-xml-name value)
                          (shape:member-name value))))
    (destructuring-bind
          (&key uri prefix) (shape:member-xml-namespace value)
      (make-xml-tag xml-tag-name
                    (loop for slot in (shape:structure-slots (class-of value))
                          when (slot-boundp value (c2mop:slot-definition-name slot))
                          do (return (list (serialize-xml-member-slot xml
                                                                      value
                                                                      slot))))
                    :namespace uri
                    :prefix prefix))))
