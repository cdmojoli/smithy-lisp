(defpackage #:smithy/sdk/protocols/xml
  (:use #:cl)
  (:import-from #:smithy/sdk/protocols/base
                #:define-serialize-rule
                #:serialize-data-as
                #:serialize-input
                #:protocol
                #:encode-payload
                #:decode-payload
                #:deserialize-output-payload)
  (:import-from #:alexandria
                #:mappend
                #:ensure-list
                #:ensure-car
                #:starts-with-subseq
                #:alist-hash-table
                #:compose)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types))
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
  (labels ((to-xml (parent elem)
             (etypecase elem
               (xml-tag
                (let ((node
                        (plump:make-element parent
                                            (xml-tag-name elem)
                                            :attributes
                                            (alist-hash-table
                                             (append
                                              (xml-tag-attributes payload)
                                              (when (xml-tag-namespace payload)
                                                (cons (format nil "xmlns~@[:~A~]"
                                                              (xml-tag-prefix payload))
                                                      (xml-tag-namespace payload))))))))
                  (map nil
                       (lambda (elem)
                         (to-xml node elem))
                       (ensure-list (xml-tag-body payload)))
                  node))
               (string
                (plump:make-text-node parent elem)))))
    (let ((root (plump:make-root)))
      (to-xml root payload)
      (plump:serialize root))))

(defmethod decode-payload ((xml xml) payload)
  (let* ((root (plump:parse payload))
         (children (plump:children root)))
    (unless (= 0 (length children))
      (labels ((to-xml-tag (elem)
                 (etypecase elem
                   (plump:nesting-node
                    (let ((attrs (plump:attributes elem))
                          namespace
                          prefix)
                      (make-xml-tag
                       (plump:tag-name elem)
                       (map 'list #'to-xml-tag
                            (plump:children elem))
                       :attributes
                       (loop for attr-name being the hash-keys of attrs
                               using (hash-value value)
                             if (string-equal attr-name "xmlns")
                               do (setf namespace value)
                             else if (starts-with-subseq "xmlns:" attr-name)
                                    do (setf namespace value
                                             prefix (subseq attr-name 6))
                             else
                               collect (cons attr-name value))
                       :namespace namespace
                       :prefix prefix)))
                   (plump:text-node
                    (plump:text elem)))))
        (to-xml-tag (aref children 0))))))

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
        (&key uri prefix)
        (shape:member-xml-namespace value)
      (make-xml-tag xml-tag-name
                    (loop for slot in (shape:structure-slots (class-of value))
                          when (slot-boundp value (c2mop:slot-definition-name slot))
                          do (return (list (serialize-xml-member-slot xml
                                                                      value
                                                                      slot))))
                    :namespace uri
                    :prefix prefix))))

(defmethod deserialize-output-payload ((xml xml) output-class payload)
  (labels ((make-object-initarg-with-slot (slot values)
             (let ((xml-tag-name (or (shape:member-xml-name slot)
                                     (shape:member-name slot))))
               (flet ((slot-xml-tag-p (node)
                        (equal (plump:tag-name node) xml-tag-name)))
                 (list (first (c2mop:slot-definition-initargs slot))
                       (case (ensure-car (shape:member-smithy-type slot))
                         (type:list
                          (let* ((element-type (second (shape:member-smithy-type slot)))
                                 (values
                                   (if (shape:member-xml-flattened-p slot)
                                       (remove-if-not (compose #'slot-xml-tag-p
                                                               (complement #'plump:text-node-p))
                                                      values)
                                       (let ((value (find-if (compose #'slot-xml-tag-p
                                                                      (complement #'plump:text-node-p))
                                                             values)))
                                         (remove-if-not (lambda (node)
                                                          (and (not (plump:text-node-p node))
                                                               (equal (plump:tag-name node)
                                                                      (or (get element-type :member-xml-name)
                                                                          "member"))))
                                                        (plump:children value))))))
                            (cond
                              ((eq element-type 'type:enum)
                               (map 'list (lambda (value)
                                            (shape:enum element-type value))
                                    values))
                              ((subtypep element-type '(or shape:smithy-structure shape:smithy-union))
                               (map 'list (lambda (value)
                                            (make-object element-type
                                                         (shape:structure-slots (find-class element-type))
                                                         value))
                                    values))
                              (t
                               (map nil (lambda (value)
                                          (string-trim '(#\Space #\Newline #\Return #\Tab)
                                                       (plump:text value)))
                                    (remove-if-not #'plump:text-node-p values))))))
                         (type:map
                          (destructuring-bind (smithy-map key-type element-type)
                              (shape:member-smithy-type slot)
                            (declare (ignore smithy-map))
                            (let* ((values
                                     (if (shape:member-xml-flattened-p slot)
                                         (remove-if-not (compose #'slot-xml-tag-p
                                                                 (complement #'plump:text-node-p))
                                                        values)
                                         (let ((value (find-if (compose #'slot-xml-tag-p
                                                                        (complement #'plump:text-node-p))
                                                               values)))
                                           (remove-if-not (lambda (node)
                                                            (and (not (plump:text-node-p node))
                                                                 (equal (plump:tag-name node) "entry")))
                                                          (plump:children value))))))
                              (flet ((key (value)
                                       (plump:render-text
                                        (find-if (lambda (node)
                                                   (and (not (plump:text-node-p node))
                                                        (equal (plump:tag-name node)
                                                               (or (get key-type :key-xml-name)
                                                                   "key"))))
                                                 (plump:children value))))
                                     (value-node (value)
                                       (find-if (lambda (node)
                                                  (and (not (plump:text-node-p node))
                                                       (equal (plump:tag-name node)
                                                              (or (get element-type :value-xml-name)
                                                                  "value"))))
                                                (plump:children value))))
                                (cond
                                  ((eq element-type 'type:enum)
                                   (map 'list (lambda (value)
                                                (cons
                                                 (key value)
                                                 (shape:enum element-type
                                                             (plump:render-text
                                                              (value-node value)))))
                                        values))
                                  ((subtypep element-type '(or shape:smithy-structure shape:smithy-union))
                                   (map 'list (lambda (value)
                                                (cons
                                                 (key value)
                                                 (make-object element-type
                                                              (shape:structure-slots (find-class element-type))
                                                              (value-node value))))
                                        values))
                                  (t
                                   (map 'list (lambda (value)
                                                (cons
                                                 (key value)
                                                 (plump:render-text (value-node value))))
                                        values)))))))
                         ((shape:smithy-structure shape:smithy-union)
                          (let ((values (remove-if #'plump:text-node-p values)))
                            (assert (= 1 (length values)))
                            (let ((target-class (find-class (shape:member-target-type slot))))
                              (make-object target-class
                                           (shape:structure-slots target-class)
                                           (aref values 0)))))
                         (otherwise
                          (string-trim '(#\Space #\Newline #\Return #\Tab)
                                       (with-output-to-string (s)
                                         (map nil (lambda (value)
                                                    (write-string (plump:text value) s))
                                              (remove-if-not #'plump:text-node-p values))))))))))
           (make-object (output-class slots payload)
             (cond
               ((null slots))
               ((consp slots)
                (apply #'make-instance output-class
                       (mappend (lambda (slot)
                                  (make-object-initarg-with-slot slot
                                                                 (plump:children payload)))
                                slots)))
               (t
                (apply #'make-instance output-class
                       (make-object-initarg-with-slot slots payload))))))
    (make-object output-class
                 (shape:http-payload-slots output-class)
                 payload)))
