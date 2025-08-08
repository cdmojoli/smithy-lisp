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
                #:alist-hash-table)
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
  (let* ((xml-tag-name (or (shape:xml-name value)
                           (shape:structure-shape-name value)))
         (slots (shape:structure-slots (class-of value)))
         (attribute-slots (remove-if-not #'shape:member-xml-attribute-p slots))
         (body-slots (if attribute-slots
                         (remove-if #'shape:member-xml-attribute-p slots)
                         slots))
         (body (mappend (lambda (slot)
                          (serialize-xml-member-slot xml value slot))
                        body-slots)))

    (when body
      (destructuring-bind (&key uri prefix) (shape:xml-namespace value)
        (make-xml-tag xml-tag-name
                      body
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
                      :prefix prefix)))))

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
                       (ensure-list (xml-tag-body elem)))
                  node))
               (string
                (plump:make-text-node parent elem)))))
    (when payload
      (let ((root (plump:make-root)))
        (to-xml root payload)
        (with-output-to-string (*standard-output*)
          (plump:serialize root))))))

(defmethod decode-payload ((xml xml) content-type payload)
  (cond
    ((streamp payload) payload)
    ((equal content-type "application/xml")
     (let* ((root (plump:parse payload))
            (children (plump:child-elements root)))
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
    (t payload)))

(defmethod serialize-input ((xml xml) service input)
  (declare (ignore service))
  (serialize-data-as xml
                     'shape:smithy-structure
                     input))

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
                        (equal (xml-tag-name node) xml-tag-name)))
                 (list (first (c2mop:slot-definition-initargs slot))
                       (case (ensure-car (shape:member-smithy-type slot))
                         (type:list
                          (let* ((element-type (second (shape:member-smithy-type slot)))
                                 (member-xml-name
                                   (or (get (shape:member-target-type slot) :member-xml-name)
                                       "member"))
                                 (values
                                   (if (shape:member-xml-flattened-p slot)
                                       (remove-if-not #'slot-xml-tag-p values)
                                       (let ((value (find-if #'slot-xml-tag-p values)))
                                         (remove-if-not (lambda (node)
                                                          (equal (xml-tag-name node)
                                                                 member-xml-name))
                                                        (xml-tag-body value))))))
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
                                                       (xml-tag-body value)))
                                    values)))))
                         (type:map
                          (destructuring-bind (smithy-map key-type element-type)
                              (shape:member-smithy-type slot)
                            (declare (ignore smithy-map))
                            (let* ((values
                                     (if (shape:member-xml-flattened-p slot)
                                         (remove-if-not #'slot-xml-tag-p values)
                                         (let ((value (find-if #'slot-xml-tag-p values)))
                                           (remove-if-not (lambda (node)
                                                            (equal (xml-tag-name node) "entry"))
                                                          (xml-tag-body value))))))
                              (flet ((key (value)
                                       (xml-tag-body
                                        (find-if (lambda (node)
                                                   (equal (xml-tag-name node)
                                                          (or (get key-type :key-xml-name)
                                                              "key")))
                                                 (xml-tag-body value))))
                                     (value-node (value)
                                       (find-if (lambda (node)
                                                  (equal (xml-tag-name node)
                                                         (or (get element-type :value-xml-name)
                                                             "value")))
                                                (xml-tag-body value))))
                                (cond
                                  ((eq element-type 'type:enum)
                                   (map 'list (lambda (value)
                                                (cons
                                                 (key value)
                                                 (shape:enum element-type
                                                             (xml-tag-body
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
                                                 (xml-tag-body (value-node value))))
                                        values)))))))
                         ((shape:smithy-structure shape:smithy-union)
                          (let ((values (remove-if-not #'slot-xml-tag-p values)))
                            (assert (= 1 (length values)))
                            (let ((target-class (find-class (shape:member-target-type slot))))
                              (make-object target-class
                                           (shape:structure-slots target-class)
                                           (first values)))))
                         (otherwise
                          (typecase values
                            (cons
                             (mappend (lambda (val)
                                        (etypecase val
                                          (xml-tag
                                           (when (slot-xml-tag-p val)
                                             (list (format nil "~{~A~}" (xml-tag-body val)))))
                                          (string (list val))))
                                      values))
                            (otherwise values))))))))
           (make-object-initargs (slots payload)
             (cond
               ((null slots) nil)
               ((consp slots)
                (mappend (lambda (slot)
                           (make-object-initarg-with-slot slot
                                                          (xml-tag-body payload)))
                         slots))
               (t
                (make-object-initarg-with-slot slots payload))))
           (make-object (output-class slots payload)
             (apply #'make-instance output-class
                    (make-object-initargs slots payload))))
    (make-object-initargs (shape:http-payload-slots output-class)
                          payload)))
