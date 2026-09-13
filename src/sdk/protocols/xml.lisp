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
  (:import-from #:cl-ppcre)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types))
  (:export #:xml
           #:xml-tag
           #:xml-tag-name
           #:xml-tag-body
           #:deserialize-payload-as-xml))
(in-package #:smithy/sdk/protocols/xml)

(defclass xml (protocol) ())

(defstruct (xml-tag
            (:constructor make-xml-tag (name body &key attributes namespace prefix))
            (:copier nil)
            (:predicate nil))
  name
  body
  attributes
  namespace
  prefix)

(defstruct (xml-list (:include xml-tag)
                     (:constructor make-xml-list (name body
                                                  &key
                                                    attributes
                                                    namespace
                                                    prefix
                                                    member-xml-name
                                                    flattened-p))
                     (:copier nil)
                     (:predicate nil))
  member-xml-name
  flattened-p)

(defstruct (xml-map (:include xml-tag)
                    (:constructor make-xml-map (name body
                                                &key
                                                  attributes
                                                  namespace
                                                  prefix
                                                  key-xml-name
                                                  value-xml-name
                                                  flattened-p))
                    (:copier nil)
                    (:predicate nil))
  key-xml-name
  value-xml-name
  flattened-p)

(defstruct (xml-structure (:include xml-tag)
                          (:constructor make-xml-structure (name body
                                                            &key
                                                              attributes
                                                              namespace
                                                              prefix))
                          (:copier nil)
                          (:predicate nil)))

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

(defparameter *timestamp-format* "date-time")

(define-serialize-rule (xml type:timestamp) (value subtype)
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

(define-serialize-rule (xml type:document) (value)
  value)

(define-serialize-rule (xml type:enum) (value subtype)
  (or (shape:enum-value subtype value)
      (error "Invalid enum for ~A: ~S" subtype value)))

(defmethod serialize-data-as ((xml xml) (smithy-type (eql 'type:list)) value &optional subtype)
  (let ((member-type (second (or (get subtype :smithy-type)
                                 subtype))))
    (destructuring-bind (&key uri prefix)
        (get member-type :xml-namespace)
      (make-xml-list (get subtype :xml-name)
                     (map 'list (lambda (member)
                                  (serialize-data-as xml
                                                     (ensure-car
                                                      (or (get member-type :smithy-type)
                                                          member-type))
                                                     member
                                                     member-type))
                          value)
                     :namespace uri
                     :prefix prefix
                     :member-xml-name (or (get member-type :member-xml-name)
                                          "member")))))

(defun serialize-xml-member-slot (xml structure slot)
  (when (and (slot-boundp structure (c2mop:slot-definition-name slot))
             (not (shape:member-xml-attribute-p slot)))
    (let ((xml-tag-name (or (shape:member-xml-name slot)
                            (shape:member-name slot)))
          (*timestamp-format* (or (shape:member-timestamp-format slot)
                                  *timestamp-format*)))
      (destructuring-bind (&key uri prefix) (shape:member-xml-namespace slot)
        (let ((smithy-type (shape:member-smithy-type slot)))
          (case (ensure-car smithy-type)
            (type:list
             (let ((member-type (second smithy-type)))
               (make-xml-list xml-tag-name
                              (map 'list (lambda (member)
                                           (serialize-data-as xml
                                                              (ensure-car
                                                               (or (get member-type :smithy-type)
                                                                   member-type))
                                                              member
                                                              member-type))
                                   (slot-value structure (c2mop:slot-definition-name slot)))
                              :namespace uri
                              :prefix prefix
                              :member-xml-name (or (get (shape:member-target-type slot) :member-xml-name)
                                                   "member")
                              :flattened-p (shape:member-xml-flattened-p slot))))
            (type:map
             (destructuring-bind (key-type value-type)
                 (rest smithy-type)
               (make-xml-map xml-tag-name
                             (mapcar (lambda (entry)
                                       (cons (serialize-data-as xml
                                                                (ensure-car (or (get key-type :smithy-type)
                                                                                key-type))
                                                                (car entry)
                                                                key-type)
                                             (serialize-data-as xml
                                                                (ensure-car (or (get value-type :smithy-type)
                                                                                value-type))
                                                                (cdr entry)
                                                                value-type)))
                                     (slot-value structure (c2mop:slot-definition-name slot)))
                             :key-xml-name (or (get (shape:member-target-type slot) :key-xml-name)
                                               "key")
                             :value-xml-name (or (get (shape:member-target-type slot) :value-xml-name)
                                                 "value")
                             :namespace uri
                             :prefix prefix
                             :flattened-p (shape:member-xml-flattened-p slot))))
            ((shape:smithy-structure shape:smithy-union)
             (make-xml-structure xml-tag-name
                                 (serialize-data-as xml
                                                    (shape:member-smithy-type slot)
                                                    (slot-value structure (c2mop:slot-definition-name slot))
                                                    (shape:member-target-type slot))
                                 :namespace uri
                                 :prefix prefix))
            (otherwise
             (make-xml-tag xml-tag-name
                           (serialize-data-as xml
                                              (shape:member-smithy-type slot)
                                              (slot-value structure (c2mop:slot-definition-name slot))
                                              (shape:member-target-type slot))
                           :namespace uri
                           :prefix prefix))))))))

(define-serialize-rule ((xml xml) shape:smithy-structure) (value)
  (check-type value shape:smithy-structure)
  (let ((xml-tag-name (shape:xml-name value))
        (attribute-slots (remove-if-not #'shape:member-xml-attribute-p
                                        (shape:structure-slots (class-of value))))
        (body-slots (shape:http-payload-slots value)))
    (when body-slots
      (cond
        ((consp body-slots)
         (let ((body (mappend (lambda (slot)
                                (ensure-list (serialize-xml-member-slot xml value slot)))
                              body-slots)))
           (destructuring-bind (&key uri prefix) (shape:xml-namespace value)
             (make-xml-structure xml-tag-name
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
                                 :prefix prefix))))
        (t
         (when attribute-slots
           (warn "XML attributes are ignores as there's a single payload slot."))
         (let ((slot body-slots))
           (when (slot-boundp value (c2mop:slot-definition-name slot))
             (if (eq (shape:member-smithy-type slot) 'type:blob)
                 (slot-value value (c2mop:slot-definition-name slot))
                 (serialize-data-as xml
                                    (ensure-car (shape:member-smithy-type slot))
                                    (slot-value value (c2mop:slot-definition-name slot))
                                    (shape:member-target-type slot))))))))))

(defmethod encode-payload ((xml xml) content-type payload)
  (macrolet ((make-element (parent child elem)
               `(if (xml-tag-name ,elem)
                    (plump:make-element ,parent
                                        ,child
                                        :attributes
                                        (alist-hash-table
                                         (append
                                          (xml-tag-attributes ,elem)
                                          (when (xml-tag-namespace ,elem)
                                            (list
                                             (cons (format nil "xmlns~@[:~A~]"
                                                           (xml-tag-prefix ,elem))
                                                   (xml-tag-namespace ,elem)))))))
                    ,parent)))
    (labels ((to-xml (parent elem)
               (etypecase elem
                 (xml-list
                  (cond
                    ((xml-list-flattened-p elem)
                     (map nil (lambda (child)
                                (let ((node (make-element parent
                                                          (xml-tag-name elem)
                                                          elem)))
                                  (typecase child
                                    (null node)
                                    (xml-structure
                                     (map nil (lambda (child)
                                                (to-xml node child))
                                          (xml-tag-body child)))
                                    (otherwise
                                     (to-xml node child)))))
                          (xml-tag-body elem)))
                    (t
                     (let ((node (make-element parent
                                               (xml-tag-name elem)
                                               elem)))
                       (map nil (lambda (child)
                                  (let ((node
                                            (plump:make-element node
                                                                (xml-list-member-xml-name elem))))
                                    (typecase child
                                      (null node)
                                      (xml-structure
                                       (map nil (lambda (child)
                                                  (to-xml node child))
                                            (xml-tag-body child)))
                                      (otherwise
                                       (to-xml node child)))))
                            (xml-tag-body elem))))))
                 (xml-map
                  (cond
                    ((xml-map-flattened-p elem)
                     (map nil (lambda (key-value)
                                (destructuring-bind (key . value) key-value
                                  (let* ((node
                                             (make-element parent
                                                           (xml-tag-name elem)
                                                           elem))
                                         (key-elem
                                           (plump:make-element node
                                                               (xml-map-key-xml-name elem)))
                                         (value-elem
                                           (plump:make-element node
                                                               (xml-map-value-xml-name elem))))
                                    (plump:make-text-node key-elem key)
                                    (to-xml value-elem value))))
                          (xml-tag-body elem)))
                    (t
                     (let ((node
                               (make-element parent
                                             (xml-tag-name elem)
                                             elem)))
                       (map nil (lambda (key-value)
                                  (let* ((entry (plump:make-element node "entry"))
                                         (key-elem (plump:make-element entry
                                                                       (xml-map-key-xml-name elem)))
                                         (value-elem (plump:make-element entry
                                                                         (xml-map-value-xml-name elem))))
                                    (plump:make-text-node key-elem (car key-value))
                                    (to-xml value-elem (cdr key-value))))
                            (xml-tag-body elem))))))
                 (xml-structure
                  (let ((node
                            (make-element parent
                                          (xml-tag-name elem)
                                          elem)))
                    (typecase (xml-tag-body elem)
                      (null node)
                      (xml-structure
                       (map nil (lambda (child)
                                  (to-xml node child))
                            (xml-tag-body (xml-tag-body elem))))
                      (otherwise
                       (map nil (lambda (child)
                                  (to-xml node child))
                            (ensure-list (xml-tag-body elem)))))))
                 (xml-tag
                  (let ((node
                            (make-element parent
                                          (xml-tag-name elem)
                                          elem)))
                    (map nil
                         (lambda (elem)
                           (to-xml node elem))
                         (ensure-list (xml-tag-body elem)))
                    node))
                 (string
                  (plump:make-text-node parent elem))
                 (number
                  (plump:make-text-node parent (write-to-string elem))))))
      (when payload
        (cond
          ((or (null content-type)
               (equal content-type "application/xml")
               (equal content-type "text/xml"))
           (let ((root (plump:make-root)))
             (to-xml root payload)
             (with-output-to-string (*standard-output*)
               (plump:serialize root))))
          (content-type
           payload)
          (t
           nil))))))

(defun parse-payload-as-xml (payload)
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
                       (remove ""
                               (map 'list #'to-xml-tag
                                    (plump:children elem))
                               :test 'equal)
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
                    (string-trim '(#\Space #\Tab #\Newline #\Return)
                                 (plump:text elem))))))
        (to-xml-tag (aref children 0))))))

(defmethod decode-payload ((xml xml) content-type payload)
  (cond
    ((or (null content-type)
         (ppcre:scan "(?i)^(?:application|text)/xml(?:\\s|;|$)" content-type))
     (parse-payload-as-xml
      (etypecase payload
        ((vector (unsigned-byte 8))
         (babel:octets-to-string payload))
        (string
         payload))))
    (t
     payload)))

(defmethod serialize-input ((xml xml) service operation input)
  (declare (ignore service operation))
  (let ((body-slots (shape:http-payload-slots input)))
    (when body-slots
      (cond
        ((consp body-slots)
         (let ((xml-tag
                 (serialize-data-as xml
                                    'shape:smithy-structure
                                    input)))
           (setf (xml-tag-name xml-tag)
                 (or (shape:xml-name input)
                     (shape:structure-shape-name input)))
           xml-tag))
        (t
         (let ((slot body-slots)
               (attribute-slots (remove-if-not #'shape:member-xml-attribute-p
                                               (shape:structure-slots (class-of input)))))

           (when attribute-slots
             (warn "XML attributes are ignores as there's a single payload slot."))
           (when (slot-boundp input (c2mop:slot-definition-name slot))
             (case (ensure-car (shape:member-smithy-type slot))
               (type:blob
                (slot-value input (c2mop:slot-definition-name slot)))
               (shape:smithy-structure
                (let ((xml-tag-name (or (shape:member-xml-name slot)
                                        (let ((target-class (find-class (shape:member-target-type slot) nil)))
                                          (and target-class
                                               (or (shape:xml-name target-class)
                                                   (shape:structure-shape-name target-class))))))
                      (res (serialize-data-as xml
                                              (ensure-car (shape:member-smithy-type slot))
                                              (slot-value input (c2mop:slot-definition-name slot))
                                              (shape:member-target-type slot))))
                  (setf (xml-tag-name res) xml-tag-name)
                  res))
               (otherwise
                (let ((res
                        (serialize-data-as xml
                                           (ensure-car (shape:member-smithy-type slot))
                                           (slot-value input (c2mop:slot-definition-name slot))
                                           (shape:member-target-type slot))))
                  (when (typep res 'xml-tag)
                    (setf (xml-tag-name res)
                          (or (shape:member-xml-name slot)
                              (let ((target-class (find-class (shape:member-target-type slot) nil)))
                                (and target-class
                                     (or (shape:xml-name target-class)
                                         (shape:structure-shape-name target-class)))))))
                  res))))))))))

(define-serialize-rule ((xml xml) shape:smithy-union) (value)
  (let ((xml-tag-name (shape:xml-name value)))
    (destructuring-bind
        (&key uri prefix)
        (shape:xml-namespace value)
      (make-xml-structure xml-tag-name
                          (loop for slot in (shape:structure-slots (class-of value))
                                when (slot-boundp value (c2mop:slot-definition-name slot))
                                  do (return (list (serialize-xml-member-slot xml
                                                                              value
                                                                              slot))))
                          :namespace uri
                          :prefix prefix))))

(defun deserialize-payload-as-xml (output-class payload)
  (labels ((make-object-initarg-with-slot (slot values)
             (let ((xml-tag-name (or (shape:member-xml-name slot)
                                     (shape:member-name slot))))
               (let ((values (remove-if-not
                              (lambda (node)
                                (equal (xml-tag-name node) xml-tag-name))
                              values)))
                 (when values
                   (list
                    (cons
                     (shape:member-name slot)
                     (case (ensure-car (shape:member-smithy-type slot))
                       (type:list
                        (let* ((element-type (second (shape:member-smithy-type slot)))
                               (member-xml-name
                                 (or (get (shape:member-target-type slot) :member-xml-name)
                                     "member"))
                               (values
                                 (if (shape:member-xml-flattened-p slot)
                                     values
                                     (let ((value (first values)))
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
                                          (make-object-initargs
                                           (shape:structure-slots (find-class element-type))
                                           value))
                                  values))
                            (t
                             (map 'list (lambda (value)
                                          (string-trim '(#\Space #\Newline #\Return #\Tab)
                                                       (format nil "~{~A~}"
                                                               (xml-tag-body value))))
                                  values)))))
                       (type:map
                        (destructuring-bind (smithy-map key-type element-type)
                            (shape:member-smithy-type slot)
                          (declare (ignore smithy-map))
                          (let* ((values
                                   (if (shape:member-xml-flattened-p slot)
                                       values
                                       (let ((value (first values)))
                                         (remove-if-not (lambda (node)
                                                          (equal (xml-tag-name node) "entry"))
                                                        (xml-tag-body value))))))
                            (when values
                              (list
                               (cons
                                (shape:member-name slot)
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
                                                   (make-object-initargs
                                                    (shape:structure-slots (find-class element-type))
                                                    (value-node value))))
                                          values))
                                    (t
                                     (map 'list (lambda (value)
                                                  (cons
                                                   (key value)
                                                   (xml-tag-body (value-node value))))
                                          values))))))))))
                       ((shape:smithy-structure shape:smithy-union)
                        (let ((target-class (find-class (shape:member-target-type slot))))
                          (make-object-initargs (shape:structure-slots target-class)
                                                (first values))))
                       (otherwise
                        (typecase values
                          (cons
                           (format nil "~{~A~}"
                                   (mappend (lambda (val)
                                              (etypecase val
                                                (xml-tag
                                                 (list (format nil "~{~A~}" (xml-tag-body val))))
                                                (string (list val))))
                                            values)))
                          (otherwise values))))))))))
           (make-object-initargs (slots payload)
             (cond
               ((null slots) nil)
               ((consp slots)
                (mappend (lambda (slot)
                           (make-object-initarg-with-slot slot
                                                          (xml-tag-body payload)))
                         slots))
               (t
                (make-object-initarg-with-slot slots payload)))))
    (make-object-initargs (shape:http-payload-slots output-class)
                          payload)))

(defmethod deserialize-output-payload ((xml xml) output-class payload)
  (deserialize-payload-as-xml output-class payload))
