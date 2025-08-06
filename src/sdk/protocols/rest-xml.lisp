(defpackage #:smithy/sdk/protocols/rest-xml
  (:use #:cl)
  (:local-nicknames
   (#:shape #:smithy/sdk/shapes)
   (#:type #:smithy/sdk/smithy-types)
   (#:xml #:smithy/sdk/protocols/xml)
   (#:operation #:smithy/sdk/operation)
   (#:base #:smithy/sdk/protocols/base)
   (#:util #:smithy/utils))
  (:export #:rest-xml))
(in-package #:smithy/sdk/protocols/rest-xml)

(defclass rest-xml (xml:xml)
  ()
  (:metaclass base:protocol-metaclass)
  (:protocol-id :rest-xml))

(defmethod base:additional-headers ((json rest-xml) input)
  (list
   (cons :content-type
         (let ((slots (shape:http-payload-slots input)))
           (cond
             ((consp slots)
              "application/xml")
             (t
              (let ((slot slots))
                (or (get (shape:member-target-type slot) :media-type)
                    (case (ensure-car (shape:member-smithy-type slot))
                      ((type:string type:enum) "text/plain")
                      (type:blob "application/octet-stream")
                      (type:document (error "document is not supported"))
                      (shape:smithy-structure "application/xml")
                      (shape:smithy-union "application/xml")
                      (otherwise "application/xml"))))))))))

(defmethod base:find-error-shape ((xml rest-xml) operation status headers payload)
  (let* ((code-node
           (find-if (lambda (node)
                      (and (not (plump:text-node-p node))
                           (equal (plump:tag-name node) "Code")))
                    (plump:children payload)))
         (error-shape-name (and code-node
                                (plump:text code-node))))
    (or (and error-shape-name
             (find (util:shape-name->symbol error-shape-name
                                            (symbol-package (operation:operation-name operation)))
                   (operation:operation-errors operation)))
        (error "Undefined error class for ~A" status))))
