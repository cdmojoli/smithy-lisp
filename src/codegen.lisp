(defpackage #:smithy/codegen
  (:use #:cl)
  (:import-from #:kebab)
  (:import-from #:alexandria
                #:make-keyword)
  (:local-nicknames
   (#:shape #:smithy/shapes)
   (#:util #:smithy/utils)
   (#:spec #:smithy/spec)
   (#:sdk #:smithy/sdk))
  (:export #:codegen-shape))
(in-package #:smithy/codegen)

(defgeneric codegen-shape (shape-id shape)
  (:method (shape-id shape)
    (warn "Can't codegen: ~A" (type-of shape))))

(defmethod codegen-shape (shape-id (shape shape:primitive-type))
  `(deftype ,(util:shape-id->symbol shape-id) ()
     ',(shape:shape-lisp-type shape)))

(defmethod codegen-shape (shape-id (shape shape:list))
  (let* ((ref (shape:list-member shape))
         (member-type
           (spec:shape-id->type (shape:reference-target ref)))
         (shape-name (util:shape-id->symbol shape-id)))
    `(progn
       (deftype ,shape-name () 'list)
       (defun ,shape-name (members)
         ;; TODO: Custom condition
         (assert (every (lambda (member)
                          (typep member ',member-type))
                        members))
         members))))

(defmethod codegen-shape (shape-id (shape shape:map))
  (let* ((shape-name (util:shape-id->symbol shape-id))
         (key-ref (shape:map-key shape))
         (value-ref (shape:map-value shape))
         (key-type (spec:shape-id->type (shape:reference-target key-ref)))
         (value-type (and value-ref
                          (spec:shape-id->type (shape:reference-target value-ref)))))
    `(progn
       (deftype ,shape-name () 'list)
       (defun ,shape-name (alist)
         ;; TODO: Custom condition
         (assert (every (lambda (kv)
                          (and (typep (car kv) ',key-type)
                               ,@(and value-type
                                      `((typep (cdr kv) ',value-type)))))
                        alist))
         alist))))

(defmethod codegen-shape (shape-id (shape shape:enum))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-enum ,shape-name (,@(mapcar (lambda (mixin)
                                          (spec:shape-id->type (shape:reference-target mixin)))
                                        (shape:mixins shape)))
       ,@(mapcar (lambda (member)
                   (let ((enum (util:shape-name->symbol (shape:member-name member))))
                     `(,(make-keyword enum)
                       ,(cdr (assoc 'smithy/traits/type-refinement::enum-value
                                    (shape:traits member))))))
                 (shape:members shape)))))

(defmethod codegen-shape (shape-id (shape shape:structure))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(defclass ,shape-name (,@(mapcar (lambda (mixin)
                                        (spec:shape-id->type (shape:reference-target mixin)))
                                      (shape:mixins shape)))
       (,@(mapcar (lambda (member)
                    (let ((column-name (util:shape-name->symbol (shape:member-name member))))
                      `(,column-name
                        :type ,(spec:shape-id->type (shape:reference-target member))
                        :initarg ,(make-keyword column-name)
                        :initform nil)))
                  (shape:members shape))))))

(defmethod codegen-shape (shape-id (shape shape:union))
  (let ((shape-name (util:shape-id->symbol shape-id)))
    `(sdk:define-union ,shape-name (,@(mapcar (lambda (mixin)
                                                (spec:shape-id->type (shape:reference-target mixin)))
                                              (shape:mixins shape)))
       ,@(mapcar (lambda (member)
                   (let ((column-name (util:shape-name->symbol (shape:member-name member))))
                     `(,column-name ,(spec:shape-id->type (shape:reference-target member)))))
                 (shape:members shape)))))
