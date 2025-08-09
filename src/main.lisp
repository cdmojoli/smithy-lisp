(defpackage #:smithy
  (:use #:cl)
  (:import-from #:alexandria
                #:compose)
  (:local-nicknames
   (#:spec #:smithy/spec)
   (#:codegen #:smithy/codegen)
   (#:shape #:smithy/shapes)
   (#:trait #:smithy/traits)
   (#:json #:smithy/json)
   (#:util #:smithy/utils))
  (:export #:codegen))
(in-package #:smithy)

(defun aws-models (models-dir &optional services)
  (mapcar (lambda (service-and-dir)
            (destructuring-bind (service &rest model-dir) service-and-dir
              (let* ((service-dir (merge-pathnames #P"service/" model-dir))
                     (version-dir (first (uiop:subdirectories service-dir))))
                (cons service (car (last (uiop:directory-files version-dir "*.json")))))))
          (if services
              (mapcar (lambda (service)
                        (cons service (uiop:ensure-directory-pathname (merge-pathnames service models-dir))))
                      services)
              (mapcar (lambda (model-dir)
                        (cons (car (last (pathname-directory model-dir)))
                              model-dir))
                      (uiop:subdirectories models-dir)))))

(defun read-aws-model (json-file)
  (check-type json-file pathname)
  (assert (uiop:file-exists-p json-file))
  (spec:read-spec (json:parse json-file :boolean-as-symbol t)))

(defun sort-shape-specs (shape-specs)
  (sort shape-specs
        #'<
        :key (lambda (shape)
               ;; Service is the top, operations are the bottom.
               (typecase (second shape)
                 (shape:service 0)
                 (shape:operation 5)
                 (otherwise 1)))))

(defun codegen (models-dir output-dir &key services prefix)
  (check-type output-dir pathname)
  (let ((output-dir (uiop:ensure-directory-pathname output-dir))
        (package (make-package '#:smithy-codegen)))
    (ensure-directories-exist output-dir)
    (unwind-protect
         (progn
           (mapc (lambda (service-and-json-file)
                   (destructuring-bind (service &rest json-file) service-and-json-file
                     (let* ((output-file (make-pathname :defaults output-dir
                                                        :name service
                                                        :type "lisp"))
                            (spec (read-aws-model json-file))
                            (spec:*spec* spec)
                            (*print-case* :downcase)
                            (*package* package))
                       (uiop:with-output-file (out output-file :if-exists :supersede :if-does-not-exist :create)
                         (let ((package-name (make-symbol (string-upcase (format nil "~@[~A~]~A" prefix service)))))
                           (prin1 `(uiop:define-package ,package-name
                                       (:use)
                                     (:export ,@(mapcar (compose #'make-symbol
                                                                 #'symbol-name
                                                                 #'util:shape-id->symbol
                                                                 #'first)
                                                        (remove-if
                                                         (lambda (spec)
                                                           (let ((shape (second spec)))
                                                             (and (typep shape 'shape:structure)
                                                                  (or (trait:input shape)
                                                                      (trait:output shape)
                                                                      (trait:error shape)))))
                                                         spec))))
                                  out)
                           (fresh-line out)
                           (prin1 `(in-package ,package-name) out)
                           (fresh-line out))
                         (mapc #'(lambda (shape-spec)
                                   (terpri out)
                                   (prin1 (codegen:codegen-shape (first shape-spec) (second shape-spec)) out)
                                   (fresh-line out))
                               (sort-shape-specs spec))))))
                 (aws-models models-dir services)))
      (delete-package package)))
  (values))
