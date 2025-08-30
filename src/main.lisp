(defpackage #:smithy
  (:use #:cl)
  (:import-from #:alexandria
                #:compose
                #:symbolicate)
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

(defun read-aws-model (json-file &key test)
  (check-type json-file pathname)
  (assert (uiop:file-exists-p json-file))
  (spec:read-spec (json:parse json-file) :test test))

(defun sort-shape-specs (shape-specs)
  (sort shape-specs
        #'<
        :key (lambda (shape)
               ;; Service is the top, operations are the bottom.
               (typecase (second shape)
                 (shape:service 0)
                 (shape:operation 5)
                 (otherwise 1)))))

(defun codegen-from-json (json-file &key package-name base-error-name service-error-name use (output *standard-output*) test)
  (let* ((spec (read-aws-model json-file :test test))
         (spec:*spec* spec)
         (*print-case* :downcase))
    (let ((tmp-package (make-package '#:smithy-codegen))
          (output-stream
            (etypecase output
              (stream output)
              (pathname
               (ensure-directories-exist output)
               (open output :direction :output :if-exists :supersede :if-does-not-exist :create)))))
      (unwind-protect
           (let ((*standard-output* output-stream)
                 (*package* tmp-package))
             (let ((package-name (make-symbol (string-upcase package-name))))
               (prin1 `(uiop:define-package ,package-name
                           (:use ,@use)
                         (:export ,@(mapcar (compose #'make-symbol
                                                     #'symbol-name
                                                     #'util:shape-id->symbol
                                                     #'first)
                                            (remove-if
                                             (lambda (spec)
                                               (let ((shape (second spec)))
                                                 (and (typep shape 'shape:structure)
                                                      (or (trait:input shape)
                                                          (trait:output shape)))))
                                             spec))
                                  ,@(and service-error-name
                                         `(,(make-symbol (string-upcase service-error-name)))))))
               (fresh-line)
               (prin1 `(cl:in-package ,package-name))
               (fresh-line))
             (when service-error-name
               (terpri)
               (prin1
                `(define-condition ,(intern service-error-name) ,(and base-error-name
                                                                  (list base-error-name)) ()))
               (fresh-line))
             (let ((codegen:*default-error-condition*
                     (and service-error-name
                          (intern service-error-name))))
               (mapc #'(lambda (shape-spec)
                         (terpri)
                         (prin1 (codegen:codegen-shape (first shape-spec) (second shape-spec)))
                         (fresh-line))
                     (sort-shape-specs spec))))
        (delete-package tmp-package)
        (when (pathnamep output)
          (close output-stream))))))

(defun codegen (models-dir output-dir &key services prefix base-error-name)
  (check-type output-dir pathname)
  (let ((output-dir (uiop:ensure-directory-pathname output-dir)))
    (ensure-directories-exist output-dir)
    (mapc (lambda (service-and-json-file)
            (destructuring-bind (service &rest json-file) service-and-json-file
              (let ((output-file (make-pathname :defaults output-dir
                                                :name service
                                                :type "lisp")))
                (codegen-from-json json-file
                                   :package-name (format nil "~@[~A~]~A" prefix service)
                                   :output output-file
                                   :base-error-name base-error-name
                                   :service-error-name (format nil "~:@(~A~)-~A" service '#:error)))))
          (aws-models models-dir services)))
  (values))
