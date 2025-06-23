(defpackage #:smithy
  (:use #:cl)
  (:import-from #:yason)
  (:local-nicknames
   (#:spec #:smithy/spec)
   (#:codegen #:smithy/codegen)
   (#:shape #:smithy/shapes)
   (#:util #:smithy/utils))
  (:export #:codegen))
(in-package #:smithy)

(defun aws-models (&optional services)
  (let ((models-dir
          (asdf:system-relative-pathname :smithy #P"assets/aws-models/models/")))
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
                        (uiop:subdirectories models-dir))))))

(defun json-parse (input)
  (let ((yason:*parse-json-arrays-as-vectors* t)
        (yason:*parse-json-booleans-as-symbols* t)
        (yason:*parse-object-as* :hash-table))
    (yason:parse input)))

(defun read-aws-model (json-file)
  (check-type json-file pathname)
  (assert (uiop:file-exists-p json-file))
  (spec:read-spec (json-parse json-file)))

(defun sort-shape-specs (shape-specs)
  (labels ((shape-deps (shape)
             (alexandria:mappend (lambda (dep-shape-id)
                                   (destructuring-bind (&optional dep-shape-id dep-shape)
                                       (assoc dep-shape-id shape-specs :test 'equal)
                                     (when dep-shape-id
                                       (cons (list dep-shape-id dep-shape)
                                             (shape-deps dep-shape)))))
                                 (shape:shape-dependencies shape))))
    (let* ((service
             (find-if (lambda (shape-specs)
                        (typep (second shape-specs) 'shape:service))
                      shape-specs)))
      (cons service
            (nreverse
             (delete-duplicates
              (shape-deps (second service))
              :test 'equal
              :key 'car))))))

(defun codegen (output-dir &key services)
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
                         (let ((package-name (make-symbol (string-upcase (format nil "aws/~A" service)))))
                           (prin1 `(uiop:define-package ,package-name (:use #:smithy/sdk)) out)
                           (fresh-line out)
                           (prin1 `(in-package ,package-name) out)
                           (fresh-line out))
                         (mapc #'(lambda (shape-spec)
                                   (terpri out)
                                   (prin1 (codegen:codegen-shape (first shape-spec) (second shape-spec)) out)
                                   (fresh-line out))
                               (sort-shape-specs spec))))))
                 (aws-models services)))
      (delete-package package)))
  (values))
