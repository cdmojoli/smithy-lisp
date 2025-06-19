(defpackage #:smithy
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:import-from #:yason)
  (:local-nicknames
   (#:spec #:smithy/spec)
   (#:codegen #:smithy/codegen))
  (:export #:aws-models
           #:read-aws-model
           #:codegen))
(in-package #:smithy)

(defun aws-models (&optional service)
  (let ((models-dir
          (asdf:system-relative-pathname :smithy #P"assets/aws-models/models/")))
    (mappend (lambda (service-dir)
               (let* ((service-dir (merge-pathnames #P"service/" service-dir))
                      (version-dir (first (uiop:subdirectories service-dir))))
                 (uiop:directory-files version-dir "*.json")))
             (if service
                 (list (uiop:ensure-directory-pathname (merge-pathnames service models-dir)))
                 (uiop:subdirectories models-dir)))))

(defun json-parse (input)
  (let ((yason:*parse-json-arrays-as-vectors* t)
        (yason:*parse-json-booleans-as-symbols* t)
        (yason:*parse-object-as* :hash-table))
    (yason:parse input)))

(defun read-aws-model (json-file)
  (check-type json-file pathname)
  (assert (uiop:file-exists-p json-file))
  (spec:read-spec (json-parse json-file)))

(defun codegen (spec)
  (let ((spec:*spec* spec))
    (mapc #'(lambda (shape-spec)
              (prin1 (codegen:codegen-shape (first shape-spec) (second shape-spec)))
              (fresh-line))
          spec)))
