(defpackage #:smithy
  (:use #:cl)
  (:import-from #:alexandria
                #:mappend)
  (:import-from #:yason)
  (:export #:aws-models))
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
  (json-parse json-file))
