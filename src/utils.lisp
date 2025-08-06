(defpackage #:smithy/utils
  (:use #:cl)
  (:import-from #:alexandria
                #:once-only)
  (:import-from #:split-sequence
                #:split-sequence)
  (:export #:with-hash-values
           #:parse-shape-id
           #:shape-name->symbol
           #:shape-id->symbol))
(in-package #:smithy/utils)

(defmacro with-hash-values ((&rest bindings) object &body body)
  (once-only (object)
    `(let (,@(mapcar (lambda (binding)
                       `(,(first binding) (gethash ,(second binding) ,object)))
                     bindings))
       ,@body)))

(defun parse-shape-id (shape-id)
  (check-type shape-id string)
  (apply #'values
         (reverse
          (split-sequence #\# shape-id :count 2))))

(defun shape-name->symbol (shape-name &optional package)
  (intern (string-upcase (kebab:to-lisp-case shape-name))
          (or package *package*)))

(defun shape-id->symbol (shape-id)
  (shape-name->symbol (parse-shape-id shape-id)))
