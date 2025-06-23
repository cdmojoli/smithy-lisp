(defpackage #:smithy/uri
  (:use #:cl)
  (:export #:apply-uri-pattern))
(in-package #:smithy/uri)

(defun apply-uri-pattern (uri data)
  (ppcre:regex-replace-all "{(.+?)}"
                           uri
                           (lambda (match var &rest registers)
                             (declare (ignore match registers))
                             (cdr (or (assoc var data :test 'equal)
                                      (error "Not exists: ~A" var))))
                           :simple-calls t))
