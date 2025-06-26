(defpackage #:smithy/uri
  (:use #:cl)
  (:import-from #:split-sequence
                #:split-sequence)
  (:import-from #:cl-ppcre)
  (:import-from #:quri)
  (:export #:apply-uri-pattern))
(in-package #:smithy/uri)

(defun apply-uri-pattern (uri data)
  (values
   (ppcre:regex-replace-all "{(.+?)}"
                            uri
                            (lambda (match var &rest registers)
                              (declare (ignore match registers))
                              (let* ((greedy (char= #\+ (aref var (1- (length var)))))
                                     (var (if greedy
                                              (subseq var 0 (- (length var) 1))
                                              var))
                                     (value
                                       (cdr (or (assoc var data :test 'equal)
                                                (error "Not exists: ~A" var)))))
                                (if greedy
                                    (format nil "~{~A~^/~}"
                                            (mapcar #'quri:url-encode (split-sequence #\/ value)))
                                    (quri:url-encode value))))
                            :simple-calls t)))
