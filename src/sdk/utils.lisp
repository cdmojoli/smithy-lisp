(defpackage #:smithy/sdk/utils
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-car)
  (:import-from #:split-sequence
                #:split-sequence)
  (:import-from #:cl-ppcre)
  (:import-from #:quri)
  (:local-nicknames
   (#:type #:smithy/sdk/smithy-types))
  (:export #:apply-uri-pattern
           #:to-string))
(in-package #:smithy/sdk/utils)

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
                                                (error "Not exists: ~A" var))))
                                     (value
                                       (etypecase value
                                         (string value)
                                         (float (format nil "~F" value))
                                         (number (write-to-string value)))))
                                (if greedy
                                    (format nil "~{~A~^/~}"
                                            (mapcar #'quri:url-encode (split-sequence #\/ value)))
                                    (quri:url-encode value))))
                            :simple-calls t)))

(defun to-string (value smithy-type)
  (cond
    ((or (eq smithy-type 'type:boolean)
         (subtypep smithy-type 'boolean))
     (if value
         "true"
         "false"))
    ((eq (ensure-car smithy-type) 'type:list)
     (map 'list (lambda (el)
                  (to-string el (second smithy-type)))
          value))
    ((eq (ensure-car smithy-type) 'type:map)
     (error "Map can't be converted into a string"))
    (t
     (when value
       (etypecase value
         ((or string integer) (princ-to-string value))
         (float (format nil "~F" value)))))))
