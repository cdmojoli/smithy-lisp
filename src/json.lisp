(defpackage #:smithy/json
  (:use #:cl)
  (:export #:parse
           #:encode
           #:true
           #:false))
(in-package #:smithy/json)

(defparameter true 'true)
(defparameter false 'false)

(defun parse (input &key boolean-as-symbol)
  (let ((yason:*parse-json-arrays-as-vectors* t)
        (yason:*parse-object-as* :alist)
        (yason:*parse-json-booleans-as-symbols* boolean-as-symbol))
    (yason:parse input)))

(defun encode (data)
  (let ((yason:*list-encoder* #'yason:encode-alist))
    (yason:with-output-to-string* ()
      (etypecase data
        (null "{}")
        (cons
         (yason:encode-alist data))
        (string
         (yason:encode data))))))
