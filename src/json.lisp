(defpackage #:smithy/json
  (:use #:cl)
  (:export #:parse
           #:encode
           #:true
           #:false))
(in-package #:smithy/json)

(defparameter true 'true)
(defparameter false 'false)

(defun parse-boolean (value)
  (declare (type string value))
  (cond
    ((string= value "true"))
    ((string= value "false"))
    ((string= value "null") nil)
    (t
     (error "Invalid boolean: ~A" value))))

(defun parse (input &key boolean-as-symbol)
  (let ((json:*json-array-type* 'vector)
        (json:*boolean-handler* (if boolean-as-symbol
                                    #'parse-boolean
                                    json:*boolean-handler*))
        (json:*json-identifier-name-to-lisp* #'identity)
        (json:*identifier-name-to-key* #'identity))
    (json:decode-json-from-source input)))

(defun encode (data)
  (with-output-to-string (s)
    (json:encode-json data s)))
