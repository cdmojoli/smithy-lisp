(defpackage #:smithy/serialization
  (:use #:cl)
  (:import-from #:alexandria
                #:ensure-car)
  (:export #:to-string))
(in-package #:smithy/serialization)

(defun to-string (value type)
  (case (ensure-car type)
    (boolean
     (if value
         "true"
         "false"))
    (list
     (mapcar (lambda (el)
               (to-string el (second type)))
             value))
    (otherwise
     (when value
       (etypecase value
         ((or string integer) (princ-to-string value))
         (float (format nil "~F" value)))))))
