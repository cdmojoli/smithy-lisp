(defpackage #:smithy/checksum
  (:use #:cl)
  (:import-from #:ironclad)
  (:import-from #:cl-base64)
  (:export #:content-md5))
(in-package #:smithy/checksum)

(defun content-md5 (value)
  (base64:usb8-array-to-base64-string
   (ironclad:digest-sequence 'ironclad:md5
                             (etypecase value
                               (string (babel:string-to-octets value))
                               ((vector (unsigned-byte 8)) value)))))
