(defpackage #:smithy/sdk/errors
  (:use #:cl)
  (:export #:smithy-error
           #:construction-failure
           #:missing-http-label))
(in-package #:smithy/sdk/errors)

(define-condition smithy-error (error) ())

(define-condition construction-failure (smithy-error) ())

(define-condition missing-http-label (construction-failure)
  ((label-name :initarg :label-name))
  (:report (lambda (condition stream)
             (format stream "No value provided for input HTTP label: ~A"
                     (slot-value condition 'label-name)))))
