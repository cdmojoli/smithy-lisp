(defpackage #:smithy/conditions
  (:use #:cl)
  (:export #:smithy-warning
           #:unknown-enum-value
           #:unknown-union
           #:enum-mixins-type-mismatch
           #:list-member-type-error
           #:structure-member-type-error
           #:structure-member-missing))
(in-package #:smithy/conditions)

(define-condition smithy-warning (warning) ())
(define-condition smithy-error (error) ())

(define-condition unknown-enum-value (smithy-warning)
  ((enum-name :initarg :enum-name)
   (value :initarg :value))
  (:report (lambda (condition stream)
             (with-slots (enum-name value) condition
               (format stream "Unknown enum value in ~A: ~S"
                       enum-name
                       value)))))

(define-condition unknown-union (smithy-warning)
  ((union-name :initarg :union-name)
   (key :initarg :key)
   (value :initarg :value))
  (:report (lambda (condition stream)
             (with-slots (union-name key value) condition
               (format stream "Unknown union value for ~S: Key=~S, Value=~S"
                       union-name
                       key
                       value)))))

(define-condition enum-mixins-type-mismatch (smithy-error)
  ((enum-name :initarg :enum-name)
   (mixins :initarg :mixins))
  (:report (lambda (condition stream)
             (with-slots (enum-name mixins) condition
               (format stream "Type of enum ~S is mismatched with ~S"
                       enum-name
                       mixins)))))

(define-condition list-member-type-error (smithy-error)
  ((list-type :initarg :list-type)
   (value :initarg :value)
   (expected-type :initarg :expected-type)
   (actual-type :initarg :actual-type))
  (:report (lambda (condition stream)
             (with-slots (list-type value expected-type actual-type) condition
               (format stream "The member of ~A must be ~A, but got ~A: ~S"
                       list-type
                       expected-type
                       actual-type
                       value)))))

(define-condition structure-member-type-error (smithy-error)
  ((structure-name :initarg :structure-name)
   (member-name :initarg :member-name)
   (value :initarg :value)
   (expected-type :initarg :expected-type)
   (actual-type :initarg :actual-type))
  (:report (lambda (condition stream)
             (with-slots (structure-name member-name value expected-type actual-type) condition
               (format stream "The ~S in ~S must be ~A, but got ~A: ~S"
                       member-name
                       structure-name
                       expected-type
                       actual-type
                       value)))))

(define-condition structure-member-missing (smithy-error)
  ((structure-name :initarg :structure-name)
   (member-name :initarg :member-name))
  (:report (lambda (condition stream)
             (with-slots (structure-name member-name) condition
               (format stream "The ~S of ~S is missing"
                       member-name
                       structure-name)))))
