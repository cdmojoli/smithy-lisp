(uiop:define-package #:smithy/traits
  (:use-reexport #:smithy/traits/base
                 #:smithy/traits/constraint
                 #:smithy/traits/type-refinement
                 #:smithy/traits/documentation
                 #:smithy/traits/behavior
                 #:smithy/traits/auth
                 #:smithy/traits/serialization
                 #:smithy/traits/streaming
                 #:smithy/traits/http
                 #:smithy/traits/endpoint
                 #:smithy/traits/aws
                 #:smithy/traits/test))
