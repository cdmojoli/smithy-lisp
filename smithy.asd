(defsystem "smithy"
  :depends-on ("alexandria"
               "closer-mop"
               "split-sequence"
               "kebab"
               "yason")
  :pathname "src"
  :serial t
  :components
  ((:file "utils")
   (:module "traits-subpackages"
    :pathname "traits"
    :components
    ((:file "base")
     (:file "constraint")
     (:file "type-refinement")
     (:file "documentation")
     (:file "behavior")
     (:file "http")
     (:file "aws")))
   (:file "traits")
   (:module "shapes-subpackages"
    :pathname "shapes"
    :components
    ((:file "base")
     (:file "primitive-types")
     (:file "collection-types")
     (:file "aggregate-types")
     (:file "operation")
     (:file "service")))
   (:file "shapes")
   (:file "spec")
   (:file "sdk")
   (:file "codegen")
   (:file "main"))
  :in-order-to ((test-op (test-op "smithy/tests"))))

(defsystem "smithy/sdk"
  :depends-on ("alexandria"
               "closer-mop")
  :components
  ((:file "src/sdk")))

(defsystem "smithy/tests"
  :depends-on ("smithy"
               "rove")
  :pathname "tests"
  :serial t
  :components
  ()
  :perform (test-op (op c) (symbol-call :rove :run c)))
