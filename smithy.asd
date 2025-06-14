(defsystem "smithy"
  :depends-on ("local-time"
               "alexandria"
               "closer-mop"
               "cl-ppcre"
               "split-sequence"
               "kebab")
  :pathname "src"
  :serial t
  :components
  ((:module "traits-subpackages"
    :pathname "traits"
    :components
    ((:file "base")
     (:file "constraint")
     (:file "type-refinement")
     (:file "documentation")
     (:file "behavior")))
   (:file "traits")
   (:module "shapes-subpackages"
    :pathname "shapes"
    :components
    ((:file "base")
     (:file "primitive-types")
     (:file "collection-types")
     (:file "aggregative-types")))
   (:file "shapes")
   (:file "main"))
  :in-order-to ((test-op (test-op "smithy/tests"))))

(defsystem "smithy/tests"
  :depends-on ("smithy"
               "rove")
  :pathname "tests"
  :serial t
  :components
  ()
  :perform (test-op (op c) (symbol-call :rove :run c)))
