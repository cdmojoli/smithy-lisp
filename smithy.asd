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
  ((:file "conditions")
   (:file "simple-types")
   (:file "aggregate-types")
   (:file "shapes")
   (:file "main"))
  :in-order-to ((test-op (test-op "smithy/tests"))))

(defsystem "smithy/tests"
  :depends-on ("smithy"
               "rove")
  :pathname "tests"
  :serial t
  :components
  ((:file "simple-types"))
  :perform (test-op (op c) (symbol-call :rove :run c)))
