(defsystem "smithy"
  :depends-on ("local-time"
               "alexandria"
               "closer-mop")
  :pathname "src"
  :serial t
  :components
  ((:file "conditions")
   (:file "simple-types")
   (:file "aggregate-types")
   (:file "main")))
