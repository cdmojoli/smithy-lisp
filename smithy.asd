(defsystem "smithy"
  :author "Eitaro Fukamachi"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("smithy/sdk"
               "smithy/utils"
               "alexandria"
               "closer-mop"
               "split-sequence"
               "kebab"
               "yason"
               "babel"
               "assoc-utils")
  :pathname "src"
  :serial t
  :components
  ((:file "json")
   (:module "traits-subpackages"
    :pathname "traits"
    :components
    ((:file "base")
     (:file "constraint")
     (:file "type-refinement")
     (:file "documentation")
     (:file "behavior")
     (:file "auth")
     (:file "serialization")
     (:file "streaming")
     (:file "http")
     (:file "endpoint")
     (:file "aws")
     (:file "test")))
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
   (:file "codegen")
   (:file "main"))
  :in-order-to ((test-op (test-op "smithy/tests"))))

(defsystem "smithy/utils"
  :depends-on ("kebab"
               "alexandria"
               "split-sequence")
  :pathname "src"
  :components
  ((:file "utils")))

(defsystem "smithy/sdk"
  :depends-on ("smithy/utils"
               "alexandria"
               "closer-mop"
               "quri"
               "cl-ppcre"
               "local-time"
               "yason"
               "plump"
               "ironclad/digests"
               "cl-base64"
               "assoc-utils")
  :pathname "src"
  :serial t
  :components
  ((:file "json")
   (:file "checksum")
   (:module "sdk-subpackages"
    :pathname "sdk"
    :components
    ((:file "smithy-types")
     (:file "utils")
     (:file "errors")
     (:file "shapes")
     (:file "operation")
     (:file "service")
     (:file "http")
     (:module "protocols-subpackages"
      :pathname "protocols"
      :components
      ((:file "base")
       (:file "json")
       (:file "xml")))
     (:file "protocols")))
   (:file "sdk")))

(defsystem "smithy/tests"
  :depends-on ("smithy"
               "rove")
  :pathname "tests"
  :serial t
  :components
  ()
  :perform (test-op (op c) (symbol-call :rove :run c)))
