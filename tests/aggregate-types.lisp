(defpackage #:smithy/tests/aggregate-types
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:sp #:smithy/simple-types)
   (#:ag #:smithy/aggregate-types)))
(in-package #:smithy/tests/aggregate-types)

(deftest list
  (deftype username () 'sp:string)
  (ag:define-list usernames
    :member username)

  (ok (usernames))
  (ok (usernames "foo" "bar"))
  (ok (signals (usernames 1))))

(deftest map
  (ag:define-map user-scores
    :key username
    :value sp:integer))
