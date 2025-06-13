(defpackage #:smithy/tests/simple-types
  (:use #:cl
        #:rove)
  (:local-nicknames
   (#:type #:smithy/simple-types)))
(in-package #:smithy/tests/simple-types)

(deftest enum
  (type:define-enum suit ()
    :diamond
    :club
    :heart
    :spade)
  (ok (equal (type:enum-value 'suit :diamond)
             "diamond"))
  (ok (eq (suit "diamond") :diamond))
  (ok (typep :diamond 'suit))

  (type:define-enum suit ()
    (:diamond "DIAMOND")
    (:club "CLUB")
    (:heart "HEART")
    (:spade "SPADE"))

  (ok (equal (type:enum-value 'suit :diamond) "DIAMOND"))

  (type:define-int-enum user-errors ()
    (:bad-request 400)
    (:not-found 404))

  (type:define-int-enum server-errors ()
    (:internal 500))

  (type:define-int-enum http-errors (user-errors server-errors))

  (ok (eql (user-errors 400) :bad-request))
  (ok (eql (http-errors 400) :bad-request)))
