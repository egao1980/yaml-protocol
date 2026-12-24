(in-package #:yaml-protocol/tests)

;;; JSON is a subset of YAML: compare with json-protocol on jzon (a test
;;; dependency), and check :style :json reuses a bound JSON backend.

(defmacro with-jzon (&body body)
  "BODY with jzon as the JSON backend, bound (not set) so later tests see
   the backend they bind themselves (yaml-protocol#53)."
  `(let ((json:*json-backend* (json-backend-jzon:make-jzon-backend)))
     ,@body))

(deftest yaml-json-subset-scalars
  (with-jzon
      (dolist (s '("null" "true" "false" "0" "42" "-7" "1.5" "1e2" "\"hi\""))
        (ok (%lisp= (json:decode s) (decode s)) s))))

(deftest yaml-json-subset-structures
  (with-jzon
      (dolist (s '("[]" "{}" "[1,2,3]" "{\"a\":1}"
                   "{\"a\":[1,{\"b\":null}],\"c\":false,\"d\":true}"
                   " [ 1 , { \"k\" : \"v\" } ] "))
        (ok (%lisp= (json:decode s) (decode s)) s))))

(deftest yaml-style-json-delegates-when-backend-bound
  (with-jzon
      (let ((ht (make-hash-table :test #'equal)))
        (setf (gethash "a" ht) 1)
        (ok (string= (json:encode ht) (encode ht :style :json))))))
