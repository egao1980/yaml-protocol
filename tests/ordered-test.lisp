(in-package #:yaml-protocol/tests)

;;; Key order (#21, #23): :ordered t → alists in document order.

(defun %keys (m) (mapcar #'car m))

(defun %get (m k) (cdr (assoc k m :test #'equal)))

(deftest ordered-keeps-document-order
  (let* ((text (format nil "zeta: 1~%alpha:~%  y: 2~%  b: 3~%mid: [x, {q: 1, a: 2}]~%"))
         (v (decode text :ordered t)))
    (ok (consp v))
    (ok (equal '("zeta" "alpha" "mid") (%keys v)))
    (ok (equal '("y" "b") (%keys (%get v "alpha"))))
    (ok (equal '("q" "a") (%keys (aref (%get v "mid") 1))))
    (ok (string= (format nil "zeta: 1~%alpha:~%  y: 2~%  b: 3~%mid:~%  - x~%  - q: 1~%    a: 2~%")
                 (encode v))
        "encode writes the same order")
    (ok (string= "{\"zeta\":1,\"alpha\":{\"y\":2,\"b\":3},\"mid\":[\"x\",{\"q\":1,\"a\":2}]}"
                 (encode v :style :json))))
  (ok (hash-table-p (decode "b: 1")) "default stays hash-table")
  (let ((*decode-ordered* t))
    (ok (equal '(("b" . 1)) (decode "b: 1")) "*decode-ordered*")))

(deftest ordered-duplicates-and-merges
  (let ((v (decode (format nil "a: 1~%b: 2~%a: 3~%") :ordered t)))
    (ok (equal '("a" "b") (%keys v)) "a later duplicate keeps the first place")
    (ok (eql 3 (%get v "a"))))
  (let* ((v (decode (format nil "base: &b {x: 1, y: 2}~%item:~%  <<: *b~%  z: 3~%  x: 9~%")
                    :ordered t))
         (item (%get v "item")))
    (ok (equal '("x" "y" "z") (%keys item)))
    (ok (eql 9 (%get item "x")))))

(deftest ordered-aliases-and-cycles
  (let ((v (decode (format nil "a: &x {k: 1}~%b: *x~%") :ordered t)))
    (ok (eq (%get v "a") (%get v "b")) "aliases stay EQ"))
  (let ((v (decode "&s [1, {back: *s}]" :ordered t)))
    (ok (eq v (%get (aref v 1) "back")) "cycles through a sequence work"))
  (let ((v (decode "&m {name: n, self: *m}" :ordered t)))
    (ok (eq v (%get v "self")) "a mapping that contains itself")
    (ok (string= (format nil "&id1~%name: n~%self: *id1~%") (encode v)))
    (let ((again (decode (encode v) :ordered t)))
      (ok (eq again (%get again "self")))))
  (let ((v (decode "&m {k: !T {back: *m}}" :ordered t)))
    (multiple-value-bind (typed raw) (decode "&m {k: !T {back: *m}}" :ordered t)
      (declare (ignore typed))
      (ok (eq raw (%get (%get raw "k") "back")) "raw keeps the cycle"))
    (ok (eq v (%get (yaml-tagged-value (%get v "k")) "back")))))

(deftest ordered-empty-and-alist-input
  (let ((v (decode "a: {}" :ordered t)))
    (ok (hash-table-p (%get v "a")) "an empty mapping is an empty hash-table")
    (ok (string= (format nil "a: {}~%") (encode v))))
  (ok (string= (format nil "zeta: 1~%alpha: 2~%") (encode '((:zeta . 1) ("alpha" . 2))))
      "alists are written in their order, symbol keys downcased")
  (ok (string= (format nil "a: 1~%") (encode '(("a" . 1) ("a" . 2))))
      "the first of a repeated key wins, as json-protocol")
  (ok (string= "{\"b\":1,\"a\":2}" (encode '(("b" . 1) ("a" . 2)) :style :json)))
  (ok (string= (format nil "- - 1~%  - 2~%") (encode '((1 2))))
      "a list of lists stays a sequence"))

(deftest ordered-tags
  (multiple-value-bind (typed raw)
      (decode (format nil "z: !Ref b~%a: !GetAtt [R, Arn]~%") :ordered t)
    (ok (equal '("z" "a") (%keys typed)))
    (ok (yaml-tagged-p (%get typed "z")))
    (ok (equal '("z" "a") (%keys raw)))
    (ok (string= "b" (%get raw "z")))
    (ok (string= (format nil "z: !Ref b~%a: !GetAtt~%  - R~%  - Arn~%") (encode typed))))
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Pair" :registry r
                               :decode (lambda (c tag) (declare (ignore tag)) (%keys c)))
    (let ((v (decode (format nil "k: !Pair {b: 1, a: 2}~%j: 0~%") :tags r :ordered t)))
      (ok (equal '("b" "a") (%get v "k")) "handlers get replay-maps")
      (ok (equal '("k" "j") (%keys v))))))

(deftest ordered-collection-keys
  (let ((v (decode (format nil "b: 1~%? [1, 2]~%: here~%a: 2~%") :ordered t)))
    (ok (string= (format nil "b: 1~%? - 1~%  - 2~%: here~%a: 2~%") (encode v))
        "collection keys keep their place")))

(deftest ordered-decode-all-and-events
  (let ((docs (decode-all (format nil "b: 1~%a: 2~%---~%d: 1~%c: 2~%") :ordered t)))
    (ok (equal '("b" "a") (%keys (aref docs 0))))
    (ok (equal '("d" "c") (%keys (aref docs 1)))))
  (let ((v (compose-events (parse-events (format nil "y: 1~%x: 2")) :ordered t)))
    (ok (equal '("y" "x") (%keys v)))))
