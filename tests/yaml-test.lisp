(in-package #:yaml-protocol/tests)

(defun %lisp= (a b &optional (seen (make-hash-table :test #'eq)))
  (cond
    ((eq a b) t)
    ((and (hash-table-p a) (hash-table-p b))
     (let ((pair (cons a b)))
       (or (gethash pair seen)
           (progn
             (setf (gethash a seen) b)
             (and (= (hash-table-count a) (hash-table-count b))
                  (loop for k being the hash-keys of a using (hash-value v)
                        always (and (nth-value 1 (gethash k b))
                                    (%lisp= v (gethash k b) seen))))))))
    ((and (vectorp a) (not (stringp a))
          (vectorp b) (not (stringp b)))
     (or (eq a b)
         (and (= (length a) (length b))
              (loop for i from 0 below (length a)
                    always (%lisp= (aref a i) (aref b i) seen)))))
    ((and (yaml-tagged-p a) (yaml-tagged-p b))
     (and (string= (yaml-tagged-tag a) (yaml-tagged-tag b))
          (%lisp= (yaml-tagged-value a) (yaml-tagged-value b) seen)))
    ((and (floatp a) (floatp b))
     (< (abs (- a b)) 1d-9))
    ((and (numberp a) (numberp b))
     (= a b))
    (t (equal a b))))

(deftest yaml-json-style-without-json-backend
  "Native :style :json — no json-backend required."
  (let ((json:*json-backend* nil)
        (ht (make-hash-table :test #'equal)))
    (setf (gethash "a" ht) 1
          (gethash "z" ht) :null
          (gethash "ok" ht) t
          (gethash "no" ht) nil)
    (let ((text (encode ht :style :json)))
      (ok (string= "{\"a\":1,\"no\":false,\"ok\":true,\"z\":null}" text))
      (ok (%lisp= ht (decode text))))))

(deftest yaml-block-roundtrip
  (let ((ht (decode (format nil "a: 1~%b: null~%c:~%  - x~%  - y~%"))))
    (ok (hash-table-p ht))
    (ok (= 1 (gethash "a" ht)))
    (ok (eq :null (gethash "b" ht)))
    (ok (equalp #("x" "y") (gethash "c" ht)))
    (ok (%lisp= ht (decode (encode ht :style :block))))))

(deftest yaml-comments
  (let ((v (decode (format nil "# head~%foo: bar # tail~%"))))
    (ok (string= "bar" (gethash "foo" v)))))

(deftest yaml-norway-is-string
  "YAML 1.2 Core — NO is not a boolean (unlike YAML 1.1)."
  (ok (string= "NO" (decode "NO")))
  (ok (string= "Yes" (decode "Yes"))))

(deftest yaml-nonspecific-tag-is-string
  "[100] c-non-specific-tag `!` resolves to str (S4JQ)."
  (ok (equalp #("12" 12 "12")
              (decode (format nil "- \"12\"~%- 12~%- ! 12~%")))))

(deftest yaml-core-bools
  (ok (eq t (decode "true")))
  (ok (eq nil (decode "false")))
  (ok (eq :null (decode "~")))
  (ok (eq :null (decode ""))))

(deftest yaml-hex-oct
  (ok (= 255 (decode "0xff")))
  (ok (= 8 (decode "0o10"))))

;;; yaml-protocol#39: Core schema int is [-+]?[0-9]+ | 0o[0-7]+ | 0x[0-9a-fA-F]+.
(deftest core-schema-integers
  (loop for (text want) in '(("0X1F" "0X1F") ("0O17" "0O17")
                             ("-0x1F" "-0x1F") ("+0x1F" "+0x1F")
                             ("-0o17" "-0o17") ("+0o17" "+0o17")
                             ("007" 7) ("-007" -7) ("+007" 7) ("00" 0)
                             ("0" 0) ("-0" 0) ("+12" 12)
                             ("0o17" 15) ("0x1F" 31) ("0x" "0x") ("0o" "0o")
                             ("0x1G" "0x1G") ("0o8" "0o8"))
        do (ok (equal want (decode text)) text))
  (dolist (s '("0X1F" "0O17" "-0x1F" "+0x1F" "007" "-007"))
    (ok (equal s (decode (encode s))) s)))

;;; yaml-protocol#49: only a lone ~ is null.
(deftest tilde-prefix-is-a-string
  (let ((m (decode (format nil "home: ~~/bin~%user: ~~bob~%n: ~~~%"))))
    (ok (equal "~/bin" (gethash "home" m)))
    (ok (equal "~bob" (gethash "user" m)))
    (ok (eq :null (gethash "n" m))))
  (ok (equalp #("~/a" "~x y" :null) (decode (format nil "- ~~/a~%- ~~x y~%- ~~~%"))))
  (ok (equalp #("~/a" :null) (decode "[~/a, ~]")))
  (ok (equal '("~/a") (loop for k being the hash-keys of (decode (format nil "~~/a: 1~%"))
                            collect k)))
  (ok (equal '("null") (loop for k being the hash-keys of (decode (format nil "~~: 1~%"))
                             collect k)))
  (ok (eq :null (decode "~")))
  (ok (equal "~/bin" (decode (encode "~/bin"))))
  (ok (equal "~" (decode (encode "~")))))

;;; yaml-protocol#45: each Core schema spelling resolves alike plain and tagged.
(deftest core-spellings-plain-and-tagged
  (flet ((same (tag spellings test)
           (dolist (s spellings)
             (let ((plain (decode s))
                   (tagged (decode (format nil "!!~A ~A" tag s))))
               (ok (funcall test plain) (format nil "plain ~A" s))
               (ok (equalp plain tagged) (format nil "!!~A ~A" tag s))))))
    (same "null" '("~" "null" "Null" "NULL") (lambda (v) (eq v :null)))
    (same "bool" '("true" "True" "TRUE") (lambda (v) (eq v t)))
    (same "bool" '("false" "False" "FALSE") #'null)
    (same "float" '(".inf" ".Inf" ".INF" "+.inf" "+.Inf" "+.INF")
          (lambda (v) (and (floatp v) (float-features:float-infinity-p v) (plusp v))))
    (same "float" '("-.inf" "-.Inf" "-.INF")
          (lambda (v) (and (floatp v) (float-features:float-infinity-p v) (minusp v))))
    (same "int" '("0" "12" "-3" "0o17" "0x1F") #'integerp)
    (same "float" '("1.5" "-2e3" ".5") #'floatp))
  (dolist (s '(".nan" ".NaN" ".NAN"))
    (ok (float-features:float-nan-p (decode s)))
    (ok (float-features:float-nan-p (decode (format nil "!!float ~A" s)))))
  (ok (equal "yes" (decode "!!str yes")))
  (ok (equal "12" (decode "! 12"))))

(deftest yaml-quoted
  (ok (string= "a:b" (decode "\"a:b\"")))
  (ok (string= "it's" (decode "'it''s'")))
  (ok (string= (format nil "a~%b") (decode "\"a\\nb\""))))

(deftest yaml-literal-block
  (ok (string= (format nil "hi~%there~%")
               (decode (format nil "|~%  hi~%  there~%")))))

(deftest yaml-nested-block
  (let ((v (decode (format nil "outer:~%  inner: 2~%"))))
    (ok (= 2 (gethash "inner" (gethash "outer" v))))))

(deftest yaml-anchors
  (let ((v (decode (format nil "a: &x 1~%b: *x~%"))))
    (ok (= 1 (gethash "a" v)))
    (ok (= 1 (gethash "b" v)))))

(deftest yaml-multi-doc
  (let ((docs (decode-all (format nil "1~%---~%2~%"))))
    (ok (equalp #(1 2) docs))))

(deftest yaml-serdes
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "k" ht) "v")
    (ok (%lisp= ht (serdes-protocol:decode
                    (serdes-protocol:encode ht :format :yaml)
                    :format :yaml)))))

(deftest yaml-jsonl-style-stream
  (let ((raw (with-output-to-string (o)
               (let ((out (serdes-protocol:make-output-stream o :format :yaml)))
                 (serdes-protocol:stream-encode-value out 1)
                 (serdes-protocol:stream-encode-value out 2))))
        (acc '()))
    (let ((in (serdes-protocol:make-input-stream
               (make-string-input-stream raw) :format :yaml)))
      (loop
        (let ((v (serdes-protocol:stream-decode-value in)))
          (when (eq v :eof) (return))
          (push v acc))))
    (ok (equal '(2 1) acc))))

(deftest yaml-predicates
  (ok (null-p :null))
  (ok (true-p t))
  (ok (false-p nil))
  (ok (not (false-p :null))))

(deftest encode-default-is-block
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "a" ht) 1
          (gethash "b" ht) 2)
    (let ((s (encode ht)))
      (ok (not (eql (char s 0) #\{)))
      (ok (search "a: " s))
      (ok (eq :block *default-yaml-style*)))))

(defun %lines-with-trailing-space (text)
  "Lines of TEXT that end in a space or tab (yamllint trailing-spaces)."
  (with-input-from-string (in text)
    (loop for line = (read-line in nil)
          while line
          when (and (plusp (length line))
                    (member (char line (1- (length line))) '(#\Space #\Tab)))
            collect line)))

(deftest block-encode-no-trailing-space-after-nested-key
  "yaml-protocol#7: a key whose value is a nested mapping or sequence
   is written as `key:` then a newline, with no space before it."
  (ok (string= (format nil "langs:~%  - lisp~%  - ml~%name: Ada")
               (string-right-trim '(#\Newline)
                                  (encode (decode "{name: Ada, langs: [lisp, ml]}")))))
  (let ((text (encode (decode (format nil "a:~%  b:~%    c: [1, 2]~%  d: x~%e: [[1], {f: 2}]~%")))))
    (ok (null (%lines-with-trailing-space text))
        (format nil "lines with trailing space: ~S" (%lines-with-trailing-space text)))))

(deftest block-encode-key-line-edge-cases
  "yaml-protocol#7 edges: scalars, empty containers and aliases stay on
   the key's line after one space; a shared nested container puts its
   anchor on the key's line; nothing ends in a space; all round-trip."
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "e" ht) (make-hash-table :test #'equal)
          (gethash "l" ht) #()
          (gethash "n" ht) :null
          (gethash "s" ht) "")
    (let ((text (encode ht)))
      (ok (string= (format nil "e: {}~%l: []~%n: null~%s: \"\"")
                   (string-right-trim '(#\Newline) text)))
      (ok (null (%lines-with-trailing-space text)))))
  (let* ((shared (decode "{x: 1, y: [2, 3]}"))
         (ht (make-hash-table :test #'equal)))
    (setf (gethash "a" ht) shared
          (gethash "b" ht) shared)
    (let ((text (encode ht)))
      (ok (null (%lines-with-trailing-space text))
          (format nil "lines with trailing space: ~S"
                  (%lines-with-trailing-space text)))
      (ok (search (format nil "a: &id1~%  x: 1") text) text)
      (ok (search "b: *id1" text) text)
      (let ((round (decode text)))
        (ok (eq (gethash "a" round) (gethash "b" round)))
        (ok (equalp #(2 3) (gethash "y" (gethash "a" round)))))))
  (let ((text (encode (decode "{rows: [{k: 1, v: [a]}, {k: 2, v: {}}]}"))))
    (ok (null (%lines-with-trailing-space text))
        (format nil "lines with trailing space: ~S"
                (%lines-with-trailing-space text)))
    (ok (string= (format nil "rows:~%  - k: 1~%    v:~%      - a~%  - k: 2~%    v: {}")
                 (string-right-trim '(#\Newline) text))
        text)))

(deftest yaml-merge-alias
  (let ((v (decode (format nil "base: &b~%  a: 1~%  b: 2~%item:~%  <<: *b~%  c: 3~%"))))
    (let ((item (gethash "item" v)))
      (ok (= 1 (gethash "a" item)))
      (ok (= 2 (gethash "b" item)))
      (ok (= 3 (gethash "c" item))))))

;;; yaml-protocol#37: merge keys with inline values, and sequence order.
(defun %merged (text key &key ordered)
  "The mapping under KEY as a sorted alist, through DECODE and through
   COMPOSE-EVENTS; both must agree."
  (flet ((entries (m)
           (sort (if (hash-table-p m)
                     (loop for k being the hash-keys of m using (hash-value v)
                           collect (cons k v))
                     (copy-list m))
                 #'string< :key #'car))
         (child (doc)
           (if (hash-table-p doc)
               (gethash key doc)
               (cdr (assoc key doc :test #'equal)))))
    (let ((a (entries (child (decode text :ordered ordered))))
          (b (entries (child (compose-events (parse-events text)
                                             :ordered ordered)))))
      (values a b))))

(deftest merge-key-inline-and-sequence-order
  (dolist (ordered '(nil t))
    (dolist (case
                (list
                 (list (format nil "c:~%  <<: {x: 1}~%  q: 3~%")
                       '(("q" . 3) ("x" . 1)))
                 (list (format nil "a: &a {x: 1}~%b: &b {x: 2}~%c:~%  <<: [*a, *b]~%")
                       '(("x" . 1)))
                 (list (format nil "c:~%  <<: [{x: 1, y: 1}, {x: 2, z: 2}]~%")
                       '(("x" . 1) ("y" . 1) ("z" . 2)))
                 (list (format nil "c:~%  <<:~%    x: 1~%    y: 1~%  x: 9~%")
                       '(("x" . 9) ("y" . 1)))
                 (list (format nil "c:~%  x: 9~%  <<: {x: 1, y: 1}~%")
                       '(("x" . 9) ("y" . 1)))
                 (list (format nil "c: {<<: [{x: 1}, {x: 2}], w: 0}~%")
                       '(("w" . 0) ("x" . 1)))))
      (destructuring-bind (text want) case
        (multiple-value-bind (a b) (%merged text "c" :ordered ordered)
          (ok (equal want a) (format nil "decode ~S ordered ~A" text ordered))
          (ok (equal want b) (format nil "compose ~S ordered ~A" text ordered)))))))

;;; yaml-protocol#38: numbers do not depend on the caller's printer.
(deftest numbers-ignore-ambient-printer
  (let ((keys (decode (format nil "1.5: a~%.inf: c~%1e3: d~%0x1F: e~%255: f~%"))))
    (ok (equal '(".inf" "1.5" "1000.0" "255" "31")
               (sort (loop for k being the hash-keys of keys collect k) #'string<))))
  (flet ((both (thunk)
           (let ((want (with-standard-io-syntax (funcall thunk))))
             (ok (equal want (let ((*print-base* 16)) (funcall thunk))))
             (ok (equal want (let ((*print-base* 2) (*print-radix* t)) (funcall thunk))))
             (ok (equal want (let ((*read-default-float-format* 'double-float))
                               (funcall thunk)))))))
    (both (lambda () (encode 255)))
    (both (lambda () (encode #(5 10))))
    (both (lambda () (encode #(5 10) :style :json)))
    (both (lambda () (encode '((1 . "a") (1.5d0 . "b")))))
    (both (lambda () (let ((h (decode "255: a")))
                       (loop for k being the hash-keys of h collect k)))))
  (ok (equal (format nil "255~%") (let ((*print-base* 16)) (encode 255))))
  (ok (equal '("255") (let ((*print-base* 16))
                        (loop for k being the hash-keys of (decode "255: a") collect k)))))

(defclass %yaml-person ()
  ((name :initarg :name :reader %person-name)
   (age :initarg :age :reader %person-age)))

(deftest yaml-optional-object-init
  (let ((p (decode (format nil "name: Ada~%age: 36~%")
                   :object-class '%yaml-person)))
    (ok (typep p '%yaml-person))
    (ok (string= "Ada" (%person-name p)))
    (ok (= 36 (%person-age p))))
  (let ((ht (decode (format nil "name: Ada~%"))))
    (ok (hash-table-p ht))))

;;; yaml-protocol#35: no interning from input; unknown keys are typed errors.
(defun %keyword-count ()
  (let ((n 0)) (do-symbols (s :keyword) (declare (ignore s)) (incf n)) n))

(deftest object-class-does-not-intern-keys
  (let* ((text (with-output-to-string (o)
                 (format o "name: Ada~%")
                 (dotimes (i 10000)
                   (format o "k~36R-~D-yp35: ~D~%" (random (expt 36 8)) i i))))
         (before (%keyword-count)))
    (handler-bind ((yaml-object-key-error #'continue))
      (let ((p (decode text :object-class '%yaml-person)))
        (ok (string= "Ada" (%person-name p)))))
    ;; Other threads may intern a few keywords meanwhile; interning the
    ;; document keys would add 10,000.
    (ok (< (- (%keyword-count) before) 100))))

(deftest object-class-unknown-key
  (let ((text (format nil "name: Ada~%nickname-yp35: A~%")))
    (ok (signals (decode text :object-class '%yaml-person) 'yaml-object-key-error))
    (ok (signals (decode text :object-class '%yaml-person) 'yaml-parse-error))
    (ok (equal "nickname-yp35"
               (handler-case (decode text :object-class '%yaml-person)
                 (yaml-object-key-error (e) (yaml-object-key-error-key e)))))
    (let ((p (handler-bind ((yaml-object-key-error #'continue))
               (decode text :object-class '%yaml-person))))
      (ok (string= "Ada" (%person-name p))))
    (let ((p (handler-bind ((yaml-object-key-error
                              (lambda (e) (declare (ignore e)) (use-value :age))))
               (decode text :object-class '%yaml-person))))
      (ok (equal "A" (%person-age p)))))
  ;; A key that is a keyword but not an initarg of the class.
  (ok (signals (decode (format nil "name: Ada~%test: 1~%") :object-class '%yaml-person)
               'yaml-parse-error))
  ;; Generic: functions, NIL and user methods.
  (ok (= 3 (initialize-object (lambda (m) (hash-table-count m))
                              (decode (format nil "a: 1~%b: 2~%c: 3~%")))))
  (ok (hash-table-p (initialize-object nil (decode "a: 1"))))
  (ok (typep (initialize-object (find-class '%yaml-person) (decode "name: Ada"))
             '%yaml-person)))

(deftest yaml-alias-is-eq
  "Compose shares the object. Cycles are allowed."
  (let ((v (decode (format nil "a: &x [1, 2]~%b: *x~%"))))
    (ok (eq (gethash "a" v) (gethash "b" v))))
  (let ((cyc (decode (format nil "&s~%- 1~%- *s~%"))))
    (ok (vectorp cyc))
    (ok (= 1 (aref cyc 0)))
    (ok (eq cyc (aref cyc 1))))
  (let ((m (decode (format nil "&m~%self: *m~%n: 1~%"))))
    (ok (eq m (gethash "self" m)))
    (ok (= 1 (gethash "n" m)))))

(deftest yaml-encode-cycle-uses-visited-ids
  (let ((m (make-hash-table :test #'equal)))
    (setf (gethash "self" m) m
          (gethash "n" m) 1)
    (ok (graph-cyclic-p m))
    (let ((text (encode m :style :block)))
      (ok (search "&id" text))
      (ok (search "*id" text))
      (let ((round (decode text)))
        (ok (eq round (gethash "self" round)))
        (ok (= 1 (gethash "n" round)))))
    (ok (signals (encode m :style :json) 'yaml-encode-error)))
  (let ((v (make-array 2 :adjustable t :fill-pointer 2)))
    (setf (aref v 0) 1
          (aref v 1) v)
    (let ((text (encode v :style :block)))
      (ok (search "&id" text))
      (ok (search "*id" text))
      (let ((round (decode text)))
        (ok (eq round (aref round 1)))))))

(deftest yaml-events-smoke
  (let* ((text (format nil "a: &x 1~%b: *x~%"))
         (ev (parse-events text))
         (kinds '(:stream-start :document-start :mapping-start
                  :scalar :scalar :scalar :alias
                  :mapping-end :document-end :stream-end))
         (boxed (box-events ev)))
    (ok (yaml-events-p ev))
    (ok (= (length kinds) (yaml-events-count ev)))
    (ok (equal kinds
               (loop for i from 0 below (yaml-events-count ev)
                     collect (event-kind ev i))))
    (ok (string= "x" (event-anchor ev 4)))
    (ok (string= "x" (event-value ev 6)))
    (ok (search "=ALI *x" (format-events ev)))
    (ok (search "=ALI *x" (format-events boxed)))
    (ok (equal kinds (map 'list #'yaml-event-kind boxed)))
    (let ((g1 (compose-events ev))
          (g2 (compose-events boxed)))
      (ok (%lisp= g1 g2))
      (ok (eq (gethash "a" g1) (gethash "b" g1))))))

(deftest yaml-json-fast-path-and-fallback
  "Strict JSON hits the fast path. YAML-only / leftover → full parser."
  (ok (= 1 (gethash "a" (decode "{\"a\":1}"))))
  (ok (= 1 (gethash "a" (decode "{a: 1}"))))
  (ok (eq :null (gethash "a:1" (decode "{a:1}"))))
  (ok (= 1 (gethash "a" (decode (format nil "{\"a\":1} # c")))))
  (ok (eq nil (decode "false")))
  (ok (eq :null (decode "null")))
  (ok (eq :null (decode "")))
  (ok (equalp #() (decode-all "")))
  (ok (equalp #(1) (decode-all "1")))
  (ok (equalp #(1 2) (decode-all (format nil "1~%---~%2~%")))))

(deftest yaml-extends-json
  "YAML is a CLOS extension of JSON, not a sibling and not the parent."
  (ok (subtypep 'yaml-backend 'json:json-backend))
  (ok (subtypep 'yaml-error 'json:json-error))
  (ok (subtypep 'yaml-parse-error 'json:json-parse-error))
  (ok (subtypep 'yaml-encode-error 'json:json-encode-error))
  (ok (signals (decode "[") 'json:json-parse-error)))

;;; yaml-protocol#10: plain scalars that must be quoted, and floats.

(defparameter *tricky-strings*
  (list
   ;; [126] ns-plain-first indicators
   "-" "- a" "-	a" "?" "? a" ":" ": a" "%x" "@x" "`x"
   "&a" "*a" "!a" "|" ">" "'a" "\"a" "#a" "[a" "]" "{a" "}" ","
   ;; indicators inside
   "a: b" "a #b" "a:b" "a#b" "a,b" "a[b]"
   ;; plain is fine here
   "-x" "?x" "a-b" "a b" "x" "y" "n" "Ada"
   ;; document markers
   "---" "--- a" "..." "... a"
   ;; spaces, empty, controls, line breaks
   "" " " " a" "a " "	a" "a	" "a
b" "a
" (string (code-char 7)) (string (code-char 0)) (format nil "a~Cb" (code-char #x85))
   (format nil "a~Cb" (code-char #x2028)) (string (code-char #xfeff))
   "\\" "a\\b" "\"" "'" "é" "日本"
   ;; Core schema null / bool / int / float
   "~" "null" "Null" "NULL" "true" "True" "FALSE" "false"
   "0" "-1" "+1" "0x1F" "0o17" "1.5" ".5" "-.5" "1e3" "1E3" "1.0e+20"
   ".inf" "-.inf" "+.inf" ".Inf" ".NaN" ".nan"
   ;; YAML 1.1 (PyYAML) extras
   "yes" "No" "on" "OFF" "=" "<<" "1_000" "0b101" "017" "1:20"
   ;; look numeric to nobody
   "1st" "e3" "." "-." "1.2.3" "0x" "inf" "nan")
  "Strings that must come back as themselves from DECODE (ENCODE s).")

(defparameter *tricky-doubles*
  (list 0d0 -0d0 1d0 -1.5d0 0.1d0 (/ 1d0 3) 1d20 1d-7 123456789.125d0
        most-positive-double-float least-positive-double-float
        least-positive-normalized-double-float most-negative-double-float
        float-features:double-float-positive-infinity
        float-features:double-float-negative-infinity))

(defparameter *tricky-singles*
  (list 0f0 1.5f0 0.1f0 -2.25f0 1f20 1f-7 (/ 1f0 3)
        most-positive-single-float least-positive-single-float))

(defun %roundtrip-places (x)
  "X as a mapping value, as a mapping key (strings only) and as a
sequence item, encoded :block and decoded back."
  (let ((as-value (make-hash-table :test #'equal))
        (as-key (make-hash-table :test #'equal)))
    (setf (gethash "k" as-value) x)
    (when (stringp x)
      (setf (gethash x as-key) 1))
    (list :value (gethash "k" (decode (encode as-value)))
          :key (when (stringp x)
                 (loop for k being the hash-keys of (decode (encode as-key))
                       collect k))
          :item (aref (decode (encode (vector x))) 0)
          :root (decode (encode x)))))

(deftest encode-tricky-strings-round-trip
  "decode (encode s) = s for strings that need quoting (#10)."
  (dolist (s *tricky-strings*)
    (destructuring-bind (&key value key item root) (%roundtrip-places s)
      (ok (and (equal s value) (equal (list s) key) (equal s item)
               (equal s root))
          (format nil "~S: ~S => value ~S key ~S item ~S root ~S~%~A"
                  s (encode (vector s)) value key item root
                  (encode (vector s)))))))

(deftest encode-plain-when-safe
  "Plain strings stay plain: no quotes where YAML needs none."
  (ok (string= (format nil "- -x~%- a b~%- x~%- y~%- Ada~%")
               (encode (vector "-x" "a b" "x" "y" "Ada"))))
  (ok (string= (format nil "- \"-\"~%- \"- a\"~%- \"?\"~%- \"%x\"~%- \"@x\"~%- \"`x\"~%")
               (encode (vector "-" "- a" "?" "%x" "@x" "`x")))))

(deftest encode-doubles-round-trip-exactly
  "A DOUBLE-FLOAT decodes back EQL (bit-exact, -0.0 and infinities too)."
  (dolist (x *tricky-doubles*)
    (destructuring-bind (&key value item root &allow-other-keys)
        (%roundtrip-places x)
      (ok (and (eql x value) (eql x item) (eql x root))
          (format nil "~S => ~S: ~S ~S ~S" x (encode x) value item root))))
  (ok (string= (format nil "- 0.1~%- 1.0e+20~%- 1.0e-7~%- -0.0~%- .inf~%- -.inf~%")
               (encode (vector 0.1d0 1d20 1d-7 -0d0
                               float-features:double-float-positive-infinity
                               float-features:double-float-negative-infinity)))))

(deftest encode-singles-without-exponent-marker
  "A SINGLE-FLOAT prints its own shortest digits (1.5, not 1.5f0).  It
decodes as the DOUBLE-FLOAT of those digits, which coerces back to the
same single."
  (ok (string= (format nil "k: 1.5~%")
               (let ((h (make-hash-table :test #'equal)))
                 (setf (gethash "k" h) 1.5f0)
                 (encode h))))
  (dolist (x *tricky-singles*)
    (let ((d (decode (encode x))))
      (ok (and (typep d 'double-float) (eql x (coerce d 'single-float)))
          (format nil "~S => ~S => ~S" x (encode x) d)))))

(deftest decode-special-floats-and-merge-key
  ".inf / .nan decode to IEEE values; only a plain << merges."
  (ok (eql float-features:double-float-positive-infinity (decode ".inf")))
  (ok (eql float-features:double-float-negative-infinity (decode "-.Inf")))
  (let ((nan (decode ".nan")))
    (ok (and (floatp nan) (float-features:float-nan-p nan)))
    (ok (string= (format nil ".nan~%") (encode nan))))
  (ok (equalp '(("<<" . 1))
              (let ((h (decode (format nil "\"<<\": 1~%"))))
                (loop for k being the hash-keys of h using (hash-value v)
                      collect (cons k v)))))
  (let ((h (decode (format nil "base: &b {x: 1}~%m:~%  <<: *b~%  y: 2~%"))))
    (ok (= 1 (gethash "x" (gethash "m" h))))
    (ok (null (nth-value 1 (gethash "<<" (gethash "m" h)))))))

(deftest encode-json-style-floats
  ":json style writes floats as json-protocol does (1.0e20, no `+'); no NaN /
infinity, whatever *JSON-BACKEND* is."
  (dolist (backend (list nil (json-backend-jzon:make-jzon-backend)))
    (let ((json:*json-backend* backend))
      (ok (string= "[1.5,0.1,1.0e20]" (encode (vector 1.5f0 0.1d0 1d20) :style :json)))
      (ok (signals (encode (vector float-features:double-float-positive-infinity) :style :json)
                   'yaml-encode-error)))))

;;; PyYAML cross-check.  tests/fixtures/pyyaml-crosscheck.yaml is this
;;; encoder's output for *PYYAML-VALUES*, checked with PyYAML 6.0.4:
;;; yaml.safe_load(fixture) == the same values, -0.0 sign included.
;;; *TRICKY-STRINGS* were checked the same way, as items and as keys.
;;; Re-check with PyYAML whenever the fixture has to change.

(defparameter *pyyaml-values*
  ;; Not least-positive-double-float: SBCL prints that denormal as 5.0e-324
  ;; on arm64 and 4.9406564584124654e-324 on x86-64. Both read back to it
  ;; (the double round-trip test covers it), but the bytes differ.
  (list "-" "- a" "?" "? a" "%x" "@x" "`x" "-x" "?x" ":" "---" "..."
        "yes" "No" "on" "OFF" "=" "1_000" "0b101" "017" "1:20" ".5" "1e3"
        "1.0e+20" "~" "null" "true" "0x1F" "0o17" ".inf" ".nan"
        " a" "a " "a: b" "a #b" "x" "y" "a b" "é"
        0.1d0 -1.5d0 1d20 1d-7 -0d0 123456789.125d0
        most-positive-double-float
        float-features:double-float-positive-infinity 1.5f0))

(defun %pyyaml-fixture ()
  (let ((text (uiop:read-file-string
               (asdf:system-relative-pathname
                "yaml-protocol" "tests/fixtures/pyyaml-crosscheck.yaml"))))
    ;; Drop the leading comment lines.
    (subseq text (search (format nil "~%-") text :from-end nil))))

(deftest encode-matches-pyyaml-fixture
  "Output is byte-for-byte the PyYAML-checked fixture (#10, #11)."
  (let ((fixture (string-left-trim '(#\Newline) (%pyyaml-fixture)))
        (out (encode (coerce *pyyaml-values* 'vector))))
    (ok (string= fixture out) out)
    (ok (every (lambda (a b)
                 (if (floatp a) (= a b) (equal a b)))
               *pyyaml-values* (decode fixture)))))

;;; yaml-protocol#11: a block document ends with exactly one newline.

(deftest block-encode-final-newline
  (flet ((one-final-newline-p (text)
           (and (plusp (length text))
                (char= #\Newline (char text (1- (length text))))
                (or (= 1 (length text))
                    (char/= #\Newline (char text (- (length text) 2)))))))
    (dolist (v (list (decode "{name: Ada, langs: [lisp, ml]}")
                     (vector 1 (vector 2 3)) 1 "a" "" :null
                     (make-hash-table) #()))
      (let ((text (encode v)))
        (ok (one-final-newline-p text) (format nil "~S" text))))
    (ok (string= (format nil "langs:~%  - lisp~%  - ml~%name: Ada~%")
                 (encode (decode "{name: Ada, langs: [lisp, ml]}"))))
    (ok (string= (format nil "1~%") (encode 1)))
    (ok (string= (format nil "a: 1~%")
                 (with-output-to-string (s)
                   (encode (decode "{a: 1}") :stream s))))
    (let ((json:*json-backend* nil))
      (ok (string= "{\"a\":1}" (encode (decode "{a: 1}") :style :json))))))

(deftest serdes-stream-one-newline-per-document
  (ok (string= (format nil "1~%---~%a: 2~%")
               (with-output-to-string (o)
                 (let ((out (serdes-protocol:make-output-stream o :format :yaml)))
                   (serdes-protocol:stream-encode-value out 1)
                   (serdes-protocol:stream-encode-value out (decode "{a: 2}")))))))

(deftest shared-alist-encodes-as-mapping
  "yaml-protocol#9: a shared (EQ) alist is a mapping with an anchor, the
   same shape as an unshared one; a later reference is an alias."
  (let* ((al (list (cons "x" 1) (cons "y" 2)))
         (h (make-hash-table :test #'equal)))
    (setf (gethash "a" h) al (gethash "b" h) al)
    (let ((text (encode h)))
      (ok (string= (format nil "a: &id1~%  x: 1~%  y: 2~%b: *id1")
                   (string-right-trim '(#\Newline) text))
          text)
      (let ((round (decode text)))
        (ok (hash-table-p (gethash "a" round)))
        (ok (eq (gethash "a" round) (gethash "b" round)))
        (ok (eql 2 (gethash "y" (gethash "b" round)))))))
  ;; In a sequence, and an alist that refers to itself through a value.
  (let* ((al (list (cons :k "v")))
         (text (encode (vector al al))))
    (ok (string= (format nil "- &id1~%  k: v~%- *id1")
                 (string-right-trim '(#\Newline) text))
        text))
  (let* ((al (list (cons "name" "n") (cons "self" nil))))
    (setf (cdr (second al)) al)
    (let* ((text (encode al))
           (round (decode text)))
      (ok (hash-table-p round) text)
      (ok (eq round (gethash "self" round)) text))))

(deftest yaml-tag-percent-escapes-are-utf-8
  "Tag %XX escapes decode as UTF-8 (yaml-protocol#6)."
  (let ((ev (parse-events (format nil "--- !e%C3%A9 x~%"))))
    (ok (find "!eé" (loop for i from 0 below (yaml-events-count ev)
                          collect (event-tag ev i))
              :test #'equal)))
  (let ((ev (parse-events (format nil "%TAG !e! tag:example.com,2000:~%--- !e!caf%C3%A9 x~%"))))
    (ok (find "tag:example.com,2000:café"
              (loop for i from 0 below (yaml-events-count ev)
                    collect (event-tag ev i))
              :test #'equal)))
  (ok (signals (parse-events (format nil "--- !e%C3 x~%")) 'yaml-parse-error)))

(defun %deep (n open &optional (close "") (leaf ""))
  (with-output-to-string (o)
    (dotimes (i n) (write-string open o))
    (write-string leaf o)
    (dotimes (i n) (write-string close o))))

(deftest concurrent-decode-is-thread-safe
  "Threads decoding at once each get their own parser state (yaml-protocol#25)."
  (let* ((docs (loop for k below 8
                     collect (with-output-to-string (o)
                               (dotimes (i 40)
                                 (format o "k~D_~D: [~D, ~D, {a: v~D}]~%" k i i k i)))))
         (expected (mapcar #'decode docs))
         (threads (loop for doc in docs
                        for want in expected
                        collect (let ((doc doc) (want want))
                                  (concurrency-protocol:make-thread
                                   (lambda ()
                                     (let ((bad 0))
                                       (dotimes (n 300 bad)
                                         (handler-case
                                             (unless (%lisp= (decode doc) want)
                                               (incf bad))
                                           (error () (incf bad)))))))))))
    (ok (equal (make-list 8 :initial-element 0)
               (mapcar #'concurrency-protocol:join-thread threads)))))

(deftest plain-floats-skip-the-lisp-reader
  "Float-like plain scalars never intern symbols and ignore *READ-BASE*
   (yaml-protocol#26)."
  (let ((pkg (make-package (symbol-name (gensym "YAML-INTERN-PROBE")) :use '())))
    (unwind-protect
         (let ((*package* pkg))
           (let ((ht (decode (format nil "v: 1.2.3~%ip: 10.0.0.1~%e: 1.5e~%s: 1e5.5"))))
             (ok (equal "1.2.3" (gethash "v" ht)))
             (ok (equal "10.0.0.1" (gethash "ip" ht)))
             (ok (equal "1.5e" (gethash "e" ht)))
             (ok (equal "1e5.5" (gethash "s" ht))))
           (ok (equal "1.2.3" (decode "\"1.2.3\"")))
           (ok (null (find-symbol "1.2.3" pkg)))
           (ok (null (find-symbol "10.0.0.1" pkg)))
           (ok (null (find-symbol "1.5E" pkg)))
           (ok (null (find-symbol "1E5.5" pkg)))
           (let ((digit (string (code-char #x0663)))) ; ARABIC-INDIC DIGIT THREE
             (decode (format nil "[1.~A]" digit))
             (decode (format nil "x: 1.~A" digit))
             (ok (null (find-symbol (format nil "1.~A" digit) pkg)))))
      (delete-package pkg)))
  (let ((*read-base* 16))
    (ok (eql 100000d0 (gethash "x" (decode "x: 1e5"))))
    (ok (equalp #(100000d0 1.5d0) (decode "[1e5, 1.5]")))
    (ok (eql 0.5d0 (decode ".5")))
    (ok (eql 1d0 (decode "1.")))
    (ok (eql -1.5d-3 (decode "-1.5e-3")))
    (ok (eql 1d3 (decode "+1.E3"))))
  (ok (stringp (decode "1e999999999999"))))

(deftest loading-does-not-select-yaml-for-serdes
  "Loading registers :yaml but keeps the default serdes format (yaml-protocol#27)."
  (ok (eq :json serdes-protocol:*serdes-format*))
  (ok (not (typep serdes-protocol:*serdes-backend* 'yaml-serdes-backend)))
  (ok (typep (serdes-protocol:find-backend :yaml) 'yaml-serdes-backend))
  (let ((serdes-protocol:*serdes-format* serdes-protocol:*serdes-format*)
        (serdes-protocol:*serdes-backend* serdes-protocol:*serdes-backend*))
    (use-yaml-serdes-backend)
    (ok (eq :yaml serdes-protocol:*serdes-format*))))

(deftest flow-pair-lookahead
  (testing "Only implicit flow keys are limited to 1024 characters on one line"
    (let* ((key (make-string 1024 :initial-element #\a))
           (long (concatenate 'string key "b")))
      (ok (= 1 (gethash key (aref (decode (format nil "[~A: 1]" key)) 0))))
      (ok (signals (decode (format nil "[~A: 1]" long)) 'yaml-parse-error))
      (ok (= 1 (gethash long (aref (decode (format nil "[? ~A : 1]" long)) 0))))
      (ok (string= long (aref (decode (format nil "[~A]" long)) 0)))
      (ok (signals (decode (format nil "[first~% second: 1]")) 'yaml-parse-error))))
  (testing "Quoted punctuation is data, and adjacent values follow JSON-style keys"
    (ok (equalp (decode "[\"a\\\",]: b\":1, 'c'',}: d':2, a:b]" :ordered t)
                #((("a\",]: b" . 1)) (("c',}: d" . 2)) "a:b")))))

(deftest nesting-limit
  "Deep input signals YAML-PARSE-LIMIT-ERROR, not stack exhaustion
   (yaml-protocol#28)."
  (ok (= 1000 *yaml-max-depth*))
  (flet ((limited (text)
           (handler-case (progn (decode text) :no-error)
             (yaml-parse-limit-error (e)
               (and (typep e 'yaml-parse-error)
                    (typep e 'json:json-parse-limit-error)
                    (eq :max-depth (json:json-limit-error-limit e))
                    (eql *yaml-max-depth* (json:json-limit-error-value e))))
             (error (e) (type-of e))
             (storage-condition (e) (type-of e)))))
    (ok (eq t (limited (make-string 200000 :initial-element #\[))))
    (ok (eq t (limited (%deep 100000 "- " "" "a"))))
    (ok (eq t (limited (%deep 100000 "{a: " "}" "1"))))
    (ok (eq t (limited (%deep 50000 "? " "" "a"))))
    (ok (eq t (limited (%deep 1001 "[" "]"))))
    (ok (eq t (limited (%deep 1001 "{\"a\":" "}" "1"))))
    (ok (= 1000 (loop for v = (decode (%deep 1000 "[" "]")) then (aref v 0)
                      for n from 1
                      when (zerop (length v)) return n)))
    (let ((*yaml-max-depth* 3))
      (ok (eq t (limited "a: [{b: [1]}]")))
      (ok (eq t (limited "[[[[1]]]]")))
      (ok (eq :no-error (limited "a: [{b: 1}]")))
      (ok (eq :no-error (limited "[[[1]]]"))))
    (let ((events (let ((*yaml-max-depth* nil)) (parse-events (%deep 50 "[" "]")))))
      (ok (vectorp (compose-events events)))
      (let ((*yaml-max-depth* 10))
        (ok (signals (compose-events events) 'yaml-parse-limit-error))))))

;;; yaml-protocol#44: parse errors carry offset, line and column.
(defun %parse-error-of (text)
  (handler-case (progn (decode text) nil)
    (yaml-parse-error (e) e)))

(deftest parse-error-position
  (let ((e (%parse-error-of (format nil "a: 1~%b: [1, 2~%c: 3~%"))))
    (ok (typep e 'yaml-parse-error))
    (ok (eql 14 (yaml-parse-error-position e)))
    (ok (eql 3 (yaml-parse-error-line e)))
    (ok (eql 0 (yaml-parse-error-column e)))
    (ok (equal "expected , or ] in flow sequence" (yaml-error-message e)))
    (ok (search "line 3, column 0" (princ-to-string e))))
  ;; CRLF counts once per break (lone CR: yaml-protocol#58).
  (dolist (nl (list (format nil "~C~C" #\Return #\Newline)
                    (string #\Newline)))
    (let ((e (%parse-error-of (format nil "a: 1~Ab: [1, 2~Ac: 3~A" nl nl nl))))
      (ok (eql 3 (yaml-parse-error-line e)) (format nil "~S" nl))
      (ok (eql 0 (yaml-parse-error-column e)))))
  (let ((e (%parse-error-of (format nil "a: 1~%b:   *x~%"))))
    (ok (typep e 'yaml-parse-error))
    (ok (eql 2 (yaml-parse-error-line e)))
    (ok (integerp (yaml-parse-error-column e))))
  (let ((e (handler-case (progn (parse-events "[1, 2") nil)
             (yaml-parse-error (e) e))))
    (ok (eql 1 (yaml-parse-error-line e)))
    (ok (eql 5 (yaml-parse-error-column e)))))

;;; yaml-protocol#41: compose-events checks depth and malformed streams.
(deftest compose-events-depth-and-malformed
  (let ((events (let ((*yaml-max-depth* nil)) (parse-events (%deep 50 "[" "]")))))
    (ok (signals (let ((*yaml-max-depth* 10)) (compose-events events))
                 'yaml-parse-limit-error))
    (ok (vectorp (compose-events events))))
  (let ((boxed (box-events (parse-events "[1, {a: 2}]"))))
    ;; Drop -SEQ -DOC -STR: unclosed collection.
    (ok (signals (compose-events (subseq boxed 0 (- (length boxed) 3)))
                 'yaml-parse-error))
    ;; Drop -DOC -STR: missing document end.
    (ok (signals (compose-events (subseq boxed 0 (- (length boxed) 2)))
                 'yaml-parse-error))
    ;; No +STR.
    (ok (signals (compose-events (subseq boxed 1)) 'yaml-parse-error))
    ;; An end with nothing open.
    (ok (signals (compose-events (concatenate 'vector (subseq boxed 0 2)
                                              (vector (elt boxed (- (length boxed) 3)))))
                 'yaml-parse-error))))

;;; yaml-protocol#42: one list walker and one child walk for every pass.
(deftest node-walkers-agree
  ;; A dotted tail is the last item in both styles.
  (ok (equalp #(1 2 3) (decode (encode '(1 2 . 3)))))
  (let ((json:*json-backend* nil))
    (ok (equalp #(1 2 3) (decode (encode '(1 2 . 3) :style :json))))
    (ok (equal "[1,2,3]" (encode '(1 2 . 3) :style :json))))
  ;; A cycle through a hash-table key.
  (let* ((h (make-hash-table :test #'equal))
         (k (vector 1 h)))
    (setf (gethash k h) 1)
    (ok (graph-cyclic-p h))
    (ok (signals (encode h :style :json) 'yaml-encode-error)))
  ;; A circular list is a cycle.
  (let ((l (list 1 2)))
    (setf (cddr l) l)
    (ok (graph-cyclic-p l)))
  (ok (not (graph-cyclic-p (list 1 (vector 2) (list 3 4)))))
  ;; Shared nodes stay shared through the raw copy and ordered mode.
  (multiple-value-bind (typed raw)
      (decode (format nil "a: &x !t [1]~%b: *x~%c: &y {k: 1}~%d: *y~%"))
    (declare (ignore typed))
    (ok (eq (gethash "a" raw) (gethash "b" raw)))
    (ok (eq (gethash "c" raw) (gethash "d" raw))))
  (let ((v (decode (format nil "a: &y {k: 1}~%b: *y~%") :ordered t)))
    (ok (eq (cdr (assoc "a" v :test #'equal)) (cdr (assoc "b" v :test #'equal))))))

;;; yaml-protocol#56: one escape table for reading and writing.
(deftest double-quoted-escape-table
  (loop for (letter . code) in yaml-protocol::+double-quoted-escapes+
        for text = (format nil "\"a\\~Cb\"" letter)
        do (ok (equal (format nil "a~Cb" (code-char code)) (decode text))
               (format nil "\\~C" letter)))
  (loop for (nil . code) in yaml-protocol::+double-quoted-escapes+
        for s = (format nil "x~Cy" (code-char code))
        do (ok (equal s (decode (encode s))) (format nil "round trip ~D" code))
           (let ((json:*json-backend* nil))
             (ok (equal s (decode (encode s :style :json)))
                 (format nil "json round trip ~D" code))))
  (ok (signals (decode "\"\\q\"") 'yaml-parse-error))
  (ok (equal (string (code-char #x263A)) (decode "\"\\u263A\"")))
  (ok (equal (string (code-char #x1F600)) (decode "\"\\U0001F600\"")))
  (ok (equal "A" (decode "\"\\x41\""))))

;;; yaml-protocol#55: a missing backend is a recoverable set-up error.
(deftest missing-backend-restarts
  (let ((*yaml-backend* nil))
    (ok (signals (decode "a") 'yaml-backend-missing))
    (ok (signals (encode 1) 'yaml-backend-missing))
    (ok (equal "a" (handler-bind ((yaml-backend-missing
                                    (lambda (c) (declare (ignore c))
                                      (use-value (make-instance 'yaml-protocol::native-yaml-backend)))))
                     (decode "a"))))
    (ok (null *yaml-backend*))
    (ok (equal "b" (handler-bind ((yaml-backend-missing
                                    (lambda (c) (declare (ignore c)) (invoke-restart 'store-value))))
                     (decode "b"))))
    (ok (typep *yaml-backend* 'yaml-protocol::native-yaml-backend))))

(deftest serdes-empty-stream-eof-twice
  (with-input-from-string (s "")
    (let ((in (serdes-protocol:make-input-stream s :format :yaml)))
      (ok (eq :eof (serdes-protocol:stream-decode-value in)))
      (ok (eq :eof (serdes-protocol:stream-decode-value in)))))
  (with-input-from-string (s (format nil "a: 1~%---~%b~%"))
    (let ((in (serdes-protocol:make-input-stream s :format :yaml)))
      (ok (hash-table-p (serdes-protocol:stream-decode-value in)))
      (ok (equal "b" (serdes-protocol:stream-decode-value in)))
      (ok (eq :eof (serdes-protocol:stream-decode-value in))))))

;;; yaml-protocol#57: UTF-8, UTF-16 and UTF-32 octets, with or without BOM.
(defun %utf-octets (string encoding bom)
  (let ((codes (map 'list #'char-code string))
        (out '()))
    (when bom (push #xfeff codes))
    (dolist (c codes)
      (ecase encoding
        (:utf-8 (setf out (revappend (coerce (encoding-protocol:encode (string (code-char c))) 'list) out)))
        (:utf-16le (push (ldb (byte 8 0) c) out) (push (ldb (byte 8 8) c) out))
        (:utf-16be (push (ldb (byte 8 8) c) out) (push (ldb (byte 8 0) c) out))
        (:utf-32le (dotimes (i 4) (push (ldb (byte 8 (* 8 i)) c) out)))
        (:utf-32be (loop for i from 3 downto 0 do (push (ldb (byte 8 (* 8 i)) c) out)))))
    (coerce (nreverse out) '(vector (unsigned-byte 8)))))

(deftest octets-in-every-utf
  (let ((text (format nil "a: 1~%b: [x, é]~%")))
    (dolist (enc '(:utf-8 :utf-16le :utf-16be :utf-32le :utf-32be))
      (dolist (bom '(nil t))
        (ok (%lisp= (decode text) (decode (%utf-octets text enc bom)))
            (format nil "~A~:[~; with BOM~]" enc bom)))))
  (ok (= 1 (gethash "a" (decode (vector 97 58 32 49)))) "a simple-vector of octets")
  (ok (= 2 (gethash "b" (decode (format nil "~Ca: 1~%b: 2~%" (code-char #xfeff)))))
      "a BOM does not shift the first line's indentation")
  (ok (signals (decode 42) 'yaml-parse-error))
  (ok (signals (decode (vector 97 300)) 'yaml-parse-error))
  (ok (signals (decode (coerce #(#xff #xfe 97) '(vector (unsigned-byte 8)))) 'yaml-parse-error)
      "odd UTF-16")
  (let ((v (decode "k: [1, \"ü\"]")))
    (ok (%lisp= v (decode (encode-to-octets v))))))

;;; yaml-protocol#51: json-protocol's mapping, not private copies.
(deftest json-protocol-mapping-shared
  (let ((json:*json-backend* nil))
    (ok (signals (encode #\a) 'yaml-unsupported-value-error))
    (ok (signals (encode #\a) 'json:json-unsupported-value-error))
    (ok (equal #\a (handler-case (encode #\a)
                     (yaml-unsupported-value-error (e) (json:json-error-datum e)))))
    (flet ((with-a (style)
             (handler-bind ((yaml-unsupported-value-error
                              (lambda (e) (declare (ignore e)) (use-value "a"))))
               (encode (vector 1 #\a) :style style))))
      (ok (equal (format nil "- 1~%- a~%") (with-a :block)))
      (ok (equal "[1,\"a\"]" (with-a :json))))
    ;; Symbol keys: the same text in :block and :json (json-member-name).
    (let ((h (make-hash-table)))
      (setf (gethash :foo-bar h) 1 (gethash 2 h) 2)
      (ok (equal (format nil "\"2\": 2~%foo-bar: 1~%") (encode h)))
      (ok (equal "{\"2\":2,\"foo-bar\":1}" (encode h :style :json))))
    (ok (equal (format nil "foo-bar: 1~%") (encode '((:foo-bar . 1)))))
    (ok (equal "{\"foo-bar\":1}" (encode '((:foo-bar . 1)) :style :json)))
    ;; An alist with an integer key is a list (json-kind :array) in both.
    (ok (%lisp= (decode (encode '((1 . "a")))) (decode (encode '((1 . "a")) :style :json))))
    ;; Keys sort by code point.
    (let ((h (make-hash-table :test #'equal)))
      (setf (gethash (string (code-char #x1F600)) h) 1
            (gethash (string (code-char #xFF5E)) h) 2)
      (ok (equal (list (string (code-char #xFF5E)) (string (code-char #x1F600)))
                 (mapcar #'car (yaml-protocol::%map-entries h #'yaml-protocol::%key-text)))))
    (ok (equal (format nil "- .nan~%- .inf~%- -.inf~%")
               (float-features:with-float-traps-masked t
                 (encode (vector float-features:double-float-nan
                                 float-features:double-float-positive-infinity
                                 float-features:double-float-negative-infinity)))))))

;;; yaml-protocol#52: repeated keys follow json-protocol's policy.
(deftest duplicate-keys-policy
  (let ((block (format nil "a: 1~%b: 2~%a: 3~%"))
        (flow "{a: 1, b: 2, a: 3}")
        (json "{\"a\":1,\"b\":2,\"a\":3}"))
    (dolist (text (list block flow json))
      (ok (= 3 (gethash "a" (decode text))) "default: last wins")
      (ok (= 3 (gethash "a" (decode text :duplicate-keys :last))))
      (ok (= 1 (gethash "a" (decode text :duplicate-keys :first))))
      (ok (equal '(("a" . 1) ("b" . 2)) (decode text :duplicate-keys :first :ordered t)))
      (ok (equal '(("a" . 3) ("b" . 2)) (decode text :duplicate-keys :last :ordered t)))
      (ok (signals (decode text :duplicate-keys :error) 'yaml-duplicate-key-error))
      (ok (signals (decode text :duplicate-keys :error) 'json:json-duplicate-name-error))
      (ok (signals (decode text :duplicate-keys :error) 'yaml-parse-error))
      (ok (= 1 (gethash "a" (handler-bind ((yaml-duplicate-key-error #'continue))
                              (decode text :duplicate-keys :error)))))
      (ok (= 9 (gethash "a" (handler-bind ((yaml-duplicate-key-error
                                             (lambda (e) (declare (ignore e)) (use-value 9))))
                              (decode text :duplicate-keys :error)))))
      (let ((json:*json-duplicate-keys* :first))
        (ok (= 1 (gethash "a" (decode text))) "the variable is the default")))
    (ok (signals (decode "{1: a, \"1\": b}" :duplicate-keys :error) 'yaml-duplicate-key-error)
        "1 and \"1\" are one key")
    (ok (signals (compose-events (parse-events block) :duplicate-keys :error)
                 'yaml-duplicate-key-error))
    (ok (= 1 (gethash "a" (gethash "c" (decode (format nil "b: &m {a: 0}~%c:~%  <<: *m~%  a: 1~%")
                                               :duplicate-keys :error))))
        "a key repeated through << does not signal")))

;;; yaml-protocol#34: the JSON fast path and :json style are json-protocol's.
(deftest json-fast-path-is-json-protocol
  (dolist (backend (list nil (json-backend-jzon:make-jzon-backend)))
    (let ((json:*json-backend* backend))
      ;; An integer -0 is YAML's 0; a float -0.0 stays negative zero.
      (ok (equalp #(0 1) (decode "[-0, 1]")))
      (ok (eql 0 (decode "-0")))
      (let ((v (decode "[-0.0, \"item-0 \"]")))
        (ok (eql -0.0d0 (aref v 0)))
        (ok (equal "item-0 " (aref v 1))))
      ;; A BOM before a JSON text.
      (ok (equalp #(1) (decode (format nil "~C[1]" (code-char #xfeff)))))
      ;; A \u surrogate pair is one character.
      (ok (equal (string (code-char #x1F600)) (aref (decode "[\"\\ud83d\\ude00\"]") 0)))
      ;; :ordered keeps a JSON object's key order.
      (ok (equal '("b" "a") (mapcar #'car (decode "{\"b\": 1, \"a\": 2}" :ordered t))))
      ;; Too deep for the fast path: the YAML limit error.
      (ok (signals (let ((*yaml-max-depth* 2)) (decode "[[[1]]]"))
                   'yaml-parse-limit-error))
      ;; :json output does not depend on the backend.
      (ok (equal "{\"a\":[1,2.5,\"é\",null,true,false]}"
                 (encode '(("a" . (1 2.5d0 "é" :null t nil))) :style :json))))))

(deftest duplicate-key-error-position
  "The error names the repeated key's line and column (yaml-protocol#61)."
  (flet ((mark (text)
           (handler-case (progn (decode text :duplicate-keys :error) nil)
             (yaml-duplicate-key-error (e)
               (list (yaml-parse-error-line e) (yaml-parse-error-column e))))))
    (ok (equal '(3 0) (mark (format nil "host: a~%port: 80~%host: b.example~%"))) "block")
    (ok (equal '(3 2) (mark (format nil "top:~%  host: a~%  host: b~%"))) "nested block")
    (ok (equal '(3 2) (mark (format nil "- x~%- a: 1~%  &k a: 2~%"))) "key with properties")
    (ok (equal '(1 13) (mark "{a: 1, b: 2, a: 3}")) "flow")
    (ok (equal '(1 8) (mark "[{a: 1, a: 2}]")) "flow in flow")
    (ok (equal '(2 1) (mark (format nil "{\"a\": 1,~% \"a\": 2}"))) "JSON")))

(deftest bad-source-message
  "A source of the wrong type is printed, not its type (yaml-protocol#61)."
  (let ((text (handler-case (progn (decode 42) nil)
                (yaml-parse-error (e) (princ-to-string e)))))
    (ok (search "42 is not a string, octet vector or character stream" text))
    (ok (not (search "INTEGER" text)))))

;;; yaml-protocol#58: a lone CR ends a line, as LF and CRLF do.
(deftest lone-cr-line-breaks
  (flet ((cr (fmt &rest args)
           (substitute #\Return #\Newline (apply #'format nil fmt args))))
    (let ((h (decode (cr "a: 1~%b: 2~%"))))
      (ok (= 1 (gethash "a" h)))
      (ok (= 2 (gethash "b" h))))
    (ok (equalp #("x" "y") (decode (cr "- x~%- y"))))
    (let ((h (decode (cr "a: |~%  l1~%  l2~%b: \"q~%  r\"~%"))))
      (ok (equal (format nil "l1~%l2~%") (gethash "a" h)))
      (ok (equal "q r" (gethash "b" h))))
    (ok (eql 3 (yaml-parse-error-line (%parse-error-of (cr "a: 1~%b: [~%"))))
        "error lines count lone CRs")))
