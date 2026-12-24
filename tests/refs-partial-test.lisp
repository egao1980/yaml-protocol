;;;; Contract: reference events (#63) and partial YAML documents (#64), on
;;;; serdes-protocol#47 / #48 and json-protocol#93.
;;;; See docs/refs-partial.md. Failing until built.

(in-package #:yaml-protocol/tests)

;;; A. :ALIASES :REFERENCE

(defun %y (text)
  "TEXT with ~% as a newline (the tables are written that way)."
  (format nil text))

(defparameter *reference-cases*
  '(("a: &x [1]~%b: *x~%"
     ((:begin-object nil) (:object-key "a") (:anchor "x") (:begin-array nil) (:value 1)
      (:end-array nil) (:object-key "b") (:reference "x") (:end-object nil)))
    ;; A recursive alias is just a reference.
    ("&a [*a]"
     ((:anchor "a") (:begin-array nil) (:reference "a") (:end-array nil)))
    ("&m {self: *m}"
     ((:anchor "m") (:begin-object nil) (:object-key "self") (:reference "m") (:end-object nil)))
    ("&m~%self: *m~%n: 1~%"
     ((:anchor "m") (:begin-object nil) (:object-key "self") (:reference "m")
      (:object-key "n") (:value 1) (:end-object nil)))
    ;; Scalars: the anchor comes before the :VALUE.
    ("[&s 1, *s]"
     ((:begin-array nil) (:anchor "s") (:value 1) (:reference "s") (:end-array nil)))
    ;; A redefined anchor: references name the latest.
    ("[&x 1, *x, &x 2, *x]"
     ((:begin-array nil) (:anchor "x") (:value 1) (:reference "x")
      (:anchor "x") (:value 2) (:reference "x") (:end-array nil)))
    ;; Every anchor is announced, referenced or not.
    ("&u [1]"
     ((:anchor "u") (:begin-array nil) (:value 1) (:end-array nil)))
    ;; Tags resolve as in replay mode.
    ("&t !!str 7" ((:anchor "t") (:value "7")))
    ;; Keys are :OBJECT-KEY strings: an anchor on a key is not announced and an
    ;; alias to it is replayed; an alias as a key is the key string.
    ("{&k a: 1, b: *k}"
     ((:begin-object nil) (:object-key "a") (:value 1) (:object-key "b") (:value "a")
      (:end-object nil)))
    ("[&k a, {*k : 1}]"
     ((:begin-array nil) (:anchor "k") (:value "a") (:begin-object nil) (:object-key "a")
      (:value 1) (:end-object nil) (:end-array nil)))
    ;; << merges stay expanded.
    ("base: &b {x: 1}~%m: {<<: *b, y: 2}~%"
     ((:begin-object nil) (:object-key "base") (:anchor "b") (:begin-object nil)
      (:object-key "x") (:value 1) (:end-object nil) (:object-key "m") (:begin-object nil)
      (:object-key "x") (:value 1) (:object-key "y") (:value 2) (:end-object nil)
      (:end-object nil)))
    ;; Anchors are per document.
    ("&a [1]~%---~%[&a 2, *a]"
     ((:anchor "a") (:begin-array nil) (:value 1) (:end-array nil)
      (:begin-array nil) (:anchor "a") (:value 2) (:reference "a") (:end-array nil)))))

(deftest yaml-reference-events
  (dolist (case *reference-cases*)
    (destructuring-bind (yaml expected) case
      (ok (equal expected (%events (%y yaml) :yaml :aliases :reference)) yaml))))

(deftest yaml-reference-replay-unchanged
  (ok (signals (%events "&a [*a]" :yaml) 'yaml-parse-error) "default: replay")
  (ok (signals (%events "&a [*a]" :yaml :aliases :replay) 'yaml-parse-error))
  (ok (equal (%events (format nil "a: &x [1]~%b: *x~%") :yaml)
             (%events (format nil "a: &x [1]~%b: *x~%") :yaml :aliases :replay)))
  (ok (null (find-if (lambda (e) (member (first e) '(:anchor :reference)))
                     (%events (format nil "a: &x [1]~%b: *x~%") :yaml)))))

(deftest yaml-reference-errors-and-limits
  (ok (signals (%events "*nope" :yaml :aliases :reference) 'yaml-parse-error)
      "an unknown alias is still an error")
  (ok (signals (%events "{[1]: 2}" :yaml :aliases :reference) 'yaml-parse-error)
      "a collection key still has no event form")
  (ok (= 4 (length (%events "&a [*a]" :yaml :aliases :reference :max-depth 1)))
      "a reference opens nothing")
  (ok (signals (%events "&a [[*a]]" :yaml :aliases :reference :max-depth 1)
               'yaml-parse-limit-error)))

;;; A consumer that rebuilds from events: an anchor table, the same object at
;;; each reference. It gets what DECODE gives, cycles and sharing included.

(defun %rebuild (yaml)
  (let ((anchors (make-hash-table :test #'equal))
        (stack '()) (root nil) (pending-anchor nil))
    (labels ((place (object)
               (let ((top (first stack)))
                 (cond ((null top) (setf root object))
                       ((vectorp (car top)) (vector-push-extend object (car top)))
                       (t (setf (gethash (cdr top) (car top)) object)))))
             (bind (object)
               (when pending-anchor
                 (setf (gethash pending-anchor anchors) object pending-anchor nil))
               object))
      (serdes-protocol:map-events
       (lambda (event value)
         (ecase event
           (:anchor (setf pending-anchor value))
           (:reference (place (gethash value anchors)))
           (:value (place (bind value)))
           (:object-key (setf (cdr (first stack)) value))
           (:begin-array
            (let ((v (bind (make-array 0 :adjustable t :fill-pointer 0))))
              (place v) (push (cons v nil) stack)))
           (:begin-object
            (let ((h (bind (make-hash-table :test #'equal))))
              (place h) (push (cons h nil) stack)))
           ((:end-array :end-object) (pop stack))))
       yaml :format :yaml :aliases :reference)
      root)))

(deftest yaml-reference-rebuild-matches-decode
  (let ((d (decode "&a [*a]")) (r (%rebuild "&a [*a]")))
    (ok (eq d (aref d 0)) "decode builds the cycle")
    (ok (eq r (aref r 0)) "so does the rebuild"))
  (let ((d (decode "&m {self: *m}")) (r (%rebuild "&m {self: *m}")))
    (ok (eq d (gethash "self" d)))
    (ok (eq r (gethash "self" r))))
  (let* ((yaml (format nil "a: &x [1]~%b: *x~%"))
         (d (decode yaml)) (r (%rebuild yaml)))
    (ok (eq (gethash "a" d) (gethash "b" d)))
    (ok (eq (gethash "a" r) (gethash "b" r)))
    (ok (equalp (gethash "a" d) (gethash "a" r)))))

;;; B. :PARTIAL

;;; (INPUT CLOSED EOF-P POSITION): what the text before the cut gives with
;;; open quoted scalars and flow collections closed there (YAML semantics
;;; apply to the closed text: a flow key alone is a key with a null value,
;;; a plain scalar cut short is the scalar read so far).
(defparameter *yaml-partial-cases*
  '(("[1, 2" "[1, 2]" t 5)
    ("[1, " "[1, ]" t 4)
    ("[12" "[12]" t 3)
    ("[tru" "[tru]" t 4)
    ("a: \"abc" "a: \"abc\"" t 7)
    ("\"abc\\u00" "\"abc\"" t 8)
    ("'it''s" "'it''s'" t 6)
    ("{a: 1, b" "{a: 1, b}" t 8)
    ("{a: 1, b: " "{a: 1, b: }" t 10)
    ("{\"a\": 1, \"b\"" "{\"a\": 1, \"b\"}" t 12)
    ("a:~%  b: 1~%  c: [x" "a:~%  b: 1~%  c: [x]" t 17)
    ("a: 1~%b: [x, {c: 'd" "a: 1~%b: [x, {c: 'd'}]" t 18)
    ("[1, @x, 2]" "[1]" nil 4)
    ("[1, 2]]" "[1, 2]" nil 6)
    ("a: 1~%b: @x~%c: 2" "a: 1~%b: " nil 8)))

(defun %same-yaml (a b)
  (string= (json:encode a) (json:encode b)))

(deftest yaml-partial-decode-table
  (with-jzon
    (dolist (case *yaml-partial-cases*)
      (destructuring-bind (input closed eof-p position) (list* (%y (first case)) (%y (second case)) (cddr case))
        (multiple-value-bind (typed raw incomplete) (decode input :partial t)
          (declare (ignore raw))
          (ok (%same-yaml (decode closed) typed) input)
          (ok (typep incomplete 'yaml-syntax-error) input)
          (ok (typep incomplete 'yaml-parse-error))
          (ok (typep incomplete 'json:json-syntax-error))
          (ok (typep incomplete 'serdes-protocol:serdes-syntax-error))
          (ok (eq eof-p (and (serdes-protocol:serdes-syntax-error-eof-p incomplete) t)) input)
          (ok (eql position (serdes-protocol:serdes-parse-error-position incomplete)) input)
          (ok (eql position (yaml-parse-error-position incomplete)))
          (ok (eql (yaml-parse-error-line incomplete)
                   (serdes-protocol:serdes-parse-error-line incomplete)))
          (ok (eql (yaml-parse-error-column incomplete)
                   (serdes-protocol:serdes-parse-error-column incomplete))))))))

(deftest yaml-partial-values
  (ok (= 3 (length (multiple-value-list (decode "[1, 2" :partial t))))
      "(values typed raw incomplete)")
  (ok (null (nth-value 2 (decode "[1, 2]" :partial t))) "complete: NIL")
  (ok (= 2 (length (multiple-value-list (decode "[1, 2]")))) "strict: as before")
  (multiple-value-bind (docs raw incomplete) (decode-all (format nil "1~%---~%[2, 3") :partial t)
    (declare (ignore raw))
    (ok (equalp #(1 #(2 3)) docs))
    (ok (eql 11 (serdes-protocol:serdes-parse-error-position incomplete))))
  (let ((v (decode "&a [*a" :partial t)))
    (ok (eq v (aref v 0)) "anchors in the read part work as in DECODE")))

(deftest yaml-partial-what-never-closes
  (dolist (input '("@x" "]"))
    (ok (signals (decode input :partial t) 'yaml-syntax-error) "nothing began"))
  (ok (null (block probe
              (handler-bind ((yaml-syntax-error
                               (lambda (c)
                                 (return-from probe
                                   (find-restart 'serdes-protocol:close-document c)))))
                (decode "@x")))))
  (let ((c (handler-case (decode "[1, *nope" :partial t) (error (e) e))))
    (ok (typep c 'yaml-parse-error) "an unknown alias is no syntax error")
    (ok (not (typep c 'yaml-syntax-error))))
  (let ((*yaml-max-depth* 2))
    (ok (signals (decode "[[[[1" :partial t) 'yaml-parse-limit-error))))

(deftest yaml-partial-strict-offers-the-restart
  (ok (signals (decode "[1, 2") 'yaml-syntax-error))
  (ok (equalp #(1 2) (handler-bind ((yaml-syntax-error #'serdes-protocol:close-document))
                       (decode "[1, 2")))))

(deftest yaml-partial-through-serdes
  (multiple-value-bind (value incomplete)
      (serdes-protocol:decode "{a: [1, 2" :format :yaml :partial t)
    (ok (%same-yaml (decode "{a: [1, 2]}") value))
    (ok (typep incomplete 'yaml-syntax-error))))

(defun %partial-yaml-events (source &rest keys)
  (let ((out '()))
    (serdes-protocol:with-event-parser (p source :format :yaml :partial t
                                                 :aliases (getf keys :aliases :replay))
      (loop (multiple-value-bind (event value) (serdes-protocol:parse-next-event p)
              (unless event (return))
              (push (list event value) out)))
      (list (nreverse out) (serdes-protocol:event-parser-incomplete p)))))

(deftest yaml-partial-events
  (with-jzon
    (dolist (case *yaml-partial-cases*)
      (destructuring-bind (input closed eof-p position) (list* (%y (first case)) (%y (second case)) (cddr case))
        (destructuring-bind (events incomplete) (%partial-yaml-events input)
          (ok (equal (%events closed :yaml) events) input)
          (ok (typep incomplete 'yaml-syntax-error) input)
          (ok (eq eof-p (and (serdes-protocol:serdes-syntax-error-eof-p incomplete) t)))
          (ok (eql position (serdes-protocol:serdes-parse-error-position incomplete)))))))
  (destructuring-bind (events incomplete) (%partial-yaml-events "[1, 2]")
    (ok (equal (%events "[1, 2]" :yaml) events))
    (ok (null incomplete)))
  (destructuring-bind (events incomplete) (%partial-yaml-events "&a [*a" :aliases :reference)
    (ok (equal '((:anchor "a") (:begin-array nil) (:reference "a") (:end-array nil)) events)
        ":partial and :aliases combine")
    (ok (serdes-protocol:serdes-syntax-error-eof-p incomplete))))
