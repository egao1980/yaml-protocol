(in-package #:yaml-protocol)

;;; Event stream (yaml-test-suite DSL) + compose.
;;; Parser emits events; compose builds the Lisp graph. Aliases / << / Core
;;; schema are compose-time. :object-class is post-compose (see protocol.lisp).

(defconstant +ev-stride+ 7)

(defstruct (yaml-event
            (:constructor make-yaml-event)
            (:constructor %yaml-event (kind implicit flow-p anchor tag style value)))
  (kind :scalar :type keyword)
  (implicit t)
  (flow-p nil)
  (anchor nil)
  (tag nil)
  (style :plain)
  (value nil))

(defstruct (yaml-events (:constructor %yaml-events (data count)))
  "Packed event stream. DATA is stride-7 slots; COUNT is the event count."
  (data #() :type simple-vector)
  (count 0 :type fixnum))

(declaim (inline event-kind event-implicit event-flow-p
                 event-anchor event-tag event-style event-value))

(defun event-kind (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (* i +ev-stride+))))

(defun event-implicit (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 1))))

(defun event-flow-p (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 2))))

(defun event-anchor (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 3))))

(defun event-tag (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 4))))

(defun event-style (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 5))))

(defun event-value (events i)
  (declare (type yaml-events events) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (aref (yaml-events-data events) (the fixnum (+ (the fixnum (* i +ev-stride+)) 6))))

(defun box-events (events)
  "Allocate a vector of YAML-EVENT from packed EVENTS. Opt-in; parse does not."
  (let* ((n (yaml-events-count events))
         (out (make-array n)))
    (declare (type fixnum n))
    (loop for i from 0 below n
          do (setf (aref out i)
                   (%yaml-event (event-kind events i)
                                (event-implicit events i)
                                (event-flow-p events i)
                                (event-anchor events i)
                                (event-tag events i)
                                (event-style events i)
                                (event-value events i))))
    out))

(declaim (inline hex-digit-p))

(defun hex-digit-p (c)
  (declare (optimize (speed 3) (safety 1)))
  (and c (or (char<= #\0 c #\9)
             (char<= #\a c #\f)
             (char<= #\A c #\F))))

(defun %all-hex-p (s start end)
  (declare (type string s) (type fixnum start end)
           (optimize (speed 3) (safety 1)))
  (when (>= start end)
    (return-from %all-hex-p nil))
  (loop for i from start below end
        always (hex-digit-p (char s i))))

(defun %all-oct-p (s start end)
  (declare (type string s) (type fixnum start end)
           (optimize (speed 3) (safety 1)))
  (when (>= start end)
    (return-from %all-oct-p nil))
  (loop for i from start below end
        always (char<= #\0 (char s i) #\7)))

(defun %all-digits-p (s start end)
  (declare (type string s) (type fixnum start end)
           (optimize (speed 3) (safety 1)))
  (loop for i from start below end
        always (char<= #\0 (char s i) #\9)))

(defun %core-integer (s)
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((sign 1)
        (start 0)
        (n (length s)))
    (declare (type fixnum start n) (type (integer -1 1) sign))
    (when (zerop n)
      (return-from %core-integer nil))
    (cond
      ((char= (char s 0) #\+) (setf start 1))
      ((char= (char s 0) #\-) (setf start 1 sign -1)))
    (when (>= start n)
      (return-from %core-integer nil))
    (cond
      ((and (>= (the fixnum (- n start)) 3)
            (char= (char s start) #\0)
            (or (char= (char s (1+ start)) #\x)
                (char= (char s (1+ start)) #\X)))
       (let ((from (the fixnum (+ start 2))))
         (when (%all-hex-p s from n)
           (* sign (parse-integer s :start from :end n :radix 16)))))
      ((and (>= (the fixnum (- n start)) 3)
            (char= (char s start) #\0)
            (or (char= (char s (1+ start)) #\o)
                (char= (char s (1+ start)) #\O)))
       (let ((from (the fixnum (+ start 2))))
         (when (%all-oct-p s from n)
           (* sign (parse-integer s :start from :end n :radix 8)))))
      ((and (char= (char s start) #\0) (= n (1+ start)))
       0)
      ((and (char<= #\1 (char s start) #\9)
            (%all-digits-p s start n))
       (* sign (parse-integer s :start start :end n)))
      ((and (char= (char s start) #\0)
            (%all-digits-p s start n)
            (= n (1+ start)))
       0)
      (t nil))))

(defun %core-float-syntax-p (s)
  "S is a Core schema float with a `.' or an exponent:
   [-+]? ( \\.[0-9]+ | [0-9]+ ( \\.[0-9]* )? ) ( [eE] [-+]? [0-9]+ )?"
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n (length s))
        (i 0)
        (digits 0)
        (dot nil)
        (exp nil))
    (declare (type fixnum n i digits))
    (flet ((sign ()
             (when (and (< i n) (member (char s i) '(#\+ #\-)))
               (incf i)))
           (digits ()
             (let ((start i))
               (loop while (and (< i n) (char<= #\0 (char s i) #\9))
                     do (incf i))
               (- i start))))
      (sign)
      (incf digits (digits))
      (when (and (< i n) (char= (char s i) #\.))
        (incf i)
        (setf dot t)
        (incf digits (digits)))
      (when (zerop digits)
        (return-from %core-float-syntax-p nil))
      (when (and (< i n) (char-equal (char s i) #\e))
        (incf i)
        (setf exp t)
        (sign)
        (when (zerop (digits))
          (return-from %core-float-syntax-p nil)))
      (and (= i n) (or dot exp)))))

(defun %read-decimal-float (s &optional (start 0) (end (length s)))
  "S from START to END, already checked to be decimal float syntax, as a
   DOUBLE-FLOAT, or NIL (overflow). Standard reader syntax, base 10: the
   caller's *READ-BASE*, readtable and package play no part (yaml-protocol#26)."
  (with-standard-io-syntax
      (let ((*read-default-float-format* 'double-float)
            (*read-eval* nil))
        (handler-case
            (let ((v (read-from-string s t nil :start start :end end)))
              (and (realp v) (float v 1.0d0)))
          (error () nil)))))

(defun %core-float (s)
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n (length s)))
    (declare (type fixnum n))
    (when (zerop n)
      (return-from %core-float nil))
    (flet ((inf-p (x)
             (or (string= x ".inf") (string= x ".Inf") (string= x ".INF")
                 (string= x "+.inf") (string= x "+.Inf") (string= x "+.INF")))
           (ninf-p (x)
             (or (string= x "-.inf") (string= x "-.Inf") (string= x "-.INF")))
           (nan-p (x)
             (or (string= x ".nan") (string= x ".NaN") (string= x ".NAN"))))
      (cond
        ;; FIND-SYMBOL in *PACKAGE* never found the implementation's
        ;; infinities, so .inf read as MOST-POSITIVE-DOUBLE-FLOAT
        ;; (yaml-protocol#10).  float-features gives portable IEEE values.
        ((inf-p s) float-features:double-float-positive-infinity)
        ((ninf-p s) float-features:double-float-negative-infinity)
        ((nan-p s) float-features:double-float-nan)
        (t
         ;; Only Core float syntax reaches the reader: other text such as
         ;; `1.2.3' was read as a symbol and interned (yaml-protocol#26).
         (when (%core-float-syntax-p s)
           (%read-decimal-float s)))))))

(defun resolve-plain (s)
  "YAML 1.2 Core schema on a plain scalar (not 1.1 — NO is a string)."
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n (length s)))
    (declare (type fixnum n))
    (when (zerop n)
      (return-from resolve-plain :null))
    (let ((c (char s 0)))
      (cond
        ((or (char<= #\0 c #\9) (char= c #\+) (char= c #\-) (char= c #\.))
         (or (%core-integer s) (%core-float s) s))
        ((or (char= c #\~)
             (and (= n 4) (or (string= s "null") (string= s "Null")
                              (string= s "NULL") (string= s "true")
                              (string= s "True") (string= s "TRUE"))))
         (if (or (char= c #\~) (char= c #\n) (char= c #\N))
             :null
             t))
        ((and (= n 5) (or (string= s "false") (string= s "False")
                          (string= s "FALSE")))
         nil)
        (t s)))))

(defun %event-escape (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c
               (#\\ (write-string "\\\\" o))
               (#\Nul (write-string "\\0" o))
               (#\Backspace (write-string "\\b" o))
               (#\Newline (write-string "\\n" o))
               (#\Return (write-string "\\r" o))
               (#\Tab (write-string "\\t" o))
               (t (write-char c o))))))

(defun %style-char (style)
  (ecase style
    (:plain #\:)
    (:single #\')
    (:double #\")
    (:literal #\|)
    (:folded #\>)))

(defun format-event-slots (kind implicit flow-p anchor tag style value
                           &optional (stream *standard-output*))
  (ecase kind
    (:stream-start (write-string "+STR" stream))
    (:stream-end (write-string "-STR" stream))
    (:document-start
     (write-string "+DOC" stream)
     (unless implicit
       (write-string " ---" stream)))
    (:document-end
     (write-string "-DOC" stream)
     (unless implicit
       (write-string " ..." stream)))
    (:mapping-start
     (write-string "+MAP" stream)
     (when flow-p
       (write-string " {}" stream))
     (when anchor
       (format stream " &~A" anchor))
     (when tag
       (format stream " <~A>" tag)))
    (:sequence-start
     (write-string "+SEQ" stream)
     (when flow-p
       (write-string " []" stream))
     (when anchor
       (format stream " &~A" anchor))
     (when tag
       (format stream " <~A>" tag)))
    (:mapping-end (write-string "-MAP" stream))
    (:sequence-end (write-string "-SEQ" stream))
    (:scalar
     (write-string "=VAL" stream)
     (when anchor
       (format stream " &~A" anchor))
     (when tag
       (format stream " <~A>" tag))
     (write-char #\Space stream)
     (write-char (%style-char style) stream)
     (write-string (%event-escape (or value "")) stream))
    (:alias
     (format stream "=ALI *~A" value)))
  (values))

(defun format-event (event &optional (stream *standard-output*))
  (format-event-slots (yaml-event-kind event)
                      (yaml-event-implicit event)
                      (yaml-event-flow-p event)
                      (yaml-event-anchor event)
                      (yaml-event-tag event)
                      (yaml-event-style event)
                      (yaml-event-value event)
                      stream))

(defun format-event-at (events i &optional (stream *standard-output*))
  (format-event-slots (event-kind events i)
                      (event-implicit events i)
                      (event-flow-p events i)
                      (event-anchor events i)
                      (event-tag events i)
                      (event-style events i)
                      (event-value events i)
                      stream))

(defun format-events (events)
  "Render EVENTS as yaml-test-suite test.event text (trailing newline).
   EVENTS is YAML-EVENTS or a sequence of YAML-EVENT."
  (with-output-to-string (o)
    (if (yaml-events-p events)
        (loop for i from 0 below (yaml-events-count events)
              do (format-event-at events i o)
                 (write-char #\Newline o))
        (map nil (lambda (ev)
                   (format-event ev o)
                   (write-char #\Newline o))
             events))))

(defun %float-nan-p (x)
  (float-features:float-nan-p x))

(defun %float-infinite-p (x)
  (float-features:float-infinity-p x))

(defun %write-float (x stream &key (non-finite :yaml))
  "Write X so the Core schema reads it back as a float: shortest digits
for its own format (a SINGLE-FLOAT prints as 1.5, not 1.5f0;
yaml-protocol#10), always a `.', and a signed exponent (1.0e+20, which
YAML 1.1 readers need).  Infinities and NaN are .inf / -.inf / .nan;
NON-FINITE :error signals YAML-ENCODE-ERROR instead (JSON has none)."
  (cond
    ((or (%float-nan-p x) (%float-infinite-p x))
     (when (eq non-finite :error)
       (error 'yaml-encode-error
              :message (format nil "cannot encode ~A as JSON"
                               (if (%float-nan-p x) "NaN" "infinity"))))
     (write-string (cond ((%float-nan-p x) ".nan")
                         ((plusp x) ".inf")
                         (t "-.inf"))
                   stream))
    (t
     (let* ((text (let ((*read-default-float-format* (type-of x))
                        (*print-readably* nil))
                    (princ-to-string x)))
            (e (position-if #'alpha-char-p text)))
       (cond
         ((null e) (write-string text stream))
         (t
          (write-string text stream :end e)
          (write-char #\e stream)
          (when (digit-char-p (char text (1+ e)))
            (write-char #\+ stream))
          (write-string text stream :start (1+ e))))))))

(defun %write-integer (n stream)
  "N in base 10 with no radix marker, whatever printer variables the caller
   bound (yaml-protocol#38)."
  (write n :stream stream :base 10 :radix nil :readably nil))

(defun %number-text (n)
  "N as encode writes it: base-10 integers, floats as %WRITE-FLOAT
   (1.5, .inf, 1000.0), so a key reads back as the same number."
  (with-output-to-string (s)
    (if (floatp n)
        (%write-float n s)
        (%write-integer n s))))

(defun stringify-key (key)
  "A scalar mapping key as its string: the Core schema text of the resolved
   value, so `0x1F' becomes \"31\" and `1e3' becomes \"1000.0\" (the source
   spelling is not kept)."
  (cond
    ((stringp key) key)
    ((eq key :null) "null")
    ((eq key t) "true")
    ((null key) "false")
    ((numberp key) (%number-text key))
    (t key)))

(defun merge-mapping (dest src)
  "YAML merge key <<. Existing keys win; in a sequence of mappings an
   earlier one wins over a later one (yaml.org/type/merge.html)."
  (cond
    ((hash-table-p src)
     (dolist (k (%ordered-keys src))
       (unless (nth-value 1 (gethash k dest))
         (%note-new-key dest k)
         (setf (gethash k dest) (gethash k src)))))
    ((and (vectorp src) (not (stringp src)))
     (loop for item across src
           do (merge-mapping dest item)))
    (t (error 'yaml-parse-error :message "<< merge value must be a mapping"))))

(defvar +merge-key+ (make-symbol "<<")
  "Composer stand-in for a plain `<<' mapping key (the merge key).")

(defun %merge-key-scalar-p (value tag style)
  "YAML merge key: a plain, untagged `<<' (or one tagged !!merge)."
  (and (equal value "<<")
       (or (and (null tag) (eq style :plain))
           (equal tag "tag:yaml.org,2002:merge"))))

(defun assign-map-entry (ht key val)
  "KEY is +MERGE-KEY+ only for a plain, untagged `<<' key: that merges.
A quoted \"<<\" is an ordinary string key (yaml-protocol#10)."
  (if (eq key +merge-key+)
      (merge-mapping ht val)
      (let ((k (stringify-key key)))
        (%note-new-key ht k)
        (setf (gethash k ht) val))))

(defun %resolve-scalar-raw (raw tag style)
  (let ((raw (or raw "")))
    (cond
      ((null tag)
       (if (eq style :plain)
           (resolve-plain raw)
           raw))
      ;; [100] c-non-specific-tag `!` → tag:yaml.org,2002:str (JSON/Core).
      ((or (string= tag "!")
           (string= tag "tag:yaml.org,2002:str"))
       raw)
      ((string= tag "tag:yaml.org,2002:null")
       :null)
      ((string= tag "tag:yaml.org,2002:bool")
       (cond
         ((or (string= raw "true") (string= raw "True") (string= raw "TRUE")) t)
         ((or (string= raw "false") (string= raw "False") (string= raw "FALSE")) nil)
         (t raw)))
      ((string= tag "tag:yaml.org,2002:int")
       (or (%core-integer raw) (ignore-errors (parse-integer raw)) raw))
      ((string= tag "tag:yaml.org,2002:float")
       (or (%core-float raw) raw))
      (t
       (if (eq style :plain)
           (resolve-plain raw)
           raw)))))

(defstruct composer
  events
  (index 0 :type fixnum)
  (n 0 :type fixnum)
  (packed-p nil)
  (anchors nil)
  (tagged-p nil))

(declaim (inline %c-kind %c-anchor %c-tag %c-style %c-value))

(defun %c-kind (c i)
  (declare (type composer c) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (if (composer-packed-p c)
      (event-kind (composer-events c) i)
      (yaml-event-kind (aref (composer-events c) i))))

(defun %c-anchor (c i)
  (declare (type composer c) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (if (composer-packed-p c)
      (event-anchor (composer-events c) i)
      (yaml-event-anchor (aref (composer-events c) i))))

(defun %c-tag (c i)
  (declare (type composer c) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (if (composer-packed-p c)
      (event-tag (composer-events c) i)
      (yaml-event-tag (aref (composer-events c) i))))

(defun %c-style (c i)
  (declare (type composer c) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (if (composer-packed-p c)
      (event-style (composer-events c) i)
      (yaml-event-style (aref (composer-events c) i))))

(defun %c-value (c i)
  (declare (type composer c) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (if (composer-packed-p c)
      (event-value (composer-events c) i)
      (yaml-event-value (aref (composer-events c) i))))

(defun %c-peek (c)
  (let ((i (composer-index c)))
    (when (< i (composer-n c))
      (%c-kind c i))))

(defun %c-next (c)
  "Advance. Returns the event index (not a boxed YAML-EVENT)."
  (when (>= (composer-index c) (composer-n c))
    (error 'yaml-parse-error :message "unexpected end of event stream"))
  (prog1 (composer-index c)
    (incf (composer-index c))))

(defun %c-expect (c kind)
  (let ((i (%c-next c)))
    (unless (eq (%c-kind c i) kind)
      (error 'yaml-parse-error
             :message (format nil "expected ~A got ~A" kind (%c-kind c i))))
    i))

(defun %c-bind (c i object)
  (let ((anchor (%c-anchor c i)))
    (when anchor
      (setf (gethash anchor (composer-anchors c)) object)))
  object)

(defun %compose-node (c)
  (let ((i (%c-next c)))
    (ecase (%c-kind c i)
      (:alias
       (let* ((name (%c-value c i))
              (val (gethash name (composer-anchors c) :missing)))
         (when (eq val :missing)
           (error 'yaml-parse-error
                  :message (format nil "unknown alias *~A" name)))
         val))
      (:scalar
       (let ((tag (%c-tag c i)))
         (%c-bind c i (if (%kept-tag-p tag)
                          (progn (setf (composer-tagged-p c) t)
                                 (make-yaml-tagged tag (or (%c-value c i) "")
                                                   (%c-style c i)))
                          (%resolve-scalar-raw (%c-value c i) tag (%c-style c i))))))
      (:sequence-start
       (with-nesting
         (let ((items (make-array 0 :adjustable t :fill-pointer 0)))
           (prog1 (%c-bind c i (%c-tag-node c i items))
             (loop until (eq (%c-peek c) :sequence-end)
                   do (vector-push-extend (%compose-node c) items))
             (%c-expect c :sequence-end)))))
      (:mapping-start
       (with-nesting
         (let ((ht (make-hash-table :test #'equal)))
           (prog1 (%c-bind c i (%c-tag-node c i ht))
             (loop until (eq (%c-peek c) :mapping-end)
                   do (assign-map-entry ht (%compose-key c) (%compose-node c)))
             (%c-expect c :mapping-end))))))))

(defun %c-tag-node (c i container)
  "CONTAINER, or a YAML-TAGGED around it when event I has a kept tag."
  (let ((tag (%c-tag c i)))
    (if (%kept-tag-p tag)
        (progn (setf (composer-tagged-p c) t)
               (make-yaml-tagged tag container))
        container)))

(defun %compose-key (c)
  "A mapping key: +MERGE-KEY+ for a plain `<<', else the composed node."
  (let ((j (composer-index c)))
    (if (and (eq (%c-peek c) :scalar)
             (%merge-key-scalar-p (%c-value c j) (%c-tag c j) (%c-style c j)))
        (progn (%c-next c) +merge-key+)
        (%compose-node c))))

(defun compose-events (events &key all (tags *yaml-tags*) (ordered *decode-ordered*))
  "Build Lisp values from an event stream (YAML-EVENTS or boxed YAML-EVENT).
   Aliases are EQ to the anchored object. Collections are registered
   before they are filled so cycles work. ALL true → vector of documents.
   → (values TYPED RAW), as DECODE (TAGS: the tag registry, ORDERED:
   FSET:REPLAY-MAPs in key order)."
  (let ((*key-order* (and ordered (make-hash-table :test #'eq))))
    (%compose-events events all tags)))

(defun %compose-events (events all tags)
  (multiple-value-bind (stream n packed-p)
      (cond
        ((yaml-events-p events)
         (values events (yaml-events-count events) t))
        ((and (vectorp events) (not (stringp events)))
         (values events (length events) nil))
        (t
         (let ((v (coerce events 'vector)))
           (values v (length v) nil))))
    (let ((c (make-composer :events stream :n n :packed-p packed-p
                            :anchors (make-hash-table :test #'equal)))
          (docs '()))
      (%c-expect c :stream-start)
      (loop
        (let ((k (%c-peek c)))
          (cond
            ((or (null k) (eq k :stream-end))
             (return))
            ((eq k :document-start)
             (%c-next c)
             (setf (composer-anchors c) (make-hash-table :test #'equal))
             (if (eq (%c-peek c) :document-end)
                 (push :null docs)
                 (push (%compose-node c) docs))
             (%c-expect c :document-end))
            (t
             (error 'yaml-parse-error
                    :message (format nil "unexpected event ~A" k))))))
      (when (eq (%c-peek c) :stream-end)
        (%c-next c))
      (finish-documents (nreverse docs) (composer-tagged-p c) tags all))))

(defun finish-documents (docs tagged-p registry all)
  "DOCS (a list) → (values TYPED RAW): a vector of each when ALL, else
the first document (:null when there is none)."
  (let ((pairs (mapcar (lambda (doc)
                         (multiple-value-list (finish-tags doc tagged-p registry)))
                       (ordered-documents docs))))
    (if all
        (values (map 'vector #'first pairs) (map 'vector #'second pairs))
        (if pairs
            (values-list (first pairs))
            (values :null :null)))))

;;; Live compose (decode only). Events never materialize. Lookaheads must
;;; nil ys-live and scratch on the event vector (with-ys-checkpoint).

(defstruct (lframe (:constructor %lframe (kind container)))
  (kind :seq :type keyword)
  container
  (want-key t)
  pending-key
  ;; A collection that is the value of a `<<' key: merged into MERGE-INTO
  ;; when it closes (it is still empty when it opens).
  merge-into
  node)

(defstruct (live-composer (:constructor %make-live-composer))
  (stack nil)
  (anchors nil)
  (docs nil)
  (root :empty)
  (hint 16 :type fixnum)
  (tagged-p nil))

(defun make-live-composer (&optional (hint 16))
  (%make-live-composer :anchors (make-hash-table :test #'equal :size 8)
                       :hint (max 8 hint)))

(declaim (inline live-bind live-place))

(defun live-bind (live object anchor)
  (when anchor
    (setf (gethash anchor (live-composer-anchors live)) object))
  object)

(defun live-place (live object)
  (declare (optimize (speed 3) (safety 1)))
  (let ((frame (car (live-composer-stack live))))
    (cond
      ((null frame)
       (setf (live-composer-root live) object))
      ((eq (lframe-kind frame) :seq)
       (vector-push-extend object (lframe-container frame)))
      (t
       (if (lframe-want-key frame)
           (setf (lframe-pending-key frame) object
                 (lframe-want-key frame) nil)
           (progn
             (assign-map-entry (lframe-container frame)
                               (lframe-pending-key frame)
                               object)
             (setf (lframe-want-key frame) t
                   (lframe-pending-key frame) nil))))))
  object)

(defun live-doc-start (live)
  (clrhash (live-composer-anchors live))
  (setf (live-composer-root live) :empty
        (live-composer-stack live) nil))

(defun live-doc-end (live)
  (when (live-composer-stack live)
    (error 'yaml-parse-error :message "unclosed collection at document end"))
  (push (if (eq (live-composer-root live) :empty)
            :null
            (live-composer-root live))
        (live-composer-docs live))
  (setf (live-composer-root live) :empty))

(defun live-scalar (live value anchor tag style)
  (let ((frame (car (live-composer-stack live))))
    (if (and frame
             (eq (lframe-kind frame) :map)
             (lframe-want-key frame)
             (%merge-key-scalar-p value tag style))
        (live-place live +merge-key+)
        (live-place live (live-bind live
                                    (if (%kept-tag-p tag)
                                        (progn (setf (live-composer-tagged-p live) t)
                                               (make-yaml-tagged tag (or value "") style))
                                        (%resolve-scalar-raw value tag style))
                                    anchor)))))

(defun live-tag-node (live tag container)
  "CONTAINER, or a YAML-TAGGED around it for a kept TAG."
  (if (%kept-tag-p tag)
      (progn (setf (live-composer-tagged-p live) t)
             (make-yaml-tagged tag container))
      container))

(defun live-alias (live name)
  (let ((val (gethash name (live-composer-anchors live) :missing)))
    (when (eq val :missing)
      (error 'yaml-parse-error
             :message (format nil "unknown alias *~A" name)))
    (live-place live val)))

(defun live-open (live kind container node anchor)
  "Bind and place NODE (CONTAINER, possibly tagged), then push its frame.
   The value of a pending `<<' key is merged when it closes, not placed."
  (live-bind live node anchor)
  (let ((parent (car (live-composer-stack live)))
        (frame (%lframe kind container)))
    (if (and parent
             (eq (lframe-kind parent) :map)
             (not (lframe-want-key parent))
             (eq (lframe-pending-key parent) +merge-key+))
        (setf (lframe-merge-into frame) (lframe-container parent)
              (lframe-node frame) node
              (lframe-want-key parent) t
              (lframe-pending-key parent) nil)
        (live-place live node))
    (push frame (live-composer-stack live))))

(defun live-close (live kind)
  (let ((frame (car (live-composer-stack live))))
    (unless (and frame (eq (lframe-kind frame) kind))
      (error 'yaml-parse-error
             :message (if (eq kind :seq) "unexpected -SEQ" "unexpected -MAP")))
    (pop (live-composer-stack live))
    (when (lframe-merge-into frame)
      (merge-mapping (lframe-merge-into frame) (lframe-node frame)))))

(defun live-seq-start (live anchor tag)
  (let ((items (make-array (live-composer-hint live)
                           :adjustable t :fill-pointer 0)))
    (live-open live :seq items (live-tag-node live tag items) anchor)))

(defun live-seq-end (live)
  (live-close live :seq))

(defun live-map-start (live anchor tag)
  (let ((ht (make-hash-table :test #'equal :size (live-composer-hint live))))
    (live-open live :map ht (live-tag-node live tag ht) anchor)))

(defun live-map-end (live)
  (live-close live :map))

(defun live-emit (live kind anchor tag style value)
  (declare (optimize (speed 3) (safety 1)))
  (case kind
    (:stream-start)
    (:stream-end)
    (:document-start (live-doc-start live))
    (:document-end (live-doc-end live))
    (:scalar (live-scalar live value anchor tag style))
    (:alias (live-alias live value))
    (:sequence-start (live-seq-start live anchor tag))
    (:sequence-end (live-seq-end live))
    (:mapping-start (live-map-start live anchor tag))
    (:mapping-end (live-map-end live))
    (t (error 'yaml-parse-error
              :message (format nil "unexpected event ~A" kind)))))

(defun live-result (live &key all)
  "→ (values DOCS TAGGED-P): the document vector (ALL) or the first document."
  (let ((docs (nreverse (live-composer-docs live))))
    (values (if all
                (coerce docs 'vector)
                (if docs
                    (first docs)
                    :null))
            (live-composer-tagged-p live))))
