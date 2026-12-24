(in-package #:yaml-protocol)

;;; Event stream (yaml-test-suite DSL) + compose.
;;; Parser emits events; compose builds the Lisp graph. Aliases / << / Core
;;; schema are compose-time. :object-class is post-compose (see protocol.lisp).

(defstruct (yaml-events (:constructor %yaml-events (data count)))
  "Packed event stream. DATA holds +EV-STRIDE+ slots per event; COUNT is
   the event count."
  (data #() :type simple-vector)
  (count 0 :type fixnum))

(defmacro define-event-slots (&rest specs)
  "The event slots, once. Each spec is (NAME DEFAULT &key TYPE). Defines
   +EV-STRIDE+, the boxed YAML-EVENT struct (MAKE-YAML-EVENT and the
   positional %YAML-EVENT), the inlined packed readers EVENT-<NAME>,
   EVENT-VALUES / YAML-EVENT-VALUES (the slots as values, in order) and
   %PACK-EVENT (store one event at a fill position)."
  (let* ((names (mapcar #'first specs))
         (n (length specs))
         (pkg (symbol-package 'define-event-slots))
         (readers (mapcar (lambda (s) (intern (format nil "EVENT-~A" s) pkg)) names))
         (boxed (mapcar (lambda (s) (intern (format nil "YAML-EVENT-~A" s) pkg)) names)))
    `(progn
       (defconstant +ev-stride+ ,n)
       (defstruct (yaml-event
                   (:constructor make-yaml-event)
                   (:constructor %yaml-event ,names))
         ,@(mapcar (lambda (spec)
                     (destructuring-bind (name default &key type) spec
                       (if type `(,name ,default :type ,type) `(,name ,default))))
                   specs))
       (declaim (inline ,@readers event-values yaml-event-values %pack-event))
       ,@(loop for reader in readers
               for k from 0
               collect `(defun ,reader (events i)
                          (declare (type yaml-events events) (type fixnum i)
                                   (optimize (speed 3) (safety 1)))
                          (aref (yaml-events-data events)
                                (the fixnum (+ (the fixnum (* i +ev-stride+)) ,k)))))
       (defun event-values (events i)
         "The slots of event I of packed EVENTS as values, in slot order."
         (declare (type yaml-events events) (type fixnum i)
                  (optimize (speed 3) (safety 1)))
         (let ((data (yaml-events-data events))
               (base (the fixnum (* i +ev-stride+))))
           (values ,@(loop for k below n
                           collect `(aref data (the fixnum (+ base ,k)))))))
       (defun yaml-event-values (event)
         "The slots of the boxed EVENT as values, in slot order."
         (values ,@(mapcar (lambda (b) `(,b event)) boxed)))
       (defun %pack-event (data fp ,@names)
         "Store one event's slots in DATA from FP."
         (declare (type fixnum fp) (optimize (speed 3) (safety 1)))
         (setf ,@(loop for name in names
                       for k from 0
                       append `((aref data (the fixnum (+ fp ,k))) ,name)))))))

(define-event-slots
    (kind :scalar :type keyword)
    (implicit t)
  (flow-p nil)
  (anchor nil)
  (tag nil)
  (style :plain)
  (value nil))

(defun box-events (events)
  "Allocate a vector of YAML-EVENT from packed EVENTS. Opt-in; parse does not."
  (let* ((n (yaml-events-count events))
         (out (make-array n)))
    (declare (type fixnum n))
    (dotimes (i n out)
      (setf (aref out i)
            (multiple-value-call #'%yaml-event (event-values events i))))))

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
  "YAML 1.2.2 Core schema int (10.3.2): [-+]? [0-9]+ | 0o [0-7]+ |
   0x [0-9a-fA-F]+.  Leading zeros are decimal (007 is 7); hex and octal
   take no sign and only a lower-case prefix (0X1F is a string)."
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (let ((n (length s)))
    (declare (type fixnum n))
    (when (zerop n)
      (return-from %core-integer nil))
    (cond
      ((and (> n 2) (char= (char s 0) #\0) (char= (char s 1) #\x))
       (when (%all-hex-p s 2 n)
         (parse-integer s :start 2 :radix 16)))
      ((and (> n 2) (char= (char s 0) #\0) (char= (char s 1) #\o))
       (when (%all-oct-p s 2 n)
         (parse-integer s :start 2 :radix 8)))
      (t
       (let ((start (if (or (char= (char s 0) #\+) (char= (char s 0) #\-)) 1 0)))
         (declare (type fixnum start))
         (when (and (< start n) (%all-digits-p s start n))
           (parse-integer s :radix 10)))))))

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

;;; YAML 1.2.2 Core schema (10.3.2) spellings, one list each.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +null-spellings+ '("~" "null" "Null" "NULL"))
  (defparameter +true-spellings+ '("true" "True" "TRUE"))
  (defparameter +false-spellings+ '("false" "False" "FALSE"))
  (defparameter +inf-spellings+ '(".inf" ".Inf" ".INF" "+.inf" "+.Inf" "+.INF"))
  (defparameter +negative-inf-spellings+ '("-.inf" "-.Inf" "-.INF"))
  (defparameter +nan-spellings+ '(".nan" ".NaN" ".NAN")))
(defmacro %spelled-p (s spellings)
  "S is one of the strings in the list named SPELLINGS, expanded inline at
   compile time (a length test and a STRING= per spelling)."
  (let ((v (gensym "S")) (n (gensym "N")))
    `(let* ((,v ,s) (,n (length ,v)))
       (declare (type fixnum ,n))
       (or ,@(mapcar (lambda (x) `(and (= ,n ,(length x)) (string= ,v ,x)))
                     (symbol-value spellings))))))

(defun %core-float (s)
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (cond
    ((zerop (length s)) nil)
    ;; FIND-SYMBOL in *PACKAGE* never found the implementation's
    ;; infinities, so .inf read as MOST-POSITIVE-DOUBLE-FLOAT
    ;; (yaml-protocol#10).  float-features gives portable IEEE values.
    ((%spelled-p s +inf-spellings+) float-features:double-float-positive-infinity)
    ((%spelled-p s +negative-inf-spellings+) float-features:double-float-negative-infinity)
    ((%spelled-p s +nan-spellings+) float-features:double-float-nan)
    ;; Only Core float syntax reaches the reader: other text such as
    ;; `1.2.3' was read as a symbol and interned (yaml-protocol#26).
    ((%core-float-syntax-p s) (%read-decimal-float s))
    (t nil)))

(defun resolve-plain (s)
  "YAML 1.2 Core schema on a plain scalar (not 1.1 — NO is a string)."
  (declare (type string s) (optimize (speed 3) (safety 1)))
  (when (zerop (length s))
    (return-from resolve-plain :null))
  ;; Dispatch on the first character first: most plain scalars are words.
  (let ((c (char s 0)))
    (cond
      ((or (char<= #\0 c #\9) (char= c #\+) (char= c #\-) (char= c #\.))
       (or (%core-integer s) (%core-float s) s))
      ((or (> (length s) 5) (not (find c "~nNtTfF"))) s)
      ((%spelled-p s +null-spellings+) :null)
      ((%spelled-p s +true-spellings+) t)
      ((%spelled-p s +false-spellings+) nil)
      (t s))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +double-quoted-escapes+
    '((#\0 . 0) (#\a . 7) (#\b . 8) (#\t . 9) (#\n . 10) (#\v . 11)
      (#\f . 12) (#\r . 13) (#\e . 27) (#\" . 34) (#\/ . 47) (#\\ . 92)
      (#\N . #x85) (#\_ . #xa0) (#\L . #x2028) (#\P . #x2029)
      (#\Space . 32) (#\Tab . 9))
    "[62] c-ns-esc-char: escape character → char code, for reading (the
     parser's CASE is built from it) and writing (letters come first, so a
     tab writes as \\t). \\x, \\u, \\U and the escaped break are code."))

(defun %write-escape (c stream)
  "Write C as its backslash escape from +DOUBLE-QUOTED-ESCAPES+."
  (write-char #\\ stream)
  (write-char (car (rassoc (char-code c) +double-quoted-escapes+)) stream))

(defun %event-escape (s)
  "S as yaml-test-suite event text: \\\\ \\0 \\b \\n \\r \\t escaped."
  (with-output-to-string (o)
    (loop for c across s
          do (if (member c '(#\\ #\Nul #\Backspace #\Newline #\Return #\Tab))
                 (%write-escape c o)
                 (write-char c o)))))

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
  (multiple-value-call #'format-event-slots (yaml-event-values event) stream))

(defun format-event-at (events i &optional (stream *standard-output*))
  (multiple-value-call #'format-event-slots (event-values events i) stream))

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

(defun %unsupported-value (value)
  "Signal YAML-UNSUPPORTED-VALUE-ERROR for VALUE; USE-VALUE returns a stand-in."
  (restart-case
      (error 'yaml-unsupported-value-error
             :datum value
             :message (format nil "cannot encode ~S as YAML" value))
    (use-value (replacement)
      :report "Write another value in its place."
      :interactive (lambda () (list (eval (read *query-io*))))
      replacement)))

(defun %write-float (x stream &key (non-finite :yaml))
  "Write X so the Core schema reads it back as a float: shortest digits
for its own format (a SINGLE-FLOAT prints as 1.5, not 1.5f0;
yaml-protocol#10), always a `.', and a signed exponent (1.0e+20, which
YAML 1.1 readers need).  Infinities and NaN are .inf / -.inf / .nan;
NON-FINITE :error signals YAML-ENCODE-ERROR instead (JSON has none)."
  (let ((special (json-protocol:float-special x)))
    (cond
      (special
       (when (eq non-finite :error)
         (error 'yaml-encode-error
                :message (format nil "cannot encode ~A as JSON"
                                 (if (eq special :nan) "NaN" "infinity"))))
       (write-string (ecase special
                       (:nan ".nan")
                       (:infinity ".inf")
                       (:-infinity "-.inf"))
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
            (write-string text stream :start (1+ e)))))))))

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

(defvar *merged-keys* nil
  "NIL, or an EQ hash-table: mapping → EQUAL set of the keys `<<' put there.
   Bound per decode / compose-events.")

(defun merge-mapping (dest src)
  "YAML merge key <<. Existing keys win; in a sequence of mappings an
   earlier one wins over a later one (yaml.org/type/merge.html). Keys merged
   in are noted in *MERGED-KEYS*: an explicit key later replaces them
   without counting as a repeat."
  (let ((src (%unmark src)))
    (cond
      ((hash-table-p src)
       (dolist (k (%ordered-keys src))
         (unless (nth-value 1 (gethash k dest))
           (%note-new-key dest k)
           (when *merged-keys*
             (setf (gethash k (or (gethash dest *merged-keys*)
                                  (setf (gethash dest *merged-keys*)
                                        (make-hash-table :test #'equal))))
                   t))
           ;; A member's own anchor is not announced again in the copy.
           (setf (gethash k dest)
                 (let ((v (gethash k src)))
                   (if (%anchored-p v) (%anchored-node v) v))))))
      ((typep src 'yaml-sequence)
       (loop for item across src
             do (merge-mapping dest item)))
      (t (error 'yaml-parse-error :message "<< merge value must be a mapping")))))

(defvar +merge-key+ (make-symbol "<<")
  "Composer stand-in for a plain `<<' mapping key (the merge key).")

(defparameter +merge-tag+ (concatenate 'string +yaml-org-tag-prefix+ "merge"))

(defun %merge-key-scalar-p (value tag style)
  "YAML merge key: a plain, untagged `<<' (or one tagged !!merge)."
  (and (equal value "<<")
       (or (and (null tag) (eq style :plain))
           (equal tag +merge-tag+))))

(defun %store-entry (ht k val)
  "Store VAL under K in mapping HT. A repeated K goes through
   JSON-PROTOCOL:STORE-MEMBER with *JSON-DUPLICATE-KEYS* (:backend and :last:
   last wins; :first; :error signals YAML-DUPLICATE-KEY-ERROR, with
   CONTINUE and USE-VALUE passed on to STORE-MEMBER's). A key `<<' merged in
   is replaced and is no repeat."
  (cond
    ((not (nth-value 1 (gethash k ht)))
     (%note-new-key ht k)
     (setf (gethash k ht) val))
    ((let ((merged (and *merged-keys* (gethash ht *merged-keys*))))
       (and merged (remhash k merged)))
     (setf (gethash k ht) val))
    (t
     (handler-bind ((json-protocol:json-duplicate-name-error
                      (lambda (e)
                        (unless (typep e 'yaml-duplicate-key-error)
                          (restart-case
                              (error 'yaml-duplicate-key-error
                                     :name k :cause e
                                     :message (format nil "duplicate mapping key ~S" k))
                            (continue ()
                              :report "Keep the first value."
                              (invoke-restart (find-restart 'continue e)))
                            (use-value (value)
                              :report "Store another value."
                              (invoke-restart (find-restart 'use-value e) value)))))))
       (json-protocol:store-member ht k val json-protocol:*json-duplicate-keys*)))))

(defun assign-map-entry (ht key val)
  "KEY is +MERGE-KEY+ only for a plain, untagged `<<' key: that merges.
A quoted \"<<\" is an ordinary string key (yaml-protocol#10)."
  (if (eq key +merge-key+)
      (merge-mapping ht val)
      (%store-entry ht (stringify-key key) val)))

(defmacro with-key-mark ((position &optional text) &body body)
  "Run BODY (storing a mapping entry). Under :DUPLICATE-KEYS :ERROR a
   YAML-DUPLICATE-KEY-ERROR gets POSITION, the repeated key's start (in TEXT
   when given; else the parser fills line and column)."
  (let ((pos (gensym "POS")) (fn (gensym "BODY")))
    `(let ((,pos ,position))
       (flet ((,fn () ,@body))
         (if (and ,pos (eq json-protocol:*json-duplicate-keys* :error))
             (handler-bind ((yaml-duplicate-key-error
                              (lambda (e) (mark-parse-error e ,text ,pos))))
               (,fn))
             (,fn))))))

;;; Explicit Core schema scalar tags: resolved tag -> function of the
;;; scalar text giving (values VALUE FITS-P).
(defun %core-tag (name)
  (concatenate 'string +yaml-org-tag-prefix+ name))

(defun %resolve-str (s) (values s t))

(defun %resolve-null (s)
  (values :null (or (zerop (length s)) (%spelled-p s +null-spellings+))))

(defun %resolve-bool (s)
  (cond ((%spelled-p s +true-spellings+) (values t t))
        ((%spelled-p s +false-spellings+) (values nil t))
        (t (values nil nil))))

(defun %resolve-int (s)
  (let ((v (%core-integer s)))
    (values v (and v t))))

(defun %resolve-float (s)
  "Core float, or a decimal integer read as a float (the float regex of
   10.3.2 takes `1')."
  (let ((v (or (%core-float s)
               (let ((start (if (and (plusp (length s)) (find (char s 0) "+-")) 1 0)))
                 (and (< start (length s))
                      (%all-digits-p s start (length s))
                      (%read-decimal-float s))))))
    (values v (and v t))))

(defparameter +core-scalar-resolvers+
  (list (cons "!" #'%resolve-str)       ; [100] c-non-specific-tag → str
        (cons (%core-tag "str") #'%resolve-str)
        (cons (%core-tag "null") #'%resolve-null)
        (cons (%core-tag "bool") #'%resolve-bool)
        (cons (%core-tag "int") #'%resolve-int)
        (cons (%core-tag "float") #'%resolve-float))
  "Core schema scalar tags and their resolvers.")

(defun %collection-tag-p (tag)
  (or (string= tag (%core-tag "seq")) (string= tag (%core-tag "map"))))

(defun %collection-node (tag kind container node)
  "NODE when TAG may stand on a collection of KIND (:seq / :map): none, `!',
   a kept tag or the matching !!seq / !!map. Else YAML-TAG-ERROR (CONTINUE
   keeps CONTAINER, USE-VALUE supplies the node)."
  (if (or (null tag)
          (string= tag "!")
          (%kept-tag-p tag)
          (string= tag (%core-tag (if (eq kind :seq) "seq" "map"))))
      node
      (%tag-failure tag nil container
                    (format nil "tag ~A on a ~(~A~)" tag
                            (if (eq kind :seq) "sequence" "mapping")))))

(defun %resolve-scalar-raw (raw tag style)
  "RAW under TAG: a Core scalar tag resolves through its table entry; text
   that does not fit, or !!seq / !!map on a scalar, signals YAML-TAG-ERROR
   (CONTINUE keeps the untagged value, USE-VALUE supplies one). No tag takes
   the plain rule for a plain scalar."
  (let* ((raw (or raw ""))
         (resolver (and tag (cdr (assoc tag +core-scalar-resolvers+ :test #'string=))))
         (untagged (if (eq style :plain) (resolve-plain raw) raw)))
    (cond
      (resolver
       (multiple-value-bind (value fits) (funcall resolver raw)
         (if fits
             value
             (%tag-failure tag nil raw
                           (format nil "~S does not fit tag ~A" raw tag)))))
      ((and tag (%collection-tag-p tag))
       (%tag-failure tag nil untagged
                     (format nil "collection tag ~A on scalar ~S" tag raw)))
      (t untagged))))

(defun compose-events (events &key all (tags *yaml-tags*) (ordered *decode-ordered*)
                                (duplicate-keys json-protocol:*json-duplicate-keys*))
  "Build Lisp values from an event stream (YAML-EVENTS or boxed YAML-EVENT).
   Aliases are EQ to the anchored object. Collections are registered
   before they are filled so cycles work. ALL true → vector of documents.
   → (values TYPED RAW), as DECODE (TAGS: the tag registry, ORDERED:
   mappings as alists in key order, DUPLICATE-KEYS: as DECODE)."
  (let ((*key-order* (and ordered (make-hash-table :test #'eq)))
        (json-protocol:*json-duplicate-keys* duplicate-keys)
        (*merged-keys* (make-hash-table :test #'eq)))
    (%compose-events events all tags)))

(defun %compose-events (events all tags)
  "Feed EVENTS to the live composer DECODE uses, checking the stream shape
   the parser guarantees (one +STR first, nodes only inside a document)."
  (let* ((packed-p (yaml-events-p events))
         (events (if (or packed-p (vectorp events)) events (coerce events 'vector)))
         (n (if packed-p (yaml-events-count events) (length events)))
         (live (make-live-composer))
         (in-doc nil))
    (flet ((bad (fmt &rest args)
             (error 'yaml-parse-error :message (apply #'format nil fmt args))))
      (dotimes (i n (when (or in-doc (zerop n)) (bad "unexpected end of event stream")))
        (multiple-value-bind (kind implicit flow-p anchor tag style value)
            (if packed-p
                (event-values events i)
                (yaml-event-values (aref events i)))
          (declare (ignore implicit flow-p))
          (cond
            ((zerop i)
             (unless (eq kind :stream-start)
               (bad "expected STREAM-START got ~A" kind)))
            ((eq kind :stream-start) (bad "unexpected event ~A" kind))
            ((eq kind :stream-end)
             (when in-doc (bad "expected DOCUMENT-END got ~A" kind))
             (return))
            ((eq kind :document-start)
             (when in-doc (bad "expected DOCUMENT-END got ~A" kind))
             (setf in-doc t)
             (live-doc-start live))
            ((not in-doc) (bad "unexpected event ~A" kind))
            ((eq kind :document-end)
             (setf in-doc nil)
             (live-doc-end live))
            (t (live-emit live kind anchor tag (or style :plain) value))))))
    (multiple-value-bind (docs tagged-p) (live-result live :all t)
      (finish-documents (coerce docs 'list) tagged-p tags all))))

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
  ;; Text position where PENDING-KEY starts (NIL: unknown).
  key-start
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
  (depth 0 :type fixnum)
  (tagged-p nil)
  ;; *COMPOSE-REFERENCES* at creation: place reference markers.
  (references-p nil)
  ;; Text position of the node the parser is on (NIL from COMPOSE-EVENTS).
  (node-start nil))

(defun make-live-composer (&optional (hint 16))
  (%make-live-composer :anchors (make-hash-table :test #'equal :size 8)
                       :hint (max 8 hint)
                       :references-p *compose-references*))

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
       (unless (eq (live-composer-root live) :empty)
         (error 'yaml-parse-error :message "more than one node in a document"))
       (setf (live-composer-root live) object))
      ((eq (lframe-kind frame) :seq)
       (vector-push-extend object (lframe-container frame)))
      (t
       (if (lframe-want-key frame)
           (setf (lframe-pending-key frame) object
                 (lframe-key-start frame) (live-composer-node-start live)
                 (lframe-want-key frame) nil)
           (progn
             (with-key-mark ((lframe-key-start frame))
               (assign-map-entry (lframe-container frame)
                                 (lframe-pending-key frame)
                                 object))
             (setf (lframe-want-key frame) t
                   (lframe-pending-key frame) nil
                   (lframe-key-start frame) nil))))))
  object)

(defun %mark (live object anchor)
  "OBJECT, or an %ANCHORED around it when LIVE places reference markers and
   the anchored OBJECT goes to a node slot."
  (if (and anchor (live-composer-references-p live) (live-node-slot-p live))
      (%anchored anchor object)
      object))

(defun live-node-slot-p (live)
  "The next node goes to a root, a sequence item or a mapping value: not a
   key, not the value of a `<<' key."
  (let ((frame (car (live-composer-stack live))))
    (or (null frame)
        (eq (lframe-kind frame) :seq)
        (and (not (lframe-want-key frame))
             (not (eq (lframe-pending-key frame) +merge-key+))))))

(defun live-doc-start (live)
  (clrhash (live-composer-anchors live))
  (setf (live-composer-root live) :empty
        (live-composer-stack live) nil
        (live-composer-depth live) 0))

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
        (live-place live
                    (%mark live
                           (live-bind live
                                      (if (%kept-tag-p tag)
                                          (progn (setf (live-composer-tagged-p live) t)
                                            (make-yaml-tagged tag (or value "") style))
                                          (%resolve-scalar-raw value tag style))
                                      anchor)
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
    (live-place live (if (and (live-composer-references-p live) (live-node-slot-p live))
                         (%reference name val)
                         val))))

(defun live-open (live kind container node anchor)
  "Bind and place NODE (CONTAINER, possibly tagged), then push its frame.
   The value of a pending `<<' key is merged when it closes, not placed.
   Past *YAML-MAX-DEPTH* signals YAML-PARSE-LIMIT-ERROR (hand-built
   streams too)."
  (let ((depth (incf (live-composer-depth live)))
        (max *yaml-max-depth*))
    (when (and max (> depth max))
      (%nesting-limit-error max)))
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
        (live-place live (%mark live node anchor)))
    (push frame (live-composer-stack live))))

(defun live-close (live kind)
  (let ((frame (car (live-composer-stack live))))
    (unless (and frame (eq (lframe-kind frame) kind))
      (error 'yaml-parse-error
             :message (if (eq kind :seq) "unexpected -SEQ" "unexpected -MAP")))
    (unless (lframe-want-key frame)
      (error 'yaml-parse-error :message "mapping key without a value"))
    (pop (live-composer-stack live))
    (decf (live-composer-depth live))
    (when (lframe-merge-into frame)
      (merge-mapping (lframe-merge-into frame) (lframe-node frame)))))

(defun live-seq-start (live anchor tag)
  (let ((items (make-array (live-composer-hint live)
                           :adjustable t :fill-pointer 0)))
    (live-open live :seq items
               (%collection-node tag :seq items (live-tag-node live tag items))
               anchor)))

(defun live-seq-end (live)
  (live-close live :seq))

(defun live-map-start (live anchor tag)
  (let ((ht (make-hash-table :test #'equal :size (live-composer-hint live))))
    (live-open live :map ht
               (%collection-node tag :map ht (live-tag-node live tag ht))
               anchor)))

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
