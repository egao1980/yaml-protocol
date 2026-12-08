(in-package #:yaml-protocol)

;;; YAML 1.2 emitter. :block is default. :json is JSON-schema YAML (no anchors).
;;; Cycles / shared objects: two-pass. Count by EQ, assign ids, then emit
;;; with a visited set — first time &id, later *id. :json errors on a cycle.

(defvar *emit-ctx* nil)

(defvar *emit-tags* nil
  "Tag registry for this encode (registered types are written with a tag).")

(defvar *emit-views* nil
  "EQ cache: object → (tag . content), so an encoder runs once per object.")

(defun %tag-view (value)
  "→ (values TAG CONTENT) for a YAML-TAGGED or an object of a type
registered in *EMIT-TAGS*; NIL for anything else."
  (cond
    ((yaml-tagged-p value)
     (values (yaml-tagged-tag value) (yaml-tagged-value value)))
    ((or (null *emit-tags*)
         (null (yaml-tag-registry-by-type *emit-tags*))
         (typep value '(or string number symbol hash-table fset:map vector cons)))
     nil)
    (t
     (let ((hit (and *emit-views* (gethash value *emit-views*))))
       (if hit
           (values (car hit) (cdr hit))
           (let ((entry (%encoder-for value *emit-tags*)))
             (when entry
               (multiple-value-bind (content tag)
                   (funcall (yaml-tag-entry-encode entry) value)
                 (let ((tag (if tag (normalize-tag tag) (yaml-tag-entry-tag entry))))
                   (when *emit-views*
                     (setf (gethash value *emit-views*) (cons tag content)))
                   (values tag content))))))))))

(defun %tag-view-p (value)
  (and (%tag-view value) t))

(defun %tagged-plain-p (s)
  "S can follow a tag as a plain scalar: the tag fixes its type, so only
the syntax matters (no Core / YAML 1.1 resolution check)."
  (and (plusp (length s))
       (not (find-if #'%plain-forbidden-char-p s))
       (not (%plain-blank-p (char s 0)))
       (not (%plain-blank-p (char s (1- (length s)))))
       (not (%plain-bad-start-p s))))

(defstruct emit-ctx
  (ids (make-hash-table :test #'eq))
  (emitted (make-hash-table :test #'eq)))

(defun %container-p (value)
  (or (%map-p value)
      (and (vectorp value) (not (stringp value)))
      (consp value)
      (%tag-view-p value)))

(defun %nonempty-container-p (value)
  (cond
    ((%map-p value) (plusp (%map-count value)))
    ((and (vectorp value) (not (stringp value))) (plusp (length value)))
    ((consp value) t)
    (t nil)))

(defun %cycle-safe-alist-p (list)
  (let ((seen (make-hash-table :test #'eq)))
    (loop for cell = list then (cdr cell)
          while (consp cell)
          do (when (gethash cell seen)
               (return-from %cycle-safe-alist-p nil))
             (setf (gethash cell seen) t)
             (let ((pair (car cell)))
               (unless (and (consp pair)
                            (or (stringp (car pair)) (symbolp (car pair))))
                 (return-from %cycle-safe-alist-p nil)))
          finally (return (null cell)))))

(defun %walk-count (value counts)
  (unless (%container-p value)
    (return-from %walk-count))
  (let ((n (incf (gethash value counts 0))))
    (when (= n 1)
      (cond
        ((%tag-view-p value)
         (%walk-count (nth-value 1 (%tag-view value)) counts))
        ((hash-table-p value)
         (maphash (lambda (k v)
                    (%walk-count k counts)
                    (%walk-count v counts))
                  value))
        ((fset:map? value)
         (fset:do-map (k v value)
           (%walk-count k counts)
           (%walk-count v counts)))
        ((and (vectorp value) (not (stringp value)))
         (loop for i from 0 below (length value)
               do (%walk-count (aref value i) counts)))
        ((%cycle-safe-alist-p value)
         ;; Emitted as a mapping: the values are the nodes, not the pairs.
         (dolist (pair value)
           (%walk-count (cdr pair) counts)))
        ((consp value)
         (let ((seen (make-hash-table :test #'eq)))
           (loop for cell = value then (cdr cell)
                 while (consp cell)
                 until (gethash cell seen)
                 do (setf (gethash cell seen) t)
                    (%walk-count (car cell) counts)
                 finally (when (and cell (not (consp cell)))
                           (%walk-count cell counts)))))))))

(defun %make-emit-ctx (root)
  (let ((counts (make-hash-table :test #'eq))
        (ids (make-hash-table :test #'eq))
        (n 0))
    (%walk-count root counts)
    (maphash (lambda (obj c)
               (when (>= c 2)
                 (incf n)
                 (setf (gethash obj ids) (format nil "id~D" n))))
             counts)
    (make-emit-ctx :ids ids :emitted (make-hash-table :test #'eq))))

(defun %anchor-id (value)
  (and *emit-ctx* (gethash value (emit-ctx-ids *emit-ctx*))))

(defun %already-emitted-p (value)
  (and *emit-ctx* (gethash value (emit-ctx-emitted *emit-ctx*))))

(defun %mark-emitted (value)
  (when *emit-ctx*
    (setf (gethash value (emit-ctx-emitted *emit-ctx*)) t)))

(defun %emit-inline-p (value)
  (or (not (%nonempty-container-p value))
      (and (%anchor-id value) (%already-emitted-p value))))

;;; A tagged scalar keeps the style it was read in (#19): plain, 'single',
;;; "double", | literal or > folded.  Each candidate is parsed back and
;;; used only if it gives the same text; double-quoted always does.

(defun %scalar-reads-back-p (text content)
  "T when the document `!t TEXT' is one scalar whose value is CONTENT."
  (let ((events (handler-case (parse-events-from-string
                                ;; In the output a line break always follows.
                                (concatenate 'string "!t " text (string #\Newline)))
                  (error () nil))))
    (and events
         (let ((scalars 0) (value nil))
           (loop for i from 0 below (yaml-events-count events)
                 do (case (event-kind events i)
                      ((:sequence-start :mapping-start :alias)
                       (return-from %scalar-reads-back-p nil))
                      (:scalar (incf scalars)
                       (setf value (event-value events i)))))
           (and (= scalars 1) (equal value content))))))

(defun %render-single (content)
  (and (not (find #\Newline content))
       (not (find-if #'%nonprintable-char-p content))
       (with-output-to-string (o)
         (write-char #\' o)
         (loop for c across content
               do (if (char= c #\') (write-string "''" o) (write-char c o)))
         (write-char #\' o))))

(defun %block-body (content)
  "→ (values LINES CHOMP) for a block scalar, or NIL when one can't hold
CONTENT (no indentation indicator: a first line may not start blank)."
  (let* ((end (length (string-right-trim '(#\Newline) content)))
         (trailing (- (length content) end))
         (lines (uiop:split-string (subseq content 0 end) :separator '(#\Newline))))
    (and (plusp end)
         (not (find-if (lambda (c)
                         (and (char/= c #\Newline)
                              (or (%nonprintable-char-p c) (char= c #\Return))))
                       content))
         (not (%plain-blank-p (char (first lines) 0)))
         (values lines (case trailing (0 "-") (1 "") (t "+"))))))

(defun %render-block (content style indent)
  "| or > text with lines at INDENT (at least 2), or NIL."
  (multiple-value-bind (lines chomp) (%block-body content)
    (when lines
      (let ((pad (make-string (max indent 2) :initial-element #\Space))
            (trailing (- (length content)
                         (length (string-right-trim '(#\Newline) content)))))
        (with-output-to-string (o)
          (write-char (if (eq style :literal) #\| #\>) o)
          (write-string chomp o)
          (loop for (line . more) on lines
                do (write-char #\Newline o)
                   (if (string= line "")
                       nil
                       (progn (write-string pad o) (write-string line o)))
                   ;; Folded: after a text line, k content breaks are k
                   ;; empty lines (one break alone would fold to a space).
                   (when (and more (eq style :folded) (string/= line ""))
                     (write-char #\Newline o)))
          (when (> trailing 1)
            (dotimes (i (1- trailing)) (write-char #\Newline o))))))))

(defun %styled-scalar-text (content style indent)
  "CONTENT written in STYLE if it reads back the same, else NIL."
  (let ((text (case style
                (:plain (and (plusp (length content))
                             (not (find #\Newline content))
                             (not (find-if #'%nonprintable-char-p content))
                             (not (%plain-blank-p (char content 0)))
                             (not (%plain-blank-p (char content (1- (length content)))))
                             content))
                (:single (%render-single content))
                ((:literal :folded) (%render-block content style indent))
                (t nil))))
    (and text
         ;; Block text is checked at the root with its own indentation.
         (%scalar-reads-back-p text content)
         text)))

(defun %write-tagged-scalar (content style stream indent)
  (let ((text (or (and style (%styled-scalar-text content style indent))
                  (and (null style) (%tagged-plain-p content) content))))
    (if text
        (write-string text stream)
        (%emit-quoted content stream))))

(defun %write-tagged (value tag content stream indent)
  "`[&idN ]!tag' then the content: a scalar on the same line, a non-empty
collection on the next lines at INDENT."
  (let ((id (%anchor-id value)))
    (when id
      (format stream "&~A " id)
      (%mark-emitted value)))
  (write-string (tag-shorthand tag) stream)
  (cond
    ((%nonempty-container-p content)
     (write-char #\Newline stream)
     (%indent stream indent)
     (emit-block content stream indent :first t))
    ((stringp content)
     (write-char #\Space stream)
     (%write-tagged-scalar content
                           (and (yaml-tagged-p value) (yaml-tagged-style value))
                           stream indent))
    (t
     (write-char #\Space stream)
     (emit-block content stream indent :first t))))

(defun %complex-key-p (k)
  "A key written as `? key': a collection, or a tag on a collection."
  (multiple-value-bind (tag content) (%tag-view k)
    (if tag
        (not (or (stringp content) (not (%container-p content))))
        (and (%container-p k) t))))

(defun %key< (a b)
  "Scalar keys sorted by text, then `? ' keys in table order."
  (let ((ca (%complex-key-p a)) (cb (%complex-key-p b)))
    (cond ((and (not ca) (not cb))
           (string< (%key-text a) (%key-text b)))
          (t (and (not ca) cb)))))

(defun %key-text (k)
  (multiple-value-bind (tag content) (%tag-view k)
    (cond ((and tag (stringp content)) content)
          ((stringp k) k)
          (t (princ-to-string k)))))

(defun %write-key (k stream)
  "A mapping key: a string, a tagged scalar (`!tag text'), or its printed form."
  (multiple-value-bind (tag content) (%tag-view k)
    (cond
      ((and tag (stringp content))
       (write-string (tag-shorthand tag) stream)
       (write-char #\Space stream)
       (if (%tagged-plain-p content)
           (write-string content stream)
           (%emit-quoted content stream)))
      (tag
       ;; A non-string scalar (a number from an encoder); collections go `? '.
       (write-string (tag-shorthand tag) stream)
       (write-char #\Space stream)
       (emit-block content stream 0 :first t))
      (t
       (let ((ks (if (stringp k) k (princ-to-string k))))
         (if (%safe-plain-p ks)
             (write-string ks stream)
             (%emit-quoted ks stream)))))))

(defun %value-on-key-line-p (value)
  "T when a mapping VALUE starts on its key's line (`key: VALUE').
Scalars, empty containers and aliases fit on the line.  A first-seen
anchored container does too: `key: &idN' then %WRITE-ANCHOR breaks the
line.  Any other nested container goes below as `key:' + newline."
  (or (%emit-inline-p value)
      (and (%anchor-id value) t)))

(defun graph-cyclic-p (value &optional (visiting (make-hash-table :test #'eq)))
  "T if VALUE's object graph has a back-edge (EQ visited set)."
  (unless (%container-p value)
    (return-from graph-cyclic-p nil))
  (when (gethash value visiting)
    (return-from graph-cyclic-p t))
  (setf (gethash value visiting) t)
  (prog1
      (cond
        ((%tag-view-p value)
         (graph-cyclic-p (nth-value 1 (%tag-view value)) visiting))
        ((hash-table-p value)
         (loop for v being the hash-values of value
               thereis (graph-cyclic-p v visiting)))
        ((fset:map? value)
         (loop for (nil . v) in (%map-entries value nil)
               thereis (graph-cyclic-p v visiting)))
        ((and (vectorp value) (not (stringp value)))
         (loop for i from 0 below (length value)
               thereis (graph-cyclic-p (aref value i) visiting)))
        ((consp value)
         (let ((seen (make-hash-table :test #'eq)))
           (loop for cell = value then (cdr cell)
                 while (consp cell)
                 thereis (or (gethash cell seen)
                             (progn
                               (setf (gethash cell seen) t)
                               (graph-cyclic-p (car cell) visiting)))
                 finally (return (and cell (not (consp cell))
                                      (graph-cyclic-p cell visiting))))))
        (t nil))
    (remhash value visiting)))

(defun %plain-blank-p (c)
  (or (char= c #\Space) (char= c #\Tab)))

(defun %nonprintable-char-p (c)
  "C0/C1 controls (but tab), DEL, BOM, and the YAML 1.1 line breaks
NEL / LS / PS.  These are always written as escapes in a quoted scalar."
  (let ((code (char-code c)))
    (and (/= code 9)
         (or (< code #x20)
             (<= #x7f code #x9f)
             (= code #x2028) (= code #x2029) (= code #xfeff)))))

(defun %plain-forbidden-char-p (c)
  "Characters that never go into a plain scalar.  Flow indicators,
`:' and `#' anywhere is stricter than YAML 1.2 needs (only `: ' and
` #' break a plain scalar) but keeps flow context and old readers safe."
  (or (%nonprintable-char-p c)
      (find c ":#&*!|>'\"{}[],")))

(defun %plain-bad-start-p (s)
  "[126] ns-plain-first: S may not start with an indicator.  `-', `?'
and `:' are fine when a non-blank follows; `%', `@' and the backquote
never are.  `---' / `...' would read as document markers at the root."
  (let ((c (char s 0))
        (n (length s)))
    (or (find c "%@`")
        (and (find c "-?:")
             (or (= n 1) (%plain-blank-p (char s 1))))
        (and (>= n 3)
             (or (string= s "---" :end1 3)
                 (string= s "..." :end1 3))))))

(defun %yaml11-special-p (s)
  "T when a YAML 1.1 reader (PyYAML safe_load) would not read S as a
string: 1.1 booleans (yes/no/on/off; like PyYAML, not y/n, so `x' / `y'
keys stay plain), the `=' value and `<<' merge keys, and anything
number-like (1_000, 0b1, 017, 1e3, .5).  The number test is loose on
purpose: an optional sign, then a digit or `.', then only digits, hex
letters, `_', `.', `+', `-', `x' / `o'."
  (or (member s '("yes" "Yes" "YES" "no" "No" "NO"
                  "on" "On" "ON" "off" "Off" "OFF" "=" "<<")
              :test #'string=)
      (let* ((start (if (find (char s 0) "+-") 1 0))
             (n (length s)))
        (and (< start n)
             (or (digit-char-p (char s start))
                 (char= (char s start) #\.))
             (some #'digit-char-p s)
             (every (lambda (c)
                      (or (digit-char-p c 16) (find c "_.+-xXoO")))
                    (subseq s start))))))

(defun %safe-plain-p (s)
  "T when S can be written as a plain scalar and read back as the same
string, by this decoder (YAML 1.2 Core) and by YAML 1.1 readers such as
PyYAML (yaml-protocol#10).  Over-quoting is safe; under-quoting is not."
  (and (plusp (length s))
       (not (find-if #'%plain-forbidden-char-p s))
       (not (%plain-blank-p (char s 0)))
       (not (%plain-blank-p (char s (1- (length s)))))
       (not (%plain-bad-start-p s))
       (not (%yaml11-special-p s))
       (stringp (resolve-plain s))))

(defun %emit-quoted (s stream)
  "Double-quoted scalar.  Non-printables go out as \\uXXXX, which YAML
and JSON both read, so :json output stays valid JSON."
  (write-char #\" stream)
  (loop for c across s
        do (case c
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Return (write-string "\\r" stream))
             (#\Tab (write-string "\\t" stream))
             (t (if (%nonprintable-char-p c)
                    (format stream "\\u~4,'0X" (char-code c))
                    (write-char c stream)))))
  (write-char #\" stream))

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

(defun %indent (stream n)
  (dotimes (i n)
    (write-char #\Space stream)))

(defun %write-anchor (value stream indent)
  (let ((id (%anchor-id value)))
    (when id
      (format stream "&~A" id)
      (%mark-emitted value)
      (if (%nonempty-container-p value)
          (progn
            (write-char #\Newline stream)
            (%indent stream indent))
          (write-char #\Space stream))
      t)))

(defun %write-alias (value stream)
  (format stream "*~A" (%anchor-id value)))

(defun emit-block (value stream &optional (indent 0) &key (first t))
  (unless *emit-ctx*
    (let ((*emit-ctx* (%make-emit-ctx value)))
      (return-from emit-block
        (emit-block value stream indent :first first))))
  (when (and (%container-p value) (%anchor-id value) (%already-emitted-p value))
    (%write-alias value stream)
    (return-from emit-block))
  (multiple-value-bind (tag content) (%tag-view value)
    (when tag
      (%write-tagged value tag content stream indent)
      (return-from emit-block)))
  (cond
    ((eq value :null)
     (write-string "null" stream))
    ((eq value t)
     (write-string "true" stream))
    ((null value)
     (write-string "false" stream))
    ((stringp value)
     (if (%safe-plain-p value)
         (write-string value stream)
         (%emit-quoted value stream)))
    ((integerp value)
     (princ value stream))
    ((floatp value)
     (%write-float value stream))
    ((%map-p value)
     ;; #21: a hash-table is unordered (keys sorted); a replay-map keeps its order.
     (%write-anchor value stream indent)
     (if (zerop (%map-count value))
         (write-string "{}" stream)
         (let ((entries (%map-entries value #'%key<)))
           (loop for (k . v) in entries
                 for i from 0
                 do (unless (and first (zerop i))
                      (write-char #\Newline stream)
                      (%indent stream indent))
                    ;; #19: a collection key (tagged or not) is `? key'
                    ;; with its `:' on the next line, as PyYAML writes it.
                    (if (%complex-key-p k)
                        (progn
                          (write-string "? " stream)
                          (emit-block k stream (+ indent 2) :first t)
                          (write-char #\Newline stream)
                          (%indent stream indent))
                        (%write-key k stream))
                    (progn
                      ;; yaml-protocol#7: the separating space belongs to a
                      ;; value on the key's line, never before a line break.
                      (write-char #\: stream)
                      (if (%value-on-key-line-p v)
                          (progn
                            (write-char #\Space stream)
                            (emit-block v stream (+ indent 2) :first t))
                          (progn
                            (write-char #\Newline stream)
                            (%indent stream (+ indent 2))
                            (emit-block v stream (+ indent 2) :first t))))))))
    ((and (vectorp value) (not (stringp value)))
     (%write-anchor value stream indent)
     (if (zerop (length value))
         (write-string "[]" stream)
         (loop for i from 0 below (length value)
               do (unless (and first (zerop i))
                    (write-char #\Newline stream)
                    (%indent stream indent))
                  (write-string "- " stream)
                  (emit-block (aref value i) stream (+ indent 2) :first t))))
    ((and (consp value) (%cycle-safe-alist-p value))
     ;; A shared alist is still a mapping (#9): the fresh table takes over
     ;; its anchor, and the alist counts as emitted so later references
     ;; (including ones inside its own values) become aliases.
     (let ((ht (%alist-to-ht value))
           (id (%anchor-id value)))
       (when id
         (setf (gethash ht (emit-ctx-ids *emit-ctx*)) id)
         (%mark-emitted value))
       (emit-block ht stream indent :first first)))
    ((consp value)
     (%write-anchor value stream indent)
     (let ((seen (make-hash-table :test #'eq))
           (i 0))
       (loop for cell = value then (cdr cell)
             while (consp cell)
             until (gethash cell seen)
             do (setf (gethash cell seen) t)
                (unless (and first (zerop i))
                  (write-char #\Newline stream)
                  (%indent stream indent))
                (write-string "- " stream)
                (emit-block (car cell) stream (+ indent 2) :first t)
                (incf i)
             finally (when (and cell (not (consp cell)))
                       (write-char #\Newline stream)
                       (%indent stream indent)
                       (write-string "- " stream)
                       (emit-block cell stream (+ indent 2) :first t)))))
    (t
     (error 'yaml-encode-error
            :message (format nil "cannot encode ~S as YAML" value)))))

(defun %alist-to-ht (alist)
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (pair alist ht)
      (setf (gethash (if (stringp (car pair))
                         (car pair)
                         (string-downcase (string (car pair))))
                     ht)
            (cdr pair)))))

(defun %json-key (k)
  (multiple-value-bind (tag content) (%tag-view k)
    (cond ((and tag (stringp content)) content)
          ((stringp k) k)
          (t (string-downcase (string k))))))

(defun emit-json (value stream &optional (visiting (make-hash-table :test #'eq)))
  "JSON-schema YAML (flow). No anchors, no tags (a tagged node writes its
content). Cycle → yaml-encode-error."
  (multiple-value-bind (tag content) (%tag-view value)
    (when tag
      (return-from emit-json (emit-json content stream visiting))))
  (when (%container-p value)
    (when (gethash value visiting)
      (error 'yaml-encode-error
             :message "cycle cannot be encoded as :json (no anchors)"))
    (setf (gethash value visiting) t))
  (cond
    ((eq value :null)
     (write-string "null" stream))
    ((eq value t)
     (write-string "true" stream))
    ((null value)
     (write-string "false" stream))
    ((stringp value)
     (%emit-quoted value stream))
    ((integerp value)
     (princ value stream))
    ((floatp value)
     (%write-float value stream :non-finite :error))
    ((%map-p value)
     (write-char #\{ stream)
     (let ((entries (%map-entries value (lambda (a b)
                                          (string< (%json-key a) (%json-key b))))))
       (loop for (k . v) in entries
             for i from 0
             do (unless (zerop i)
                  (write-char #\, stream))
                (%emit-quoted (%json-key k) stream)
                (write-char #\: stream)
                (emit-json v stream visiting)))
     (write-char #\} stream))
    ((and (vectorp value) (not (stringp value)))
     (write-char #\[ stream)
     (loop for i from 0 below (length value)
           do (unless (zerop i)
                (write-char #\, stream))
              (emit-json (aref value i) stream visiting))
     (write-char #\] stream))
    ((and (consp value) (%cycle-safe-alist-p value))
     (emit-json (%alist-to-ht value) stream visiting))
    ((consp value)
     (write-char #\[ stream)
     (let ((seen (make-hash-table :test #'eq))
           (i 0))
       (loop for cell = value then (cdr cell)
             while (consp cell)
             until (gethash cell seen)
             do (setf (gethash cell seen) t)
                (unless (zerop i)
                  (write-char #\, stream))
                (emit-json (car cell) stream visiting)
                (incf i)))
     (write-char #\] stream))
    (t
     (error 'yaml-encode-error
            :message (format nil "cannot encode ~S as YAML" value))))
  (when (%container-p value)
    (remhash value visiting)))
