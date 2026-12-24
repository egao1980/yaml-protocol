(in-package #:yaml-protocol)

;;; Native YAML 1.2.2 event parser. No FFI. Events are the parse product.
;;; Functions are spec productions (https://yaml.org/spec/1.2.2/). [n] is
;;; the 1.2.2 production number. Structure follows spec chapters 5–9.
;;;
;;; Parameters: indent n, context via :flow / :key
;;;   :flow nil + :key nil        → block-in / block-out
;;;   :key :implicit              → block-key / flow-key (one-line)
;;;   :flow t                     → flow-in / flow-out
;;; Chomp t ∈ {strip, clip, keep}.
;;; Prefixes: c- indicator, s- space, ns- non-space, b- break, l- line,
;;; nb- non-break, e- empty.

;;; Cursor mark is libyaml `yaml_mark_t` / SKIP: column lives on the
;;; cursor and updates as we consume. Scanning back to the last LF on
;;; every indent check is O(line) and O(n²) on one-line flow (go-yaml
;;; `skip`, libyaml `SKIP` / `SKIP_LINE`). We only reset column on
;;; `#\Newline` — same as the old backward scan (CR does not start a line).

(defstruct (ys (:constructor %make-ys))
  (text "" :type simple-string)
  (pos 0 :type fixnum)
  (col 0 :type fixnum)
  (len 0 :type fixnum)
  (events nil)
  (buf (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)
       :type (array character (*)))
  (live nil)
  (tag-handles nil)
  (parent-indent -1 :type fixnum)
  (yaml-directive-p nil))

(defun %simple-text (text)
  (let ((text (or text "")))
    (if (simple-string-p text) text (copy-seq text))))

(defun make-ys (text)
  (let ((text (%simple-text text)))
    (%make-ys :text text :pos 0 :col 0 :len (length text)
              :events (make-array 448 :adjustable t :fill-pointer 0)
              :buf (make-array 256 :element-type 'character
                               :adjustable t :fill-pointer 0)
              :tag-handles (make-hash-table :test #'equal))))
(defun take-events (ys)
  "Return packed YAML-EVENTS. Copy used slots so YS can reuse the buffer."
  (let* ((evs (ys-events ys))
         (n (fill-pointer evs))
         (count (truncate n +ev-stride+))
         (data (make-array n)))
    (declare (type fixnum n count))
    (replace data evs :end1 n :end2 n)
    (setf (fill-pointer evs) 0)
    (%yaml-events data count)))

(declaim (inline ys-buf-clear ys-buf-push ys-buf-take ys-buf-nspaces ys-buf-append))

(defun ys-buf-clear (ys)
  (setf (fill-pointer (ys-buf ys)) 0))

(defun ys-buf-push (ys c)
  (declare (type character c) (optimize (speed 3) (safety 1)))
  (let ((buf (ys-buf ys)))
    (declare (type (array character (*)) buf))
    (vector-push-extend c buf)))

(defun ys-buf-nspaces (ys n)
  (declare (type fixnum n) (optimize (speed 3) (safety 1)))
  (let ((buf (ys-buf ys)))
    (declare (type (array character (*)) buf))
    (dotimes (i n)
      (vector-push-extend #\Space buf))))

(defun ys-buf-append (ys text start end)
  (declare (type simple-string text) (type fixnum start end)
           (optimize (speed 3) (safety 1)))
  (let* ((buf (ys-buf ys))
         (n (the fixnum (- end start)))
         (fp (fill-pointer buf))
         (need (the fixnum (+ fp n)))
         (dim (array-dimension buf 0)))
    (declare (type (array character (*)) buf)
             (type fixnum fp need dim))
    (when (> need dim)
      (adjust-array buf (max need (the fixnum (* 2 dim)))))
    (setf (fill-pointer buf) need)
    (replace buf text :start1 fp :start2 start :end2 end)))

(defun ys-buf-take (ys)
  (let* ((buf (ys-buf ys))
         (n (fill-pointer buf)))
    (if (zerop n)
        ""
        (subseq buf 0 n))))

(defun %text-slice (text start end)
  "Displaced slice of TEXT. Empty → \"\" (do not keep the source alive)."
  (declare (type string text) (type fixnum start end))
  (if (= start end)
      ""
      (make-array (- end start)
                  :element-type (array-element-type text)
                  :displaced-to text
                  :displaced-index-offset start)))

(defun reset-tag-handles (ys)
  (let ((ht (ys-tag-handles ys)))
    (clrhash ht)
    (setf (ys-yaml-directive-p ys) nil
          (gethash "!" ht) "!"
          (gethash "!!" ht) "tag:yaml.org,2002:")))

(declaim (inline ys-eof-p ys-peek ys-next ys-column ys-goto ys-backup
                 s-space-p s-tab-p s-white-p b-break-p ns-char-p
                 c-flow-indicator-p))

(defun ys-eof-p (ys)
  (declare (type ys ys) (optimize (speed 3) (safety 1)))
  (>= (ys-pos ys) (ys-len ys)))

(defun ys-peek (ys &optional (n 0))
  (declare (type ys ys) (type fixnum n)
           (optimize (speed 3) (safety 1)))
  (let ((i (the fixnum (+ (ys-pos ys) n))))
    (when (< i (ys-len ys))
      (schar (ys-text ys) i))))

(defun ys-next (ys)
  "libyaml SKIP: advance index; column++ unless the char is a line break
   (LF or CR, so a lone CR ends a line too; yaml-protocol#58): column = 0."
  (declare (type ys ys) (optimize (speed 3) (safety 1)))
  (let ((pos (ys-pos ys)))
    (declare (type fixnum pos))
    (when (< pos (ys-len ys))
      (let ((c (schar (ys-text ys) pos)))
        (setf (ys-pos ys) (the fixnum (1+ pos)))
        (if (or (char= c #\Newline) (char= c #\Return))
            (setf (ys-col ys) 0)
            (incf (ys-col ys)))
        c))))

(defun ys-column (ys)
  (ys-col ys))

(defun ys-goto (ys pos col)
  "Restore a saved mark (libyaml marks stack / simple-key rewind)."
  (declare (type ys ys) (type fixnum pos col)
           (optimize (speed 3) (safety 1)))
  (setf (ys-pos ys) pos
        (ys-col ys) col)
  pos)

(defun ys-backup (ys n)
  "Rewind N characters that did not include a newline."
  (declare (type ys ys) (type fixnum n))
  (decf (ys-pos ys) n)
  (decf (ys-col ys) n))

(defun emit-packed (ys kind implicit flow-p anchor tag style value)
  "SoA-style: +EV-STRIDE+ slots per event in ys-events. take-events copies
   the used slots."
  (declare (type ys ys) (optimize (speed 3) (safety 1)))
  (let* ((evs (ys-events ys))
         (fp (fill-pointer evs))
         (need (the fixnum (+ fp +ev-stride+)))
         (dim (array-dimension evs 0)))
    (declare (type fixnum fp need dim))
    (when (> need dim)
      (adjust-array evs (max need (the fixnum (* 2 dim)))))
    (%pack-event evs fp kind implicit flow-p anchor tag style value)
    (setf (fill-pointer evs) need)))

(defun emit-event (ys kind implicit flow-p anchor tag style value)
  "Positional emit. Live compose never builds events. parse-events returns
   packed YAML-EVENTS (box-events is opt-in)."
  (declare (type ys ys) (optimize (speed 3) (safety 1)))
  (let ((anchor (and (stringp anchor) (plusp (length anchor)) anchor))
        (style (or style :plain))
        (live (ys-live ys)))
    (if live
        (live-emit live kind anchor tag style value)
        (emit-packed ys kind implicit flow-p anchor tag style value))))
(declaim (inline emit))

(defun emit (ys kind &key (implicit t) flow-p anchor tag style value)
  "Keyword form of EMIT-EVENT; inlined, so constant keywords cost nothing."
  (emit-event ys kind implicit flow-p anchor tag style value))

(defmacro with-ys-checkpoint ((ys) &body body)
  "Restore mark, event fp, buf fp. Nil ys-live so lookahead cannot
   mutate a live compose tree — scratch events instead."
  (let ((pos (gensym "POS"))
        (col (gensym "COL"))
        (fp (gensym "FP"))
        (live (gensym "LIVE"))
        (buf-fp (gensym "BUF-FP"))
        (s (gensym "YS")))
    `(let* ((,s ,ys)
            (,pos (ys-pos ,s))
            (,col (ys-col ,s))
            (,fp (fill-pointer (ys-events ,s)))
            (,live (ys-live ,s))
            (,buf-fp (fill-pointer (ys-buf ,s))))
       (setf (ys-live ,s) nil)
       (unwind-protect (progn ,@body)
         (setf (ys-pos ,s) ,pos
               (ys-col ,s) ,col
               (fill-pointer (ys-events ,s)) ,fp
               (ys-live ,s) ,live
               (fill-pointer (ys-buf ,s)) ,buf-fp)))))
(defvar *open-closers* '()
  "Closing characters of the quoted scalar and flow collections being read,
   innermost first. Bound (never set) where each opens, so lookahead rewinds
   it for free.")

(defvar *escape-start* nil
  "Position of the backslash of the escape being read, or NIL.")

(defun fail-parse (ys fmt &rest args)
  "Signal YAML-SYNTAX-ERROR at YS's position: the grammar rejects the text.
   EOF-P is true at the end of input; CUT and CLOSERS say how CLOSE-DOCUMENT
   closes the text there."
  (let ((pos (ys-pos ys)))
    (multiple-value-bind (line column) (text-mark (ys-text ys) pos)
      (error 'yaml-syntax-error
             :message (apply #'format nil fmt args)
             :position pos :line line :column column
             :eof-p (>= pos (ys-len ys))
             :cut (or *escape-start* pos)
             :closers (coerce *open-closers* 'string)))))

;;; Scanner vocabulary (yaml-protocol#43).

(declaim (inline ys-accept))
(defun ys-accept (ys char)
  "Consume CHAR and return T when it is next; else NIL."
  (declare (type ys ys) (optimize (speed 3) (safety 1)))
  (when (eql (ys-peek ys) char)
    (ys-next ys)
    t))

(defun ys-expect (ys char &optional message)
  "Consume the next character; fail with MESSAGE (default `expected CHAR')
   unless it is CHAR."
  (unless (eql (ys-next ys) char)
    (if message
        (fail-parse ys "~A" message)
        (fail-parse ys "expected ~A" char))))

(defun ys-take-while (ys predicate)
  "Consume the run of characters PREDICATE accepts; return it as a string."
  (declare (type ys ys) (type function predicate))
  (let ((start (ys-pos ys)))
    (loop for c = (ys-peek ys)
          while (and c (funcall predicate c))
          do (ys-next ys))
    (subseq (ys-text ys) start (ys-pos ys))))

(defun ys-skip-while (ys predicate)
  "Consume the run of characters PREDICATE accepts."
  (declare (type ys ys) (type function predicate))
  (loop for c = (ys-peek ys)
        while (and c (funcall predicate c))
        do (ys-next ys)))

(defmacro with-ys-rewind ((ys) &body body)
  "Run BODY; restore YS's position and column unless BODY returns true.
   No events are undone: use WITH-YS-CHECKPOINT for look-ahead that emits."
  (let ((s (gensym "YS")) (pos (gensym "POS")) (col (gensym "COL")) (ok (gensym "OK")))
    `(let* ((,s ,ys) (,pos (ys-pos ,s)) (,col (ys-col ,s))
            (,ok (progn ,@body)))
       (unless ,ok
         (ys-goto ,s ,pos ,col))
       ,ok)))

(defun %token-char-p (c)
  "A character of a directive token: not white, not a break."
  (not (or (s-white-p c) (b-break-p c))))

;;;; ch. 5 Character Set

(defmacro define-char-class (name production spec)
  "Define the inlined predicate NAME-P for YAML 1.2.2 production [PRODUCTION].
   SPEC is the class's characters (a string or a list), or (:or CLASS ...)
   naming classes defined before. The predicate takes a character or NIL."
  (let* ((union-p (and (consp spec) (eq (first spec) :or)))
         (chars (unless union-p (coerce spec 'list)))
         (fn (intern (format nil "~A-P" name) (symbol-package name)))
         (doc (format nil "[~D] ~(~A~) ::= ~A" production name
                      (if union-p
                          (format nil "~{~(~A~)~^ | ~}" (rest spec))
                          (format nil "~{~S~^ | ~}" chars)))))
    `(progn
       (declaim (inline ,fn))
       (defun ,fn (c)
         ,doc
         (declare (optimize (speed 3) (safety 1)))
         ,(if union-p
              `(or ,@(mapcar (lambda (class)
                               `(,(intern (format nil "~A-P" class) (symbol-package name)) c))
                             (rest spec)))
              `(case c ((,@chars) t) (t nil)))))))

(define-char-class s-space 31 " ")

(define-char-class s-tab 32 (#\Tab))

(define-char-class s-white 33 (:or s-space s-tab))

(define-char-class b-break 28 (#\Newline #\Return))

(defun ns-char-p (c)
  "[34] ns-char ::= nb-char - s-white"
  (declare (optimize (speed 3) (safety 1)))
  (and c (not (s-white-p c)) (not (b-break-p c))))

(defun ns-dec-digit-p (c)
  "[35] ns-dec-digit"
  (and c (char<= #\0 c #\9)))

(defun ns-word-char-p (c)
  "[38] ns-word-char ::= ns-dec-digit | ns-ascii-letter | '-'"
  (and c (or (alphanumericp c) (char= c #\-))))

(define-char-class c-indicator 22 "-?:,[]{}#&*!|>'\"%@`")

(define-char-class c-flow-indicator 23 ",[]{}")

;;;; ch. 6 Structural Characters — indentation, separation, comments

(defun s-indent (ys)
  "[63] s-indent(n) — spaces only. Consumes all leading s-space on the line."
  (loop while (s-space-p (ys-peek ys)) do (ys-next ys)))

(defun s-separate-in-line (ys)
  "[66] s-separate-in-line ::= s-white+ | /* start of line */"
  (loop while (s-white-p (ys-peek ys)) do (ys-next ys)))

(defun b-as-line-feed (ys)
  "[29] b-as-line-feed. Consumes CRLF / CR / LF. Returns T if a break was eaten."
  (cond
    ((eql (ys-peek ys) #\Return)
     (ys-next ys)
     (when (eql (ys-peek ys) #\Newline)
       (ys-next ys))
     t)
    ((eql (ys-peek ys) #\Newline)
     (ys-next ys)
     t)
    (t nil)))

(defun c-nb-comment-text-p (ys)
  "[75] c-nb-comment-text starts with `#` only after s-white or b-char (9JBA)."
  (and (eql (ys-peek ys) #\#)
       (or (zerop (ys-pos ys))
           (let ((prev (schar (ys-text ys) (1- (ys-pos ys)))))
             (or (s-white-p prev) (b-break-p prev))))))

(defun c-nb-comment-text (ys)
  "[75] c-nb-comment-text ::= '#' nb-char*"
  (when (eql (ys-peek ys) #\#)
    (loop until (or (ys-eof-p ys) (b-break-p (ys-peek ys)))
          do (ys-next ys))))

(defun s-b-comment (ys)
  "[77] s-b-comment — `#` only after s-separate-in-line."
  (when (s-white-p (ys-peek ys))
    (s-separate-in-line ys)
    (when (eql (ys-peek ys) #\#)
      (c-nb-comment-text ys)))
  (or (ys-eof-p ys) (b-break-p (ys-peek ys)) (null (ys-peek ys))))

(defun s-l-comments (ys)
  "[79] s-l-comments. Also used where [80] s-separate allows a break.
   A tab at column 0 is s-indent (illegal) unless the line is a flow node (6CA3).
   A tab after spaces on the same line is s-separate-in-line (DK95)."
  (loop
    (when (and (zerop (ys-column ys))
               (eql (ys-peek ys) #\Tab))
      (let ((bad nil))
        ;; Look past the tabs, then always rewind.
        (with-ys-rewind (ys)
          (s-separate-in-line ys)
          (let ((c (ys-peek ys)))
            (setf bad (not (or (null c) (b-break-p c)
                               (member c '(#\[ #\] #\{ #\}))
                               (c-nb-comment-text-p ys)))))
          nil)
        (when bad
          (fail-parse ys "tab cannot be used as indentation"))))
    (s-separate-in-line ys)
    (cond
      ((c-nb-comment-text-p ys) (c-nb-comment-text ys))
      ((b-as-line-feed ys))
      (t (return)))))

(defun at-bol-p (ys)
  (or (zerop (ys-pos ys))
      (let ((c (schar (ys-text ys) (1- (ys-pos ys)))))
        (or (char= c #\Newline) (char= c #\Return)))))

(defun c-forbidden-p (ys)
  "[206] c-forbidden ::= <start-of-line> (--- | ...) (s-white | b-char | EOF)"
  (and (at-bol-p ys)
       (or (at-marker-p ys "---")
           (at-marker-p ys "..."))))

(defun at-marker-p (ys marker)
  (and (at-bol-p ys)
       (let ((n (length marker)))
         (loop for i below n
               unless (eql (ys-peek ys i) (char marker i))
                 return nil
               finally (let ((c (ys-peek ys n)))
                         (return (or (null c) (s-white-p c) (b-break-p c)
                                     (eql c #\#))))))))

(defun consume-marker (ys marker)
  (dotimes (i (length marker))
    (ys-next ys))
  (s-separate-in-line ys)
  (when (c-nb-comment-text-p ys)
    (c-nb-comment-text ys)))

(defun consume-end-marker (ys)
  "[205] l-document-suffix. Trailing tokens on the same line are invalid (3HFZ)."
  (consume-marker ys "...")
  (unless (or (ys-eof-p ys) (b-break-p (ys-peek ys)))
    (fail-parse ys "invalid content after document end marker")))

(defun ns-plain-safe-p (c flow)
  "[129] ns-plain-safe-in ::= ns-char - c-flow-indicator
   [128] ns-plain-safe-out ::= ns-char"
  (and (ns-char-p c)
       (not (and flow (c-flow-indicator-p c)))))

(defun ns-plain-first-p (ys flow)
  "[126] ns-plain-first(c) — `-` `?` `:` only if followed by ns-plain-safe."
  (let ((c (ys-peek ys)))
    (cond
      ((null c) nil)
      ((member c '(#\- #\? #\:))
       (ns-plain-safe-p (ys-peek ys 1) flow))
      ((c-indicator-p c) nil)
      (t (ns-char-p c)))))

;;;; ch. 6.8–6.9 Node Properties / Alias

(defun c-byte-order-mark (ys)
  "[3] c-byte-order-mark ::= #xFEFF. Not part of the line: the column stays 0."
  (when (eql (ys-peek ys) (code-char #xfeff))
    (ys-next ys)
    (setf (ys-col ys) 0)))

(defun parse-hex (ys n)
  (let ((acc 0))
    (dotimes (i n acc)
      (let ((c (ys-next ys)))
        (unless (hex-digit-p c)
          (fail-parse ys "bad hex escape"))
        (setf acc (+ (* acc 16)
                     (digit-char-p c 16)))))))

(defun percent-decode (ys s)
  "Tag text S with %XX escapes decoded as UTF-8 (YAML 1.2 tags are URIs).
   A malformed escape or invalid UTF-8 fails the parse."
  (handler-case (encoding-protocol:percent-decode s)
    (encoding-protocol:encoding-error (e)
      (fail-parse ys "bad tag escape: ~a" e))))

(defun resolve-tag (ys raw)
  "Resolve a tag token (!foo, !!str, !e!name, !<uri>, !) against handles."
  (cond
    ((or (null raw) (string= raw "")) nil)
    ((and (>= (length raw) 2)
          (char= (char raw 0) #\<)
          (char= (char raw (1- (length raw))) #\>))
     (subseq raw 1 (1- (length raw))))
    ((string= raw "!") "!")
    ((and (>= (length raw) 2) (char= (char raw 0) #\!)
          (char= (char raw 1) #\!))
     (concatenate 'string (gethash "!!" (ys-tag-handles ys) "tag:yaml.org,2002:")
                  (percent-decode ys (subseq raw 2))))
    ((char= (char raw 0) #\!)
     (let* ((rest (subseq raw 1))
            (bang (position #\! rest)))
       (if bang
           (let* ((handle (concatenate 'string "!" (subseq rest 0 (1+ bang))))
                  (suffix (percent-decode ys (subseq rest (1+ bang))))
                  (prefix (gethash handle (ys-tag-handles ys))))
             (unless prefix
               (error 'yaml-parse-error
                      :message (format nil "undefined tag handle ~A" handle)))
             (concatenate 'string prefix suffix))
           (let ((prefix (gethash "!" (ys-tag-handles ys) "!")))
             (concatenate 'string prefix (percent-decode ys rest))))))
    (t raw)))

(defun ns-tag-char-p (c)
  "[40] ns-tag-char — ns-uri-char minus '!' / c-flow-indicator. `:` allowed."
  (and (ns-char-p c) (not (c-flow-indicator-p c))))

(defun c-verbatim-tag (ys)
  "[98] c-verbatim-tag ::= '!' '<' ns-uri-char+ '>'
   First `!` already consumed."
  (ys-next ys)                          ; <
  (let ((uri (ys-take-while ys (lambda (c) (char/= c #\>)))))
    (ys-expect ys #\> "unterminated verbatim tag")
    (concatenate 'string "<" uri ">")))

(defun c-ns-shorthand-tag (ys)
  "[99] c-ns-shorthand-tag ::= c-tag-handle ns-tag-char+
   First `!` already consumed. `!!` is [91] c-secondary-tag-handle."
  (let ((handle (if (ys-accept ys #\!) "!!" "!")))
    (concatenate 'string handle (ys-take-while ys #'ns-tag-char-p))))

(defun c-ns-tag-property (ys)
  "[97] c-ns-tag-property ::= c-verbatim-tag | c-ns-shorthand-tag | c-non-specific-tag
   First `!` already consumed. [100] c-non-specific-tag is `!` alone."
  (cond
    ((eql (ys-peek ys) #\<) (c-verbatim-tag ys))
    (t (c-ns-shorthand-tag ys))))

(defun ns-anchor-char-p (c)
  "[102] ns-anchor-char ::= ns-char - c-flow-indicator. `:` is allowed (2SXE)."
  (and (ns-char-p c) (not (c-flow-indicator-p c))))

(defun ns-anchor-name (ys)
  "[103] ns-anchor-name ::= ns-anchor-char+"
  (let ((name (ys-take-while ys #'ns-anchor-char-p)))
    (when (zerop (length name))
      (fail-parse ys "empty anchor/alias"))
    name))

(defun c-ns-anchor-property (ys)
  "[101] c-ns-anchor-property ::= '&' ns-anchor-name
   `&` already consumed."
  (ns-anchor-name ys))

(defun c-ns-alias-node (ys)
  "[104] c-ns-alias-node ::= '*' ns-anchor-name"
  (ys-next ys)
  (emit ys :alias :value (ns-anchor-name ys)))

(defun c-ns-properties (ys &key (indent -1))
  "[96] c-ns-properties(n,c) — optional &anchor / !tag (either order, at most one).
   May continue after a line break via s-separate(n+1) (9KAX, BU8L) unless the
   next `&`/`!` starts a mapping key (4JVG). Continuation must be indented
   past n (H7J7)."
  (let ((anchor nil)
        (tag nil)
        (any nil))
    (loop
      (s-separate-in-line ys)
      (cond
        ((eql (ys-peek ys) #\&)
         (when anchor
           (fail-parse ys "duplicate anchor"))
         (ys-next ys)
         (setf anchor (c-ns-anchor-property ys)
               any t))
        ((eql (ys-peek ys) #\!)
         (when tag
           (fail-parse ys "duplicate tag"))
         (ys-next ys)
         (setf tag (resolve-tag ys (c-ns-tag-property ys))
               any t))
        ((and any
              (or (b-break-p (ys-peek ys))
                  (c-nb-comment-text-p ys)
                  (ys-eof-p ys)))
         (unless (with-ys-rewind (ys)
                   (when (c-nb-comment-text-p ys)
                     (c-nb-comment-text ys))
                   (b-as-line-feed ys)
                   (s-indent ys)
                   (and (or (eql (ys-peek ys) #\&) (eql (ys-peek ys) #\!))
                        (> (ys-column ys) indent)
                        (not (ns-s-block-map-implicit-key-p ys))
                        (not (c-sequence-entry-p ys))))
           (return)))
        (t (return))))
    (values anchor tag)))

(defun s-separate-after-properties (ys)
  "[80]/[81] s-separate after [96] c-ns-properties.
   Returns T if a line break was consumed.
   Same-line properties belong to the next node (often a mapping key);
   properties + break belong to the following collection (2SXE vs 26DV)."
  (s-separate-in-line ys)
  (when (c-nb-comment-text-p ys)
    (c-nb-comment-text ys))
  (cond
    ((or (b-break-p (ys-peek ys)) (ys-eof-p ys))
     (b-as-line-feed ys)
     (loop
       (s-indent ys)
       (cond
         ((eql (ys-peek ys) #\#)
          (c-nb-comment-text ys)
          (b-as-line-feed ys))
         ((b-break-p (ys-peek ys))
          (b-as-line-feed ys))
         (t (return))))
     t)
    (t nil)))

;;;; ch. 7 Flow Styles

(defun c-ns-esc-char (ys)
  "[62] c-ns-esc-char. `\\` already consumed. Returns a char or :escaped-break
   ([112] s-double-escaped)."
  (let ((e (ys-next ys)))
    (when (null e)
      (fail-parse ys "unterminated escape"))
    (macrolet ((table-case (var &rest more)
                 `(case ,var
                    ,@(mapcar (lambda (pair) `(,(car pair) (code-char ,(cdr pair))))
                              +double-quoted-escapes+)
                    ,@more)))
      (table-case e
                  (#\x (code-char (parse-hex ys 2)))
                  (#\u (code-char (parse-hex ys 4)))
                  (#\U (code-char (parse-hex ys 8)))
                  ((#\Newline #\Return)
                   (when (and (char= e #\Return) (eql (ys-peek ys) #\Newline))
                     (ys-next ys))
                   :escaped-break)
                  (t (fail-parse ys "unknown escape \\~A" e))))))

(defun s-flow-folded (ys indent)
  "[74] s-flow-folded(n). Writes into ys-buf. Trailing s-space on the
   line is discarded; an escaped tab already in the buf is ns-esc-char,
   not line s-white (DE56)."
  (let ((buf (ys-buf ys)))
    (loop while (and (plusp (fill-pointer buf))
                     (s-space-p (char buf (1- (fill-pointer buf)))))
          do (decf (fill-pointer buf)))
    (b-as-line-feed ys)
    (let ((empty 0))
      (loop
        (s-indent ys)
        (when (and (eql (ys-peek ys) #\Tab)
                   (>= indent 0)
                   (< (ys-column ys) indent))
          (fail-parse ys "tab used as indentation"))
        (s-separate-in-line ys)
        (cond
          ((b-break-p (ys-peek ys))
           (b-as-line-feed ys)
           (incf empty))
          (t (return))))
      (s-separate-in-line ys)
      (let ((c (ys-peek ys)))
        (when (and (not (null c))
                   (not (b-break-p c))
                   (>= indent 0)
                   (< (ys-column ys) indent))
          (fail-parse ys "wrong indent in flow/quoted")))
      (if (plusp empty)
          (dotimes (i empty)
            (ys-buf-push ys #\Newline))
          (ys-buf-push ys #\Space)))))

(defun c-double-quoted (ys &key (indent -1) single-line)
  "[109] c-double-quoted(n,c) / [110] nb-double-text.
   Trailing s-white before a break is [66] s-separate-in-line (DE56/04);
   escaped tabs are already [62] ns-esc-char and stay (DE56/00)."
  (ys-expect ys #\")
  (ys-buf-clear ys)
  (let ((*open-closers* (cons #\" *open-closers*)))
    (let ((pending-fp nil))
      (flet ((flush-pending ()
               (setf pending-fp nil))
             (discard-pending ()
               (when pending-fp
                 (setf (fill-pointer (ys-buf ys)) pending-fp
                       pending-fp nil))))
        (loop
          (let ((c (ys-peek ys)))
            (cond
              ((null c) (fail-parse ys "unterminated double-quoted string"))
              ((char= c #\")
               (flush-pending)
               (ys-next ys)
               (return (ys-buf-take ys)))
              ((c-forbidden-p ys)
               (fail-parse ys "document marker inside double-quoted scalar"))
              ((char= c #\\)
               (flush-pending)
               (ys-next ys)
               (let ((x (let ((*escape-start* (1- (ys-pos ys))))
                          (c-ns-esc-char ys))))
                 (if (eq x :escaped-break)
                     ;; [112] s-double-escaped → [69] s-flow-line-prefix = s-indent.
                     ;; Leading spaces are prefix (565N); `\`+space after that is content (NP9H).
                     (loop while (s-space-p (ys-peek ys))
                           do (ys-next ys))
                     (ys-buf-push ys x))))
              ((b-break-p c)
               (when single-line
                 (fail-parse ys "multiline implicit key"))
               (discard-pending)
               (s-flow-folded ys indent))
              ((s-white-p c)
               (unless pending-fp
                 (setf pending-fp (fill-pointer (ys-buf ys))))
               (ys-buf-push ys (ys-next ys)))
              (t
               (flush-pending)
               (ys-buf-push ys (ys-next ys))))))))))

(defun c-single-quoted (ys &key (indent -1) single-line)
  "[120] c-single-quoted(n,c) / [121] nb-single-text. [117] c-quoted-quote = ''."
  (ys-expect ys #\')
  (ys-buf-clear ys)
  (let ((*open-closers* (cons #\' *open-closers*)))
    (loop
        (let ((c (ys-peek ys)))
          (cond
            ((null c) (fail-parse ys "unterminated single-quoted string"))
            ((char= c #\')
             (ys-next ys)
             (if (eql (ys-peek ys) #\')
                 (ys-buf-push ys (ys-next ys))
                 (return (ys-buf-take ys))))
            ((c-forbidden-p ys)
             (fail-parse ys "document marker inside single-quoted scalar"))
            ((b-break-p c)
             (when single-line
               (fail-parse ys "multiline implicit key"))
             (s-flow-folded ys indent))
            (t
             (ys-buf-push ys (ys-next ys))))))))

(defun plain-stop-p (c flow)
  "[129]/[132] — flow indicators end ns-plain. Breaks are [133] vs [135]."
  (or (null c)
      (and flow (c-flow-indicator-p c))))

(defun colon-ends-plain-p (ys flow &optional (offset 0))
  (let ((n (ys-peek ys (1+ offset))))
    (or (null n) (s-white-p n) (b-break-p n)
        (and flow (c-flow-indicator-p n)))))

(defun ns-plain (ys &key flow (indent -1) single-line)
  "[133] ns-plain-one-line (block-key / flow-key) vs
   [135] ns-plain-multi-line (flow-in / flow-out / block-in).
   After a break, s-white (including tab) is s-line-prefix, not content (HS5T).
   `-` starts a new block seq only at col <= n (AB8U).
   One-line (no fold) is a displaced slice of ys-text."
  (let ((start (ys-pos ys))
        (folded nil)
        (chars '()))
    (flet ((hash-comment-p ()
             (if folded
                 (and chars (s-white-p (car chars)))
                 (and (> (ys-pos ys) start)
                      (s-white-p (schar (ys-text ys) (1- (ys-pos ys)))))))
           (ensure-folded-chars ()
             (unless folded
               (loop for i from start below (ys-pos ys)
                     do (push (schar (ys-text ys) i) chars))
               (setf folded t))))
      (loop
        (let ((c (ys-peek ys)))
          (cond
            ((and (b-break-p c) single-line)
             (return))
            ((b-break-p c)
             (when (c-forbidden-p ys)
               (return))
             (ensure-folded-chars)
             (let ((saved (ys-pos ys))
                   (saved-col (ys-col ys))
                   (saved-chars chars))
               (loop while (and chars (s-white-p (car chars)))
                     do (pop chars))
               (b-as-line-feed ys)
               (let ((empty 0)
                     (ok t))
                 (loop
                   (s-separate-in-line ys)
                   (cond
                     ((b-break-p (ys-peek ys))
                      (b-as-line-feed ys)
                      (incf empty))
                     (t (return))))
                 (s-separate-in-line ys)
                 (let ((col (ys-column ys))
                       (n (ys-peek ys)))
                   (when (or (null n)
                             (if flow (< col indent) (<= col indent))
                             (c-forbidden-p ys)
                             (c-nb-comment-text-p ys)
                             (and flow (c-flow-indicator-p n))
                             (and (eql n #\-)
                                  (<= col indent)
                                  (let ((x (ys-peek ys 1)))
                                    (or (null x) (s-white-p x) (b-break-p x))))
                             (and (eql n #\?)
                                  (<= col indent)
                                  (let ((x (ys-peek ys 1)))
                                    (or (null x) (s-white-p x) (b-break-p x))))
                             (and (eql n #\:)
                                  (<= col indent)
                                  (let ((x (ys-peek ys 1)))
                                    (or (null x) (s-white-p x) (b-break-p x)))))
                     (ys-goto ys saved saved-col)
                     (setf chars saved-chars
                           ok nil)))
                 (if ok
                     (if (plusp empty)
                         (dotimes (i empty) (push #\Newline chars))
                         (push #\Space chars))
                     (return)))))
            ((plain-stop-p c flow)
             (return))
            ((and (eql c #\:) (colon-ends-plain-p ys flow))
             (return))
            ((and (s-white-p c) (eql (ys-peek ys 1) #\#))
             (return))
            ((eql c #\#)
             (if (hash-comment-p)
                 (return)
                 (if folded
                     (push (ys-next ys) chars)
                     (ys-next ys))))
            (t
             (if folded
                 (push (ys-next ys) chars)
                 (ys-next ys))))))
      (if folded
          (progn
            (loop while (and chars (s-white-p (car chars)))
                  do (pop chars))
            (coerce (nreverse chars) 'string))
          (let ((end (ys-pos ys))
                (text (ys-text ys)))
            (loop while (and (> end start) (s-white-p (char text (1- end))))
                  do (decf end))
            (%text-slice text start end))))))

;;;; ch. 8 Block Styles

(defun c-b-block-header (ys)
  "[162] c-b-block-header — chomp/indent then s-b-comment.
   `#` without s-white is invalid (X4QW)."
  (let ((chomp :clip)
        (explicit-indent nil))
    (loop
      (let ((c (ys-peek ys)))
        (cond
          ((eql c #\-) (ys-next ys) (setf chomp :strip))
          ((eql c #\+) (ys-next ys) (setf chomp :keep))
          ((and c (char<= #\1 c #\9))
           (setf explicit-indent (digit-char-p (ys-next ys))))
          (t (return)))))
    (unless (s-b-comment ys)
      (fail-parse ys "trailing junk after block scalar header"))
    (let ((header-break (b-as-line-feed ys)))
      (values chomp explicit-indent header-break))))

(defun %apply-chomp-buf (ys chomp header-break)
  "[163]–[167] c-chomping-indicator / l-chomped-empty.
   Empty keep keeps the header break when it exists (K858 vs 2G84/03)."
  (let ((buf (ys-buf ys)))
    (flet ((strip-nl ()
             (loop while (and (plusp (fill-pointer buf))
                              (char= (char buf (1- (fill-pointer buf))) #\Newline))
                   do (decf (fill-pointer buf)))))
      (ecase chomp
        (:keep
         (cond
           ((zerop (fill-pointer buf))
            (if header-break (string #\Newline) ""))
           ((char= (char buf (1- (fill-pointer buf))) #\Newline)
            (ys-buf-take ys))
           (t
            (ys-buf-push ys #\Newline)
            (ys-buf-take ys))))
        (:strip
         (strip-nl)
         (ys-buf-take ys))
        (:clip
         (strip-nl)
         (if (zerop (fill-pointer buf))
             ""
             (progn
               (ys-buf-push ys #\Newline)
               (ys-buf-take ys))))))))

(defun l+block-scalar (ys &key (indent -1))
  "[170]/[174] c-l+literal / c-l+folded. Parent n may be -1 (l-bare-document).
   Tab after s-indent is nb-char content (96NN), not s-indent.
   `#` at content-indent is content (DK3J). [206] c-forbidden ends the scalar.
   Writes into ys-buf (no per-line concatenate)."
  (let ((kind (ys-next ys)))
    (unless (or (char= kind #\|) (char= kind #\>))
      (fail-parse ys "expected block scalar"))
    (multiple-value-bind (chomp explicit-indent header-break)
        (c-b-block-header ys)
      (let* ((parent indent)
             (content-indent (and explicit-indent (+ (max parent 0) explicit-indent)))
             (max-empty 0)
             (literal (char= kind #\|))
             (prev-empty t)
             (prev-more nil)
             (blank-after-more nil)
             (first t))
        (ys-buf-clear ys)
        (flet ((fold-empty ()
                 (ys-buf-push ys #\Newline)
                 (when prev-more (setf blank-after-more t))
                 (setf prev-empty t prev-more nil))
               (fold-more (extra start end)
                 (unless first
                   (ys-buf-push ys #\Newline))
                 (ys-buf-nspaces ys extra)
                 (ys-buf-append ys (ys-text ys) start end)
                 (setf prev-empty nil first nil prev-more t blank-after-more nil))
               (fold-plain (start end)
                 (unless first
                   (cond
                     (blank-after-more (ys-buf-push ys #\Newline))
                     (prev-empty)
                     (prev-more (ys-buf-push ys #\Newline))
                     (t (ys-buf-push ys #\Space))))
                 (ys-buf-append ys (ys-text ys) start end)
                 (setf prev-empty nil first nil prev-more nil blank-after-more nil)))
          (loop
            (when (ys-eof-p ys)
              (return))
            (when (c-forbidden-p ys)
              (return))
            (let ((col 0))
              (loop while (s-space-p (ys-peek ys))
                    do (ys-next ys) (incf col))
              (cond
                ((and (eql (ys-peek ys) #\Tab)
                      (if content-indent
                          (< col content-indent)
                          (<= col parent)))
                 (fail-parse ys "tab used as indentation"))
                ((or (ys-eof-p ys) (b-break-p (ys-peek ys)))
                 (cond
                   ((and content-indent (> col content-indent))
                    (let ((extra (- col content-indent)))
                      (if literal
                          (progn
                            (ys-buf-nspaces ys extra)
                            (ys-buf-push ys #\Newline))
                          (fold-more extra 0 0))))
                   (t
                    (setf max-empty (max max-empty col))
                    (if literal
                        (ys-buf-push ys #\Newline)
                        (fold-empty))))
                 (b-as-line-feed ys))
                ((and content-indent (< col content-indent)
                      (eql (ys-peek ys) #\#))
                 (return))
                (t
                 (unless content-indent
                   (when (<= col parent)
                     (ys-backup ys col)
                     (return))
                   (when (and (plusp max-empty) (< col max-empty))
                     (fail-parse ys "block scalar content indented less than preceding empty line"))
                   (setf content-indent col))
                 (when (< col content-indent)
                   (ys-backup ys col)
                   (return))
                 (let* ((extra (- col content-indent))
                        (start (ys-pos ys)))
                   (loop until (or (ys-eof-p ys) (b-break-p (ys-peek ys)))
                         do (ys-next ys))
                   (let ((end (ys-pos ys))
                         (more (or (plusp extra)
                                   (and (< start (ys-pos ys))
                                        (s-white-p (schar (ys-text ys) start))))))
                     (cond
                       (literal
                        (ys-buf-nspaces ys extra)
                        (ys-buf-append ys (ys-text ys) start end)
                        (ys-buf-push ys #\Newline))
                       (more
                        (fold-more extra start end))
                       (t
                        (fold-plain start end))))
                   (b-as-line-feed ys))))))
          (values (%apply-chomp-buf ys chomp header-break)
                  (if literal :literal :folded)))))))
(defun c-sequence-entry-p (ys)
  "[4] c-sequence-entry `-` as [184] c-l-block-seq-entry (followed by s-white / b-break / '#')."
  (and (eql (ys-peek ys) #\-)
       (let ((n (ys-peek ys 1)))
         (or (null n) (s-white-p n) (b-break-p n) (eql n #\#)))))

(defun c-mapping-key-p (ys &optional flow)
  "[5] c-mapping-key `?` as an explicit key. In flow, `?` may sit against
   `,` `]` `}` (DFF7)."
  (and (eql (ys-peek ys) #\?)
       (let ((n (ys-peek ys 1)))
         (or (null n) (s-white-p n) (b-break-p n) (eql n #\#)
             (and flow (c-flow-indicator-p n))))))

(defun ns-s-block-map-implicit-key-p (ys)
  "[193] ns-s-block-map-implicit-key lookahead — implicit key may be a
   flow node (LX3P, Q9WF). Also true for [189] explicit `?`."
  (or (c-mapping-key-p ys)
      (with-ys-checkpoint (ys)
        (when (or (eql (ys-peek ys) #\&) (eql (ys-peek ys) #\!))
          (c-ns-properties ys)
          (s-separate-in-line ys))
        (cond
          ((eql (ys-peek ys) #\")
           (ignore-errors (c-double-quoted ys)))
          ((eql (ys-peek ys) #\')
           (ignore-errors (c-single-quoted ys)))
          ((eql (ys-peek ys) #\*)
           (ys-next ys)
           (ignore-errors (ns-anchor-name ys)))
          ((eql (ys-peek ys) #\[)
           (let ((start (ys-pos ys)))
             (handler-case (with-nesting (c-flow-sequence ys))
               (yaml-parse-error ()
                 (return-from ns-s-block-map-implicit-key-p nil)))
             (when (loop for i from start below (ys-pos ys)
                         thereis (b-break-p (schar (ys-text ys) i)))
               (return-from ns-s-block-map-implicit-key-p nil))))
          ((eql (ys-peek ys) #\{)
           (let ((start (ys-pos ys)))
             (handler-case (with-nesting (c-flow-mapping ys))
               (yaml-parse-error ()
                 (return-from ns-s-block-map-implicit-key-p nil)))
             (when (loop for i from start below (ys-pos ys)
                         thereis (b-break-p (schar (ys-text ys) i)))
               (return-from ns-s-block-map-implicit-key-p nil))))
          (t
           (loop
             (let ((c (ys-peek ys)))
               (cond
                 ((or (null c) (b-break-p c))
                  (return))
                 ((and (eql c #\#)
                       (or (zerop (ys-pos ys))
                           (s-white-p (schar (ys-text ys) (1- (ys-pos ys))))))
                  (return))
                 ((and (eql c #\:) (colon-ends-plain-p ys nil))
                  (return))
                 (t (ys-next ys)))))))
        (s-separate-in-line ys)
        (eql (ys-peek ys) #\:))))

(defun emit-scalar (ys value &key anchor tag style)
  (emit ys :scalar :anchor anchor :tag tag :style (or style :plain)
        :value (or value "")))

(defun ns-flow-pair-p (ys)
  "[150] An explicit key starts a pair immediately. For an implicit key,
   look for a top-level colon on this line within 1024 characters (YAML 1.2 §7.4.2)."
  (when (c-mapping-key-p ys t)
    (return-from ns-flow-pair-p t))
  ;; Peek only. The real parse decodes escapes and builds the scalar once.
  (loop with depth = 0
        with delimiter = nil
        with escaped = nil
        for offset from 0 to 1024
        for c = (ys-peek ys offset)
        while (and c (not (b-break-p c)))
        do (cond
             (escaped (setf escaped nil))
             (delimiter
              ;; Doubled single quotes close and reopen the quoted region.
              (cond ((char= c delimiter) (setf delimiter nil))
                    ((and (char= delimiter #\") (char= c #\\))
                     (setf escaped t))))
             ((member c '(#\" #\')) (setf delimiter c))
             ((member c '(#\[ #\{)) (incf depth))
             ((member c '(#\] #\}))
              (when (zerop depth) (return nil))
              (decf depth))
             ((and (zerop depth) (char= c #\,)) (return nil))
             ((and (zerop depth) (char= c #\:))
              ;; [149] JSON-style keys also allow an adjacent value (9MMW).
              (when (or (colon-ends-plain-p ys t offset)
                        (and (plusp offset)
                             (member (ys-peek ys (1- offset)) '(#\" #\' #\] #\}))))
                (return t))))))

(defun colon-after-break-p (ys)
  "True when `:` is the first non-white on its line (DK4H)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((text (ys-text ys))
        (i (1- (ys-pos ys))))
    (declare (type simple-string text) (type fixnum i))
    (loop while (and (>= i 0) (s-white-p (schar text i)))
          do (decf i))
    (or (minusp i) (b-break-p (schar text i)))))

(defun e-node (ys &key anchor tag)
  "[105] e-scalar / [106] e-node"
  (emit-scalar ys "" :anchor anchor :tag tag))

(defun ns-flow-pair (ys &key (indent -1))
  "[150] ns-flow-pair(n,c). Multiline plain is allowed (8KB6);
   `:` after a break is not (DK4H)."
  (emit ys :mapping-start :flow-p t)
  (if (c-mapping-key-p ys t)
      (progn
        (ys-next ys)
        (s-l-comments ys)
        (when (c-forbidden-p ys)
          (fail-parse ys "document marker in flow"))
        (if (member (ys-peek ys) '(#\: #\, #\] #\}))
            (e-node ys)
            (ns-flow-node ys :indent indent :key :explicit)))
      (ns-flow-node ys :indent indent))
  (s-l-comments ys)
  (unless (eql (ys-peek ys) #\:)
    (fail-parse ys "expected : in flow pair"))
  (when (colon-after-break-p ys)
    (fail-parse ys "implicit key must be on one line"))
  (ys-next ys)
  (s-l-comments ys)
  (if (member (ys-peek ys) '(#\, #\] #\}))
      (e-node ys)
      (ns-flow-node ys :indent indent))
  (emit ys :mapping-end))

(defun s-flow-line-prefix-ok (ys indent)
  "[69] s-flow-line-prefix(n) ::= s-indent(n) s-separate-in-line?
   Closers may sit at n."
  (let ((c (ys-peek ys)))
    (when (and c
               (not (member c '(#\] #\})))
               (>= indent 0)
               (< (ys-column ys) indent))
      (fail-parse ys "wrong indent in flow"))))

(defun ns-flow-seq-entry (ys &key (indent -1))
  "[139] ns-flow-seq-entry(n,c) ::= ns-flow-pair | ns-flow-node"
  (if (ns-flow-pair-p ys)
      (ns-flow-pair ys :indent indent)
      (ns-flow-node ys :indent indent)))

(defun c-flow-sequence (ys &key anchor tag (indent -1))
  "[137] c-flow-sequence(n,c) / [138] ns-s-flow-seq-entries"
  (ys-expect ys #\[)
  (emit ys :sequence-start :flow-p t :anchor anchor :tag tag)
  (s-l-comments ys)
  (let ((*open-closers* (cons #\] *open-closers*)))
    (flet ((end-p ()
             (when (ys-accept ys #\])
               (emit ys :sequence-end)
               t)))
      (loop
        (s-l-comments ys)
        (when (c-forbidden-p ys)
          (fail-parse ys "document marker in flow"))
        (s-flow-line-prefix-ok ys indent)
        (when (end-p) (return))
        (when (eql (ys-peek ys) #\,)
          (fail-parse ys "empty entry in flow sequence"))
        (ns-flow-seq-entry ys :indent indent)
        (s-l-comments ys)
        (cond
          ((end-p) (return))
          ((ys-accept ys #\,)
           (s-l-comments ys)
           (when (eql (ys-peek ys) #\,)
             (fail-parse ys "empty entry in flow sequence"))
           (when (end-p) (return)))
          (t (fail-parse ys "expected , or ] in flow sequence")))))))

(defun ns-flow-map-explicit-entry (ys &key (indent -1))
  "[143] ns-flow-map-explicit-entry(n,c)"
  (ys-next ys)                          ; [5] c-mapping-key
  (s-l-comments ys)
  (if (member (ys-peek ys) '(#\: #\, #\}))
      (e-node ys)
      (ns-flow-node ys :indent indent :key :explicit))
  (s-l-comments ys)
  (if (eql (ys-peek ys) #\:)
      (progn
        (ys-next ys)
        (s-l-comments ys)
        (if (member (ys-peek ys) '(#\, #\}))
            (e-node ys)
            (ns-flow-node ys :indent indent)))
      (e-node ys)))

(defun ns-flow-map-implicit-entry (ys &key (indent -1))
  "[144] ns-flow-map-implicit-entry / [145] yaml-key / [146] empty-key /
   [148] json-key. [149] adjacent value after JSON key is valid."
  (if (and (eql (ys-peek ys) #\:) (colon-ends-plain-p ys t))
      (e-node ys)
      (ns-flow-node ys :indent indent))
  (s-l-comments ys)
  (cond
    ((eql (ys-peek ys) #\:)
     (ys-next ys)
     (s-l-comments ys)
     (if (member (ys-peek ys) '(#\, #\}))
         (e-node ys)
         (ns-flow-node ys :indent indent)))
    ((member (ys-peek ys) '(#\, #\}))
     (e-node ys))
    (t (fail-parse ys "expected : , or } in flow mapping"))))

(defun ns-flow-map-entry (ys &key (indent -1))
  "[142] ns-flow-map-entry(n,c)"
  (if (c-mapping-key-p ys t)
      (ns-flow-map-explicit-entry ys :indent indent)
      (ns-flow-map-implicit-entry ys :indent indent)))

(defun c-flow-mapping (ys &key anchor tag (indent -1))
  "[140] c-flow-mapping(n,c) / [141] ns-s-flow-map-entries"
  (ys-expect ys #\{)
  (emit ys :mapping-start :flow-p t :anchor anchor :tag tag)
  (s-l-comments ys)
  (let ((*open-closers* (cons #\} *open-closers*)))
    (flet ((end-p ()
             (when (ys-accept ys #\})
               (emit ys :mapping-end)
               t)))
      (loop
        (s-l-comments ys)
        (when (c-forbidden-p ys)
          (fail-parse ys "document marker in flow"))
        (s-flow-line-prefix-ok ys indent)
        (when (end-p) (return))
        (ns-flow-map-entry ys :indent indent)
        (s-l-comments ys)
        (cond
          ((end-p) (return))
          ((ys-accept ys #\,))
          (t (fail-parse ys "expected , or } in flow mapping")))))))

(defun l+block-sequence (ys &key anchor tag)
  "[183] l+block-sequence(n)"
  (let ((indent (ys-column ys)))
    (emit ys :sequence-start :anchor anchor :tag tag)
    (loop
      (s-indent ys)
      (when (or (ys-eof-p ys) (c-forbidden-p ys))
        (return))
      (let ((col (ys-column ys)))
        (cond
          ((< col indent)
           (return))
          ((> col indent)
           (fail-parse ys "bad sequence indent"))
          ((not (c-sequence-entry-p ys))
           (return))
          (t
           (ys-next ys)                 ; [4] c-sequence-entry
           (cond
             ((or (ys-eof-p ys) (b-break-p (ys-peek ys)) (eql (ys-peek ys) #\#))
              (c-nb-comment-text ys)
              (b-as-line-feed ys)
              (s-l-comments ys)
              (if (and (not (ys-eof-p ys))
                       (not (c-forbidden-p ys))
                       (> (ys-column ys) indent))
                  (s-l+block-node ys :indent indent :in-seq t)
                  (e-node ys)))
             ((s-white-p (ys-peek ys))
              (%tab-then-block-indicator ys)
              (s-separate-in-line ys)
              (if (or (ys-eof-p ys) (b-break-p (ys-peek ys)) (eql (ys-peek ys) #\#))
                  (progn
                    (c-nb-comment-text ys)
                    (b-as-line-feed ys)
                    (s-l-comments ys)
                    (if (and (not (ys-eof-p ys))
                             (> (ys-column ys) indent)
                             (not (c-forbidden-p ys)))
                        (s-l+block-node ys :indent indent :in-seq t)
                        (e-node ys)))
                  (s-l+block-node ys :indent indent :in-seq t)))
             (t
              (ys-backup ys 1)
              (return))))))
      (s-l-comments ys))
    (emit ys :sequence-end)))

(defun c-l-block-map-implicit-value (ys indent)
  "[194] c-l-block-map-implicit-value. Same-line value is not
   s-l+block-collection (needs a newline). Compact `key: - item` (5U3A)
   and `a: b: c` (ZCZ6) are invalid. Flow collections on the same line remain valid."
  (when (c-sequence-entry-p ys)
    (fail-parse ys "block sequence on the same line as mapping key"))
  (when (and (ns-s-block-map-implicit-key-p ys)
             (not (member (ys-peek ys) '(#\{ #\[))))
    (fail-parse ys "block mapping on the same line as mapping key"))
  (s-l+block-node ys :indent indent))

(defun block-value-here-p (ys indent)
  "After `key:\\n`, a same-indent block sequence is the value (`key:\\n- item`).
   A same-indent mapping key is the next entry, not the value (6KGN)."
  (and (not (ys-eof-p ys))
       (not (at-marker-p ys "---"))
       (not (at-marker-p ys "..."))
       (let ((col (ys-column ys)))
         (or (> col indent)
             (and (= col indent) (c-sequence-entry-p ys))))))

(defun %tab-then-block-indicator (ys)
  "[63] s-indent is spaces. A tab in the separator before a block
   indicator or implicit key is an error (Y79Y)."
  (let ((saw-tab nil)
        (saved (ys-pos ys))
        (saved-col (ys-col ys)))
    (loop while (s-white-p (ys-peek ys))
          do (when (eql (ys-peek ys) #\Tab)
               (setf saw-tab t))
             (ys-next ys))
    (when (and saw-tab (or (c-sequence-entry-p ys)
                           (c-mapping-key-p ys)
                           (ns-s-block-map-implicit-key-p ys)
                           (eql (ys-peek ys) #\:)))
      (fail-parse ys "tab used as indentation"))
    (ys-goto ys saved saved-col)))

(defun c-l-block-map-explicit-entry (ys indent)
  "[189] c-l-block-map-explicit-entry / [190] explicit-key / [191] explicit-value"
  (ys-next ys)                          ; [5] c-mapping-key
  (%tab-then-block-indicator ys)
  (s-separate-in-line ys)
  (when (c-nb-comment-text-p ys)
    (c-nb-comment-text ys))
  (cond
    ((or (ys-eof-p ys) (b-break-p (ys-peek ys)))
     (b-as-line-feed ys)
     (s-l-comments ys)
     (if (block-value-here-p ys indent)
         (s-l+block-node ys :indent indent :key :explicit)
         (e-node ys)))
    (t (s-l+block-node ys :indent indent :key :explicit)))
  (s-l-comments ys)
  (s-indent ys)
  (if (and (= (ys-column ys) indent) (eql (ys-peek ys) #\:))
      (progn
        (ys-next ys)
        (%tab-then-block-indicator ys)
        (s-separate-in-line ys)
        (when (c-nb-comment-text-p ys)
          (c-nb-comment-text ys))
        (cond
          ((or (ys-eof-p ys) (b-break-p (ys-peek ys)))
           (b-as-line-feed ys)
           (s-l-comments ys)
           (if (block-value-here-p ys indent)
               (s-l+block-node ys :indent indent)
               (e-node ys)))
          (t (s-l+block-node ys :indent indent))))
      (e-node ys)))

(defun ns-l-block-map-implicit-entry (ys indent)
  "[192] ns-l-block-map-implicit-entry / [193] implicit-key / [194] implicit-value"
  (s-l+block-node ys :indent indent :key :implicit)
  (s-separate-in-line ys)
  (unless (eql (ys-peek ys) #\:)
    (fail-parse ys "expected : after mapping key"))
  (ys-next ys)
  (%tab-then-block-indicator ys)
  (s-separate-in-line ys)
  (when (c-nb-comment-text-p ys)
    (c-nb-comment-text ys))
  (cond
    ((or (ys-eof-p ys) (b-break-p (ys-peek ys)))
     (b-as-line-feed ys)
     (s-l-comments ys)
     (if (block-value-here-p ys indent)
         (s-l+block-node ys :indent indent)
         (e-node ys)))
    (t (c-l-block-map-implicit-value ys indent))))

(defun ns-l-block-map-entry (ys indent)
  "[188] ns-l-block-map-entry ::= explicit-entry | implicit-entry"
  (if (c-mapping-key-p ys)
      (c-l-block-map-explicit-entry ys indent)
      (ns-l-block-map-implicit-entry ys indent)))

(defun l+block-mapping (ys &key anchor tag)
  "[187] l+block-mapping(n)"
  (let ((indent (ys-column ys)))
    (emit ys :mapping-start :anchor anchor :tag tag)
    (loop
      (s-indent ys)
      (when (or (ys-eof-p ys) (c-forbidden-p ys))
        (return))
      (let ((col (ys-column ys)))
        (when (< col indent)
          (return))
        (when (c-sequence-entry-p ys)
          (when (> col indent)
            (fail-parse ys "wrong indentation in block sequence"))
          (return))
        (when (eql (ys-peek ys) #\Tab)
          (fail-parse ys "tab used as indentation"))
        (unless (= col indent)
          (when (> col indent)
            (fail-parse ys "bad mapping indent"))
          (return))
        (unless (or (c-mapping-key-p ys) (ns-s-block-map-implicit-key-p ys))
          (return))
        (ns-l-block-map-entry ys indent))
      (s-l-comments ys))
    (emit ys :mapping-end)))

(defun s-l+block-node (ys &key flow (indent -1) key in-seq doc-same-line)
  "[196] s-l+block-node(n,c) / [198] s-l+block-in-block / [161] ns-flow-node.
   KEY :implicit — [154] ns-s-implicit-yaml-key (one-line plain; no block collection).
   KEY :explicit — [5] `?` key; block collections allowed.
   IN-SEQ — same-indent `-` after properties+break is the next item (FH7J, PW8X).
   DOC-SAME-LINE — [200] s-l+block-collection needs s-l-comments; not on `---` line.
   [104] alias nodes do not take properties (SR86)."
  (let ((live (ys-live ys)))
    (when live
      (setf (live-composer-node-start live) (ys-pos ys))))
  (let ((saved (ys-pos ys))
        (saved-col (ys-col ys))
        (allow-block (and (not (eq key :implicit))
                          (or (not doc-same-line)))))
    (when (eql (ys-peek ys) #\*)
      (when (and (not flow) allow-block (ns-s-block-map-implicit-key-p ys))
        (with-nesting (l+block-mapping ys))
        (return-from s-l+block-node))
      (c-ns-alias-node ys)
      (return-from s-l+block-node))
    (multiple-value-bind (anchor tag)
        (c-ns-properties ys :indent indent)
      (let ((broke (s-separate-after-properties ys))
            (c (ys-peek ys)))
        (when (and (or anchor tag) (eql c #\*)
                   (not (ns-s-block-map-implicit-key-p ys)))
          (fail-parse ys "alias node cannot have properties"))
        (when (and broke (or (eql c #\&) (eql c #\!))
                   (<= (ys-column ys) indent))
          (fail-parse ys "properties must be more-indented than parent"))
        (when (and (or anchor tag) (not broke) c
                   (not (s-white-p c))
                   (not (member c '(#\{ #\[ #\| #\> #\" #\' #\*)))
                   (not (and flow (c-flow-indicator-p c)))
                   (not (and (eql c #\:) (colon-ends-plain-p ys flow)))
                   (not (ns-plain-first-p ys flow))
                   (not (and (not flow) (or (c-sequence-entry-p ys)
                                            (ns-s-block-map-implicit-key-p ys)))))
          (fail-parse ys "expected s-separate after properties"))
        (flet ((collection (parse-fn)
                 (with-nesting
                   (if (and (not broke) (or anchor tag))
                       (progn
                         (ys-goto ys saved saved-col)
                         (funcall parse-fn ys))
                       (funcall parse-fn ys :anchor anchor :tag tag))))
               (block-coll-ok ()
                 (and (not flow)
                      (not (eq key :implicit))
                      (or broke (not doc-same-line))))
               (flow-n ()
                 "[197] s-l+flow-in-block(n) uses n+1; [161] ns-flow-node keeps n."
                 (if flow indent (1+ indent))))
          (cond
            ((and flow (c-forbidden-p ys))
             (fail-parse ys "document marker in flow"))
            ((or (null c)
                 (and flow (member c '(#\, #\] #\})))
                 (and (eql c #\:) (colon-ends-plain-p ys flow)
                      (or flow
                          (eq key :implicit)
                          (not (ns-s-block-map-implicit-key-p ys))))
                 (and (not flow)
                      (or (c-forbidden-p ys)
                          (< (ys-column ys) indent))))
             (e-node ys :anchor anchor :tag tag))
            ((and in-seq broke (c-sequence-entry-p ys)
                  (<= (ys-column ys) indent))
             (e-node ys :anchor anchor :tag tag))
            ((or (eql c #\{) (eql c #\[))
             (if (and (block-coll-ok) (ns-s-block-map-implicit-key-p ys))
                 (collection #'l+block-mapping)
                 (with-nesting
                   (if (eql c #\{)
                       (c-flow-mapping ys :anchor anchor :tag tag :indent (flow-n))
                       (c-flow-sequence ys :anchor anchor :tag tag :indent (flow-n))))))
            ((or (eql c #\|) (eql c #\>))
             (multiple-value-bind (text style)
                 (l+block-scalar ys :indent indent)
               (emit-scalar ys text :anchor anchor :tag tag :style style)))
            ((and (block-coll-ok) (c-sequence-entry-p ys))
             (if (and broke (< (ys-column ys) indent))
                 (e-node ys :anchor anchor :tag tag)
                 (collection #'l+block-sequence)))
            ((and (block-coll-ok) (ns-s-block-map-implicit-key-p ys))
             (if (and broke (<= (ys-column ys) indent))
                 (e-node ys :anchor anchor :tag tag)
                 (collection #'l+block-mapping)))
            ((eql c #\")
             (emit-scalar ys (c-double-quoted ys :indent (flow-n)
                                                 :single-line (and (eq key :implicit)
                                                                   (not flow)))
                          :anchor anchor :tag tag :style :double))
            ((eql c #\')
             (emit-scalar ys (c-single-quoted ys :indent (flow-n)
                                                 :single-line (and (eq key :implicit)
                                                                   (not flow)))
                          :anchor anchor :tag tag :style :single))
            ((ns-plain-first-p ys flow)
             (emit-scalar ys (ns-plain ys :flow flow :indent indent
                                       :single-line (eq key :implicit))
                          :anchor anchor :tag tag :style :plain))
            (t
             (fail-parse ys "invalid node"))))))))

(defun ns-flow-node (ys &key (indent -1) key)
  "[161] ns-flow-node(n,c) ::= c-ns-alias-node | ns-flow-yaml-node | c-flow-json-node"
  (s-l+block-node ys :flow t :indent indent :key key))

(defun parse-node (ys &key flow (indent -1) key in-seq doc-same-line)
  (if flow
      (ns-flow-node ys :indent indent :key key)
      (s-l+block-node ys :indent indent :key key
                      :in-seq in-seq :doc-same-line doc-same-line)))

;;;; ch. 9 YAML Documents

(defun ns-yaml-version (ys)
  "[87] ns-yaml-version ::= ns-dec-digit+ '.' ns-dec-digit+"
  (unless (and (ys-peek ys) (digit-char-p (ys-peek ys)))
    (fail-parse ys "bad %YAML version"))
  (loop while (and (ys-peek ys) (digit-char-p (ys-peek ys)))
        do (ys-next ys))
  (unless (eql (ys-peek ys) #\.)
    (fail-parse ys "bad %YAML version"))
  (ys-next ys)
  (unless (and (ys-peek ys) (digit-char-p (ys-peek ys)))
    (fail-parse ys "bad %YAML version"))
  (loop while (and (ys-peek ys) (digit-char-p (ys-peek ys)))
        do (ys-next ys)))

(defun l-directive (ys)
  "[82] l-directive. %TAG updates handles. More than one %YAML is an error (SF5V).
   [87] then only s-b-comment — extra tokens (H7TQ) or `#` without
   s-separate-in-line (MUS6/00) are invalid."
  (ys-expect ys #\%)
  (let ((name (ys-take-while ys #'%token-char-p)))
    (cond
      ((string= name "TAG")
       (s-separate-in-line ys)
       (let ((handle (ys-take-while ys #'%token-char-p)))
         (s-separate-in-line ys)
         (let ((prefix (ys-take-while ys (lambda (c)
                                           (and (%token-char-p c)
                                                (not (eql c #\#)))))))
           (when (or (zerop (length handle)) (zerop (length prefix)))
             (fail-parse ys "bad %TAG"))
           (setf (gethash handle (ys-tag-handles ys)) prefix))))
      ((string= name "YAML")
       (when (ys-yaml-directive-p ys)
         (fail-parse ys "multiple %YAML directives"))
       (setf (ys-yaml-directive-p ys) t)
       (unless (s-white-p (ys-peek ys))
         (fail-parse ys "expected s-separate-in-line after %YAML"))
       (s-separate-in-line ys)
       (ns-yaml-version ys))
      (t
       (ys-skip-while ys (lambda (c) (not (b-break-p c))))))
    (unless (s-b-comment ys)
      (fail-parse ys "trailing junk after directive"))
    (b-as-line-feed ys)))

(defun l-document-prefix (ys)
  "[202] l-document-prefix (comments / empty lines) plus [82] l-directive
   when present — those make [209] l-directive-document, which still needs
   [203] c-directives-end."
  (let ((any nil))
    (loop
      (s-indent ys)
      (cond
        ((and (at-bol-p ys) (eql (ys-peek ys) #\%))
         (setf any t)
         (l-directive ys))
        ((c-nb-comment-text-p ys)
         (c-nb-comment-text ys)
         (b-as-line-feed ys))
        ((b-break-p (ys-peek ys))
         (b-as-line-feed ys))
        (t (return))))
    any))

(defun c-directives-end (ys)
  "[203] c-directives-end ::= '---'"
  (consume-marker ys "---"))

(defun l-document-suffix (ys)
  "[205] l-document-suffix ::= [204] c-document-end s-l-comments"
  (consume-end-marker ys)
  (s-l-comments ys)
  t)

(defun l-any-document (ys)
  "[210] l-any-document = l-directive-document | l-explicit-document | l-bare-document.
   Returns :empty if only a document suffix was consumed, else T."
  (reset-tag-handles ys)
  (let ((had-directives (l-document-prefix ys))
        (explicit-start nil)
        (explicit-end nil)
        (doc-same-line nil))
    (s-l-comments ys)
    (when (at-marker-p ys "---")
      (c-directives-end ys)
      (setf explicit-start t
            doc-same-line (not (or (ys-eof-p ys) (b-break-p (ys-peek ys)))))
      (s-l-comments ys))
    (when (and had-directives (not explicit-start))
      (fail-parse ys "directives require a document start marker"))
    (when (and (not explicit-start)
               (not had-directives)
               (or (ys-eof-p ys)
                   (at-marker-p ys "...")))
      (when (at-marker-p ys "...")
        (l-document-suffix ys))
      (return-from l-any-document :empty))
    (emit ys :document-start :implicit (not explicit-start))
    (cond
      ((or (ys-eof-p ys)
           (at-marker-p ys "---")
           (at-marker-p ys "..."))
       (e-node ys))
      (t
       (s-l+block-node ys :indent -1 :doc-same-line doc-same-line)
       (s-l-comments ys)
       (unless (or (ys-eof-p ys)
                   (at-marker-p ys "---")
                   (at-marker-p ys "..."))
         (fail-parse ys "unexpected content after document"))))
    (s-l-comments ys)
    (when (at-marker-p ys "...")
      (l-document-suffix ys)
      (setf explicit-end t))
    (emit ys :document-end :implicit (not explicit-end))
    (if explicit-end :ended t)))

(defun l-yaml-stream (ys)
  "[211] l-yaml-stream. After a document without l-document-suffix, only
   l-explicit-document may follow — not a bare %YAML (MUS6/01). After empty
   `...`, another l-any-document is allowed (M7A3)."
  (s-l-comments ys)
  (let ((need-suffix nil))
    (loop
      (s-l-comments ys)
      (when (ys-eof-p ys)
        (return))
      (when (and need-suffix (at-bol-p ys) (eql (ys-peek ys) #\%))
        (fail-parse ys "directives require a document end marker"))
      (let ((pos (ys-pos ys))
            (kind (l-any-document ys)))
        (when (= pos (ys-pos ys))
          (return))
        (setf need-suffix (eq kind t))))))

(defun %json-ws (text i)
  (declare (type simple-string text) (type fixnum i)
           (optimize (speed 3) (safety 1)))
  (let ((n (length text)))
    (loop while (and (< i n)
                     (let ((c (schar text i)))
                       (or (char= c #\Space) (char= c #\Tab)
                           (char= c #\Newline) (char= c #\Return))))
          do (incf i))
    i))

(defun %json-string (text i)
  (declare (type simple-string text) (type fixnum i))
  (let ((n (length text)))
    (unless (and (< i n) (char= (schar text i) #\"))
      (return-from %json-string (values nil nil)))
    (incf i)
    (let ((start i)
          (need-copy nil)
          (out nil))
      (flet ((ensure-copy ()
               (unless need-copy
                 (setf need-copy t
                       out (make-array (max 0 (- i start))
                                       :element-type 'character
                                       :adjustable t
                                       :fill-pointer (max 0 (- i start))))
                 (when (plusp (- i start))
                   (replace out text :start2 start :end2 i)))))
        (loop
          (when (>= i n)
            (return-from %json-string (values nil nil)))
          (let ((c (schar text i)))
            (cond
              ((char= c #\")
               (return (values (if need-copy
                                   (subseq out 0 (fill-pointer out))
                                   (%text-slice text start i))
                               (1+ i))))
              ((char= c #\\)
               (ensure-copy)
               (incf i)
               (when (>= i n)
                 (return-from %json-string (values nil nil)))
               (let ((e (schar text i)))
                 (case e
                   (#\" (vector-push-extend #\" out))
                   (#\\ (vector-push-extend #\\ out))
                   (#\/ (vector-push-extend #\/ out))
                   (#\b (vector-push-extend #\Backspace out))
                   (#\f (vector-push-extend #\Page out))
                   (#\n (vector-push-extend #\Newline out))
                   (#\r (vector-push-extend #\Return out))
                   (#\t (vector-push-extend #\Tab out))
                   (#\u
                    (when (> (+ i 5) n)
                      (return-from %json-string (values nil nil)))
                    (let ((code 0))
                      (dotimes (k 4)
                        (incf i)
                        (let ((d (digit-char-p (schar text i) 16)))
                          (unless d
                            (return-from %json-string (values nil nil)))
                          (setf code (+ (* code 16) d))))
                      (vector-push-extend (or (code-char code) #\?) out)))
                   (t (return-from %json-string (values nil nil))))
                 (incf i)))
              ((char< c #\Space)
               (return-from %json-string (values nil nil)))
              (t
               (when need-copy
                 (vector-push-extend c out))
               (incf i)))))))))

(defun %json-number (text i)
  (declare (type simple-string text) (type fixnum i))
  (let ((n (length text))
        (start i))
    (flet ((digit-at-p (i)
             ;; ASCII only: DIGIT-CHAR-P takes other scripts' digits, which
             ;; the reader then interned as symbols (yaml-protocol#26).
             (and (< i n) (char<= #\0 (schar text i) #\9))))
      (when (and (< i n) (char= (schar text i) #\-))
        (incf i))
      (when (>= i n)
        (return-from %json-number (values nil nil)))
      (let ((c (schar text i)))
        (cond
          ((char= c #\0) (incf i))
          ((char<= #\1 c #\9)
           (loop do (incf i)
                 while (digit-at-p i)))
          (t (return-from %json-number (values nil nil)))))
      (let ((realp nil))
        (when (and (< i n) (char= (schar text i) #\.))
          (incf i)
          (unless (digit-at-p i)
            (return-from %json-number (values nil nil)))
          (setf realp t)
          (loop do (incf i)
                while (digit-at-p i)))
        (when (and (< i n) (or (char= (schar text i) #\e) (char= (schar text i) #\E)))
          (incf i)
          (when (and (< i n) (or (char= (schar text i) #\+) (char= (schar text i) #\-)))
            (incf i))
          (unless (digit-at-p i)
            (return-from %json-number (values nil nil)))
          (setf realp t)
          (loop do (incf i)
                while (digit-at-p i)))
        (values (if realp
                    (or (%read-decimal-float text start i)
                        (return-from %json-number (values nil nil)))
                    (parse-integer text :start start :end i))
                i)))))

(defun %json-value (text i depth)
  (declare (type simple-string text) (type fixnum i depth))
  (setf i (%json-ws text i))
  (when (>= i (length text))
    (return-from %json-value (values nil nil)))
  (let ((c (schar text i)))
    (cond
      ((char= c #\") (%json-string text i))
      ((char= c #\{) (%json-object text i depth))
      ((char= c #\[) (%json-array text i depth))
      ((char= c #\t)
       (if (and (<= (+ i 4) (length text))
                (string= text "true" :start1 i :end1 (+ i 4)))
           (values t (+ i 4))
           (values nil nil)))
      ((char= c #\f)
       (if (and (<= (+ i 5) (length text))
                (string= text "false" :start1 i :end1 (+ i 5)))
           (values nil (+ i 5))
           (values nil nil)))
      ((char= c #\n)
       (if (and (<= (+ i 4) (length text))
                (string= text "null" :start1 i :end1 (+ i 4)))
           (values :null (+ i 4))
           (values nil nil)))
      ((or (char= c #\-) (digit-char-p c))
       (%json-number text i))
      (t (values nil nil)))))

(defun %json-object (text i depth)
  (declare (type simple-string text) (type fixnum i depth))
  ;; Too deep: fall back, so the YAML parser signals the limit error (#28).
  (when (and *yaml-max-depth* (> depth *yaml-max-depth*))
    (return-from %json-object (values nil nil)))
  (incf i)
  (setf i (%json-ws text i))
  (let ((n (length text))
        (ht (make-hash-table :test #'equal)))
    (when (and (< i n) (char= (schar text i) #\}))
      (return-from %json-object (values ht (1+ i))))
    (loop
      (multiple-value-bind (k j) (%json-string text i)
        (unless j (return-from %json-object (values nil nil)))
        (let ((key-start i))
          (setf i (%json-ws text j))
          (unless (and (< i n) (char= (schar text i) #\:))
            (return-from %json-object (values nil nil)))
          (incf i)
          (setf i (%json-ws text i))
          (multiple-value-bind (v j2) (%json-value text i (1+ depth))
            (unless j2 (return-from %json-object (values nil nil)))
            (with-key-mark (key-start text)
              (%store-entry ht k v))
            (setf i (%json-ws text j2)))))
      (cond
        ((and (< i n) (char= (schar text i) #\}))
         (return (values ht (1+ i))))
        ((and (< i n) (char= (schar text i) #\,))
         (incf i)
         (setf i (%json-ws text i))
         (when (and (< i n) (char= (schar text i) #\}))
           (return-from %json-object (values nil nil))))
        (t (return-from %json-object (values nil nil)))))))

(defun %json-array (text i depth)
  (declare (type simple-string text) (type fixnum i depth))
  ;; Too deep: fall back, so the YAML parser signals the limit error (#28).
  (when (and *yaml-max-depth* (> depth *yaml-max-depth*))
    (return-from %json-array (values nil nil)))
  (incf i)
  (setf i (%json-ws text i))
  (let ((n (length text))
        (items (make-array 4 :adjustable t :fill-pointer 0)))
    (when (and (< i n) (char= (schar text i) #\]))
      (return-from %json-array (values items (1+ i))))
    (loop
      (multiple-value-bind (v j) (%json-value text i (1+ depth))
        (unless j (return-from %json-array (values nil nil)))
        (vector-push-extend v items)
        (setf i (%json-ws text j)))
      (cond
        ((and (< i n) (char= (schar text i) #\]))
         (return (values items (1+ i))))
        ((and (< i n) (char= (schar text i) #\,))
         (incf i)
         (setf i (%json-ws text i))
         (when (and (< i n) (char= (schar text i) #\]))
           (return-from %json-array (values nil nil))))
        (t (return-from %json-array (values nil nil)))))))

(defun try-json-fast-path (text)
  "Strict JSON → Lisp mapping. Leftover (including `# comment`) → fail.
   Returns (values value t) or (values nil nil). Decode only — no events."
  (let* ((text (if (simple-string-p text) text (copy-seq text)))
         (i 0)
         (n (length text)))
    (declare (type simple-string text) (type fixnum i n))
    (when (and (plusp n) (char= (schar text 0) #\ufeff))
      (setf i 1))
    (setf i (%json-ws text i))
    (when (>= i n)
      (return-from try-json-fast-path (values nil nil)))
    (multiple-value-bind (val j) (%json-value text i 1)
      (unless j
        (return-from try-json-fast-path (values nil nil)))
      (setf j (%json-ws text j))
      (if (>= j n)
          (values val t)
          (values nil nil)))))

(defun %run-parser (ys)
  "The whole stream on YS: BOM, tag handles, +STR, documents, -STR. Errors
   the parser or a live composer signals get YS's position."
  (handler-bind ((yaml-parse-error
                   (lambda (e) (mark-parse-error e (ys-text ys) (ys-pos ys)))))
    (c-byte-order-mark ys)
    (reset-tag-handles ys)
    (emit ys :stream-start)
    (l-yaml-stream ys)
    (emit ys :stream-end)))

(defun parse-events-from-string (text)
  ;; A fresh YS per call: a shared cache let threads parse each other's
  ;; text (yaml-protocol#25).
  (let ((ys (make-ys (or text ""))))
    (%run-parser ys)
    (take-events ys)))

(defun live-began-p (live)
  "LIVE holds a composed document, a root node or an open collection."
  (or (live-composer-docs live)
      (live-composer-stack live)
      (not (eq (live-composer-root live) :empty))))

(defun %closed-text (text e)
  "TEXT before E's cut, then its open quote closed, then a newline (a cut
   comment would eat the brackets) and its open brackets, innermost first."
  (let* ((closers (%syntax-error-closers e))
         (quote-p (and (plusp (length closers)) (find (char closers 0) "\"'")))
         (brackets (if quote-p (subseq closers 1) closers)))
    (concatenate 'string
                 (subseq text 0 (%syntax-error-cut e))
                 (if quote-p (string (char closers 0)) "")
                 (if (plusp (length brackets)) (string #\Newline) "")
                 brackets)))

(defun %parse-closed (text failure all)
  "Parse the closed text of FAILURE strictly. A syntax error in it with a
   strictly earlier cut is closed again; any other one means closing failed:
   FAILURE is signalled again, now with no CLOSE-DOCUMENT. Other errors
   (duplicate keys, limits) are signalled as themselves."
  (handler-bind ((yaml-syntax-error
                   (lambda (e)
                     (unless (eq e failure)
                       (let ((r (find-restart 'serdes-protocol:close-document e)))
                         (if (and r (< (%syntax-error-cut e) (%syntax-error-cut failure)))
                             (invoke-restart r)
                             (error failure)))))))
    (parse-yaml (%closed-text text failure) :all all)))

(defun parse-yaml-live (text &key all)
  "→ (values VALUE TAGGED-P), or (values VALUE TAGGED-P INCOMPLETE) when a
   handler invoked CLOSE-DOCUMENT on the YAML-SYNTAX-ERROR INCOMPLETE.
   The restart is visible for that condition only, and only when a document
   began before the cut (something open, or a node or document composed)."
  (let ((ys (make-ys (or text "")))
        ;; Fixed small start size per collection; a length-based hint
        ;; preallocated every map / seq and exhausted the heap (#15).
        (live (make-live-composer))
        (failure nil))
    (setf (ys-live ys) live)
    (restart-case
        (handler-bind ((yaml-syntax-error
                         (lambda (e)
                           ;; Decides at signal time, then declines.
                           (when (and (null failure)
                                      (or (plusp (length (%syntax-error-closers e)))
                                          (live-began-p live)))
                             (setf failure e)))))
          (%run-parser ys)
          (live-result live :all all))
      (serdes-protocol:close-document ()
        :report "Return what was read, open strings and collections closed."
        :test (lambda (c) (and failure (or (null c) (eq c failure))))
        (multiple-value-bind (value tagged-p) (%parse-closed text failure all)
          (values value tagged-p failure))))))

(defun parse-yaml (text &key all)
  (let ((text (or text "")))
    (multiple-value-bind (json ok) (try-json-fast-path text)
      (if ok
          (if all (vector json) json)
          (parse-yaml-live text :all all)))))
