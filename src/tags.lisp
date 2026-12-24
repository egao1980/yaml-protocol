(in-package #:yaml-protocol)

;;; Tags (yaml-protocol#17).
;;;
;;; Names: tags are matched resolved, as the parser gives them.  `!!x' is
;;; tag:yaml.org,2002:x, `%TAG' handles and `!<uri>' expand, and a local
;;; `!x' stays "!x".  NORMALIZE-TAG does the same for the names callers
;;; register, so "!!binary" and "tag:yaml.org,2002:binary" are one tag.
;;;
;;; Compose: the core JSON tags (`!', str, int, float, bool, null, seq,
;;; map, merge) give plain values as before.  Any other tag is kept: the
;;; node composes to a YAML-TAGGED holding the tag, the content (a scalar
;;; stays its source text) and the scalar style.  Anchors bind the wrapper,
;;; so aliases stay EQ.
;;;
;;; Decode returns (values TYPED RAW).  TYPED is the graph with wrappers,
;;; each one replaced by its registered decode handler's object.  RAW is
;;; the JSON graph with no tags, as decode gave before #17: a tagged
;;; scalar resolves as an untagged one of its style.  With no kept tag in
;;; a document RAW is EQ to TYPED and nothing is copied.
;;;
;;; Handlers: REGISTER-YAML-TAG in a YAML-TAG-REGISTRY (*YAML-TAGS* by
;;; default, or :TAGS per call).  :DECODE (content tag) → object; it sees
;;; its content with nested handlers already applied.  :ENCODE object →
;;; content for objects of :TYPE; a second value overrides the tag.
;;;
;;; Cycles (#19): a node that refers back to itself (`&a !Node {self: *a}')
;;; needs its object before its content exists, as PyYAML's two-step
;;; constructors (`yield obj', then fill).  :MAKE (tag) → a fresh object,
;;; used for every reference; :FILL (object content tag) then sets it up
;;; from the content, which may hold the object itself.  A one-step
;;; :DECODE node reached again while its content is still being built is
;;; a YAML-TAG-ERROR (PyYAML: "found unconstructable recursive node").
;;;
;;; A handler that signals, or such a cycle, is a YAML-TAG-ERROR with
;;; USE-VALUE (an object to use) and CONTINUE (keep the YAML-TAGGED; after
;;; :FILL, keep the object as it is).
;;;
;;; Encode: YAML-TAGGED and registered objects are written with their tag
;;; (`!!x', `!x' or `!<uri>').  :json style has no tags: it writes the
;;; content.

(defparameter +yaml-org-tag-prefix+ "tag:yaml.org,2002:")

(defparameter +core-tags+
  (cons "!"
        (mapcar (lambda (name) (concatenate 'string +yaml-org-tag-prefix+ name))
                '("str" "int" "float" "bool" "null" "seq" "map" "merge"))))

(defun %kept-tag-p (tag)
  "T when TAG is not core: the node composes to a YAML-TAGGED."
  (and tag (not (member tag +core-tags+ :test #'string=))))

(defstruct (yaml-tagged (:constructor make-yaml-tagged (tag value &optional style))
                        (:copier nil))
  "A node with a tag that has no decode handler: TAG (resolved), VALUE
(a string for a scalar, else the composed vector / hash-table) and the
scalar STYLE (:plain, :single-quoted, … or NIL)."
  (tag "" :type string)
  (value nil)
  (style nil))

(defmethod print-object ((object yaml-tagged) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~A ~S" (yaml-tagged-tag object) (yaml-tagged-value object))))

(defun normalize-tag (tag)
  "TAG as the parser resolves it: `!<uri>' → uri, `!!x' →
tag:yaml.org,2002:x with %XX decoded; `!x' and full tags as given."
  (check-type tag string)
  (let ((n (length tag)))
    (cond
      ((and (>= n 3) (string= "!<" tag :end2 2) (char= (char tag (1- n)) #\>))
       (subseq tag 2 (1- n)))
      ((and (> n 2) (string= "!!" tag :end2 2))
       (concatenate 'string +yaml-org-tag-prefix+
                    (encoding-protocol:percent-decode (subseq tag 2))))
      ((and (> n 1) (char= (char tag 0) #\!))
       (concatenate 'string "!" (encoding-protocol:percent-decode (subseq tag 1))))
      (t tag))))

;;; Registry

(defstruct (yaml-tag-entry (:constructor %make-yaml-tag-entry (tag decode encode type make fill))
                           (:copier nil))
  (tag "" :type string)
  (decode nil)
  (encode nil)
  (type nil)
  (make nil)
  (fill nil))

(defstruct (yaml-tag-registry (:constructor make-yaml-tag-registry ())
                              (:copier nil))
  "Tag handlers by resolved tag, and the encodable types in registration order."
  (by-tag (make-hash-table :test #'equal) :type hash-table)
  (by-type '() :type list))

(defvar *yaml-tags* (make-yaml-tag-registry)
  "Default tag registry for DECODE / ENCODE. Register at load time; pass
:TAGS for a per-call registry.")

(defun register-yaml-tag (tag &key decode make fill encode type (registry *yaml-tags*))
  "Handle TAG (any spelling NORMALIZE-TAG takes).
DECODE: (content tag) → object. Or two-step, for nodes that refer to
themselves: MAKE (tag) → object, then FILL (object content tag).
ENCODE: object of TYPE → content (second value: tag). Replaces an
earlier registration of TAG. Returns the resolved tag."
  (check-type registry yaml-tag-registry)
  (flet ((bad (why) (error 'yaml-tag-registration-error :tag tag :reason why)))
    (when (and encode (null type)) (bad ":encode needs :type"))
    (when (and decode make) (bad "give :decode or :make, not both"))
    (when (and fill (null make)) (bad ":fill needs :make")))
  (let ((name (normalize-tag tag)))
    (unregister-yaml-tag name :registry registry)
    (let ((entry (%make-yaml-tag-entry name
                                       (and decode (coerce decode 'function))
                                       (and encode (coerce encode 'function))
                                       type
                                       (and make (coerce make 'function))
                                       (and fill (coerce fill 'function)))))
      (setf (gethash name (yaml-tag-registry-by-tag registry)) entry)
      (when encode
        (setf (yaml-tag-registry-by-type registry)
              (append (yaml-tag-registry-by-type registry) (list entry)))))
    name))

(defun unregister-yaml-tag (tag &key (registry *yaml-tags*))
  "Forget TAG's handlers. T when it had any."
  (check-type registry yaml-tag-registry)
  (let ((name (normalize-tag tag)))
    (setf (yaml-tag-registry-by-type registry)
          (remove name (yaml-tag-registry-by-type registry)
                  :key #'yaml-tag-entry-tag :test #'string=))
    (remhash name (yaml-tag-registry-by-tag registry))))

(defun find-yaml-tag (tag &key (registry *yaml-tags*))
  "→ (values decode encode type make fill) for TAG, or NIL."
  (let ((entry (gethash (normalize-tag tag) (yaml-tag-registry-by-tag registry))))
    (and entry
         (values (yaml-tag-entry-decode entry)
                 (yaml-tag-entry-encode entry)
                 (yaml-tag-entry-type entry)
                 (yaml-tag-entry-make entry)
                 (yaml-tag-entry-fill entry)))))

(defun %encoder-for (object registry)
  "The first entry whose :TYPE OBJECT is, or NIL."
  (and registry
       (find-if (lambda (entry) (typep object (yaml-tag-entry-type entry)))
                (yaml-tag-registry-by-type registry))))

;;; After compose: RAW copy, then handlers on TYPED.

(defun %raw-value (x memo)
  "X without tags (memoized by EQ, so shared nodes stay shared)."
  (cond
    ((yaml-tagged-p x)
     (with-node-memo (x memo)
       (let ((v (yaml-tagged-value x)))
         (if (stringp v)
             (%resolve-scalar-raw v nil (yaml-tagged-style x))
             (%raw-value v memo)))))
    ((%reference-p x)
     (with-node-memo (x memo)
       (%reference (%reference-name x) (%raw-value (%reference-target x) memo))))
    ((%anchored-p x)                 ; reference markers, :ALIASES :REFERENCE
     (with-node-memo (x memo)
       (%anchored (%anchored-name x) (%raw-value (%anchored-node x) memo))))
    ((consp x)
     ;; Ordered mode (#23): an alist; its first cell exists before its content.
     (with-node-memo (x memo :placeholder (head (list (cons nil nil))))
       (loop for (k . v) in x
             for cell = head then (setf (cdr cell) (list (cons nil nil)))
             do (setf (car (car cell)) (stringify-key (%raw-value k memo))
                      (cdr (car cell)) (%raw-value v memo)))
       head))
    ((hash-table-p x)
     (with-node-memo (x memo :placeholder
                        (copy (make-hash-table :test #'equal
                                               :size (max 8 (hash-table-count x)))))
       (maphash (lambda (k v)
                  (setf (gethash (stringify-key (%raw-value k memo)) copy)
                        (%raw-value v memo)))
                x)
       copy))
    ((typep x 'yaml-sequence)
     (with-node-memo (x memo :placeholder
                        (copy (make-array (length x) :adjustable t :fill-pointer 0)))
       (loop for item across x
             do (vector-push-extend (%raw-value item memo) copy))
       copy))
    (t x)))

(define-condition yaml-tag-error (yaml-parse-error)
  ((tag :initarg :tag :reader yaml-tag-error-tag))
  (:documentation "A tag that cannot be applied: a decode handler that failed
   (its error is the inherited CAUSE), text that does not fit a Core tag, a
   node that refers to itself under a one-step handler.")
  (:report (lambda (c s)
             (format s "YAML tag error: ~A"
                     (or (json-protocol:json-error-message c)
                         (format nil "tag ~A" (yaml-tag-error-tag c))))
             (when (yaml-parse-error-line c)
               (format s " (line ~D, column ~D)"
                       (yaml-parse-error-line c) (yaml-parse-error-column c))))))

(defun yaml-tag-error-cause (condition)
  "The error a decode handler signalled, or NIL: JSON-ERROR-CAUSE."
  (json-protocol:json-error-cause condition))

(define-condition yaml-tag-registration-error (error)
  ((tag :initarg :tag :reader yaml-tag-registration-error-tag)
   (reason :initarg :reason :reader yaml-tag-registration-error-reason))
  (:documentation "REGISTER-YAML-TAG called with arguments that do not go
   together. A caller mistake, so no YAML-ERROR.")
  (:report (lambda (c s)
             (format s "register-yaml-tag ~A: ~A"
                     (yaml-tag-registration-error-tag c)
                     (yaml-tag-registration-error-reason c)))))

(defmacro with-tag-restarts ((keep) &body body)
  "BODY with USE-VALUE (return its object) and CONTINUE (return KEEP): the
   restarts of a YAML-TAG-ERROR."
  `(restart-case (progn ,@body)
     (use-value (object)
       :report "Use another object for this node."
       object)
     (continue ()
       :report "Keep the node as it is."
       ,keep)))

(defun %tag-failure (tag cause keep &optional message)
  "Signal YAML-TAG-ERROR for TAG; USE-VALUE returns its object, CONTINUE KEEP."
  (with-tag-restarts (keep)
    (error 'yaml-tag-error
           :tag tag :cause cause
           :message (or message (format nil "tag ~A: ~A" tag cause)))))

(defun %call-handler (fn keep tag &rest args)
  "FN on ARGS; a failure is a YAML-TAG-ERROR (CONTINUE returns KEEP).
Signalled from a HANDLER-BIND, so FN's frames and restarts are still there."
  (with-tag-restarts (keep)
    (handler-bind ((error (lambda (e)
                            (unless (typep e 'yaml-tag-error)
                              (error 'yaml-tag-error
                                     :tag tag :cause e
                                     :message (format nil "tag ~A: ~A" tag e))))))
      (apply fn args))))

(defvar +in-progress+ (make-symbol "IN-PROGRESS")
  "Memo mark: a one-step node whose content is being built.")

(defun %typed-value (x registry memo)
  "X with registered decode handlers applied (containers updated in place)."
  (cond
    ((yaml-tagged-p x)
     (multiple-value-bind (r found) (gethash x memo)
       (cond
         ((and found (eq r +in-progress+))
          (let ((tag (yaml-tagged-tag x)))
            (%tag-failure tag nil x
                          (format nil "tag ~A: the node refers to itself; register it with :make / :fill"
                                  tag))))
         (found r)
         (t
          (let* ((tag (yaml-tagged-tag x))
                 (entry (gethash tag (yaml-tag-registry-by-tag registry))))
            (cond
              ((and entry (yaml-tag-entry-make entry))
               ;; Two-step: every reference, cycles included, gets OBJ.
               (let ((obj (%call-handler (yaml-tag-entry-make entry) x tag tag)))
                 (setf (gethash x memo) obj)
                 (let ((content (%typed-value (yaml-tagged-value x) registry memo))
                       (fill (yaml-tag-entry-fill entry)))
                   (if (eq obj x)
                       (setf (yaml-tagged-value x) content) ; :make failed, CONTINUE
                       (when fill
                         (%call-handler fill obj tag obj content tag))))
                 obj))
              ((and entry (yaml-tag-entry-decode entry))
               (setf (gethash x memo) +in-progress+)
               (setf (yaml-tagged-value x) (%typed-value (yaml-tagged-value x) registry memo))
               (setf (gethash x memo)
                     (%call-handler (yaml-tag-entry-decode entry) x tag
                                    (yaml-tagged-value x) tag)))
              (t
               ;; No handler: the wrapper stays; its content may hold handled nodes.
               (setf (gethash x memo) x)
               (setf (yaml-tagged-value x) (%typed-value (yaml-tagged-value x) registry memo))
               x)))))))
    ((consp x)
     ;; Ordered mode (#23): an alist, updated in place.
     (with-node-memo (x memo :placeholder (same x))
       (dolist (pair x same)
         (setf (car pair) (%typed-value (car pair) registry memo)
               (cdr pair) (%typed-value (cdr pair) registry memo)))))
    ((hash-table-p x)
     (with-node-memo (x memo :placeholder (same x))
       (let ((changes '()))
         (maphash (lambda (k v)
                    (let ((k2 (%typed-value k registry memo))
                          (v2 (%typed-value v registry memo)))
                      (unless (and (eq k k2) (eq v v2))
                        (push (list k k2 v2) changes))))
                  x)
         (loop for (k k2 v2) in changes
               do (unless (eq k k2) (remhash k x))
                  (setf (gethash k2 x) v2)))
       same))
    ((typep x 'yaml-sequence)
     (with-node-memo (x memo :placeholder (same x))
       (dotimes (i (length x) same)
         (setf (aref x i) (%typed-value (aref x i) registry memo)))))
    (t x)))

(defun finish-tags (doc tagged-p registry)
  "→ (values TYPED RAW) for one composed document."
  (if (not tagged-p)
      (values doc doc)
      (let ((raw (%raw-value doc (make-hash-table :test #'eq))))
        (values (if (and registry
                         (plusp (hash-table-count (yaml-tag-registry-by-tag registry))))
                    (%typed-value doc registry (make-hash-table :test #'eq))
                    doc)
                raw))))

;;; Encode side

(defparameter +tag-suffix-safe+ "#;/?:@&=+$_.~*'()"
  "[40] ns-tag-char beyond the unreserved set (no `!', no flow indicators).")

(defparameter +tag-uri-safe+ "#;/?:@&=+$,_.!~*'()[]"
  "[39] ns-uri-char beyond the unreserved set (verbatim tags).")

(defun tag-shorthand (tag)
  "TAG as written: `!!x' for tag:yaml.org,2002:x, `!x' for a local tag,
else `!<uri>'. Characters a tag cannot hold are %XX (UTF-8)."
  (let ((pl (length +yaml-org-tag-prefix+)))
    (cond
      ((and (> (length tag) pl) (string= +yaml-org-tag-prefix+ tag :end2 pl))
       (concatenate 'string "!!"
                    (encoding-protocol:percent-encode (subseq tag pl) :safe +tag-suffix-safe+)))
      ((and (> (length tag) 1) (char= (char tag 0) #\!))
       (concatenate 'string "!"
                    (encoding-protocol:percent-encode (subseq tag 1) :safe +tag-suffix-safe+)))
      (t
       (concatenate 'string "!<"
                    (encoding-protocol:percent-encode tag :safe +tag-uri-safe+)
                    ">")))))
