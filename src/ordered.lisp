(in-package #:yaml-protocol)

;;; Key order (#21, #23).  DECODE :ORDERED T returns mappings as alists,
;;; which keep keys in the order they were read, as json-protocol writes
;;; alists.  Alists are mutable, so aliases and cycles work.
;;;
;;; Composing still fills EQUAL hash-tables (aliases, cycles and merge
;;; keys work on them unchanged).  *KEY-ORDER* records each table's keys
;;; as they first arrive, and %TO-ORDERED rebuilds the document before the
;;; tag passes, so tag handlers see alists too.  The default (NIL)
;;; costs one special-variable read per mapping entry.

(defvar *decode-ordered* nil
  "Default for DECODE :ORDERED. True → mappings decode to alists in the
document's key order (an empty one to an empty hash-table); NIL → EQUAL
hash-tables.")

(defvar *key-order* nil
  "NIL, or an EQ hash-table: composed hash-table → adjustable vector of
its keys in first-insert order.")

(declaim (inline %note-new-key))
(defun %note-new-key (ht key)
  "Record KEY for HT when keeping order and KEY is new. Call before storing."
  (let ((order *key-order*))
    (when (and order (not (nth-value 1 (gethash key ht))))
      (vector-push-extend key
                          (or (gethash ht order)
                              (setf (gethash ht order)
                                    (make-array 8 :adjustable t :fill-pointer 0)))))))

(defun %ordered-keys (ht)
  "HT's keys in first-insert order when recorded, else hash-table order."
  (let ((v (and *key-order* (gethash ht *key-order*))))
    (if v
        (coerce v 'list)
        (loop for k being the hash-keys of ht collect k))))

(defun %to-ordered (x memo)
  "X with every composed hash-table replaced by an alist in the recorded
key order. The alist's first cell exists before its content, so a mapping
that contains itself (`&a {self: *a}') works. An empty mapping stays an
empty hash-table: NIL would read back as false. Sequences and tagged nodes
are updated in place."
  (cond
    ((hash-table-p x)
     (with-node-memo (x memo :placeholder (head (if (zerop (hash-table-count x))
                                                    x
                                                    (list (cons nil nil)))))
       (unless (eq head x)
         (loop for k in (remove-if-not (lambda (k) (nth-value 1 (gethash k x)))
                                       (%ordered-keys x))
               for cell = head then (setf (cdr cell) (list (cons nil nil)))
               do (setf (car (car cell)) (%to-ordered k memo)
                        (cdr (car cell)) (%to-ordered (gethash k x) memo))))
       head))
    ((typep x 'yaml-sequence)
     (with-node-memo (x memo :placeholder (same x))
       (dotimes (i (length x) same)
         (setf (aref x i) (%to-ordered (aref x i) memo)))))
    ((yaml-tagged-p x)
     (with-node-memo (x memo :placeholder (same x))
       (setf (yaml-tagged-value x) (%to-ordered (yaml-tagged-value x) memo))
       same))
    ((%reference-p x)
     (with-node-memo (x memo :placeholder (same x))
       (setf (%reference-target x) (%to-ordered (%reference-target x) memo))
       same))
    ((%anchored-p x)                 ; reference markers, :ALIASES :REFERENCE
     (with-node-memo (x memo :placeholder (same x))
       (setf (%anchored-node x) (%to-ordered (%anchored-node x) memo))
       same))
    (t x)))

;;; Mappings of either kind, for the passes that read them.  An alist is
;;; a mapping when every element is a pair whose key is a string, symbol,
;;; sequence vector, tagged value or alist (the keys decode gives); else a
;;; list is a sequence.

(defun %alist-key-p (k &optional (nested t))
  (or (stringp k)
      (symbolp k)
      (typep k 'yaml-sequence)
      (yaml-tagged-p k)
      (and nested (consp k) (%alist-map-p k nil))))

(defun %proper-list-p (x)
  "X is a proper list: not dotted, not circular."
  (loop for fast = x then (cddr fast)
        for slow = x then (cdr slow)
        for first = t then nil
        do (cond ((null fast) (return t))
                 ((atom fast) (return nil))
                 ((null (cdr fast)) (return t))
                 ((atom (cdr fast)) (return nil))
                 ((and (not first) (eq fast slow)) (return nil)))))

(defun %alist-map-p (x &optional (nested t))
  "X is a proper list of pairs with mapping keys."
  (and (consp x)
       (%proper-list-p x)
       (every (lambda (pair) (and (consp pair) (%alist-key-p (car pair) nested))) x)))

(declaim (inline %map-p))
(defun %map-p (x)
  (or (hash-table-p x) (%alist-map-p x)))

(defun %map-count (m)
  (if (hash-table-p m) (hash-table-count m) (length m)))

(defun %alist-entry-key (k)
  "An alist key as json-protocol names it (JSON-MEMBER-NAME: a symbol is its
   downcased name); a YAML collection or tagged key stays as it is."
  (if (or (stringp k) (symbolp k))
      (json-protocol:json-member-name k)
      k))

(defun %map-entries (m &optional sort-key)
  "M's entries as (key . value): an alist in its order (the first of a
repeated key wins); a hash-table in recorded order, or when SORT-KEY is given
sorted by code point (CODE-POINT<) on (SORT-KEY key), computed once per key.
Keys whose SORT-KEY is NIL go last, in recorded order."
  (if (hash-table-p m)
      (let ((pairs (mapcar (lambda (k) (cons k (gethash k m))) (%ordered-keys m))))
        (if sort-key
            (mapcar #'cdr
                    (stable-sort (mapcar (lambda (pair) (cons (funcall sort-key (car pair)) pair))
                                         pairs)
                                 (lambda (a b)
                                   (if (and a b) (json-protocol:code-point< a b) (and a (not b))))
                                 :key #'car))
            pairs))
      (let ((seen (make-hash-table :test #'equal)) (pairs '()))
        (dolist (pair m (nreverse pairs))
          (let ((k (%alist-entry-key (car pair))))
            (unless (gethash k seen)
              (setf (gethash k seen) t)
              (push (cons k (cdr pair)) pairs)))))))

(defun ordered-documents (docs)
  "DOCS (a list) with their mappings as alists in document key order, when
   *KEY-ORDER* is on. An empty mapping stays an empty hash-table."
  (if *key-order*
      (mapcar (lambda (doc) (%to-ordered doc (make-hash-table :test #'eq))) docs)
      docs))
