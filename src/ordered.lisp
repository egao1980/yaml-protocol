(in-package #:yaml-protocol)

;;; Key order (#21).  DECODE :ORDERED T returns mappings as
;;; FSET:REPLAY-MAPs, which keep keys in the order they were read.
;;;
;;; Composing still fills EQUAL hash-tables (aliases, cycles and merge
;;; keys work on them unchanged).  *KEY-ORDER* records each table's keys
;;; as they first arrive, and %TO-ORDERED rebuilds the document before the
;;; tag passes, so tag handlers see replay-maps too.  The default (NIL)
;;; costs one special-variable read per mapping entry.

(defvar *decode-ordered* nil
  "Default for DECODE :ORDERED. True → mappings decode to FSET:REPLAY-MAPs,
which keep the document's key order; NIL → EQUAL hash-tables.")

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

(defvar +converting+ (make-symbol "CONVERTING")
  "Memo mark: a mapping whose replay-map is being built.")

(defun %ordered-cycle (ht)
  "A mapping that contains itself through mappings only (`&a {self: *a}')
has no immutable form. CONTINUE keeps HT, a hash-table, at that place."
  (restart-case
      (error 'yaml-parse-error
             :message "a mapping that contains itself can't be an ordered map")
    (continue ()
      :report "Keep that mapping as a hash-table."
      ht)))

(defun %to-ordered (x memo)
  "X with every composed hash-table replaced by a FSET:REPLAY-MAP in the
recorded key order. Sequences and tagged nodes are updated in place."
  (cond
    ((hash-table-p x)
     (multiple-value-bind (r found) (gethash x memo)
       (cond
         ((and found (eq r +converting+)) (%ordered-cycle x))
         (found r)
         (t
          (setf (gethash x memo) +converting+)
          (let ((m (fset:empty-replay-map)))
            (dolist (k (%ordered-keys x))
              (multiple-value-bind (v present) (gethash k x)
                (when present
                  (setf m (fset:with m (%to-ordered k memo) (%to-ordered v memo))))))
            (setf (gethash x memo) m))))))
    ((and (vectorp x) (not (stringp x)))
     (unless (gethash x memo)
       (setf (gethash x memo) x)
       (loop for i from 0 below (length x)
             do (setf (aref x i) (%to-ordered (aref x i) memo))))
     x)
    ((yaml-tagged-p x)
     (unless (gethash x memo)
       (setf (gethash x memo) x)
       (setf (yaml-tagged-value x) (%to-ordered (yaml-tagged-value x) memo)))
     x)
    (t x)))

;;; Mappings of either kind, for the passes that read them.

(declaim (inline %map-p))
(defun %map-p (x)
  (or (hash-table-p x) (fset:map? x)))

(defun %map-count (m)
  (if (hash-table-p m) (hash-table-count m) (fset:size m)))

(defun %map-entries (m sort-hash-tables)
  "M's entries as (key . value): a replay-map (any FSET map) in its own
order; a hash-table in recorded order, sorted by SORT-HASH-TABLES (a
predicate on keys) when given, else hash order."
  (if (hash-table-p m)
      (let ((pairs (mapcar (lambda (k) (cons k (gethash k m))) (%ordered-keys m))))
        (if sort-hash-tables
            (stable-sort pairs sort-hash-tables :key #'car)
            pairs))
      (let ((pairs '()))
        (fset:do-map (k v m) (push (cons k v) pairs))
        (nreverse pairs))))

(defun ordered-documents (docs)
  "DOCS (a list) with their mappings as replay-maps, when *KEY-ORDER* is on."
  (if *key-order*
      (mapcar (lambda (doc) (%to-ordered doc (make-hash-table :test #'eq))) docs)
      docs))
