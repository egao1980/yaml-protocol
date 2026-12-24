(in-package #:yaml-protocol)

;;; The node model, stated once for every graph walk (yaml-protocol#42):
;;; scalars, sequences (a vector that is not a string, or a list),
;;; mappings (an EQUAL hash-table, or an alist in ordered mode) and tagged
;;; nodes.  Walks memoize by EQ so shared nodes stay shared and cycles end.

(deftype yaml-sequence ()
  "A sequence node as composed: a vector that is not a string."
  '(and vector (not string)))

(defmacro with-node-memo ((x memo &key placeholder) &body body)
  "X's entry in MEMO when it has one. Else BODY's value, stored for X.
   PLACEHOLDER (VAR FORM): FORM is bound to VAR and stored before BODY runs,
   so a cycle back to X finds it."
  (let ((r (gensym "R")) (found (gensym "FOUND")) (key (gensym "X")))
    `(let ((,key ,x))
       (multiple-value-bind (,r ,found) (gethash ,key ,memo)
         (if ,found
             ,r
             ,(if placeholder
                  (destructuring-bind (var form) placeholder
                    `(let ((,var ,form))
                       (setf (gethash ,key ,memo) ,var)
                       (setf (gethash ,key ,memo) (progn ,@body))))
                  `(setf (gethash ,key ,memo) (progn ,@body))))))))

(defmacro do-list-items ((item list) &body body)
  "BODY with ITEM bound to each element of LIST. A circular list stops at
   its first repeated cell; a dotted tail is the last item."
  (let ((cell (gensym "CELL")) (seen (gensym "SEEN")) (visit (gensym "VISIT")))
    `(flet ((,visit (,item) ,@body))
       (let ((,seen (make-hash-table :test #'eq)))
         (loop for ,cell = ,list then (cdr ,cell)
               while (consp ,cell)
               until (gethash ,cell ,seen)
               do (setf (gethash ,cell ,seen) t)
                  (,visit (car ,cell))
               finally (when (and ,cell (atom ,cell))
                         (,visit ,cell)))))))

(defun %circular-list-p (x)
  "X is a list whose cdr chain comes back to one of its cells."
  (let ((seen (make-hash-table :test #'eq)))
    (loop for cell = x then (cdr cell)
          while (consp cell)
          thereis (prog1 (gethash cell seen)
                    (setf (gethash cell seen) t)))))
