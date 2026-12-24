(in-package #:yaml-protocol)

;;;; serdes-protocol event parser for :yaml (yaml-protocol#47).
;;;; Walks the RAW tree DECODE-ALL composes, so merges, key strings, tags and
;;;; the source depth limit are exactly DECODE's. Aliases are the same EQ node:
;;;; walking it again replays them without expanding anything.

(defstruct (%walk-frame (:constructor %walk-frame (node kind entries)))
  "One open collection. KIND is :ARRAY (NODE a vector) or :OBJECT (ENTRIES the
   (key . value) pairs left)."
  node
  (kind :array :type (member :array :object))
  (entries '() :type list)
  (index 0 :type fixnum)
  pending
  (pending-p nil :type boolean))

(defclass yaml-event-parser (serdes-protocol:serdes-event-parser)
  ((documents :initarg :documents :initform #() :type vector
              :documentation "RAW documents from DECODE-ALL :ORDERED T.")
   (index :initform 0 :type fixnum
          :documentation "Next document to walk.")
   (stack :initform '() :type list
          :documentation "Open %WALK-FRAMEs, innermost first.")
   (depth :initform 0 :type fixnum
          :documentation "Open collections the consumer has seen.")
   (max-depth :initarg :max-depth :initform nil :type (or null (integer 0))
              :documentation "Nesting limit in force at construction, or NIL.")
   (max-string-length :initarg :max-string-length :initform nil
                      :type (or null (integer 0))
                      :documentation "Longest key or string value, or NIL."))
  (:documentation "Pull parser of serdes events over YAML text. Several
documents give their roots' events back to back; aliases replay the anchored
node; non-core tags are dropped as in RAW."))

(defun %event-source-text (source)
  "SOURCE as a string. A pathname is read as octets and decoded as
   %SOURCE-STRING decodes octets; anything else goes to %SOURCE-STRING."
  (if (pathnamep source)
      (with-open-file (in source :element-type '(unsigned-byte 8))
        (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (%source-string (subseq octets 0 (read-sequence octets in)))))
      (%source-string source)))

(defmethod serdes-protocol:backend-make-event-parser
    ((backend yaml-serdes-backend) source &key max-depth max-string-length)
  "Compose SOURCE (string, octets, character stream or pathname) under
*YAML-MAX-DEPTH*, bound to MAX-DEPTH when that is non-NIL. Malformed text and
source nesting past the limit signal here; the rest at PARSE-NEXT-EVENT."
  (check-type max-string-length (or null (integer 0)))
  (let ((*yaml-max-depth* (or max-depth *yaml-max-depth*)))
    (make-instance 'yaml-event-parser
                   :backend backend :source source
                   :max-depth *yaml-max-depth*
                   :max-string-length max-string-length
                   :documents (nth-value 1 (decode-all (%event-source-text source)
                                                       :ordered t :tags nil)))))

(defun %check-string (parser string)
  (let ((max (slot-value parser 'max-string-length)))
    (when (and max (> (length string) max))
      (error 'yaml-parse-limit-error
             :limit :max-string-length :value max
             :message (format nil "string of ~D characters is longer than ~D (:max-string-length)"
                              (length string) max)))
    string))

(defun %walk-open (parser node kind entries)
  (with-slots (stack depth max-depth) parser
    (when (find node stack :key #'%walk-frame-node :test #'eq)
      (error 'yaml-parse-error
             :message "recursive alias: a node that contains itself has no event form"))
    (when (and max-depth (>= depth max-depth))
      (%nesting-limit-error max-depth))
    (push (%walk-frame node kind entries) stack)
    (incf depth)
    (values (if (eq kind :array) :begin-array :begin-object) nil)))

(defun %walk-node (parser node)
  "The first event of NODE: a :VALUE, or the begin event of a collection."
  (cond ((stringp node) (values :value (%check-string parser node)))
        ((typep node 'yaml-sequence) (%walk-open parser node :array '()))
        ((consp node) (%walk-open parser node :object node))
        ((hash-table-p node)            ; an empty mapping under :ORDERED T
         (%walk-open parser node :object
                     (loop for k being the hash-keys of node using (hash-value v)
                           collect (cons k v))))
        (t (values :value node))))

(defun %walk-close (parser kind)
  (with-slots (stack depth) parser
    (pop stack)
    (decf depth)
    (values (if (eq kind :array) :end-array :end-object) nil)))

(defmethod serdes-protocol:parse-next-event ((parser yaml-event-parser))
  "→ (values EVENT VALUE); (values NIL NIL) at EOF and on every later call."
  (with-slots (documents index stack) parser
    (let ((frame (first stack)))
      (cond ((null frame)
             (if (< index (length documents))
                 (%walk-node parser (aref documents (prog1 index (incf index))))
                 (values nil nil)))
            ((eq (%walk-frame-kind frame) :array)
             (let ((node (%walk-frame-node frame))
                   (i (%walk-frame-index frame)))
               (cond ((< i (length node))
                      (setf (%walk-frame-index frame) (1+ i))
                      (%walk-node parser (aref node i)))
                     (t (%walk-close parser :array)))))
            ((%walk-frame-pending-p frame)
             (setf (%walk-frame-pending-p frame) nil)
             (%walk-node parser (shiftf (%walk-frame-pending frame) nil)))
            ((%walk-frame-entries frame)
             (destructuring-bind (key . value) (pop (%walk-frame-entries frame))
               (unless (stringp key)
                 (error 'yaml-parse-error
                        :message "a collection as a mapping key has no event form"))
               (setf (%walk-frame-pending frame) value
                     (%walk-frame-pending-p frame) t)
               (values :object-key (%check-string parser key))))
            (t (%walk-close parser :object))))))

(defmethod serdes-protocol:close-event-parser ((parser yaml-event-parser))
  "Drop the composed documents; later PARSE-NEXT-EVENT calls give EOF."
  (with-slots (documents index stack depth) parser
    (setf documents #() index 0 stack '() depth 0))
  (call-next-method))
