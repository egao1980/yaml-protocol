(in-package #:yaml-protocol)

;;; YAML extends JSON: handlers of json-error see YAML failures.
;;; Do not invert — json-protocol must not depend on this package.

(define-condition yaml-error (json-protocol:json-error) ()
  (:report (lambda (c s)
             (format s "YAML error~@[: ~a~]" (json-protocol:json-error-message c)))))

(define-condition yaml-parse-error (yaml-error json-protocol:json-parse-error)
  ((position :initarg :position :initform nil :accessor yaml-parse-error-position
             :documentation "Character offset into the decoded text, or NIL.")
   (line :initarg :line :initform nil :accessor yaml-parse-error-line
         :documentation "1-based line (CRLF, CR and LF each end one line), or NIL.")
   (column :initarg :column :initform nil :accessor yaml-parse-error-column
           :documentation "0-based column, as libyaml marks it, or NIL."))
  (:documentation "YAML input that cannot be parsed or composed. POSITION, LINE
and COLUMN locate it when known; the message is the bare text.")
  (:report (lambda (c s)
             (format s "YAML error~@[: ~a~]" (json-protocol:json-error-message c))
             (when (yaml-parse-error-line c)
               (format s " (line ~D, column ~D)"
                       (yaml-parse-error-line c) (yaml-parse-error-column c))))))

(define-condition yaml-syntax-error (yaml-parse-error json-protocol:json-syntax-error)
  ((cut :initarg :cut :initform nil :reader %syntax-error-cut
        :documentation "Where the closed text ends: POSITION, or the backslash of an escape cut short.")
   (closers :initarg :closers :initform "" :reader %syntax-error-closers
            :documentation "Closing characters of the quoted scalar and flow collections open at the cut, innermost first."))
  (:documentation "Text the YAML grammar rejects, end of input inside a quoted
scalar or a flow collection included. Also a JSON-SYNTAX-ERROR, so a
SERDES-SYNTAX-ERROR: the serdes position, line and column readers give the
YAML ones, and EOF-P is true when the input ended at the cut. DECODE and
DECODE-ALL offer SERDES-PROTOCOL:CLOSE-DOCUMENT with it when a document
began before the cut. Unknown aliases, duplicate keys, tag errors and
limits are other classes and never close."))
(define-condition yaml-encode-error (yaml-error json-protocol:json-encode-error) ())
(define-condition yaml-object-key-error (yaml-parse-error)
  ((key :initarg :key :reader yaml-object-key-error-key)
   (object-class :initarg :object-class :reader yaml-object-key-error-class))
  (:documentation "A mapping key that names no initarg of the OBJECT-CLASS given
to DECODE. Restarts: CONTINUE skips the key; USE-VALUE takes the initarg (a
keyword) to pass instead.")
  (:report (lambda (c s)
             (format s "YAML error: key ~S is not an initarg of ~S"
                     (yaml-object-key-error-key c)
                     (yaml-object-key-error-class c)))))

(define-condition yaml-backend-missing (yaml-error) ()
  (:documentation "*YAML-BACKEND* is NIL when ENCODE / DECODE needs it. Restarts:
USE-VALUE takes a backend for this call; STORE-VALUE installs one (by default
the native backend) in *YAML-BACKEND*."))

(define-condition yaml-duplicate-key-error
    (yaml-parse-error json-protocol:json-duplicate-name-error) ()
  (:documentation "A mapping repeats a key under :DUPLICATE-KEYS :ERROR (YAML 1.2.2
3.2.1.1: keys are unique). Restarts as JSON-PROTOCOL:STORE-MEMBER: CONTINUE
keeps the first value, USE-VALUE stores the value given."))

(define-condition yaml-unsupported-value-error
    (yaml-encode-error json-protocol:json-unsupported-value-error) ()
  (:documentation "ENCODE met a value outside the YAML mapping (a character, a
structure, ...). Also a JSON-UNSUPPORTED-VALUE-ERROR: JSON-ERROR-DATUM is the
value. Restart USE-VALUE gives the value to write in its place."))

(define-condition yaml-parse-limit-error (yaml-parse-error json-protocol:json-parse-limit-error) ()
  (:documentation "Input past a limit. Also a JSON-PARSE-LIMIT-ERROR: LIMIT is
:MAX-DEPTH (collections nested deeper than *YAML-MAX-DEPTH*) or
:MAX-STRING-LENGTH (the serdes event parser's string limit), VALUE the limit in
force."))

(defvar *yaml-max-depth* 1000
  "Deepest collection nesting DECODE, PARSE-EVENTS and COMPOSE-EVENTS accept,
or NIL for no limit (deep input then exhausts the control stack).")

(defvar *yaml-depth* 0
  "Collections open around the current parse or compose step.")

(defun %nesting-limit-error (max)
  (error 'yaml-parse-limit-error
         :limit :max-depth :value max
         :message (format nil "collections nested deeper than ~D (*yaml-max-depth*)" max)))

(defmacro with-nesting (&body body)
  "Run BODY one collection deeper; signal YAML-PARSE-LIMIT-ERROR past
*YAML-MAX-DEPTH*."
  `(let ((*yaml-depth* (1+ *yaml-depth*)))
     (let ((max *yaml-max-depth*))
       (when (and max (> *yaml-depth* max))
         (%nesting-limit-error max)))
     ,@body))

(defun text-mark (text position)
  "→ (values LINE COLUMN) of POSITION in TEXT: 1-based line, 0-based column.
   CRLF, CR and LF each end one line."
  (let ((line 1) (line-start 0) (end (min position (length text))))
    (loop with i = 0
          while (< i end)
          do (let ((c (char text i)))
               (cond ((char= c #\Newline)
                      (incf line) (setf line-start (1+ i)))
                     ((char= c #\Return)
                      (when (and (< (1+ i) (length text))
                                 (char= (char text (1+ i)) #\Newline))
                        (incf i))
                      (incf line) (setf line-start (min (1+ i) end)))))
             (incf i))
    (values line (max 0 (- end line-start)))))

(defun mark-parse-error (condition text position)
  "Fill CONDITION's POSITION from POSITION unless it has one, then its LINE
   and COLUMN from that position in TEXT (when TEXT is given and the line is
   not known yet)."
  (unless (yaml-parse-error-position condition)
    (setf (yaml-parse-error-position condition) position))
  (let ((at (yaml-parse-error-position condition)))
    (when (and text at (null (yaml-parse-error-line condition)))
      (multiple-value-bind (line column) (text-mark text at)
        (setf (yaml-parse-error-line condition) line
              (yaml-parse-error-column condition) column))))
  condition)

(defun yaml-error-message (condition)
  "Synonym for json-error-message (shared slot)."
  (json-protocol:json-error-message condition))

(defun yaml-error-cause (condition)
  "Synonym for json-error-cause (shared slot): the underlying condition or NIL."
  (json-protocol:json-error-cause condition))
