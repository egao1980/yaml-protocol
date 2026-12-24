(in-package #:yaml-protocol)

;;; YAML extends JSON: handlers of json-error see YAML failures.
;;; Do not invert — json-protocol must not depend on this package.

(define-condition yaml-error (json-protocol:json-error) ()
  (:report (lambda (c s)
             (format s "YAML error~@[: ~a~]" (json-protocol:json-error-message c)))))

(define-condition yaml-parse-error (yaml-error json-protocol:json-parse-error) ())
(define-condition yaml-encode-error (yaml-error json-protocol:json-encode-error) ())
(define-condition yaml-unsupported-feature (yaml-error) ())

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

(define-condition yaml-parse-limit-error (yaml-parse-error json-protocol:json-parse-limit-error) ()
  (:documentation "Input nests collections deeper than *YAML-MAX-DEPTH*. Also a
JSON-PARSE-LIMIT-ERROR: LIMIT is :MAX-DEPTH, VALUE the limit in force."))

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

(defun yaml-error-message (condition)
  "Synonym for json-error-message (shared slot)."
  (json-protocol:json-error-message condition))
