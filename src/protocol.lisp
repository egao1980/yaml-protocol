(in-package #:yaml-protocol)

;;; YAML extends JSON (CLOS). Shared mapping; extra surface is :style / decode-all.
;;; A yaml-backend is a json-backend. Do not bind *json-backend* to one by
;;; default — JSON stays on jzon (RFC 8259), not the YAML parser.

(defvar *yaml-backend* nil
  "Current YAML backend object.")

(defclass yaml-backend (json-protocol:json-backend) ()
  (:documentation "YAML 1.2 backend; subclass of json-backend."))

(defparameter *default-yaml-style* :block
  "Default encode style. :block is YAML. :json is optional JSON-schema YAML.")

(defgeneric backend-encode (backend value &key stream style tags)
  (:documentation "Encode VALUE as YAML. STYLE defaults to :block.
   :json is optional (JSON-schema YAML), never the default.
   TAGS is the tag registry for registered types (src/tags.lisp)."))

(defgeneric backend-decode (backend source &key all object-class tags ordered)
  (:documentation "Decode SOURCE (string, octets, or character stream).
   ALL true → vector of documents.
   OBJECT-CLASS is post-compose (see INITIALIZE-OBJECT).
   → (values TYPED RAW); TAGS is the tag registry (src/tags.lisp).
   ORDERED true → mappings are FSET:REPLAY-MAPs in document key order."))

(defun null-p (object)
  (json-protocol:null-p object))

(defun true-p (object)
  (json-protocol:true-p object))

(defun false-p (object)
  (json-protocol:false-p object))

(defun %source-string (source)
  (etypecase source
    (string source)
    ((vector (unsigned-byte 8))
     (encoding-protocol:decode source))
    (stream
     (with-output-to-string (o)
       (loop for c = (read-char source nil nil)
             while c do (write-char c o))))))

(defclass native-yaml-backend (yaml-backend) ()
  (:documentation "Built-in YAML 1.2 parser/emitter (JSON-compatible Core schema)."))

(defun make-yaml-backend ()
  (make-instance 'native-yaml-backend))

(defun initialize-object (class table)
  "Post-compose object initialization. CLASS is:
   - NIL — leave the composed value (hash-table / vector / scalar)
   - a function designator — (FUNCALL CLASS composed)
   - a class designator — MAKE-INSTANCE with keyword initargs from mapping
     keys (STRING-UPCASE interned in KEYWORD). Nested mappings stay
     hash-tables. Non-mapping root → yaml-parse-error."
  (cond
    ((null class) table)
    ((functionp class) (funcall class table))
    ((and (symbolp class) (fboundp class) (not (find-class class nil)))
     (funcall class table))
    ((not (%map-p table))
     (error 'yaml-parse-error
            :message "object-class requires a mapping at the document root"))
    (t
     (apply #'make-instance class
            (loop for (k . v) in (%map-entries table nil)
                  collect (intern (string-upcase (if (stringp k)
                                                     k
                                                     (princ-to-string k)))
                                  :keyword)
                  collect v)))))

(defun parse-events (source)
  "Parse SOURCE to packed YAML-EVENTS (stride 7). Box with BOX-EVENTS."
  (unless *yaml-backend*
    (error 'yaml-parse-error :message "*yaml-backend* is unbound — load yaml-protocol"))
  (handler-case
      (parse-events-from-string (%source-string source))
    (yaml-error (e) (error e))
    (error (e)
      (error 'yaml-parse-error
             :message (format nil "YAML parse failed: ~A" e)))))

(defmethod backend-decode ((backend native-yaml-backend) source
                           &key all object-class (tags *yaml-tags*)
                             (ordered *decode-ordered*))
  (declare (ignore backend))
  (let ((*key-order* (and ordered (make-hash-table :test #'eq))))
    (%backend-decode source all object-class tags)))

(defun %backend-decode (source all object-class tags)
  (multiple-value-bind (value tagged-p)
      (handler-case
          (parse-yaml (%source-string source) :all all)
        (yaml-error (e) (error e))
        (error (e)
          (error 'yaml-parse-error
                 :message (format nil "YAML parse failed: ~A" e))))
    ;; Outside the handler-case: tag handlers' restarts stay reachable.
    (multiple-value-bind (typed raw)
        (finish-documents (if all (coerce value 'list) (list value))
                          tagged-p tags all)
      (values (cond
                ((null object-class) typed)
                (all
                 (map 'vector (lambda (doc) (initialize-object object-class doc)) typed))
                (t (initialize-object object-class typed)))
              raw))))

(defun %emit (value stream emitter)
  (handler-case
      (if stream
          (progn (funcall emitter value stream) (values))
          (with-output-to-string (o)
            (funcall emitter value o)))
    (yaml-error (e) (error e))
    (error (e)
      (error 'yaml-encode-error
             :message (format nil "YAML encode failed: ~A" e)))))

(defmethod backend-encode ((backend native-yaml-backend) value
                           &key stream style (tags *yaml-tags*))
  (declare (ignore backend))
  (let ((style (or style *default-yaml-style*))
        (*emit-tags* tags)
        (*emit-views* (make-hash-table :test #'eq)))
    (ecase style
      (:json
       (when (graph-cyclic-p value)
         (error 'yaml-encode-error
                :message "cycle cannot be encoded as :json (no anchors)"))
       ;; Optional: reuse a loaded JSON backend. Not required.
       (if json-protocol:*json-backend*
           (json-protocol:encode value :stream stream)
           (%emit value stream #'emit-json)))
      (:block
       ;; yaml-protocol#11: a block document ends with one newline, as
       ;; PyYAML's dump does (yamllint new-line-at-end-of-file).
       (%emit value stream
              (lambda (value stream)
                (emit-block value stream)
                (write-char #\Newline stream)))))))

(defun use-yaml-backend ()
  (setf *yaml-backend* (make-yaml-backend)))

(defun encode (value &key stream (style *default-yaml-style*) (tags *yaml-tags*))
  "Encode VALUE as YAML. Default STYLE is :block. :json is optional.
   YAML-TAGGED values and objects of a type registered in TAGS are written
   with their tag (:json writes the content only)."
  (unless *yaml-backend*
    (error 'yaml-encode-error :message "*yaml-backend* is unbound — load yaml-protocol"))
  (backend-encode *yaml-backend* value :stream stream :style style :tags tags))

(defun decode (source &key object-class (tags *yaml-tags*) (ordered *decode-ordered*))
  "Decode the first YAML 1.2 document. Valid JSON is valid YAML.
   Empty / comment-only stream → :null.
   OBJECT-CLASS is optional post-compose initialization (see INITIALIZE-OBJECT).
   → (values TYPED RAW). TYPED keeps non-core tags (YAML-TAGGED, or the
   object a decode handler in TAGS builds); RAW is the tag-free JSON graph,
   EQ to TYPED when the document has no such tag.
   ORDERED true → mappings are FSET:REPLAY-MAPs in document key order
   (encode writes them in that order)."
  (unless *yaml-backend*
    (error 'yaml-parse-error :message "*yaml-backend* is unbound — load yaml-protocol"))
  (backend-decode *yaml-backend* source :object-class object-class :tags tags
                                        :ordered ordered))

(defun decode-all (source &key object-class (tags *yaml-tags*) (ordered *decode-ordered*))
  "Decode every YAML document in SOURCE → (values TYPED-VECTOR RAW-VECTOR)."
  (unless *yaml-backend*
    (error 'yaml-parse-error :message "*yaml-backend* is unbound — load yaml-protocol"))
  (backend-decode *yaml-backend* source :all t :object-class object-class :tags tags
                                        :ordered ordered))

(defun encode-to-octets (value &key (style *default-yaml-style*) (tags *yaml-tags*))
  (encoding-protocol:encode (encode value :style style :tags tags)))

(defun decode-octets (octets &key object-class (tags *yaml-tags*) (ordered *decode-ordered*))
  (decode octets :object-class object-class :tags tags :ordered ordered))

(eval-when (:load-toplevel :execute)
  (use-yaml-backend))
