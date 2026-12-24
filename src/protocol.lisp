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

(defgeneric backend-decode (backend source &key all object-class tags ordered partial)
  (:documentation "Decode SOURCE (string, octets, or character stream).
   ALL true → vector of documents.
   OBJECT-CLASS is post-compose (see INITIALIZE-OBJECT).
   → (values TYPED RAW); TAGS is the tag registry (src/tags.lisp).
   ORDERED true → mappings are alists in document key order (an empty
   mapping stays an empty hash-table).
   PARTIAL true → (values TYPED RAW INCOMPLETE): a YAML-SYNTAX-ERROR is
   closed with SERDES-PROTOCOL:CLOSE-DOCUMENT and returned as INCOMPLETE
   (NIL for a complete document)."))

(defun null-p (object)
  (json-protocol:null-p object))

(defun true-p (object)
  (json-protocol:true-p object))

(defun false-p (object)
  (json-protocol:false-p object))

(defun current-backend ()
  "*YAML-BACKEND*, or YAML-BACKEND-MISSING when it is NIL (USE-VALUE: a
   backend for this call; STORE-VALUE: install one, the native by default)."
  (or *yaml-backend*
      (restart-case
          (error 'yaml-backend-missing
                 :message "*yaml-backend* is NIL: call use-yaml-backend or bind one")
        (use-value (backend)
          :report "Use a YAML backend for this call."
          backend)
        (store-value (&optional (backend (make-instance 'native-yaml-backend)))
          :report "Install the native YAML backend in *YAML-BACKEND*."
          (setf *yaml-backend* backend)))))

(defun %octets-encoding (octets)
  "The encoding of YAML OCTETS (YAML 1.2.2 5.2): from the byte order mark, or
   else from where the first character's null bytes are. Default :UTF-8."
  (let ((n (length octets)))
    (flet ((b (i) (if (< i n) (aref octets i) -1)))
      (cond ((and (= (b 0) 0) (= (b 1) 0) (= (b 2) #xfe) (= (b 3) #xff)) :utf-32be)
            ((and (= (b 0) #xff) (= (b 1) #xfe) (= (b 2) 0) (= (b 3) 0)) :utf-32le)
            ((and (= (b 0) #xfe) (= (b 1) #xff)) :utf-16be)
            ((and (= (b 0) #xff) (= (b 1) #xfe)) :utf-16le)
            ((and (= (b 0) 0) (= (b 1) 0) (= (b 2) 0) (plusp (b 3))) :utf-32be)
            ((and (plusp (b 0)) (= (b 1) 0) (= (b 2) 0) (= (b 3) 0)) :utf-32le)
            ((and (= (b 0) 0) (plusp (b 1))) :utf-16be)
            ((and (plusp (b 0)) (= (b 1) 0)) :utf-16le)
            (t :utf-8)))))

(defun %octets-string (octets)
  (encoding-protocol:decode octets :encoding (%octets-encoding octets)))

(defun %short-print (object &optional (limit 60))
  "OBJECT printed readably-ish, cut to LIMIT characters for messages."
  (let* ((text (let ((*print-length* 8) (*print-level* 3) (*print-circle* t))
                 (prin1-to-string object))))
    (if (> (length text) limit)
        (concatenate 'string (subseq text 0 (- limit 3)) "...")
        text)))

(defun %source-string (source)
  "SOURCE as a string: a string, a character stream, or octets in UTF-8,
   UTF-16 or UTF-32 (%OCTETS-ENCODING). Undecodable input or another type of
   SOURCE is a YAML-PARSE-ERROR."
  (flet ((fail (cause fmt &rest args)
           (error 'yaml-parse-error
                  :message (format nil "YAML source: ~?" fmt args)
                  :cause cause)))
    (handler-case
        (typecase source
          ((or string stream) (json-protocol:source-text source))
          ((vector (unsigned-byte 8)) (%octets-string source))
          (vector
           (if (every (lambda (x) (typep x '(unsigned-byte 8))) source)
               (%octets-string (coerce source '(vector (unsigned-byte 8))))
               (fail nil "a vector that is not all octets")))
          (t (fail nil "~A is not a string, octet vector or character stream"
                   (%short-print source))))
      (yaml-parse-error (e) (error e))
      (json-protocol:json-parse-error (e)
        (fail e "~A" (json-protocol:json-error-message e)))
      (encoding-protocol:encoding-error (e)
        (fail e "~A" e)))))

(defclass native-yaml-backend (yaml-backend) ()
  (:documentation "Built-in YAML 1.2 parser/emitter (JSON-compatible Core schema)."))

(defun make-yaml-backend ()
  (make-instance 'native-yaml-backend))

(defgeneric initialize-object (class mapping)
  (:documentation "Post-compose object initialization for DECODE's OBJECT-CLASS.
   Methods: NIL leaves the composed value; a function is called on it; a
   symbol naming a class, or a class, gets MAKE-INSTANCE with one keyword
   initarg per mapping key (a symbol naming only a function is called).
   Users may add methods for their own designators.

   Key → initarg: the keyword whose name is the key upcased, looked up with
   FIND-SYMBOL (never interned, so untrusted input cannot grow KEYWORD).
   A key with no such keyword signals YAML-OBJECT-KEY-ERROR (CONTINUE skips
   it, USE-VALUE gives the initarg). A keyword that the class does not
   accept fails in MAKE-INSTANCE, reported as a YAML-PARSE-ERROR. Nested
   mappings stay hash-tables; a non-mapping root is a YAML-PARSE-ERROR.
   This is the light path; schema-protocol models give typed slots."))

(defmethod initialize-object ((class null) mapping)
  mapping)

(defmethod initialize-object ((class function) mapping)
  (funcall class mapping))

(defmethod initialize-object ((class symbol) mapping)
  (let ((found (find-class class nil)))
    (cond (found (initialize-object found mapping))
          ((fboundp class) (funcall class mapping))
          (t (error 'yaml-parse-error
                    :message (format nil "object-class ~S names no class or function"
                                     class))))))

(defun %key-initarg (key class)
  "The keyword for mapping KEY, or the restart's choice; NIL skips it."
  (let ((name (string-upcase (if (stringp key) key (princ-to-string (stringify-key key))))))
    (or (find-symbol name :keyword)
        (restart-case (error 'yaml-object-key-error
                             :key key :object-class class
                             :message (format nil "unknown key ~S" key))
          (continue ()
            :report "Skip this key."
            nil)
          (use-value (initarg)
            :report "Pass another initarg for this key."
            :interactive (lambda () (list (read *query-io*)))
            initarg)))))

(defmethod initialize-object ((class class) mapping)
  (unless (%map-p mapping)
    (error 'yaml-parse-error
           :message "object-class requires a mapping at the document root"))
  (let ((initargs (loop for (k . v) in (%map-entries mapping nil)
                        for initarg = (%key-initarg k (class-name class))
                        when initarg
                          collect initarg and collect v)))
    (handler-case (apply #'make-instance class initargs)
      (program-error (e)
        (error 'yaml-parse-error
               :cause e
               :message (format nil "cannot make ~S from the mapping: ~A"
                                (class-name class) e))))))

(defun parse-events (source)
  "Parse SOURCE to packed YAML-EVENTS (stride +EV-STRIDE+). Box with BOX-EVENTS."
  (json-protocol:with-json-translation (yaml-parse-error :prefix "YAML parse failed")
    (parse-events-from-string (%source-string source))))

(defmethod backend-decode ((backend native-yaml-backend) source
                           &key all object-class (tags *yaml-tags*)
                             (ordered *decode-ordered*)
                             (duplicate-keys json-protocol:*json-duplicate-keys*)
                             partial)
  (declare (ignore backend))
  (let ((*key-order* (and ordered (make-hash-table :test #'eq)))
        (json-protocol:*json-duplicate-keys* duplicate-keys)
        (*merged-keys* (make-hash-table :test #'eq)))
    (%backend-decode source all object-class tags partial)))

(defun %backend-decode (source all object-class tags partial)
  (multiple-value-bind (value tagged-p incomplete)
      (json-protocol:with-json-translation (yaml-parse-error :prefix "YAML parse failed")
        (let ((text (%source-string source)))
          (if partial
              (handler-bind ((yaml-syntax-error #'serdes-protocol:close-document))
                (parse-yaml text :all all))
              (parse-yaml text :all all))))
    ;; Outside the translation: tag handlers report their own failures.
    (multiple-value-bind (typed raw)
        (finish-documents (if all (coerce value 'list) (list value))
                          tagged-p tags all)
      (let ((typed (cond
                     ((null object-class) typed)
                     (all
                      (map 'vector (lambda (doc) (initialize-object object-class doc)) typed))
                     (t (initialize-object object-class typed)))))
        (if partial
            (values typed raw incomplete)
            (values typed raw))))))

(defun %emit (value stream emitter)
  (json-protocol:with-json-translation (yaml-encode-error :prefix "YAML encode failed")
    (if stream
        (progn (funcall emitter value stream) (values))
        (with-output-to-string (o)
          (funcall emitter value o)))))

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
       (%emit value stream
              (lambda (value stream)
                ;; json-protocol's own encode errors (a float with no JSON text)
                ;; reach the caller as YAML-ENCODE-ERROR, the cause kept.
                (handler-bind ((json-protocol:json-encode-error
                                 (lambda (e)
                                   (unless (typep e 'yaml-error)
                                     (error 'yaml-encode-error
                                            :cause e
                                            :message (json-protocol:json-error-message e))))))
                  (json-protocol:encode (%json-view value) :stream stream)))))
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
  (backend-encode (current-backend) value :stream stream :style style :tags tags))

(defun decode (source &key object-class (tags *yaml-tags*) (ordered *decode-ordered*)
                        (duplicate-keys json-protocol:*json-duplicate-keys*)
                        partial)
  "Decode the first YAML 1.2 document. Valid JSON is valid YAML.
   Empty / comment-only stream → :null.
   OBJECT-CLASS is optional post-compose initialization (see INITIALIZE-OBJECT).
   → (values TYPED RAW). TYPED keeps non-core tags (YAML-TAGGED, or the
   object a decode handler in TAGS builds); RAW is the tag-free JSON graph,
   EQ to TYPED when the document has no such tag.
   ORDERED true → mappings are alists in document key order (encode writes
   them in that order); an empty mapping stays an empty hash-table.
   DUPLICATE-KEYS: a repeated mapping key, as json-protocol: :BACKEND or
   :LAST (last wins), :FIRST, :ERROR (YAML-DUPLICATE-KEY-ERROR). `<<'
   merges never count as repeats.
   Text the grammar rejects signals YAML-SYNTAX-ERROR. When a document began
   before the cut, SERDES-PROTOCOL:CLOSE-DOCUMENT is offered with it: the
   text before the cut is read with its open quoted scalars and flow
   collections closed. PARTIAL true invokes that restart and returns
   (values TYPED RAW INCOMPLETE), INCOMPLETE the closed condition or NIL.
   Nothing began (`@x', `]'): the error stands."
  (backend-decode (current-backend) source :object-class object-class :tags tags
                                           :ordered ordered
                                           :duplicate-keys duplicate-keys
                                           :partial partial))

(defun decode-all (source &key object-class (tags *yaml-tags*) (ordered *decode-ordered*)
                            (duplicate-keys json-protocol:*json-duplicate-keys*)
                            partial)
  "Decode every YAML document in SOURCE → (values TYPED-VECTOR RAW-VECTOR).
   PARTIAL true, as in DECODE: complete documents kept, the cut one closed,
   and a third value INCOMPLETE."
  (backend-decode (current-backend) source :all t :object-class object-class :tags tags
                                           :ordered ordered
                                           :duplicate-keys duplicate-keys
                                           :partial partial))

(defun encode-to-octets (value &key (style *default-yaml-style*) (tags *yaml-tags*))
  (encoding-protocol:encode (encode value :style style :tags tags)))

(defun decode-octets (octets &key object-class (tags *yaml-tags*) (ordered *decode-ordered*)
                               (duplicate-keys json-protocol:*json-duplicate-keys*)
                               partial)
  (decode octets :object-class object-class :tags tags :ordered ordered
                 :duplicate-keys duplicate-keys :partial partial))

(eval-when (:load-toplevel :execute)
  (use-yaml-backend))
