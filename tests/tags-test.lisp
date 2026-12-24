(in-package #:yaml-protocol/tests)

;;; Tags (#17): kept for round-trip, registered handlers, (values typed raw).

(defstruct ref name)

(defun %ref-registry ()
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Ref" :registry r
                              :decode (lambda (content tag)
                                        (declare (ignore tag))
                                        (make-ref :name content))
                              :encode #'ref-name
                              :type 'ref)
    r))

(defparameter +cfn+
  (format nil "Resources:~%  Bucket:~%    Type: AWS::S3::Bucket~%    Properties:~%      BucketName: !Sub \"${AWS::StackName}-data\"~%      Tags:~%        - Key: role~%          Value: !GetAtt [Role, Arn]~%  Policy:~%    Bucket: !Ref Bucket~%    Joined: !Join~%      - \":\"~%      - - a~%        - !Ref Bucket~%"))

(deftest tags-kept-and-raw
  (multiple-value-bind (typed raw) (decode "a: !Ref b")
    (let ((v (gethash "a" typed)))
      (ok (yaml-tagged-p v))
      (ok (string= "!Ref" (yaml-tagged-tag v)))
      (ok (string= "b" (yaml-tagged-value v))))
    (ok (string= "b" (gethash "a" raw)) "raw is the tag-free value"))
  (multiple-value-bind (typed raw) (decode "a: !Ref 5")
    (ok (string= "5" (yaml-tagged-value (gethash "a" typed))) "content is the source text")
    (ok (eql 5 (gethash "a" raw)) "raw resolves as an untagged plain scalar"))
  (multiple-value-bind (typed raw) (decode "a: 1")
    (ok (eq typed raw) "no kept tag: raw is the same object"))
  (multiple-value-bind (typed raw) (decode "a: !!str 1")
    (ok (eq typed raw) "core tags are not kept")
    (ok (string= "1" (gethash "a" typed)))))

(deftest tags-names-resolve
  (ok (string= "tag:yaml.org,2002:binary" (normalize-tag "!!binary")))
  (ok (string= "tag:example.com,2026:x" (normalize-tag "!<tag:example.com,2026:x>")))
  (ok (string= "!foo!bar" (normalize-tag "!foo%21bar")))
  (ok (string= "!!binary" (tag-shorthand "tag:yaml.org,2002:binary")))
  (ok (string= "!foo%21bar" (tag-shorthand "!foo!bar")))
  (ok (string= "!<tag:example.com,2026:x>" (tag-shorthand "tag:example.com,2026:x")))
  (let ((v (decode "!!binary aGk=")))
    (ok (string= "tag:yaml.org,2002:binary" (yaml-tagged-tag v))))
  (let ((v (decode (format nil "%TAG ! tag:aws.example,2026:~%--- !Ref x"))))
    (ok (string= "tag:aws.example,2026:Ref" (yaml-tagged-tag v)) "%TAG remaps !")
    (ok (string= (format nil "!<tag:aws.example,2026:Ref> x~%") (encode v)))))

(deftest tags-round-trip-text
  (ok (string= (format nil "a: !Ref b~%") (encode (decode "a: !Ref b"))))
  (ok (string= (format nil "a: !Sub 'x:y'~%") (encode (decode "a: !Sub 'x:y'"))) "single quotes kept")
  (ok (string= (format nil "- !GetAtt~%  - Role~%  - Arn~%")
               (encode (decode "- !GetAtt [Role, Arn]"))))
  (ok (string= (format nil "!Foo~%a: 1~%") (encode (decode (format nil "!Foo~%a: 1")))))
  (ok (string= (format nil "!Key k: v~%") (encode (decode "!Key k: v"))) "tagged key"))

(deftest tags-round-trip-template
  (multiple-value-bind (typed raw) (decode +cfn+)
    (let ((text (encode typed)))
      (multiple-value-bind (typed2 raw2) (decode text)
        (ok (%lisp= typed typed2) (format nil "typed round-trip~%~A" text))
        (ok (%lisp= raw raw2) "raw round-trip")))
    (ok (string= "Bucket" (gethash "Bucket" (gethash "Policy" (gethash "Resources" raw)))))))

(deftest tags-aliases-keep-identity
  (multiple-value-bind (typed raw) (decode (format nil "a: &x !Ref b~%c: *x"))
    (ok (eq (gethash "a" typed) (gethash "c" typed)))
    (ok (string= "b" (gethash "c" raw)))
    (let ((text (encode typed)))
      (ok (search "&id1 !Ref b" text) text)
      (let ((again (decode text)))
        (ok (eq (gethash "a" again) (gethash "c" again)))))))

(deftest tags-handlers
  (let ((r (%ref-registry)))
    (ok (find-yaml-tag "!Ref" :registry r))
    (multiple-value-bind (typed raw) (decode (format nil "a: !Ref b~%c: [!Ref d]") :tags r)
      (ok (ref-p (gethash "a" typed)))
      (ok (string= "d" (ref-name (aref (gethash "c" typed) 0))))
      (ok (string= "b" (gethash "a" raw))))
    (let ((v (make-hash-table :test #'equal)))
      (setf (gethash "a" v) (make-ref :name "b"))
      (ok (string= (format nil "a: !Ref b~%") (encode v :tags r)))
      (ok (string= "{\"a\":\"b\"}" (let ((json:*json-backend* nil))
                                    (encode v :style :json :tags r)))
          ":json writes the content"))
    (ok (unregister-yaml-tag "!Ref" :registry r))
    (ok (yaml-tagged-p (decode "!Ref b" :tags r)) "unregistered: kept as yaml-tagged")))

(deftest tags-nested-handlers-see-built-content
  (let ((r (%ref-registry)))
    (register-yaml-tag "!List" :registry r
                               :decode (lambda (content tag)
                                         (declare (ignore tag))
                                         (coerce content 'list)))
    (let ((v (decode "!List [!Ref a, x]" :tags r)))
      (ok (listp v))
      (ok (ref-p (first v)))
      (ok (string= "x" (second v))))))

(deftest tags-handler-errors
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Int" :registry r
                              :decode (lambda (content tag)
                                        (declare (ignore tag))
                                        (parse-integer content)))
    (ok (eql 7 (decode "!Int 7" :tags r)))
    (ok (signals (decode "!Int seven" :tags r) 'yaml-tag-error))
    (ok (eql 0 (handler-bind ((yaml-tag-error (lambda (e)
                                                 (declare (ignore e))
                                                 (invoke-restart 'use-value 0))))
                 (decode "!Int seven" :tags r)))
        "use-value")
    (ok (yaml-tagged-p (handler-bind ((yaml-tag-error #'continue))
                         (decode "!Int seven" :tags r)))
        "continue keeps the wrapper")))

;;; yaml-protocol#50: an explicit core tag whose content does not fit.
(deftest core-tag-mismatch-signals
  (loop for (text kept) in (list '("!!int abc" "abc")
                                 '("!!float abc" "abc")
                                 '("!!bool yes" "yes")
                                 '("!!int \" 12 \"" " 12 ")
                                 '("!!null abc" "abc")
                                 (list "!!str [1, 2]" #(1 2))
                                 (list "!!int {a: 1}" nil)
                                 (list "!!map [1]" #(1))
                                 '("!!seq abc" "abc"))
        do (ok (signals (decode text) 'yaml-tag-error) text)
           (let ((v (handler-bind ((yaml-tag-error #'continue)) (decode text))))
             (ok (if (hash-table-p v)
                     (= 1 (gethash "a" v))
                     (equalp kept v))
                 (format nil "continue ~A" text)))
           (ok (eq :x (handler-bind ((yaml-tag-error (lambda (e)
                                                       (declare (ignore e))
                                                       (use-value :x))))
                        (decode text)))
               (format nil "use-value ~A" text)))
  (ok (eql 12 (decode "!!int \"12\"")))
  (ok (eql 1.5d0 (decode "!!float \"1.5\"")))
  (ok (eql 1.0d0 (decode "!!float 1")))
  (ok (eq t (decode "!!bool \"true\"")))
  (ok (eq :null (decode "!!null \"\"")))
  (ok (eq :null (decode "!!null")))
  (ok (equal "12" (decode "!!str 12")))
  (ok (equalp #(1) (decode "!!seq [1]")))
  (ok (hash-table-p (decode "!!map {a: 1}")))
  (ok (equalp #(1) (decode "! [1]")))
  ;; compose-events goes through the same check.
  (ok (signals (compose-events (parse-events "!!int abc")) 'yaml-tag-error))
  (ok (search "does not fit"
              (handler-case (decode "!!int abc")
                (yaml-tag-error (e) (princ-to-string e))))))

(deftest errors-keep-type-and-restarts
  ;; #36: translation runs in HANDLER-BIND; programming errors pass as they are.
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Pt" :registry r :type 'ref
                             :encode (lambda (object)
                                       (declare (ignore object))
                                       (restart-case (error 'type-error :datum 1 :expected-type 'string)
                                         (use-text () "x"))))
    (ok (signals (encode (make-ref) :tags r) 'type-error)
        "a type-error in an encode handler stays a type-error")
    (ok (search "x" (handler-bind ((type-error (lambda (e)
                                                 (declare (ignore e))
                                                 (invoke-restart 'use-text))))
                      (encode (make-ref) :tags r)))
        "a restart below the emitter is still there"))
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Int" :registry r
                              :decode (lambda (content tag)
                                        (declare (ignore tag))
                                        (restart-case (parse-integer content)
                                          (use-zero () 0))))
    (ok (eql 0 (handler-bind ((yaml-tag-error (lambda (e)
                                                (ok (typep (yaml-tag-error-cause e) 'parse-error))
                                                (invoke-restart 'use-zero))))
                 (decode "!Int seven" :tags r)))
        "the decode handler's own restart is still there"))
  (ok (signals (decode-octets (make-array 2 :element-type '(unsigned-byte 8)
                                            :initial-contents '(#xc3 #x28)))
               'yaml-parse-error)
      "invalid text is still a yaml-parse-error"))

(deftest tags-decode-all
  (multiple-value-bind (typed raw) (decode-all (format nil "!A x~%---~%b: 1"))
    (ok (yaml-tagged-p (aref typed 0)))
    (ok (string= "x" (aref raw 0)))
    (ok (= 1 (gethash "b" (aref raw 1))))))

(deftest tags-register-spellings
  (let ((r (make-yaml-tag-registry)))
    (ok (string= "tag:yaml.org,2002:binary"
                 (register-yaml-tag "!!binary" :registry r
                                               :decode (lambda (c tag) (declare (ignore tag)) (length c)))))
    (ok (find-yaml-tag "tag:yaml.org,2002:binary" :registry r))
    (ok (eql 4 (decode "!!binary aGk=" :tags r)))
    (ok (signals (register-yaml-tag "!X" :registry r :encode #'identity)
                 'yaml-tag-registration-error)
        ":encode needs :type")))

;;; #19: original scalar style, `? ' keys, self-referencing nodes.

(defun %re-encode (text &rest args)
  (encode (apply #'decode text args)))

(deftest tags-scalar-style-kept
  (dolist (text (list (format nil "a: !Sub |~%  line1 ${X}~%  line2~%")
                      (format nil "a: !F >-~%  one~%~%  two~%")
                      (format nil "a: !F >~%  one two~%")
                      (format nil "a: !Ref 'x: y'~%")
                      (format nil "a: !Ref \"b\"~%")
                      (format nil "a: !Sub ${AWS::Region}-x~%")
                      (format nil "a: !K |+~%  x~%~%b: 1~%")
                      (format nil "!L |~%  a~%")
                      (format nil "- !L |~%  a~%  b~%- !Ref x~%")))
    (ok (string= text (%re-encode text)) (format nil "same text:~%~A" text)))
  (let ((v (decode (format nil "a: !F >~%  one~%  two~%"))))
    (ok (string= (format nil "one two~%") (yaml-tagged-value (gethash "a" v))))
    (ok (string= (format nil "a: !F >~%  one two~%") (encode v)) "folded keeps its style"))
  (let* ((text (format nil "a: !L |2~%   x~%"))
         (v (decode text)))
    (ok (string= (format nil " x~%") (yaml-tagged-value (gethash "a" v))))
    (ok (string= (format nil "a: !L \" x\\n\"~%") (encode v))
        "a style that can't hold the text falls back to double quotes")
    (ok (%lisp= v (decode (encode v))))))

(defun %only-entry (ht)
  (loop for k being the hash-keys of ht using (hash-value v) return (values k v)))

(deftest tags-collection-keys
  (let* ((text (format nil "? [1, 2]~%: here~%"))
         (out (%re-encode text)))
    (ok (string= (format nil "? - 1~%  - 2~%: here~%") out) out)
    (multiple-value-bind (k v) (%only-entry (decode out))
      (ok (equalp #(1 2) k))
      (ok (string= "here" v))))
  (let ((out (%re-encode (format nil "? {a: 1}~%: v~%b: 2~%"))))
    (ok (string= (format nil "b: 2~%? a: 1~%: v~%") out) "scalar keys first"))
  (let* ((out (%re-encode (format nil "? !Pt [1, 2]~%: here~%"))))
    (ok (string= (format nil "? !Pt~%  - 1~%  - 2~%: here~%") out) out)
    (multiple-value-bind (typed raw) (decode out)
      (multiple-value-bind (k v) (%only-entry typed)
        (ok (and (yaml-tagged-p k) (string= "!Pt" (yaml-tagged-tag k))))
        (ok (equalp #(1 2) (yaml-tagged-value k)))
        (ok (string= "here" v)))
      (ok (equalp #(1 2) (%only-entry raw)) "raw key: the plain vector"))))

(defstruct pt x y)

(deftest tags-collection-keys-with-handler
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Pt" :registry r
                             :decode (lambda (c tag) (declare (ignore tag))
                                       (make-pt :x (aref c 0) :y (aref c 1)))
                             :encode (lambda (p) (vector (pt-x p) (pt-y p)))
                             :type 'pt)
    (let* ((v (decode (format nil "? !Pt [1, 2]~%: here~%") :tags r))
           (out (encode v :tags r)))
      (ok (equalp (make-pt :x 1 :y 2) (%only-entry v)))
      (ok (string= (format nil "? !Pt~%  - 1~%  - 2~%: here~%") out) out)
      (ok (equalp (make-pt :x 1 :y 2) (%only-entry (decode out :tags r)))))))

(defstruct node name self)

(defun %node-registry (&key two-step)
  (let ((r (make-yaml-tag-registry)))
    (if two-step
        (register-yaml-tag "!Node" :registry r
                                   :make (lambda (tag) (declare (ignore tag)) (make-node))
                                   :fill (lambda (n content tag)
                                           (declare (ignore tag))
                                           (setf (node-name n) (gethash "name" content)
                                                 (node-self n) (gethash "self" content)))
                                   :encode (lambda (n)
                                             (let ((h (make-hash-table :test #'equal)))
                                               (setf (gethash "name" h) (node-name n)
                                                     (gethash "self" h) (node-self n))
                                               h))
                                   :type 'node)
        (register-yaml-tag "!Node" :registry r
                                   :decode (lambda (content tag)
                                             (declare (ignore tag))
                                             (make-node :name (gethash "name" content)
                                                        :self (gethash "self" content)))))
    r))

(defparameter +recursive-node+ (format nil "&a !Node {name: n, self: *a}"))

(deftest tags-cycles-two-step
  (let* ((r (%node-registry :two-step t))
         (n (decode +recursive-node+ :tags r)))
    (ok (node-p n))
    (ok (string= "n" (node-name n)))
    (ok (eq n (node-self n)) "the node refers to itself")
    (let ((out (encode n :tags r)))
      (ok (string= (format nil "&id1 !Node~%name: n~%self: *id1~%") out) out)
      (let ((again (decode out :tags r)))
        (ok (eq again (node-self again)))))
    (multiple-value-bind (typed raw) (decode +recursive-node+ :tags r)
      (declare (ignore typed))
      (ok (eq raw (gethash "self" raw)) "raw keeps the cycle"))))

(deftest tags-cycles-one-step
  (let ((r (%node-registry)))
    (ok (signals (decode +recursive-node+ :tags r) 'yaml-tag-error)
        "like PyYAML: found unconstructable recursive node")
    (let ((n (handler-bind ((yaml-tag-error #'continue))
               (decode +recursive-node+ :tags r))))
      (ok (node-p n))
      (ok (yaml-tagged-p (node-self n)) "continue: the inner reference keeps the wrapper"))
    (let ((n (handler-bind ((yaml-tag-error (lambda (e) (declare (ignore e))
                                              (invoke-restart 'use-value :none))))
               (decode +recursive-node+ :tags r))))
      (ok (eq :none (node-self n)) "use-value")))
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Node" :registry r :make (lambda (tag) (error "no ~A" tag)))
    (ok (yaml-tagged-p (handler-bind ((yaml-tag-error #'continue))
                         (decode "!Node {a: 1}" :tags r)))
        "a failed :make continues with the wrapper"))
  (let ((r (make-yaml-tag-registry)))
    (ok (signals (register-yaml-tag "!X" :registry r :decode #'identity :make #'identity)
                 'yaml-tag-registration-error))
    (ok (signals (register-yaml-tag "!X" :registry r :fill #'identity)
                 'yaml-tag-registration-error))))

(deftest tag-error-conditions
  "yaml-protocol#54: one cause slot, the message in the report, set-up
   mistakes outside YAML-ERROR."
  (let ((text (handler-case (decode +recursive-node+ :tags (%node-registry))
                (yaml-tag-error (e) (princ-to-string e)))))
    (ok (search "refers to itself" text) text)
    (ok (not (search "decode handler failed" text))))
  (let ((r (make-yaml-tag-registry)))
    (register-yaml-tag "!Int" :registry r
                              :decode (lambda (content tag)
                                        (declare (ignore tag))
                                        (parse-integer content)))
    (let ((e (handler-case (decode "!Int seven" :tags r)
               (yaml-tag-error (e) e))))
      (ok (typep (yaml-tag-error-cause e) 'parse-error))
      (ok (eq (yaml-tag-error-cause e) (json-protocol:json-error-cause e)))
      (ok (eq (yaml-error-cause e) (json-protocol:json-error-cause e)))
      #+sbcl
      (ok (= 1 (count "CAUSE" (sb-mop:class-slots (class-of e))
                      :key (lambda (s) (symbol-name (sb-mop:slot-definition-name s)))
                      :test #'string=))
          "one cause slot")))
  (let ((r (make-yaml-tag-registry)))
    (ok (not (typep (handler-case (register-yaml-tag "!X" :registry r :fill #'identity)
                      (error (e) e))
                    'yaml-error))
        "a registration mistake is no yaml-error")
    (ok (search ":fill needs :make"
                (handler-case (register-yaml-tag "!X" :registry r :fill #'identity)
                  (yaml-tag-registration-error (e) (princ-to-string e)))))))

(deftest tags-read-pyyaml-complex-key
  "PyYAML's dump of {(1, 2): 'here'}: an indentless sequence under `? '."
  (let* ((v (decode (format nil "? !!python/tuple~%- 1~%- 2~%: here~%"))))
    (multiple-value-bind (k x) (%only-entry v)
      (ok (string= "tag:yaml.org,2002:python/tuple" (yaml-tagged-tag k)))
      (ok (equalp #(1 2) (yaml-tagged-value k)))
      (ok (string= "here" x)))
    (ok (string= (format nil "? !!python/tuple~%  - 1~%  - 2~%: here~%") (encode v)))))
