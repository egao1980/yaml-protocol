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
  (ok (string= (format nil "a: !Sub \"x:y\"~%") (encode (decode "a: !Sub 'x:y'"))))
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
    (ok (signals (register-yaml-tag "!X" :registry r :encode #'identity) 'yaml-error)
        ":encode needs :type")))
