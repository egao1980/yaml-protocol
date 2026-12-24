(in-package #:yaml-protocol/tests)

;;; yaml-protocol#47 contract: serdes-protocol event parser for :yaml.
;;; See docs/serdes-events.md. Failing until the parser exists.

(defun %events (source format &rest keys)
  (let ((out '()))
    (apply #'serdes-protocol:map-events
           (lambda (event value) (push (list event value) out))
           source :format format keys)
    (nreverse out)))

(deftest serdes-events-match-json
  (with-jzon
    (dolist (pair (list (list "{\"a\":[1,null,true,\"s\"],\"b\":{}}"
                              (format nil "a: [1, ~~, true, s]~%b: {}~%"))
                        (list "[1.5,false,[]]" (format nil "- 1.5~%- false~%- []~%"))
                        (list "\"x\"" "x")))
      (destructuring-bind (json yaml) pair
        (ok (equal (%events json :json) (%events yaml :yaml)) yaml)))))

(deftest serdes-events-yaml-specifics
  ;; Several documents: their events one after another.
  (ok (equal '((:value 1) (:value 2)) (%events (format nil "1~%---~%2~%") :yaml)))
  ;; An alias replays the anchored node's events.
  (ok (equal '((:begin-object nil) (:object-key "a") (:begin-array nil) (:value 1)
               (:end-array nil) (:object-key "b") (:begin-array nil) (:value 1)
               (:end-array nil) (:end-object nil))
             (%events (format nil "a: &x [1]~%b: *x~%") :yaml)))
  ;; Tags: core tags resolve; others are dropped, as in RAW.
  (ok (equal '((:value "7") (:value "x"))
             (%events (format nil "--- !!str 7~%--- !Ref x~%") :yaml)))
  ;; Keys are strings, as decode gives them.
  (ok (equal '((:begin-object nil) (:object-key "1") (:value 2) (:end-object nil))
             (%events "{1: 2}" :yaml)))
  ;; A recursive alias cannot be replayed.
  (ok (signals (%events "&a [*a]" :yaml) 'yaml-parse-error))
  ;; :max-depth limits nesting like *yaml-max-depth*.
  (ok (signals (%events "[[[1]]]" :yaml :max-depth 2) 'yaml-parse-limit-error))
  (ok (= 5 (length (%events "[[1]]" :yaml :max-depth 2)))))

(deftest serdes-events-parser-protocol
  (serdes-protocol:with-event-parser (p "a: 1" :format :yaml)
    (ok (equal '(:begin-object nil) (multiple-value-list (serdes-protocol:parse-next-event p))))
    (ok (equal '(:object-key "a") (multiple-value-list (serdes-protocol:parse-next-event p))))
    (ok (equal '(:value 1) (multiple-value-list (serdes-protocol:parse-next-event p))))
    (ok (equal '(:end-object nil) (multiple-value-list (serdes-protocol:parse-next-event p))))
    (ok (null (serdes-protocol:parse-next-event p)))
    (ok (null (serdes-protocol:parse-next-event p)) "EOF stays EOF")))
