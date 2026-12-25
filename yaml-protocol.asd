(defsystem "yaml-protocol"
  :version "0.14.1"
  :description "CLOS YAML 1.2 event parser/composer; extends json-protocol (JSON ⊂ YAML); implements serdes-protocol :yaml"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.3.0") (:version "json-protocol" "0.18.0") (:version "serdes-protocol" "0.6.0") "float-features")
  ;; Own GHCR repo. Without this, discover can put json-backend-jzon first and
  ;; the owning-repo token 403s pushing that package.
  :properties (:cl-repo (:provides ("yaml-protocol")
                         :ci (:with ("json-backend-jzon"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "nodes")
               (:file "ordered")
               (:file "tags")
               (:file "events")
               (:file "parser")
               (:file "emitter")
               (:file "protocol")
               (:file "serdes")
               (:file "serdes-events"))
  :in-order-to ((test-op (test-op "yaml-protocol/tests"))))

(defsystem "yaml-protocol/tests"
  :depends-on ("yaml-protocol" "json-protocol" "json-backend-jzon" "float-features" "concurrency-protocol" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "yaml-test")
               (:file "json-interop-test")
               (:file "tags-test")
               (:file "ordered-test")
               (:file "suite-test")
               (:file "serdes-events-test")
               (:file "refs-partial-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
