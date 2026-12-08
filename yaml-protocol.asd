(defsystem "yaml-protocol"
  :version "0.6.0"
  :description "CLOS YAML 1.2 event parser/composer; extends json-protocol (JSON ⊂ YAML); implements serdes-protocol :yaml"
  :author "egao1980"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.3.0") "json-protocol" "serdes-protocol" "float-features" "fset")
  ;; Own GHCR repo. Without this, discover can put json-backend-jzon first and
  ;; the owning-repo token 403s pushing that package.
  :properties (:cl-repo (:provides ("yaml-protocol")
                         :ci (:with ("json-backend-jzon"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "ordered")
               (:file "tags")
               (:file "events")
               (:file "parser")
               (:file "emitter")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "yaml-protocol/tests"))))

(defsystem "yaml-protocol/tests"
  :depends-on ("yaml-protocol" "json-protocol" "float-features" "fset" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "yaml-test")
               (:file "json-interop-test")
               (:file "tags-test")
               (:file "ordered-test")
               (:file "suite-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
