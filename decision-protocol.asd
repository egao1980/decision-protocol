(defsystem "decision-protocol"
  :version "0.2.0"
  :description "CLOS decision protocol for cl-stack (typed batched probabilities)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "content")
               (:file "protocol")
               (:file "mock"))
  :in-order-to ((test-op (test-op "decision-protocol/tests"))))

(defsystem "decision-protocol/tests"
  :depends-on ("decision-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "features-test")
               (:file "restarts-test")
               (:file "isolation-test")
               (:file "demo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
