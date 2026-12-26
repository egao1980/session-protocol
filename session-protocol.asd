(defsystem "session-protocol"
  :version "0.3.0"
  :description "Anonymous server-side sessions for Clack apps: a session model with JSON values, a store protocol over cache-protocol, ids from secrets-protocol, a cookie policy, and begin / finish phases for middleware"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "cache-protocol" "0.2.0")
               (:version "secrets-protocol" "0.1.3")
               (:version "json-protocol" "0.2.4")
               (:version "cl-cookie" "0.2.0")
               (:version "quri" "0.7.2")
               ;; the load verdict and commit effects (manager.lisp)
               (:version "logic-protocol" "0.5.0")
               (:version "logic-backend-datalog" "0.5.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "id")
               (:file "model")
               (:file "json")
               (:file "store")
               (:file "cookie")
               (:file "manager"))
  :in-order-to ((test-op (test-op "session-protocol/tests"))))

(defsystem "session-protocol/middleware"
  :version "0.3.0"
  :description "session-protocol as a middleware-protocol mixin: SESSION-HANDLER refuses requests from another origin, begins a session in PREPARE-REQUEST and commits it in FINISH-RESPONSE for Clack requests, streamed responses included"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("session-protocol"
               (:version "middleware-protocol" "0.4.0")
               (:version "middleware-backend-clack" "0.2.0")
               ;; 0.3.0 (#9): SESSION-HANDLER is its mixin
               (:version "middleware-cross-origin" "0.1.0"))
  :pathname "src"
  :components ((:file "middleware"))
  :in-order-to ((test-op (test-op "session-protocol/tests"))))

(defsystem "session-protocol/tests"
  :version "0.3.0"
  :depends-on ("session-protocol"
               "session-protocol/middleware"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               (:version "json-backend-jzon" "0.2.4")
               (:version "crypto-backend-ironclad" "0.2.2")
               (:version "middleware-timing" "0.1.0")
               (:version "middleware-headers" "0.1.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "conditions-test")
               (:file "config-test")
               (:file "id-test")
               (:file "model-test")
               (:file "json-test")
               (:file "cookie-test")
               (:file "store-test")
               (:file "flow-test")
               (:file "expiry-test")
               (:file "lifecycle-test")
               (:file "streaming-test")
               (:file "failure-test")
               (:file "decision-test")
               ;; S0b: SESSION-HANDLER (package SESSION-PROTOCOL/MIDDLEWARE/TESTS)
               (:file "middleware-package")
               (:file "middleware-flow-test")
               (:file "middleware-streaming-test")
               (:file "middleware-compose-test")
               (:file "middleware-origin-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
