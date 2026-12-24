(defsystem "agent-eval"
  :version "0.2.1"
  :description "Agent evals on eval-protocol (stack-agent-eval): an agent adapter protocol (cl-stack-code -p first), a Terminal-Bench task loader, task environments on compute-protocol, grading through the task's tests, eval-protocol run records with pass@k, tokens, cost, time and transcripts, and run comparisons"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "eval-protocol" "0.3.0")
               (:version "compute-protocol" "0.4.0")
               (:version "json-protocol" "0.2.1")
               "json-backend-jzon"
               (:version "toml-protocol" "0.1.0")
               "toml-backend-tomlet"
               (:version "crypto-protocol" "0.2.0")
               "crypto-backend-ironclad"
               "encoding-protocol")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "util")
               (:file "tasks")
               (:file "environments")
               (:file "agents")
               (:file "cl-stack-code")
               (:file "grading")
               (:file "runner")
               (:file "metrics")
               (:file "records")
               (:file "compare"))
  :in-order-to ((test-op (test-op "agent-eval/tests"))))

;;; The container environment: Terminal-Bench semantics (one container per
;;; trial, living across agent setup, the agent and the verifier) on warm
;;; podman sessions, :rw mounts, podman cp and podman build
;;; (compute-backend-podman 0.3.0, compute-protocol 0.4.0).
(defsystem "agent-eval/podman"
  :version "0.2.1"
  :description "agent-eval container environment on compute-protocol's podman backend"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "agent-eval" "0.2.0")
               (:version "compute-protocol" "0.4.0")
               (:version "compute-backend-podman" "0.3.0"))
  :serial t
  :pathname "src/podman"
  :components ((:file "environment")))

(defsystem "agent-eval/tests"
  :depends-on ("agent-eval" "agent-eval/podman" "eval-protocol" "compute-protocol"
               "json-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "tasks-test")
               (:file "environment-test")
               (:file "agents-test")
               (:file "cl-stack-code-test")
               (:file "grading-test")
               (:file "runner-test")
               (:file "metrics-test")
               (:file "records-test")
               (:file "compare-test")
               (:file "container-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
