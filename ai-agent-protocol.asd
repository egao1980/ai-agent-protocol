(defsystem "ai-agent-protocol"
  :version "0.30.0"
  :description "Async-first CLOS agent protocol over llm-protocol (CL tools, invocations, approvals)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.14.1") "event-protocol" "bordeaux-threads"
               (:version "conversation-protocol" "0.5.0") (:version "steer-protocol" "0.3.0")
               ;; 0.21.0: call ids (UUIDv7), escaped prompt-tag attributes
               (:version "secrets-protocol" "0.4.0") (:version "xml-protocol" "0.2.0") (:version "json-protocol" "0.22.0") (:version "log-protocol" "0.3.0") (:version "schema-protocol" "0.8.0") (:version "schema-protocol-json" "0.7.1") "cl-ppcre" (:version "policy-protocol" "0.9.0") (:version "logic-backend-datalog" "0.3.0"))
  :properties (:cl-repo
               (:ci (:with ("ai-agent-protocol/mcp"
                            "ai-agent-protocol/policy"
                            "ai-agent-protocol/ag-ui"
                            "ai-agent-protocol/a2a"
                            "ai-agent-protocol/durability"
                            "ai-agent-protocol/telemetry"
                            "event-backend-libuv"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "events")
               (:file "async")
               (:file "protocol")
               (:file "tools")
               ;; 0.15.0 (#37)
               (:file "toolsets")
               ;; 0.17.0 (H3e-2b; after 0.16.0, #39)
               (:file "deferred")
               (:file "permissions")
               (:file "guardrails")
               (:file "instructions")
               (:file "loop")
               (:file "subagents")
               (:file "journal")
               (:file "skill-source")
               (:file "resilience"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/mcp"
  :version "0.5.0"
  :description "mcp-protocol tool source + sampling handler for ai-agent-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.29.0") (:version "mcp-protocol" "0.9.0")
               (:version "llm-protocol" "0.14.0")
               "bordeaux-threads"
               "json-protocol")
  :serial t
  :pathname "src/mcp"
  :components ((:file "package")
               (:file "adapter")
               ;; 0.2.0 (#37)
               (:file "source"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/policy"
  :version "0.15.0"
  :description "policy-protocol policies as tool-source predicates (filters and approvals)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.15.0") (:version "policy-protocol" "0.1.0"))
  :serial t
  :pathname "src/policy"
  :components ((:file "package")
               (:file "policy"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/ag-ui"
  :version "0.3.5"
  :description "Streaming encoder from ai-agent on-event to AG-UI events"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.29.0")
               ;; resume-payload / run-agent-input-resume exports (#74)
               (:version "ag-ui-protocol" "0.4.3"))
  :serial t
  :pathname "src/ag-ui"
  :components ((:file "package")
               (:file "adapter"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/a2a"
  :version "0.1.2"
  :description "Expose an ai-agent via a2a-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.29.0") (:version "a2a-protocol" "0.8.2"))
  :serial t
  :pathname "src/a2a"
  :components ((:file "package")
               (:file "adapter"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/durability"
  :version "0.4.2"
  :description "task-protocol journal for ai-agent-protocol (:durability)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.27.0") (:version "task-protocol" "0.7.0"))
  :serial t
  :pathname "src/durability"
  :components ((:file "package")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/telemetry"
  :version "0.4.0"
  :description "GenAI semconv spans per agent run and tool invocation, with the run audit trail"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ai-agent-protocol" "0.28.0") (:version "telemetry-protocol" "0.6.0")
               (:version "llm-protocol" "0.15.0") "llm-protocol/telemetry"
               "bordeaux-threads"
               "cl-ppcre")
  :serial t
  :pathname "src/telemetry"
  :components ((:file "package")
               (:file "instrument")
               (:file "audit"))
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))

(defsystem "ai-agent-protocol/tests"
  :depends-on ("ai-agent-protocol"
               "ai-agent-protocol/mcp"
               ;; 0.15.0 (#37)
               "ai-agent-protocol/policy"
               (:version "logic-backend-datalog" "0.1.0")
               (:version "rpc-backend-stdio" "0.3.2")
               "mcp-protocol"
               "ai-agent-protocol/ag-ui"
               ;; verify-events on resumed streams (#74)
               "ag-ui-protocol/client"
               "ai-agent-protocol/a2a"
               "ai-agent-protocol/durability"
               "ai-agent-protocol/telemetry"
               "llm-protocol/telemetry"
               "task-protocol"
               (:version "conversation-protocol" "0.5.0")
               "conversation-protocol/summary"
               "event-backend-libuv"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "restarts-test")
               (:file "retry-isolation-test")
               (:file "mcp-test")
               (:file "ag-ui-test")
               (:file "a2a-test")
               (:file "telemetry-test")
               (:file "durability-test")
               (:file "harness-test")
               (:file "permissions-test")
               (:file "unreported-resources-test")
               (:file "subagents-test")
               (:file "instructions-test")
               (:file "durable-state-test")
               (:file "durable-continue-test")
               (:file "permission-approvals-test")
               (:file "ag-ui-approvals-test")
               (:file "denial-model-test")
               (:file "cancel-continue-test")
               (:file "denied-steering-test")
               ;; 0.15.0 (#37)
               (:file "toolsets-test")
               (:file "mcp-source-test")
               ;; 0.16.0 (#39)
               (:file "resilience-test")
               ;; 0.16.1 (#51)
               (:file "tool-end-test")
               ;; 0.17.0 (H3e-2b)
               (:file "deferred-test")
               (:file "sampling-handler-test")
               ;; 0.18.0
               (:file "backlog-018-test")
               ;; 0.23.3: 2026-12-17 review (#70-#74)
               (:file "review-fixes-test")
               (:file "invocation-resources-test")
               (:file "telemetry-audit-test")
               ;; 2026-12-25 review (#91, #97-#106)
               (:file "run-failure-test")
               (:file "partial-resources-test")
               (:file "logging-test")
               (:file "event-kinds-test")
               (:file "tools-test")
               (:file "guardrails-test")
               (:file "run-policy-test")
               ;; 0.30.0 (#122)
               (:file "span-content-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

;; Thin alias. durability-test now runs in default test-op / :ci :with.
(defsystem "ai-agent-protocol/durability-tests"
  :depends-on ("ai-agent-protocol/tests")
  :in-order-to ((test-op (test-op "ai-agent-protocol/tests"))))
