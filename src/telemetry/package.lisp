(defpackage #:ai-agent-protocol/telemetry
  (:use #:cl #:ai-agent-protocol #:llm-protocol #:telemetry-protocol)
  (:local-nicknames (#:bt #:bordeaux-threads))
  (:documentation "Optional GenAI spans around RUN-AI-AGENT / INVOKE-TOOL-ASYNC and their audit events.")
  (:export
   #:*capture-tool-content*
   #:*tool-content-size-limit*
   #:*tool-content-redactor*
   #:redact-tool-content
   #:+gen-ai-agent-step+
   #:+gen-ai-tool-call-id+
   #:+gen-ai-tool-call-arguments+
   #:+gen-ai-tool-call-result+
   #:+gen-ai-usage-cost+
   #:+permission-event+
   #:+permission-metric+
   #:+permission-effect+
   #:+permission-rule+
   #:+permission-resources+
   #:+permission-by+
   #:+permission-decision+
   #:+permission-always+
   #:+permission-phase+))

(in-package #:ai-agent-protocol/telemetry)
