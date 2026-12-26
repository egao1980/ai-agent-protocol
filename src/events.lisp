(in-package #:ai-agent-protocol)

;;; The kinds of event a run reports (#92). %EMIT refuses a kind that is not here,
;;; and a consumer's test walks AGENT-EVENT-KINDS: a new kind fails that test
;;; until someone decides what the consumer does with it.

(defparameter *agent-event-kinds*
  '((:started "the run" "The run began.")
    (:step "the step number" "A step is about to ask the model.")
    (:part "an llm part" "A streamed part of the model's reply. Also goes to :ON-PART.")
    (:response "the LLM-RESPONSE" "The model's whole reply to a step.")
    (:invocation "the AGENT-INVOCATION" "A tool call has a new status.")
    (:handoff "the AI-AGENT" "Another agent took the run over.")
    (:finished "the run"
     "The run ended or is paused; AGENT-RUN-FINISH-REASON says which.")
    (:retry
     "(:reason :attempt :delay :max-attempts :status :retry-after :condition)"
     "The step asks the model again after a failure, an overflow or a cut-off call.")
    (:compacted
     "(:before :after :reason :summary :keep :tokens-before :turns-before :replaced)"
     "The history was replaced by a summary.")
    (:wrap-up "the step number" "The step limit is reached; the model is asked to wrap up.")
    (:continuation "(:step :count :max)"
     "The reply was cut off at the output limit; the model is asked to go on.")
    (:truncated "(:step :calls :max-tokens)"
     "A tool call was cut off at the output limit, so it is not run.")
    (:instructions "the new directives"
     "Instruction files for paths the run touched were added to the history.")
    (:permission "(:invocation, then :rules, or :condition :decision :by)"
     "An approval saved rules, or a call was denied.")
    (:permission-decision "(:invocation :effect :rule :resources :phase :decision)"
     "The rules were asked about a call. OBSERVE-AGENT-RUN only, not :ON-EVENT.")
    (:guardrail "(:point :resource :findings :effect :outcome :rule :decision)"
                "A content check found something; :OUTCOME is :ACCEPTED, :REDACTED or :REFUSED.")
    (:subagent "(:event :task, and :condition when it failed)"
     "A background subagent started, reported, failed, was lost or restored.")
    (:waiting "the live SUBAGENT-TASKs" "The run waits for its background subagents.")
    (:inbox "the turns" "Queued turns were added to the history.")
    (:undelivered "the turns" "The run ended with turns still in its inbox."))
  "(KIND PAYLOAD DOCUMENTATION) of every run event.")

(defun agent-event-kinds ()
  "The kinds a run passes to OBSERVE-AGENT-RUN and :ON-EVENT, as keywords."
  (mapcar #'first *agent-event-kinds*))

(defun agent-event-kind-payload (kind)
  "What comes with an event of KIND, as text; NIL for an unknown KIND."
  (second (assoc kind *agent-event-kinds* :test #'eq)))

(defun agent-event-kind-documentation (kind)
  "When a run reports KIND, as text; NIL for an unknown KIND."
  (third (assoc kind *agent-event-kinds* :test #'eq)))

(defun %check-event-kind (kind)
  (unless (assoc kind *agent-event-kinds* :test #'eq)
    (error "~s is not in *AGENT-EVENT-KINDS*" kind)))
