# ai-agent-protocol

Version **0.30.1**.

Async-first CLOS **agent loop** over [`llm-protocol`](https://github.com/egao1980/llm-protocol). Not blackboard core. Not AG-UI `run-agent` — that's `ag-ui-protocol:run-agent`. Use `run-ai-agent` / `run-ai-agent-async`.

```
AG-UI  ── expose ──┐
A2A    ── expose ──┼──► ai-agent-protocol (async-first)
MCP    ── call  ───┘
                    ├── function-tool (CL handler)
                    ├── nested ai-agent as tool (manager keeps control)
                    ├── handoff (specialist takes the run)
                    └── llm-protocol ──► models
```

**Core has zero MCP/A2A/AG-UI/task-protocol/telemetry-protocol deps.** Optional systems: `ai-agent-protocol/mcp`, `/ag-ui`, `/a2a`, `/durability`, `/telemetry`.

`on-event` kinds (keywords + llm/agent objects): `:started` `:step` `:part` `:response` `:invocation` `:handoff` `:finished`, plus `:retry` `:compacted` `:wrap-up` `:continuation` `:truncated` `:instructions` `:permission` `:guardrail` `:subagent` `:waiting` `:inbox` `:undelivered`. `observe-agent-run` also gets `:permission-decision`. `(agent-event-kinds)` lists them; `agent-event-kind-payload` and `agent-event-kind-documentation` describe one (0.27.0, #92). `%do-generate` uses `stream-generate` (`:on-part` hops onto the event loop). `run-ai-agent-async` also takes `:on-part`. `ai-agent-protocol/ag-ui` is the streaming encoder to AG-UI events (`*ag-ui-emit*`).

Primitive = callback + cancel token (http `send-async` shape). No Blackbird in the protocol. Sync `run-ai-agent` awaits on the bound `event-protocol` loop. Sync `generate` / tool handlers run **off-loop** so they must not nest `event:run`.

Context across hops (0.20.0): symbols in `*propagated-specials*` are captured where work is scheduled (onto the loop, a worker, a timer or waiter) and rebound where it runs. `*off-loop-specials*` still applies to worker thunks only.

`ai-agent-protocol/telemetry` (0.4.0) loads `llm-protocol/telemetry` and captures the active telemetry context when scheduling work. Model and tool workers inherit the backend, redaction policy, current span and `with-telemetry-attributes` bindings. For example, a scoped `session.id` follows the run onto worker spans and stays out of metric labels by default.

Each run creates one `invoke_agent` span. Model calls and tools appear as child spans in the same trace. Subagent and agent-as-tool runs start under `execute_tool`.

#### Telemetry audit trail

The run's events are recorded on its `invoke_agent` span, and permission decisions add a counter (`ai_agent.permission.decisions`, by `gen_ai.tool.name` and `ai_agent.permission.effect`):

- `permission` span events: the initial decision (`ai_agent.permission.phase` `"decision"`, effect `"permit"` / `"ask"` / `"forbid"`, deciding rule and resources), an approval (`"approval"`, who approved in `ai_agent.permission.by`) and a denial (`"denial"`, decision in `ai_agent.permission.decision`).
- `retry`, `compacted`, `wrap-up`, `handoff`, `subagent`, `waiting` (plus `inbox`, `undelivered`) span events, with the event payload's scalar fields as attributes.
- On `invoke_agent`: `gen_ai.conversation.id` (the run session), `gen_ai.agent.step`, `gen_ai.response.finish_reasons`, total `gen_ai.usage.input_tokens` / `output_tokens` (and `cache_read.input_tokens` / `cache_write.input_tokens`), and `gen_ai.usage.cost` when the model has prices. A run started under a tool call (subagent / agent-as-tool) also carries its parent `gen_ai.tool.call.id`.
- On `execute_tool`: `gen_ai.tool.call.id`; a denied call ends `:error` with `error.type` `"permission_denied"` (other errors carry their error type too).
- **Tool content** is off by default. Bind `ai-agent-protocol/telemetry:*capture-tool-content*` to `t` to record `gen_ai.tool.call.arguments` / `gen_ai.tool.call.result`: values of secret-looking keys are replaced by `[REDACTED]` (`*tool-content-redactor*`, default `redact-tool-content`: `telemetry-protocol:redact-text` with the redaction policy in force) and the result is capped to `*tool-content-size-limit*` characters (default 4096).
- **Error messages** are off by default (0.4.0, #122). A provider error can echo the prompt, and a tool's error its arguments or result, so an `exception` event has `exception.type` only.
- **Which switch records what:**

  | Switch (default) | Records |
  |---|---|
  | `llm-protocol:*capture-llm-content*` (`nil`) | prompts and answers on the model call's spans (llm-protocol), and `exception.message` on `invoke_agent` and `execute_tool`, redacted and then capped to `*tool-content-size-limit*` |
  | `*capture-tool-content*` (`nil`) | tool arguments and results. The result of a failed call is the error text the model reads. No `exception.message`, which could hold the prompt |

  - Both follow the run onto its workers and callbacks, also where the global value differs.
  - `telemetry-protocol:*record-exception-messages*` bound to `nil` keeps messages out in any case.
  - Without message capture, spans that tools and backends open with `with-span` inside a run store no message either.
  - A span your program opens **around** an agent keeps the default of telemetry-protocol and stores the message of an error that passes through. Bind `telemetry-protocol:*record-exception-messages*` to `nil` around it.
  - The resources in `permission` events (a path, a command) come from the tool's arguments and are always recorded.

`observe-agent-run (run kind payload)` is the exported hook the loop calls for its events and the initial permission decision; the telemetry system specializes it. A paused run's span stays open across `resume-ai-agent` and ends with the terminal finish reason. Runnable demo: [`scripts/telemetry-demo.lisp`](scripts/telemetry-demo.lisp) (mock model, no network), run with `cl-repo run -- sbcl --non-interactive --no-userinit --eval '(require "asdf")' --eval '(load "scripts/telemetry-demo.lisp")'`.

```lisp
(asdf:load-system "ai-agent-protocol")
(asdf:load-system "event-backend-libuv")

(let* ((eb (event-backend-libuv:make-libuv-backend))
       (el (event-protocol:make-event-loop eb))
       (agent (stack-ai-agent:make-ai-agent
               :name "echo"
               :backend (stack-llm:make-mock-llm-backend)
               :instructions "Be brief.")))
  (event-protocol:with-event-backend (eb)
    (event-protocol:with-event-loop-var (el)
      (stack-ai-agent:agent-run-text
       (stack-ai-agent:run-ai-agent agent "hi")))))
;; ⇒ "echo: hi"
```

CL tools: `define-tool` (typed parameters, below), or `function-tool` / `define-agent-tool` with a schema and argument reading of your own. Nested agent in `:tools` = one peer tool. `:handoffs` = specialist replaces `agent-run-agent` and continues the same turns. Other calls of the handoff's step are not run: each gets an error result saying the handoff took over (0.23.3, #71). `defagent` → `defclass` + `:default-initargs`.

Optional [`conversation-protocol`](https://github.com/egao1980/conversation-protocol) `:memory` — `prepare-agent-turns` recalls, terminal finish remembers (`:replace t`). Session is `:session` on the agent or `run-ai-agent`. Approval / deferred pauses do not persist.

Optional [`steer-protocol`](https://github.com/egao1980/steer-protocol) `:steering` — rules / `SKILL.md` skills (not A2A `agent-skill`). Applied after recall; merged into the system turn. `make-skill-tool-source` is a thin tool source that lists `skill-tools` and dispatches `skill-tool-fn` (same shape as `make-mcp-tool-source`).

Optional `task-protocol` `:durability` (`ai-agent-protocol/durability`) — each `generate` and tool invocation is a `with-durable-step` (idempotency key per step). HITL approve/deny journals `wait-input`; `run-ai-agent` with the same journal replays completed steps and continues. Crashes resume mid-run. Tool and hitl records are keyed `tool/<step>/<call id>` and `hitl/<step>/<call id>` (0.23.3, #72): models that number calls `call_0` every step get each call run and asked. Journals written before read their old `tool/<call id>` keys as before. The replay state between calls is a task-protocol `step-scope` (0.23.4, needs task-protocol 0.7.0); the MCP sampling handler reads typed requests through mcp-protocol 0.9.0 readers. No foreign internals remain in `src/` (#74).

#### Durable run state: subagents, inbox, instructions

Since 0.7 the journal also carries the long-run state, as more `step-completed` events (names `inbox` and `instructions`, keyed by position):

- **Inbox.** Every queued turn (`agent-run-post`, subagent reports) is journaled when it is queued (`inbox/post/<n>`), and which posts each generate received (`inbox/drain/generate/<step>`). Replay delivers the same turns at the same steps. Posts that were queued but not yet delivered at the crash are delivered before the first generate past the journal.
- **Subagents.** Tasks come back as the replay passes their `subagent` tool calls (same ids), and take the status and result their journaled reports carried. An **idle** child's history is journaled with its report, so it can still be continued by id after a restart.
- **Children live at the crash** (`:running`, or `:paused` for approval) cannot be reattached: their process is gone, and re-running them would repeat side effects. Once the replay passes the end of the journal they are **lost**: status `:failed`, result `+lost-subagent-text+`, `subagent-task-restored-p` true, event `:subagent` `(:event :lost :task task)`, and the parent gets a `<subagent … status="failed">` report, the same path as a child that failed. They are not restarted; the model can start a new one. A parent that waited for them (`:subagents-on-finish :wait`) gets the report and takes another step; with `:cancel` they are canceled as live children would be; with `:detach` the report stays queued.
- **Instructions.** The directives injected before each generate are journaled (`instructions/generate/<step>`). Replay injects those, not what is on disk now, and restores the run's injected set (`agent-run-instructions`), so files are neither injected twice nor lost; past the journal, discovery goes on from that set.
- **Compaction** (0.8). Each agent-side compaction check is journaled (`compact/<step>`, `compact/<step>/overflow` on context overflow): either nothing was compacted, or the turns kept from the end plus the new turns put before them (the summary). Replay applies that record and makes no summarizer call, so the replayed history is the one the run had.
- **Parts are lossless** (0.9). Journaled turns and generate replies use `llm-protocol:part-state`: thinking signatures, server tool calls and provider blocks (an Anthropic compaction) replay exactly. Older journals stored those as `:unknown`; they still replay as empty text.
- **Continuations** (0.8). `continue-ai-agent` / `continue-ai-agent-async` open a new segment (`agent-run-segment`): its keys are `c<n>/generate/<step>`, `c<n>/tool/<id>`, … so a continuation never replays the steps of the run before it. Replay is the same calls in the same order: `run-ai-agent`, then each `continue-ai-agent`, on the same journal. Segment 0 keeps the bare keys, so older journals replay unchanged. A continuation is a fresh turn (0.13): it clears a previous `cancel-agent-run` (`agent-run-handle-canceled-p`), and a cancel leaves no turn in flight: the partial assistant turn stays in history without its tool calls. A cancel during an in-flight generate (0.19.0, cl-stack-code#59) finishes the run `:canceled` at once, on the loop, without waiting for the request to end: the parts streamed so far stay as that partial turn, and the parts and response that arrive later are dropped (no `:part` or `:response` event, nothing committed or journaled). A request that fails after a cancel finishes the run `:canceled`, not as a generate error. llm-protocol has no request abort, so the worker thread returns when the backend does.
- **Older journals.** A journal is marked (`agent-state` / `version`) when its first step is written. A journal with steps but no marker was written before 0.7 and replays as it did then: no subagent or inbox restore, instructions found again from disk.

`tests/durability-test.lisp` runs in default `test-op` / `:ci :with` (`task-protocol` is on GHCR). `(asdf:test-system "ai-agent-protocol")` includes kill-and-replay coverage. The `ai-agent-protocol/durability-tests` system is a thin alias of the same suite.

```lisp
(asdf:load-system "ai-agent-protocol/durability")
(let ((dur (ai-agent-protocol/durability:make-agent-durability
            :journal (stack-task:make-in-memory-journal)
            :task-id "run-1")))
  (run-ai-agent agent "go" :durability dur))
```

- **Model.** `make-ai-agent :model "id"` (`defagent` `(:model …)`, reader `ai-agent-model`) is passed as `:model` to `generate` / `stream-generate` (and `context-window`); run settings `:model` (`make-agent-settings :model`, plist `(:model "id")`, reader `agent-settings-model`) overrides it per run. NIL → the backend's default model. Two agents on one backend can use different models.

```lisp
(make-ai-agent :name "echo" :backend backend
               :memory (stack-conversation:make-window-memory :window-size 8)
               :session "chat-1"
               :steering (list (stack-steer:make-steer-rule "cite"
                                                           :body "Always cite.")))
```

### Long runs: retries, compaction, max steps, tool failures

Settings `:extra` keys (plist) steer the loop; all are optional.

- **Retry by failure class.** A generate failure no handler recovered is retried when `:retry-policy` (default `llm-protocol:*retry-policy*`) covers its `llm-retry-class` — rate limit, overload, transient 5xx — after the policy's delay, scheduled on the event loop (`event:sleep*`), not by blocking it. Bad requests and auth failures fail at once. A partial streamed turn is discarded before the retry. Events: `:retry` with `(:reason class :attempt n :delay s :condition c)`. Handlers on `agent-generate-error` still win (`retry` / `compact-and-retry` / `use-value` / `abort`). `retry` is exported (0.18.0, #47) and is `llm-protocol:retry` (llm-protocol 0.8.0), so a handler can `(invoke-restart 'stack-ai-agent:retry)`. `compact-and-retry (&optional instructions)` is offered when the run has a `:compaction` memory: the turns are compacted now, with INSTRUCTIONS for the summary, and the step runs again. With nothing to compact, the step fails with the original error. `invoke-agent-retry` invokes the agent's `retry` restart; `with-auto-retry-generate` (`auto-retry-generate`) retries a step only when `agent-retryable-p` (the cause's `llm-retry-class` is a rate limit, overload or transient failure). 0.17.1 (#50): ai-agent-protocol no longer redefines `llm-protocol:auto-retry`, `invoke-retry` or `invoke-use-value`; it re-exports llm-protocol's own, so `llm-protocol:with-auto-retry` behaves the same with or without the agent loaded.
- **Agent-side compaction.** `:compaction` is a conversation memory (e.g. `stack-conversation:make-summary-memory :backend b`). Before a step whose prompt exceeds `:compact-at` tokens — or the model's context window less the completion reserve — `conversation:compact-turns` replaces the history with a templated summary plus the newest turns verbatim. The count is the last response's measured `llm-usage` plus an estimate for the turns since (`anchored-token-count`). On `llm-context-overflow` the run compacts once and retries the step. Event: `:compacted` with `(:before n :after n :reason r :summary turns :keep n :tokens-before n :turns-before turns :replaced turns)`. `:turns-before` is the history that was compacted, and `:replaced` the turns the summary stands for (0.18.0, #48), so a consumer that records turns does not lose ones summarized mid-turn. `compact-agent-run :instructions` passes them to `compact-turns` for that call only (conversation-protocol 0.5.0). The memory's prompt is never changed, so runs that share it are unaffected (#46).
- **Provider compaction on demand.** `:compaction (stack-conversation:make-provider-compaction-memory :fallback (make-summary-memory …))` makes the agent's compaction a provider call (`llm-protocol:server-compact`, Anthropic `compact-2026-09-04`): same `:compact-at` / overflow triggers, the history becomes the provider's signed summary. A later step on another backend gets it as text (`portable-turns`); a backend without compaction uses `:fallback`.
- **API-side compaction** is the backend's job: `llm-protocol-anthropic` `:server-compaction` lets the API summarize in place. The two combine; the agent's threshold then only matters for a backend without it.
- **Max steps wrap-up.** At `max-steps` the run makes one more generate with `tool-choice :none` (tools stay in the request, so the cached prefix holds) after a user turn `+max-steps-prompt+` (override: `:max-steps-prompt`), so it ends with a summary of done / left / next instead of a dangling tool loop. Finish reason stays `:max-steps`. `:max-steps-wrap-up nil` turns it off.
- **Typed tool failures.** A tool handler signals `tool-input-error`, `tool-unavailable` or `tool-timeout` (`tool-failure` subtypes) and the model gets a result that says what to do next ("Fix the arguments…", "Do not call it again…"). `tool-failure-kind` / `tool-failure-text` are generic: specialize them for a source's own errors. Kind `:fatal` fails the run with the cause unless an `agent-tool-error` handler picks `skip-tool` or `use-value`; the `abort` restart fails the run for any kind (0.23.0, #41: an MCP source's `:tool-error-behavior :error`). An unknown tool name gets the list of tools it may call.
- **A tool can end the run** (0.16.1). A tool returns `(make-agent-tool-output :text "…" :end-run t)`: once every call of that step is recorded, the run finishes `:tool-end` (terminal, like `:stop`) and no model step follows; the conversation ends with the tool results. Pending approvals come first, a cancel wins, and an error result never ends the run, so the model can retry. The flag is journaled with the tool step, so a replay ends at the same step. Queued steering stays queued (`:undelivered`).

```lisp
(make-ai-agent :name "coder" :backend backend
               :settings (make-agent-settings
                          :max-steps 40
                          :extra (list :compaction (stack-conversation:make-summary-memory
                                                    :backend backend :tail-tokens 15000)
                                       :retry-policy (stack-llm:make-retry-policy :max-attempts 6))))
```

### Tools with typed parameters

`define-tool` (0.28.0, #89) defines a function that returns a tool. The JSON Schema the model sees and the checked variables of the body come from the same parameter list.

```lisp
(stack-ai-agent:define-tool search-notes (:description "Search the notes.")
    ((query string :min-length 1 :description "Words to look for.")
     (max-results integer :minimum 1 :maximum 20 :default 5)
     (order (member :newest :oldest) :optional t))
  (find-notes query :limit max-results :order order))

(stack-ai-agent:make-ai-agent :name "notes" :tools (list (search-notes)))
```

- **Parameters** are [schema-protocol](https://github.com/egao1980/schema-protocol) slot forms `(name type . options)`. The model sees `max_results`. Without `:optional` or `:default` a parameter is required. One that was not given is `NIL`; `null` for one that is not required counts as not given. Members the schema does not name are ignored.
- **Bounds** go in `:minimum` / `:maximum`: they reach the schema and the check.
- **Choices known at run time:** `:enum form`, evaluated when the tool is made.
- **Wrong arguments** signal `tool-input-error`, which the model reads as "fix the arguments". The restart `use-value` takes other arguments, which are checked too.
- **A tool of a source:** `(define-tool (read-tool root) (:name "read") (…) …)` defines `(read-tool root)`; the body sees `root`.
- **Options:** `:name`, `:description`, `:context var` (the run context), `:on-loop t` (the body runs on the event loop's thread, so it must not block), `:class` (a subclass of `typed-tool`). Any other option is an initarg of the class: `:approval-required-p`, `:permission-resources`.

`decode-tool-arguments` reads the arguments of a call for tools written without `define-tool`: a hash table as is, `NIL` or blank text as an empty table, the text of a JSON object. Anything else is a `tool-input-error`. The tool search and `/mcp` use it too; they signaled `agent-error` before 0.28.0.

A tool source with synchronous tools inherits `sync-tool-source` and specializes `call-tool (source name arguments &key context)`. It runs on a worker thread. Its value goes back as the result, and an error goes to the error callback.

### Permissions: rules, last match wins

Modelled on [opencode v2 permissions](https://opencode.ai/v2/permissions.md). A `permission-rule` is `{action, resource, effect}`: `action` globs the tool name, `resource` globs one string the call touches, `effect` is `:allow`, `:deny` or `:ask`. Globs are whole-value: `*` is any run (including `/`), `?` one character, backslashes count as slashes, and a pattern ending in ` *` also matches the bare command (`"git status *"` matches `git status`).

- **Policies behind it** (0.28.0, #88). A rule list is one [policy-protocol](https://github.com/egao1980/policy-protocol) policy with `:last-match` combining: `(permission-rules-policy rules)`. `permission-rules-effect` returns the policy decision as its third value, `agent-permission` as its fourth, and `:permission-decision` observers get it as `:decision`. `(policy-protocol:policy-explain decision)` names the rule and the resource.
- `:permission-policy` and `*permission-policy*` also take a policy-protocol policy or layered policy. It sees the effect so far as the context fact `(effect allow)`, `(effect ask)` or `(effect deny)`, and can only tighten it.
- **Resources.** `tool-permission-resources (source name arguments &key context)` lists the strings a call touches (paths, commands). Default `("*")`: the call may touch anything (next point). Specialize it for a source, or give `make-function-tool` `:permission-resources (lambda (arguments) …)`. `subagent-tool` reports the agent name. The tool-source combinators answer `tool-permission-resources`, `tool-permission-always-resources` and `tool-instruction-paths` as they answer the other tool-source generics (0.18.0, #49). A wrapper delegates to its inner source, a prefixed or renamed one asks for the inner name, and a combined one asks the source that owns the name. So a wrapper that only changes results keeps a `skill(NAME)` deny rule matching.
- **A tool that reports no resources** (0.29.0, #118). A resource list of exactly `("*")` means any resource. An ask or deny rule for the tool then applies whatever its resource pattern: `("read" "secret/*" :deny)` refuses every call of a `read` that reports nothing. Before, it had no effect on such a tool. A later rule on resource `"*"` decides as always, so `("read" "*" :allow)` after it allows the calls. Several narrow rules: the strictest wins. Allow rules match as before. The denial text says that `:permission-resources` is missing.
  - Give each tool that touches files, commands, hosts or URLs a reporter: `:permission-resources` of `make-function-tool`, `define-tool` or `define-agent-tool`; `:permission-resources (lambda (name arguments) …)` of `make-mcp-tool-source` (0.5.0; server tool name, decoded arguments). A tool that touches nothing reports its own name.
  - Making an agent, or registering a tool, warns with `permission-resources-missing` (tool, rule) when a rule on specific resources applies to a function tool without a reporter. `muffle-warning` when that is what you want.
  - **A tool that knows only part of it** reports what it knows and `"*"`: a shell gives `("bash:sh -c 'rm x'" "program:sh" "*")`. A known resource that a deny rule matches is still denied. A deny rule that may concern the unknown part asks, and that ask wins over an allow, `("bash" "*" :allow)` included.
  - Rule order, for a tool `bash` (`rm` is not in the list, `sh` is):

    | Rules, in order | `("bash:…" "program:sh" "*")` | `("*")` |
    |---|---|---|
    | deny `program:rm` | ask | deny |
    | allow `*`, deny `program:rm` | ask | deny |
    | deny `program:rm`, allow `*` | **ask** | allow |
    | ask `*`, deny `program:rm` | ask | deny |
    | deny `program:rm`, ask `*` | ask | ask |
    | deny `*`, deny `program:rm` (both orders) | deny | deny |
    | allow `*`, ask `program:rm` | ask | ask |
    | ask `program:rm`, allow `*` | allow | allow |
    | allow `*`, deny `program:sh` | deny | deny |
    | deny `program:sh`, allow `*` | allow | allow |
    | deny `program:*`, allow `*` | **ask** | allow |
    | allow `program:sh` | the tool's default | the tool's default |
    | deny `program:rm`, allow `bash:sh *` | ask | deny |

    The bold rows are where "a later rule on `*` decides" gives way: a deny that may concern the unknown part asks wherever it stands. To lift such a ban, remove the rule. A deny on exactly a known resource is not in doubt, so the order decides it.
  - The ask says why: `agent-invocation-ask-reason` ("The rule that denies "program:rm" may apply: the tool cannot tell everything this call touches"), also in the `agent-approval-required` report, the AG-UI interrupt message and the A2A waiting message. `agent-invocation-possible-deny` is the rule. An "always" reply does not cover it: the next such call asks again.
  - Nobody to answer: the call does not run. The run pauses; a nested agent gives its parent a tool error, a background subagent ends `:paused`. A handler that approves every `agent-approval-required` approves these too; check `agent-invocation-possible-deny` there.
  - Still text matching: a policy-protocol policy given as `:permission-policy` sees the resource `"*"` as it is.
- **Checked resources** (0.24.0, #80). `agent-invocation-permission-resources` (read-only) is the resource list of the last permission decision the run took for an invocation: the first check, or the re-check on an approval reply. It is set before `invoke-tool-async`, so a tool reads it from `(getf context :invocation)` and acts on exactly what was approved; a denied call keeps its denial's list; NIL when no check ran (treat as unverified).
- **Run context for tool sources.** The loop passes one context to every tool-source call of a run: listing the tools for the model, finding the source for a call, `tool-executable-p` and approval. It is the permission plist with `:run` (0.23.1, #42). So a `filtered-tool-source` or `prepared-tool-source` whose predicate reads the context lists and routes the same way the model saw it.
- **Layers, last match wins.** `make-ai-agent :permissions` (agent layer), then settings `:extra :permissions` (run layer). Rules may be objects (`make-permission-rule action resource effect :feedback text`) or lists `("bash" "git *" :allow)`. For each resource the last matching rule decides; across resources a deny wins, then an ask. No rule decides → the tool's own default (`tool-needs-approval-p` → `:ask`, else `:allow`).
- **Policy tightens only.** Settings `:extra :permission-policy` and the global `*permission-policy*` (a rule list, or `(lambda (action resources effect))`) may turn allow into ask or deny, and ask into deny; an `:allow` from a policy changes nothing. `permission-policy-effect` is the GF to specialize for other policy objects. A run keeps the `*permission-policy*` bound where it was started, resumed or continued, on whatever thread its loop runs, and nested agents and subagents inherit it (0.28.2, #114; from 0.5.0 to 0.28.1 a binding around `run-ai-agent-async` was lost once it ended, and denied calls ran). The value bound where a call is decided applies too.
- **Wiring.** `agent-permission` → `(values effect rule resources)`. `agent-approve-p`'s default is now "effect is `:ask`", so `:ask` is the existing approval pause (`agent-approval-required`, `approve-invocation` / `deny-invocation`, `resume-ai-agent`).
- **Deny is a tool result, not an abort.** A denied call is not run; its invocation is `:denied` with `error-p` and a `tool-permission-denied` (`tool-failure` subtype, kind `:denied`) text: what was refused, the rule's `:feedback`, "do not repeat the same call". Rejecting an ask with feedback does the same: `(deny-invocation run inv :feedback "Use src/ instead")` or `(invoke-deny condition "…")` from a handler. Without feedback a rejection keeps the old `"denied"` result. The result is written to the conversation before the next generate, whether the call was denied by a rule, by a handler (`invoke-deny` / `invoke-deny-all`) or by `deny-invocation` + resume. `tool-permission-denied-resources` (and the text) name only the resources denied on their own (`bash ls && rm x` → `program:rm`, not `program:ls`); `tool-permission-denied-call-resources` keeps every resource of the call. Event `:permission` `(:invocation inv :condition c :decision d :by b)` on every denial, before `:invocation`: a rule or policy (`:deny`, `:policy`), and `deny-invocation` or the `deny` / `deny-all` restarts with or without feedback (`:rejected` + `:user`, `:deny` + `:policy`, `:unattended` + `:unattended`) (0.22.0, #35). A tool handler that signals `tool-permission-denied` itself (an observe-mode source refusing a mutation) is a denial too (0.14): status `:denied`, the same text and `:permission` event, not a tool error.

```lisp
(make-ai-agent :name "coder" :backend backend
               :permissions (list '("*" "*" :ask)
                                  '("bash" "git *" :allow)
                                  (make-permission-rule "edit" "secrets/*" :deny
                                                        :feedback "Never edit secrets."))
               :settings (make-agent-settings
                          :extra (list :permission-policy '(("bash" "rm *" :deny)))))
```

**Approval replies** (opencode's once / always / reject):

- **Once.** `(approve-invocation run inv)` or `(invoke-approve c)`.
- **Always.** `(approve-invocation run inv :always t)` or `(invoke-approve-always c)` approves the call and adds one `:allow` rule per resource (`tool-permission-always-resources`, default the call's `tool-permission-resources`; specialize to widen, e.g. a command to `"git status *"`) to `agent-run-approved-permissions` for the rest of the run, saves each through `save-permission-rule` in the run's store, and approves the other pending calls those rules now allow. Journaled with the hitl step, so durable replay restores the rules. The call is approved before the rules are saved: when `save-permission-rule` signals, `agent-permission-save-error` (an `agent-condition`, cause in `agent-permission-save-error-cause`) is signaled first with restarts `skip-save` (`invoke-skip-save`: keep the rule for this run only) and `approve-once` (`invoke-approve-once`: drop the rules); unhandled, the store error goes on, but the call stays approved (0.13).
- **Rule store.** `permission-rule-store` with GFs `save-permission-rule (store rule &key agent)` and `list-permission-rules (store &key agent)`; `make-in-memory-permission-rule-store :rules …` is the default implementation. Set it with `make-ai-agent :permission-store` (or `defagent` `(:permission-store …)`); settings `:extra :permission-store` overrides it per run. A product specializes the GFs to persist saved rules as project rules; later runs with the same store read them back.
- **Saved rules only answer asks.** Store rules and the run's always rules are consulted only when the layers above decide `:ask`; a deny from any rule layer still wins, and the policy still tightens afterwards (a policy `:ask` keeps asking).
- **Reject.** `(deny-invocation run inv :feedback "…")` rejects one call; `:all t` rejects every other pending call of the run the same way (opencode's "a rejection rejects every pending request"). From a handler: `(invoke-deny-all c "…")`.
- **Who decided** (0.13). A rejection reads "the user rejected the request" by default. A program that denies on its own says so with `:by`: `(invoke-deny c "Allow it with --allowed-tools." :by :unattended)` (headless run, no one to ask: "approval is not available (no one can be asked)") or `:by :policy` (a hook or policy: "permission denied"); same keyword on `invoke-deny-all` and `deny-invocation`. `tool-permission-denied-decision` is `:rejected`, `:unattended` or `:deny` (`denial-decision` maps `:by`), so a product can specialize `tool-failure-text` to word it.
- **Durable, whichever path decided.** The restarts (`invoke-approve`, `invoke-approve-always`, `invoke-deny`, `invoke-deny-all`) journal their decision under the call's hitl key exactly like `approve-invocation` / `deny-invocation`, so a durable replay restores it and the `agent-approval-required` handler does not run again. Replay puts journaled always rules back on the run but does not re-save them to the store: `save-permission-rule` ran when the decision was made, before it was journaled, and re-saving could bring back a rule the product has since removed.
- **AG-UI.** `ai-agent-protocol/ag-ui` tool-call interrupts advertise the replies in their `responseSchema` (`approved`, `editedArgs`, `always`, `rejectAll`, `feedback`) and in `metadata.replies` (`["once","always","reject","rejectAll"]`). `apply-resume` maps `{"approved":true,"always":true}` to `approve-invocation :always t`, `feedback` on a rejection to `deny-invocation :feedback`, and `{"rejectAll":true}` on any entry to `deny-invocation :all t`: every open interrupt is rejected (the others may be left out of the resume). Always replies are applied after the other entries, so they never override an explicit answer.
- **Approval re-checks the rules** (0.23.3, #70). `approve-invocation` and the approve restarts evaluate the rules and policies again on the call's current arguments. A call whose `editedArgs` (or a handler's change) a deny rule refuses is denied (`tool-permission-denied` result), not run.
- **AG-UI input is untrusted** (0.23.3, #73). A client `system` or `developer` message becomes a user turn, so the agent's own instructions stay the first (system) turn. A resumed AG-UI stream starts with `RUN_STARTED` for the resume input's `runId`, and a resume `apply-resume` refuses ends in `RUN_ERROR` (#74).
- **AG-UI encoder skips kinds it has no event for** (0.25.2, `/ag-ui` 0.3.2, #87). `encode-agent-event` encodes `:started` `:step` `:part` `:response` `:invocation` `:handoff` `:finished` `:error`; any other kind (`:retry`, `:compacted`, `:permission`, `:inbox`, `:waiting`, …) encodes to nothing. Before, it signalled from inside the run: a compaction during an AG-UI run left the run waiting until its timeout.
- **No ironclad** (0.25.3, #95). Call ids come from secrets-protocol 0.4.0, which reads OS randomness without a backend; `crypto-backend-ironclad` is no longer a dependency.
- **Run robustness** (0.26.0, `/ag-ui` 0.3.3, `/a2a` 0.1.1, `/telemetry` 0.3.2).
  - An error from `:on-event`, `:on-part` or an `observe-agent-run` method fails the run at once; before, the run waited for its timeout (#91).
  - A timed-out `run-ai-agent` / `resume-ai-agent` / `continue-ai-agent` cancels its run (#99). A failed resume or continue cancels the background subagents (#98).
  - `continue-ai-agent` at the step limit raises the limit of that run only, not of the agent's settings (#97).
  - A nested agent that pauses or is canceled is a `tool-unavailable` result for the parent; canceling a run cancels its nested agents (#100).
  - Durable replay runs the arguments that were approved, checked against the rules again (#102), and keeps the results given to `complete-invocation` (#103).
  - The A2A handler reports a paused run as `:input-required`, naming the calls it waits for, and a canceled one as `:canceled` (#101).
  - A denial in an AG-UI resume is sent on the resumed stream (#104).
  - `continue-ai-agent-async` is a generic function. With `/telemetry` each continuation is its own `invoke_agent` span with the same `gen_ai.conversation.id` (#105).
  - The source of a tool call is looked up on a worker, so an MCP listing no longer blocks the event loop (#106).
- **Logging** (0.27.0, #107). The core writes one [log-protocol](https://github.com/egao1980/log-protocol) line per major branch, with the run's session and step. The logger is `AI-AGENT-PROTOCOL` (0.28.4, #113).
  - `info`: run started, resumed, continued, finished with its reason.
  - `warn`: a model call retried or given up, a compaction on overflow, a failed tool, a failed or lost subagent, a failed run, an await timeout.
  - No tool arguments, results or error texts. Without a configured backend the lines go to standard error; `(stack-log:set-level :warn)` keeps only the problems.
- **Redaction is telemetry-protocol's `redact-text`** (0.30.1, `/telemetry` 0.4.1, #124): 0.7.0 covers what this system added on its own. After an unquoted secret such as `token=abc, more`, the rest of the line is redacted too.
- **Error text stays out of telemetry and logs** (0.30.0, `/telemetry` 0.4.0, #122). What changes for you:
  - `exception.message` is no longer on agent and tool spans, unless `llm-protocol:*capture-llm-content*` is on. `exception.type` and `error.type` are as before.
  - **Dashboards:** `gen_ai.usage.cache_creation.input_tokens` on `invoke_agent` is now `gen_ai.usage.cache_write.input_tokens`, as in the OpenTelemetry GenAI conventions v0.1.0.
  - The log lines of a failed model call have the error's type and HTTP status, not its text. The error callback, the `:retry` event and `agent-generate-error` still have the condition.
  - `redact-tool-content` uses `telemetry-protocol:redact-text`. It now also finds `api_key`, `client_secret` and whole `[…]` / `{…}` values, and a `Key: value` header is redacted to the end of its line.
  - `/telemetry` needs telemetry-protocol 0.6.0 and llm-protocol 0.15.0.
- **Event kinds are methods** (0.27.0, #92). `ag-ui:encode-agent-event` is a generic function, and `/telemetry` specializes `observe-agent-run` per kind. A test in each walks `(agent-event-kinds)`.
- **Durability generics** (0.27.0, #90). The core owns `coerce-agent-durability`, `durable-step-replayed`, `record-durable-step`, `durable-wait-input`, `durable-step-recorded`, `durable-recorded-steps` and `durable-state-version`; `/durability` specializes them and exports the same symbols. `json-protocol` is a declared dependency.
- `agent-run-rich-output-count` says how many rich tool outputs (images, files) a run holds to send again (0.27.0, #69).

```lisp
(let ((store (make-in-memory-permission-rule-store)))
  (make-ai-agent :name "coder" :backend backend
                 :permissions '(("edit" "*" :ask))
                 :permission-store store))
;; paused on an edit of src/a.lisp:
(approve-invocation run inv :always t)   ; ("edit" "src/a.lisp" :allow) saved
(list-permission-rules store)            ; → (#<PERMISSION-RULE "edit" "src/a.lisp" :ALLOW>)
```

### Guardrails: checks on what goes in and out

Settings `:extra :guardrails (make-guardrails)` checks the text of a run at four points (0.28.0, #61). Detectors say what a text holds, a [policy-protocol](https://github.com/egao1980/policy-protocol) policy says what to do about it.

```lisp
(make-ai-agent :name "helper" :backend backend
               :settings (make-agent-settings :extra (list :guardrails (make-guardrails))))
```

| Point | Text | Refused |
|-------|------|---------|
| `:input` | a user turn, a posted turn, a subagent's report | the run fails with `agent-content-refused` |
| `:output` | the model's reply | the run fails with `agent-content-refused` |
| `:tool-arguments` | the arguments of a call | the call is denied, the model reads why |
| `:tool-output` | a tool's result or error text | the model reads that it was withheld |

- **Default policy** (`*guardrail-policy*`): secrets are redacted in input and tool output, and refused in replies and tool arguments. E-mail addresses and card numbers are only reported.
- **Your policy:** the action is the point (`"tool-output"`), the resource is the tool's name, and the context has `(flag secret)` and `(flag secret aws-key)` for each finding. `permit` accepts, `permit` with `:obligation (redact)` or `(redact pii)` redacts, `forbid` refuses, `ask` asks. In a `make-layered-policy`, a layer can only make the others stricter.

```lisp
(make-guardrails
 :policy (policy-protocol:make-policy
          :name "strict"
          :rules '((forbid :action "tool-arguments" :when (flag pii card-number))
                   (permit :action "*" :obligation (redact)))))
```

- **Ask and refuse** signal `agent-content-flagged` with the restarts `redact`, `continue-anyway` and `abort`. With no handler the text is refused. The condition says what was found and where, never the text.
- **Detectors:** `make-regex-detector` (`*content-patterns*`: private keys, AWS, `sk-…`, GitHub and Slack keys, e-mail addresses, card numbers with a valid check digit). A function `(lambda (point text))` or a `detect-content` method returns `(make-content-finding category kind start end)`s.
- **Events:** `:guardrail` for each text with a finding, and a `guardrail` span event in `/telemetry`.
- **Streaming:** `:part` events come after the reply is checked, so nothing is shown before.
- **Not checked:** the model's thinking, structured tool output, images. A durable journal keeps the text as it was, and a replay checks it again.

### Path-scoped instructions, found as the agent reaches them

With steer-protocol **0.3**, `AGENTS.md` files are loaded when a tool call first touches a path below them, instead of all at once up front:

```lisp
(make-ai-agent :name "coder" :backend b :tools tools
               :settings (make-agent-settings
                          :extra (list :instructions-discovery #p"/work/proj/")))
;; or :extra (list :instructions-discovery '(:root #p"/work/proj/" :include-claude t))
;; or :steering (stack-steer:make-instruction-discovery #p"/work/proj/")
```

- Before each generate the loop takes the finished invocations' paths (`tool-instruction-paths`), asks the run's discovery for instruction files not yet in context (`steer:discover-instructions`, from the file's directory up to the root), and appends them as one turn (`agent-instructions-turn`, default a user turn of `<instructions path=… scope=…>` blocks). The loop emits `:instructions` with the directives.
- `tool-instruction-paths` (GF) defaults to the `tool-permission-resources` that look like paths, plus string values of `*instruction-path-keys*` (`path`, `file_path`, `paths`, …) in the JSON arguments. Specialize it for a tool source that names paths differently.
- Each run uses its own copy (`steer:copy-instruction-discovery`, see `agent-run-instructions`). Each file goes in once per run, and again if its content hash changes.
- After a `:compacted` event the run forgets what it injected and puts those files back in before the next generate.
- `:instructions-discovery` is a discovery, a root path, a plist for `steer:coerce-instruction-discovery`, or `t` for the current directory. `nil` turns it off, even when `:steering` is a discovery.
- A steer error during discovery (`steer-instruction-unreadable`) fails the run through its error callback.

### Background subagents

`make-subagent-tool (agents &key name description)` gives the model a `subagent` tool (`{"agent", "prompt"}` to start, `{"id", "prompt"}` to continue). Arguments are JSON, read with `json-protocol`.

- The call returns at once with an id (`sub-1`, …); the child runs beside the parent on the same event loop. The tool description tells the model not to poll: the result arrives in its inbox.
- When the child finishes, its last reply is queued in the parent's inbox (`agent-run-post`) and injected before the parent's next generate as a user turn `<subagent id="sub-1" name="helper">text</subagent>` (`status="failed"` / `"paused"` when it failed or waits for approval).
- Continue by id: a busy child gets the message in its own inbox, an idle one continues its history (`continue-ai-agent-async`; sync `continue-ai-agent`). `find-subagent-task`, `continue-subagent`, `subagent-task-status` (`:running` `:idle` `:paused` `:failed` `:canceled`) are the Lisp API.
- **Steering left at the finish** (0.14). `agent-run-post` during the last step (e.g. the `:max-steps` wrap-up) can leave a turn in the inbox when the run finishes. The run emits `:undelivered` with those turns before `:finished`; they stay queued and `continue-ai-agent(-async)` delivers them (after its message) before its first generate. A product that sends them itself, e.g. as the follow-up, takes them first with `(drain-agent-run-inbox run)` (atomic with `agent-run-post`), so each is sent once.
- One level only: a run started as a subagent (`agent-run-parent`) gets `tool-unavailable` if it tries to start one.
- A parent that ends its turn with live children waits (event `:waiting`) and takes another step when a report lands. Settings `:extra :subagents-on-finish` — `:wait` (default), `:cancel` (cancel them and finish), `:detach` (finish; later reports stay queued).
- `cancel-agent-run` on the parent cancels its children; a waiting parent finishes `:canceled`. A parent that fails cancels them too.
- Permission rules apply: `("subagent" "reviewer" :deny)` blocks one agent.

```lisp
(let ((researcher (make-ai-agent :name "researcher" :backend backend
                                 :instructions "Find sources for a claim.")))
  (make-ai-agent :name "lead" :backend backend
                 :tools (list (make-subagent-tool (list researcher)))))
```

With `:durability`, subagents, the inbox and injected instructions are journaled too — see [Durable run state](#durable-run-state-subagents-inbox-instructions).

MCP sampling (`create-message` → `generate`) is `ai-agent-protocol/mcp:make-mcp-sampling-handler` — **not** in `llm-protocol`. `:on-response (lambda (params response))` (0.4.0, #54) hands the host each sample's `llm-response`, its usage included, without wrapping the backend.

Live LM Studio cycle (instructions + user prompt + CL `add` tool):

```bash
set -a && source ../.env && set +a
CL_SOURCE_REGISTRY="$PWD/../:" ros -l scripts/demo.lisp
```

Part of [cl-stack](https://github.com/egao1980/cl-stack).

## License

MIT — see [LICENSE](LICENSE).
