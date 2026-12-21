---
system: ai-agent-protocol
test-system: ai-agent-protocol/tests
---

# agent-invocation-permission-resources (#80)

Issue: egao1980/ai-agent-protocol#80. Needed by egao1980/agent-tools#29: a tool
must act on exactly the resources the permission check approved, so it can
detect a link or path that changed after the check.

## Slice

A tool's `invoke-tool-async` / `invoke-tool` method reads, from
`(getf context :invocation)`, the resources the run's permission decision used
for that call.

## Locked decisions

- Reader name: `agent-invocation-permission-resources`, on `agent-invocation`
  (src/types.lisp), exported from `ai-agent-protocol` (src/package.lisp), with
  a docstring.
- Value: the list of resources (as returned by `tool-permission-resources`) of
  the LAST permission decision the run took for that invocation before running
  it: the first check (`%permission-denied-p`), or the re-check on an approval
  reply (`%denied-on-approval-p`) or when an "always" rule now allows it
  (`%now-allowed-p`).
- NIL when no permission check ran for it (fresh `make-agent-invocation` or
  `make-instance 'agent-invocation`).
- Set before the tool is invoked: it is in place when `invoke-tool-async` runs
  with `:context (list :run run :invocation inv)` (src/loop.lisp).
- Denied invocations carry the resources their denial used.
- Durable replay is out of scope (a replayed tool is not invoked).
- README: one line documenting the reader.
- ai-agent-protocol.asd: version of system "ai-agent-protocol" goes to 0.24.0.

## Contract tests

tests/invocation-resources-test.lisp:
- invocation-permission-resources-is-exported
- invocation-permission-resources-defaults-to-nil
- invocation-permission-resources-seen-by-an-allowed-tool
- invocation-permission-resources-from-the-approval-recheck
- invocation-permission-resources-on-a-denial
