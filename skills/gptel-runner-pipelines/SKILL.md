---
name: gptel-runner-pipelines
description: Design, test, run, troubleshoot, and recover gptel-runner pipelines in Emacs Lisp. Use for agent handoffs, review loops, tool approvals, per-repository commits, deferred reports, budget extensions, and saved local runs.
---

# Runner pipelines

For an existing run, go straight to [operations](references/operations.md).
For batch workers, schedules, or remote control use
[background jobs](../gptel-runner-jobs/SKILL.md). Both use the same workflow.

## Build the smallest useful workflow

Start with the [minimal pipeline](assets/minimal-pipeline.el). Use the
[review loop](assets/intent-preserving-pipeline.el) only when revision is
needed. Keep definitions separate from live starts.

- Check [presets](references/presets.md) in the intended Emacs. Match each
  runner agent to a loaded preset, its inherited tools, model and output
  contract. Replace starter placeholders. Plain gptel works alone. For
  delegated agents or discussions check [supervision](references/runtime-integrations.md#gptel-agent-presets-and-nested-work).
- Use the [public API](references/runner-api.md#definitions-and-constructors).
  Sequence dependencies, parallelize independent work, and use Elisp for
  deterministic steps. Give nodes stable IDs and parallel outputs distinct
  `:save-as` keys. Use a named workflow for persistence.
- State the goal, constraints and acceptance checks in shared `:context`.
  Read `gptel-runner-run-goal` and needed `:inputs` explicitly. Record lasting
  choices with `gptel-runner-record-decision` before dependent calls start.
- Each agent keeps its own chat. `RunnerHandoff` submits an answer and
  `RunnerAskPrevious` requests clarification. Plain prose waits for feedback
  unless the step uses `:completion 'response`. Across [routing boundaries](references/handoffs.md#messages-between-node-chats)
  pass selected results via `gptel-runner-get` or
  [managed artifacts](references/runner-api.md#managed-outputs-in-every-launch-mode).
- Bound calls, requests, duration and repeats. Validate verdicts before branching.
  Use `:pause-after t` for human review and a meaningful [progress key](references/runner-api.md#loops-joins-and-result-freshness)
  for revision loops.
- Put delivery steps that require approval after the review loop in the same
  sequence. For [Git delivery](references/runner-api.md#reviewed-git-delivery),
  let the reviewer draft per-repository messages and verify the exact files
  before committing. Keep success-only side effects out of `:finally`.

## When a run hits a limit

The default [root finalizer](references/runner-api.md#bounded-run-finalization)
defers reporting on an exhausted request, call, duration, or iteration limit.
The run fails immediately. Inspect the failure and use
[dashboard `? b` or the matching extension API](references/operations.md#budget-and-repeat-extension)
to resume with more capacity. Only set `:on-budget-exhausted 'finalize` when
a partial report is wanted at exhaustion. A blocked or stalled review needs
a different recovery decision.

## Run and verify

Relative context files resolve in the receiving node's workspace. Declare
writers with `:workspace-mode 'write` and start with `:allow-writes t`.
Runner serializes equal writer directories within a run. Provision separate
worktrees or sequence overlapping edits.

Keep ordinary confirmations unless the task authorizes a broader setting.
Distinguish [tool approval modes](references/operations.md#tool-approvals).
`:allow-unconfirmed-tools t` can include outside reads. `:auto-approve-tools t`
also covers outside edits and child requests. Tool policies and explicit gates
still apply.

Use [fake-driver tests](scripts/smoke-test.el) to check dispatched prompts,
handoffs, outputs and failure paths without model calls. For
[recovery tests](scripts/operations-smoke-test.el), check which run ID and
results survive. Verify live dependencies separately. Return the definition,
start form, prerequisites and test results. Start live work only when requested.
