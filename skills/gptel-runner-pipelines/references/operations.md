# Running and managing pipelines

Contents: [load/preflight](#load-and-preflight), [start](#start-and-retain-the-run),
[inspect](#inspect-and-determine-success), [approvals](#tool-approvals),
[choose an operation](#choose-the-operation),
[gates](#human-gates-and-pausing), [recovery](#retry-and-changed-goals),
[budgets](#budget-and-repeat-extension), [persistence](#save-and-restore),
[cleanup](#cancellation-and-cleanup).

## Load and preflight

1. Use the intended Emacs session. `(locate-library "gptel-runner")` identifies
   the discoverable library; `(symbol-file 'gptel-runner-start 'defun)` identifies
   the loaded definition. Changing `load-path` does not replace loaded Lisp.
2. Inspect the pipeline file before loading it: registration-only definitions are
   safe to load within setup scope, but top-level start forms launch work. Load
   gptel and needed tool packages, selected preset definitions, then the runner,
   helper functions, agent registrations, and the named workflow. Use the user's
   established package setup; do not reload the whole init file. For example,
   evaluate `(require 'gptel-runner)` and `(load pipeline-file nil t)` after setting
   `pipeline-file` to the inspected definition file. `require` does not discover
   or load personal presets. See [presets.md](presets.md) for runtime discovery.
3. Confirm the selected workflow, node → agent → preset mapping, output parsers,
   tool registrations, model/backend, completion mode, and confirmation behavior.
   Handoff nodes need a tool-capable model. The dashboard lists registered
   workflows, including those with no runs. The bundled starter's
   `grp-*` preset values must be replaced with compatible loaded presets before
   provider execution; do not mistake successful registration for preset validation.
4. Verify the current goal, canonical brief, acceptance checks, decision authority,
   existing artifacts, and workspaces. All step overrides must exist. Relative
   context files resolve in each receiving step's workspace and are checked even
   on later/unselected branches. Use inline text or absolute descriptors for a
   shared cross-repository brief. Check writer overlap and external effects; the
   runner's writer lock is limited to equal canonical directories within one run.
5. Confirm finite call/request/active-duration limits, concurrency, repeat bounds,
   intended gates, and the existing authorization for writes and tool execution.
   `:allow-writes t` must be supplied explicitly to start writable workflows.
   Check both [tool approval settings](#tool-approvals), the
   [worker's loaded packages](runtime-integrations.md#gptel-agent-presets-and-nested-work)
   and any independent tool policies. Keep user-requested gates in place.
6. For durable work use a named workflow, stable explicit IDs, readable Lisp
   blackboard/context data, and named context functions. Keep its definition file
   and dependencies available for restoration. Inspect existing retained runs or
   snapshots before starting another copy of work already in progress.

There is no public dry-run/validate-only command. `gptel-runner-start`
validates definitions and dispatches immediately. Use an isolated batch Emacs and
fake driver for routing checks, not a live start to test preflight. A fake driver
does not validate actual presets, credentials, tool capabilities, or artifacts.

## Start and retain the run

`gptel-runner-start` takes a workflow symbol, workflow object, or anonymous root
node plus keywords `:goal`, `:workspace`, `:inputs`, `:driver`, `:max-calls`, `:max-requests`,
`:max-duration` (seconds), `:max-concurrency`, `:context`, `:decision-memory`,
`:persist`, `:completion` (default `'handoff`), `:allow-writes`,
`:allow-unconfirmed-tools`, `:auto-approve-tools`, and `:callback`.
Unknown keywords may be silently ignored; use the supported options above.
Anonymous roots cannot be durably paused or saved. Omitted budget limits inherit
workflow defaults; otherwise nil means unlimited. Omitted workspace inherits the
workflow's `:workspace` default, then the calling buffer's `default-directory`.
Explicit nil uses `default-directory`. Check the selected directory exists.
`:inputs` initializes blackboard values before dispatch; see the
[input/default precedence contract](runner-api.md#starting-inputs-and-workspace-defaults).

For an adapted [starter](../assets/intent-preserving-pipeline.el), first set
`my-project-root` to the existing project directory and `my-brief` to the agreed
brief string or supported context sources. Select `my-driver` explicitly:
`(gptel-runner-gptel-driver-create)` for authorized live work, or a scripted
`(gptel-runner-fake-driver-create)` for a network-free check. This avoids accidentally
using a fake default in a live run. The following numbers are examples to size
against the actual task, not permission to increase an existing allowance.

```elisp
(defun my/pipeline-finished (run)
  (message "Pipeline %s: %s; inspect results and artifacts"
           (gptel-runner-run-id run) (gptel-runner-run-state run)))

(setq my-run
      (gptel-runner-start
       'grp-intent-preserving
       :goal "Add resumable import; preserve the current CLI"
       :workspace my-project-root :context my-brief :driver my-driver
       :max-calls 14 :max-requests 60 :max-duration 1800 :max-concurrency 1
       :allow-writes t
       :decision-memory t :persist t :callback #'my/pipeline-finished))
(setq my-run-id (gptel-runner-run-id my-run))
```

Evaluate Lisp with the available Emacs evaluation tool, `M-:`, or a deliberately
invoked start file. `gptel-runner-start` is not an `M-x` command. Do not append a
live start to a file meant only to register definitions. Supply initial narrative
context with `:context` and structured values with `:inputs` at start: putting
them on the blackboard afterward can miss the first dispatched call.
Ordinary prompts still need to include the initial goal explicitly; the starter's
shared context does this.

Live execution is asynchronous; return of `start` does not mean completion. A fake
driver or immediate failure may finish before `start` returns, so callbacks must
use their `run` argument, not assume `my-run` has already been assigned. Keep the
event loop responsive; a busy wait blocks callbacks/timers. The completion callback
runs once for its terminal transition. Pause is not terminal. After a previously
reported terminal outcome, pass a fresh `:callback` to retry/rerun/continue/extension
if another terminal notification is required; the previously invoked callback
is not automatically invoked again. Resume takes its callback positionally.

Run IDs are session-local. `(gptel-runner-find-run my-run-id)` retrieves a retained
run, and `(gptel-runner-list-runs)` lists newest first. After restart, load its
snapshot before relying on its ID. Prefer run objects: resume, pause, abort, save,
and inspection accessors do not generally resolve ID strings. Retry, rerun, continue,
both extension APIs, record-decision, and forget-run do accept object or ID.

## Inspect and determine success

In `M-x gptel-runner-show-dashboard`, `RET` prioritizes pending approvals and
available final results, then opens the node chat or journal. Use `? v` for
the chat, `? m` for messages, `? j` for child transcripts and `? e` for events.
Send from the base node chat. Ordinary indirect clones are read-only.

Background chats are local copies. Use the [jobs skill](../../gptel-runner-jobs/SKILL.md)
for worker commands and invocation IDs.

For a compact status read (the `grp-*` keys/ID belong to the starter):

```elisp
(let ((budget (gptel-runner-run-budget my-run)))
  (list :id (gptel-runner-run-id my-run)
        :state (gptel-runner-run-state my-run)
        :goal (gptel-runner-run-goal my-run)
        :workspace (gptel-runner-run-workspace my-run)
        :calls (list (gptel-runner-budget-calls budget)
                     (gptel-runner-budget-max-calls budget))
        :requests (list (gptel-runner-budget-requests budget)
                        (gptel-runner-budget-max-requests budget))
        :rounds (gptel-runner-iteration my-run 'grp-cycle)
        :failure (gptel-runner-run-terminal-data my-run)
        :snapshot-status (gptel-runner-store-save-status my-run)))
```

Inspect only the evidence needed for the next decision:

| Evidence | Read API |
| --- | --- |
| Current plan, result, loop history | `gptel-runner-get` with `grp-plan`, `grp-implementation`, `grp-review`, `grp-history` (or the workflow's actual keys) |
| All named values | `(gptel-runner-outputs my-run)`; prefer selected keys for downstream prompts |
| Retained reports | `(gptel-runner-artifacts my-run)`; resolve/read with `gptel-runner-artifact-file` / `gptel-runner-read-artifact` |
| Decision log and previous goals/results | `(gptel-runner-decisions my-run)`, `(gptel-runner-continuations my-run)` |
| Current node state and accepted outcome, including after recovery | `(gptel-runner-node-outcome my-run 'grp-review)`; see [node APIs](runner-api.md#node-traversal-and-outcomes) |
| Historical/current calls | `(gptel-runner-run-calls my-run)`; select by `gptel-runner-call-id` and `gptel-runner-node-id` of `gptel-runner-call-node` |
| Selected call details | `gptel-runner-call-state`, `-workspace`, `-prompt`, `-result`, `-error`, `-request-attempt`, `-iteration`, `-buffer` accessors |
| Failure chronology | `(gptel-runner-run-events my-run)`; select recent relevant events using `gptel-runner-event-type`, `-node-id`, `-call-id`, `-data` |
| Main outcome versus reporting | `(gptel-runner-finalization-outcome my-run)` gives `:phase`, `:body` and, on completion, `:result` |

The named-value, node outcome/state/result/error, and artifact readers also
accept a refreshed background invocation record. They do not restore executable
state. Local lifecycle controls below still require the owning run; use job
commands for remote mutations. Do not scan calls or raw state tables to recreate
the current node's outcome.

Calls/events are in chronological order. After loading a snapshot, the event
journal includes retained node messages and new events, not a complete replay.
Use saved node outcomes, chat calls and collected history to check earlier
work. Historical failed calls can remain after
successful recovery. Consult the current node/run state, latest relevant call,
round history, and input versions together. A displayed call may be `succeeded`
while the run is `blocked` because its valid review triggered `:stop-when`.
`waiting-confirmation` needs tool approval; use `? y` to review the pending
requests and approve only the displayed requests intended for execution. For
programmatic selection or denial, use the public
[interaction APIs](runtime-integrations.md#gptel-agent-presets-and-nested-work).
Denying selected tools lets the agent continue with a rejection result;
cancelling the call terminates its work. `waiting-tool` means tool execution
(possibly waiting for user input). In `waiting-feedback`, check whether an
agent ended its turn in prose or a proposed result is awaiting approval. The
node chat retains the conversation for subsequent turns, including tools and
feedback. The accepted node outcome and recorded decisions change through
runner operations.

Prefer a callback or a filtered `gptel-runner-event-hook` (each function receives
one event) for ongoing monitoring. If polling is needed, use a bounded observation
window and spaced compact reads, for example every 5–15 seconds. Stop and surface
the reason at terminal state, human gate, tool approval, or an unresolved blocker;
do not turn unchanged status into retries or extend monitoring indefinitely.

Report success only when the run is `succeeded` **and** current output/evidence
satisfies the brief. Check required branch outcomes (a `collect` join tolerates
failures), current-round validated reviews, actual files in the effective writer
workspace, and recorded verification. An old passing value, nonempty report,
successful provider response, or stopped stream is insufficient. Say what remains
unverified; fake-driver success establishes control flow only.

## Tool approvals

The local dashboard includes pending requests from child conversations.
Use `? y` on a node to inspect the requesting chat, arguments and scope.
Approve only the selected requests, or use `a` inside the review for all
requests currently displayed on that node. With compatible Agent versions,
remembering a folder grants that conversation revocable outside access.

| Setting | Effect |
| --- | --- |
| Both flags nil (default) | Keep usual tool confirmations and file reviews |
| `:allow-unconfirmed-tools t` | Skip ordinary confirmations and allow supervised outside reads with compatible Agent versions. Outside writes still need approval or an applicable grant. |
| `:auto-approve-tools t` | Approve pending and future requests across the run, including commands, outside edits, delegated agents and discussions. New edits can skip file review. Existing review queues remain. |

Use the broader modes only with matching authorization. Neither mode bypasses
argument policies, answers questions, releases a human gate, or supplies
`:allow-writes t`. An explicit nil at launch overrides the corresponding
workflow option. During execution, `? u` toggles automatic approval, as does
`u` inside the tool review. From Lisp inspect
`(gptel-runner-auto-approve-tools-p my-run)` and use
`(gptel-runner-set-auto-approve-tools my-run t)` or pass nil to disable it.
Enabling can immediately dispatch tools. Disabling affects future requests.
Automatic approval survives a pause and checkpoint but expires at a terminal
outcome, including a budget failure. Check the setting again after extension.

## Choose the operation

Use the current state and the cause of interruption. In the dashboard shortcuts
below, the key follows `?`; it is not a permanent direct binding. Except for
recording decisions, interactive wrappers use the selected dashboard row.

| Need / eligible state | Lisp API | Dashboard / effect |
| --- | --- | --- |
| Planned acceptance before advancing | Step `:pause-after t` | The submitted handoff waits for human approval before parsing and saving |
| Redirect a running gptel node | `(gptel-runner-steer call text)` | `S` queues instructions for the next request after pending tools and approvals. Pause or cancellation drops undelivered steering. |
| Stop a call for review | `(gptel-runner-pause-call call &optional reason)` | `p`, `gptel-runner-dashboard-pause-call`; retain live continuation |
| Send feedback to a waiting gptel call | `(gptel-runner-gptel-feedback call text)` | `f` sends a turn. An open discussion can hand off. A human approval gate waits for acceptance. |
| Accept human-reviewed call output | `(gptel-runner-complete-call-from-buffer &optional result call)` | `a`, `gptel-runner-dashboard-complete-call`; parser/validator still apply |
| Stop all work for a longer wait | `(gptel-runner-pause-run run &optional reason)` | `P`, `gptel-runner-dashboard-pause-run`; named workflow, stop duration clock, queue snapshot |
| Restart a paused run | `(gptel-runner-resume-run run &optional feedback callback)` | `r`, `gptel-runner-dashboard-resume-run`; completed nodes kept, unfinished work restarts |
| Retry same goal after failed/blocked/stalled/cancelled outcome | `(gptel-runner-retry run &key from-node feedback callback)` | `t`, `gptel-runner-dashboard-retry-run`; safe checkpoint |
| Rerun an executed agent or Elisp node in an unsuccessful run | Same retry API with `:from-node 'node-id` | `T`, `gptel-runner-dashboard-retry-node` on a call row; invalidate node and dependent sequence work |
| Start over after a terminal outcome | `(gptel-runner-rerun run &key in-place reset-budget callback)` | `R` creates an independent run. Retain the returned run. |
| Revise the goal after a terminal outcome | `(gptel-runner-continue run observation &key context reset-budget additional-requests additional-calls additional-duration callback)` | `c` starts a new cycle after success or resumes the checkpoint otherwise. |
| Add run capacity while running/paused, or recover run-budget failure | `(gptel-runner-extend run &key additional-requests additional-calls additional-duration callback)` | `b`, `gptel-runner-dashboard-extend-run`; cumulative use retained |
| Recover an exhausted repeat in a failed run | `(gptel-runner-extend-repeat run node-id additional-iterations &key additional-requests additional-calls additional-duration callback)` | `b` prompts for additional iterations and optional run capacity |
| Cancel one call / whole run | `(gptel-runner-abort-call call &optional reason)` / `(gptel-runner-abort-run run &optional reason)` | `k` / `K`, `gptel-runner-dashboard-abort-call` / `-abort-run` |
| Save without pausing / load without dispatch | `(gptel-runner-save-run run &optional file)` / `(gptel-runner-load-run file &optional callback driver)` | `s` / `l`, `gptel-runner-dashboard-save-run` / `-load-snapshot` |
| Remove retained terminal/paused run | `(gptel-runner-forget-run run &optional delete-snapshot)` | `x`, `gptel-runner-dashboard-forget-run`; check completed save first |

These are argument signatures, not forms to paste with literal `&key`/`&optional`.
Core control APIs other than pause-call/pause-run are generally Lisp functions;
use the named dashboard commands for `M-x` interaction.

## Human gates and pausing

A handoff-mode agent that ends its turn with prose parks in `waiting-feedback`.
Use ordinary gptel send in the node chat, `? f` on its dashboard row, or
`(gptel-runner-gptel-feedback call text)` to add a turn. This open discussion
reenters the regular dispatch queue, uses request budget, and can ask a previous
agent or hand off. Use `? a` to accept an answer directly.

For a planned human review put `:pause-after t` on the step. Even a tool-submitted
handoff waits before parsing, validation, saving, and downstream dispatch.
For a correction during active work use `M-x gptel-runner-pause-call` from the
chat or `? p` from its row. The runner stops the provider and leaves the call
available for review. Send a revision request with `? f` or from Lisp:

```elisp
(gptel-runner-gptel-feedback selected-call
                            "Check cancellation as well as successful completion.")
;; After inspecting the revised answer, release the review gate.
(gptel-runner-complete-call-from-buffer nil selected-call)
```

At a human review gate, feedback requires a free workspace/concurrency slot.
It reuses the logical call but charges each provider send to the request budget,
then waits again for acceptance. Inspect the revised answer or any `feedback-failed` event.
Acceptance is disabled while a feedback request is active. From the chat use
`M-x gptel-runner-complete-call-from-buffer` to submit the active region or
the latest response. With a proposed handoff and no newer response, acceptance
uses the submitted handoff. From the dashboard `? a` accepts the latest answer.
From Lisp, pass explicit text as the first argument. Parser and validator still
apply. Use `? d` to record an approved enduring decision.

A call pause or review gate leaves other branches free to run and the duration
clock ticking. Pause an entire named run with `? P` to stop its clock and queue
a checkpoint. After opening a saved run, a waiting node can receive feedback
or acceptance in its recovered chat. Accept saved parallel gates individually.
Choosing `? r` on the run restarts unfinished work from its safe checkpoint in
the existing node conversations. A prior provider request cannot be resumed.
See [save and restore](#save-and-restore) for older snapshot formats.

## Retry and changed goals

For an interrupted stream, wait for the automatic retries shown on the
dashboard. Runner checks completion even on HTTP 200, keeps completed tool
results and discards incomplete proposals. A retry of that request need not
repeat finished tools. Starting a new call at the checkpoint can repeat
side effects. Inspect the chat and workspace first. After retries run out,
use `? t` for the failed checkpoint or `? b` if capacity is exhausted.
Shorten the output or adjust the provider limit for a token cutoff. Inspect
refusals and filtering before trying again.

First fix the cause and check whether artifacts/inputs are still valid. For a
blocked review whose implementation remains valid, this example retries only the
starter's reviewer and its dependent work:

```elisp
(gptel-runner-retry
 my-run :from-node 'grp-review
 :feedback "The missing test dependency is now available; rerun the checks."
 :callback #'my/pipeline-finished)
```

Plain retry keeps the goal, completed work and cumulative usage. Successful
parallel joins retain even their failed child outcomes. Retry or resume
finishes an interrupted repeat body before rechecking `:until`. A completed
body that blocked or stalled restarts as a whole on plain retry.

`:from-node` selects an executed agent or Elisp step ID in the workflow body.
It invalidates that step and later sequence work, restoring displaced values
for shared output keys when available. Older snapshots can lack those values.
Independent successful siblings and enclosing repeat history survive.
Selecting a historical call retries the current iteration.

Retry `:feedback` reaches the selected agent's next prepared prompt, or the next
agent prompt when no node was specified or an Elisp step was selected.
Resume feedback likewise reaches only
the first unfinished prompt. Neither becomes a durable shared instruction by itself.
Record an authorized lasting correction **before** releasing work:

```elisp
(gptel-runner-record-decision
 my-run "D2 supersedes D1: preserve the existing import option names."
 "User correction: compatibility with existing scripts remains required.")
```

Use task-specific text, authority, and rationale; the above is a format example.
Update affected brief/plan artifacts too. File/function context is re-resolved for
new calls; putting text under an arbitrary blackboard key only helps if a context
or prompt function reads it. No new decision changes already prepared/running calls.
If conflicting work is still active, stop or finish it deliberately before dispatching
dependent work. Keep workspace/revision identity attached to all retained evidence.

`(setq new-run (gptel-runner-rerun my-run))` or `? R` starts a separate run
with the same workflow, goal, launch inputs, context, workspace, driver and
limits. It gets fresh chats, decisions, outputs, counters and snapshot identity.
Use `:in-place t` to keep chats and decisions and archive outputs in the
original run. Only that mode accepts `:reset-budget nil` to retain usage.

For a terminal run, a new observation can become the goal:

```elisp
(gptel-runner-continue
 my-run "Preserve resumable import and the CLI; name invalid options in errors."
 :callback #'my/pipeline-finished)
```

After success, continue archives workflow-owned outputs, clears those outputs,
resets all nodes and repeat counters/progress, and starts the whole workflow again.
The old repeat history is in the continuation archive; a new cycle builds new history.
Run-specific repeat limits remain. After failure/block/stall/cancellation, continue
archives outputs but resumes at the safe checkpoint, retaining completed predecessors
and their results. It does **not** automatically redo a stale plan. A changed goal
that invalidates that plan needs a fresh run with the corrected brief or an explicit
replan path before implementation; do not call continue and hope to repair context
after it has already dispatched. Re-registering a workflow does not retrofit its
definition into an existing run.

Optional `:context` appends run-wide sources in the same format as at start.
The observation replaces `gptel-runner-run-goal`. Previous goal and observation
are also injected into subsequent ordinary prompts. Keep unchanged requirements
in the canonical brief. Calls, events, decisions, manually stored context, and
`gptel-runner-continuations` remain. Budgets stay cumulative unless explicitly
reset or increased. `:reset-budget t` resets consumed calls/requests/duration while
retaining limits; it is a new allowance, not free recovery. Continue does not
increase an exhausted repeat limit. Do not use a new run or reset to hide exhaustion.

## Budget and repeat extension

Inspect `(gptel-runner-run-terminal-data my-run)` and the current node
outcomes before choosing an operation. The dashboard's iteration column is
the call's round number. `gptel-runner-iteration` counts completed rounds.

| Evidence | What to do |
| --- | --- |
| `:type budget` with `:kind requests`, `calls` or `duration` | Use `? b` or `gptel-runner-extend` for every exhausted run limit. A failed provider attempt using the last capacity also needs an extension. |
| `:type iteration-budget` with `:node-id` and `:max` | Use `? b` or `gptel-runner-extend-repeat` on the failed repeat. Supply run-level additions in the same operation if needed. |
| `blocked` or `stalled` | Resolve the blocker or lack of progress and choose a suitable retry point. Adding iterations alone does not address these outcomes. |

On exhaustion an ordinary sequence skips later nodes. The root
[finalizer](runner-api.md#bounded-run-finalization) defaults to
`:on-budget-exhausted 'defer`. The run fails immediately and
`:result (:state skipped :value budget-exhausted)` records why reporting
did not start. Extend the existing run to preserve accepted work. If the
wrapper explicitly uses `'finalize`, the run can show `running` while a
partial report is produced with its own fixed budget. Check `:body` to see
the original outcome. Wait for finalization to finish before extending.

For example, if review needs another send after reaching 240 requests
during round 6 of 8, add requests. Runner retries the review step within
round 6. If all 8 rounds
finish without a pass, add iterations instead. A pass in round 8 succeeds.
Older snapshots may lack the repeat ID. If multiple repeats match, verify
the failed path and use the explicit Lisp API.

Use positive additions; calls/requests/iterations require integers, duration is
seconds. Nil limits stay unlimited. For authorized additional capacity:

```elisp
(gptel-runner-extend my-run
 :additional-calls 4 :additional-requests 8 :additional-duration 300)
```

While running/paused, this updates limits in place without resetting work or
resuming a paused run. A duration extension replaces the active deadline timer
while retaining consumed time. After a budget failure or a provider error that
consumed the last call or request, increase **every** exhausted finite budget
to restart at the checkpoint. Fix the underlying cause first.

For a failed repeat that reached its effective `:max`:

```elisp
(gptel-runner-extend-repeat my-run 'grp-cycle 1
 :additional-calls 2 :additional-requests 8
 :callback #'my/pipeline-finished)
```

This adds iterations to this run only, resets the repeat body, preserves existing
history and completed iteration numbering, and leaves prior usage charged. Add
enough run-level headroom if needed. A stalled/blocked repeat with capacity left
needs cause-aware retry, not iteration extension. Existing blackboard results may
remain until replaced, so conditional producers still need freshness checks.

Retrying a local `elisp-error` or `elisp-timeout` does not require unused provider
calls or requests. Any following agent still needs its normal budget; duration
and repeat limits still apply.

For agent work, retry normally rejects exhausted limits. After work launched
by an extension fails, retry can **reapply the stored extension**
to newly exhausted run/repeat limits. Inspect `gptel-runner-run-extension-context`
and the `run-retried` event's `:reapplied-extension` / `:reapplied-repeat-extension`.
Such a retry can grant more capacity; do not silently repeat it beyond the authorized
allowance. State the cause, remaining work, and proposed increment when more authority
is needed. Budget limits are not token/cost caps.

## Save and restore

Use `M-x gptel-runner-save-session` for an explicit runner session save and
`M-x gptel-runner-open-session` to select a saved session in the dashboard
without a provider request. Opening a file already attached to a local run
selects that run. Use `:persist t` for ongoing checkpoints. `(gptel-runner-save-run run)` and
whole-run pause also enable persistence on a named run. A manual save does not
pause work. Default snapshots live under `gptel-runner-snapshot-directory`, normally
`~/.emacs.d/gptel-runner/snapshots/`; `(gptel-runner-list-snapshots)` returns paths
newest first. Use the actual `gptel-runner-run-snapshot-file`, not a guessed filename.

```elisp
(setq my-snapshot (gptel-runner-save-run my-run))
(gptel-runner-store-save-status my-run)
```

Save returns a path **before** serialization and disk I/O complete. Automatic
checkpoints are coalesced after a quiet delay (five seconds by default); manual
save/pause/terminal checkpoints bypass the delay, but still write asynchronously.
Status is `pending`, `writing`, `clean`, or `error`. Observe `snapshot-saved` or
`snapshot-error` events and use bounded status checks while yielding to Emacs's
event loop. After this requested save, require `clean` plus the expected readable
file before claiming durability. `clean` alone on a run never saved means only
that nothing is pending. A file's existence alone may reflect an older snapshot.
Pause first for a settled checkpoint before shutdown or removal. Normal
interactive shutdown flushes pending writes, retries failed saves, and cancels
exit if a save still fails. Forced `kill-emacs` and batch exits only attempt a
best-effort flush; those exits and crashes can lose queued progress.

After restart, load the same presets/tools, helpers, agents, workflow definition,
and driver before loading the snapshot as data. Reload all per-step workspace
overrides; they come from the workflow definition, not embedded workflow code.
Opening a snapshot validates the workflow structure and permissions but does
not require the original workspace or context files: saved history remains
inspectable after those files are removed. Before executing more work, check
the repositories and inputs needed by the nodes that will run. Resume/retry/rerun
check each executing node's workspace and context; completed nodes do not need
their original files. Restore does not freeze external artifacts or verify that
a changed definition has equivalent meaning.

```elisp
(setq my-run (gptel-runner-load-run
              my-snapshot #'my/pipeline-finished my-driver))
(setq my-run-id (gptel-runner-run-id my-run))
;; Inspect state, decisions, inputs, workspace and budgets before dispatch.
;; Only if the loaded state is paused and the retained plan remains valid:
(gptel-runner-resume-run my-run "Recheck the current artifacts before continuing.")
```

Loading never starts work. A nonterminal saved state loads as `paused`. A
terminal state stays terminal. Choose rerun, retry, continue, or extension
according to the outcome and which work should execute again.
Loading an ID already retained in the session is rejected; use the existing run
instead of creating a duplicate. `gptel-runner-resume-snapshot` has signature
`(file &optional feedback callback driver)` and combines load/resume immediately;
prefer separate calls when inspection is needed, and do not use it for terminal saves.

Snapshots save workflow checkpoints, budgets, accepted outcomes, blackboard
data, and the managed output registry together with each node's chat and drafts,
child discussions, delegated agent transcripts, and inter-node messages. The
outstanding question's return path is saved so an upstream reply can reach its
requester after recovery. Artifacts are separate files in the retained output
directory. Supply a new callback/driver where needed. Old provider requests,
tool approvals, timers, and live child workers end with their Emacs process.

The runner exclusively owns these chats even with global
`gptel-agent-session-mode` enabled and even before a run is saved. Use runner
sessions for recovery. Runner can reopen plain gptel chats without Agent.
Saved Agent tools resolve on demand when installed. Check missing-tool
warnings before resuming. Enabled delegation requires compatible supervision. Older snapshots retain only the data they originally recorded;
inspect the restored completion mode and available transcripts before recovery.
Keep saved outcomes and context readable as Lisp data. A mode-`0600` snapshot
may contain prompts, tool outputs, and drafts. A background invocation's
published inspection history is separate from its recoverable runner session.

## Cancellation and cleanup

`gptel-runner-abort-call` terminally cancels one call and propagates through its
parent policy; an optional branch's cancellation need not cancel the whole run.
`gptel-runner-abort-run` normally ends the run as `cancelled`; explicit
[run finalizers](runner-api.md#bounded-run-finalization) control finalization
after cancellation and retain the body's outcome.
Neither reverses completed file writes, external requests, or already launched
tool effects. Inspect those effects before retrying; cancellation is not rollback.

Before forgetting a run, retain needed artifact evidence and ensure the desired
snapshot save has completed. **Forget cancels pending snapshot writes** as well
as killing retained worker/event buffers and removing the session registry entry.
Terminal or paused runs can be forgotten; active runs are protected. Snapshots
are kept by default; the optional non-nil delete argument removes them too.
Deleting snapshots or evidence needs the corresponding user intent.

```elisp
(gptel-runner-forget-run my-run) ; After evidence retention and a completed save.
```

`gptel-runner-forget-workflow (name &optional delete-snapshots)` removes its
registration and retained runs; it rejects groups with active runs.
`gptel-runner-unregister-workflow (name)` removes only the registration, leaving
retained runs. Dashboard `? X` invokes `gptel-runner-dashboard-forget-workflow`;
`? C` invokes `gptel-runner-dashboard-clear-finished` for all terminal runs (not
paused ones). A prefix argument to these cleanup commands or `? x` also deletes
snapshots. Cleanup does not remove managed output directories, workspace artifacts,
or the definition file. Retained files require separate intentional cleanup.
