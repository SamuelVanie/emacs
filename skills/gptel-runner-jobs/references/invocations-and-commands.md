# Invocation history and remote commands

Use durable invocation records to observe and control a background worker.
Do not restore its checkpoint into the interactive Emacs or pass its plist to
in-process run control functions. For pipeline design or detailed core recovery
semantics, use the companion pipelines skill; this reference covers the job
transport, addresses, receipts, and background lifecycle.

## Inspection APIs

| Call | Contract |
| --- | --- |
| `(gptel-runner-invocation-get id)` | Read the latest manifest from the current job store. |
| `(gptel-runner-invocation-list)` | List newest first, across jobs. Skip unreadable/corrupt manifests with a message. `open`/`closing` invocations without a live owner, and `starting` invocations with a confirmed dead reservation owner, are projected as `interrupted` without rewriting history. |
| `(gptel-runner-invocation-live-p invocation)` | Test exact owner identity. Can mean a live launch reservation, not yet an initialized worker. |
| `(gptel-runner-outputs source)` / `(gptel-runner-get source key default)` | Read all named values as an alist, or one value with a missing default; nil values stay nil. Source is a run or invocation record. |
| `(gptel-runner-node-outcome source node)` | Current `:node`, `:state`, and known terminal `:value`; `node-state`, `node-result`, `node-error` also accept invocation records and node objects/IDs. |
| `(gptel-runner-artifacts source)` | Retained descriptors in publication order; source is a run or invocation record. |
| `(gptel-runner-artifact-file source descriptor)` / `(gptel-runner-read-artifact source descriptor)` | Resolve a readable managed path, or read text; same calls in either mode. |
| `(gptel-runner-invocation-call invocation call)` | Expand a compact call descriptor into its full inspection record. Both arguments are records. |
| `(gptel-runner-invocation-forget invocation &optional delete-checkpoint)` | Hide a stopped invocation from the dashboard. Its inspection history is retained. A non-nil second argument also deletes the checkpoint needed for recovery. |
| `(gptel-runner-invocation-commands invocation)` | Read receipts newest first by submission sequence; accepts a record or ID. |
| `(gptel-runner-job-command-status invocation command-id)` | Read one command receipt; accepts a record or ID. |

Filter `invocation-list` by `:job-id` when inspecting one job. Bind
`gptel-runner-job-directory` before ID-based lookup in a non-default store.
Records returned earlier are snapshots; re-read before acting or reporting.

Useful manifest fields:

| Fields | Meaning |
| --- | --- |
| `:id`, `:job-id`, `:job`, `:workflow`, `:trigger` | Invocation identity, originating definition and embedded launch configuration. |
| `:root`, `:directory` | Store and this invocation's directory. |
| `:epoch`, `:run-id` | Worker ownership generation and session-local run ID. Epoch advances on recovery in a new worker. |
| `:phase`, `:worker-state`, `:worker` | Ownership lifecycle; phases are `starting`, `open`, `closing`, `closed`. |
| `:state`, `:reason`, `:error` | Pipeline or worker outcome. Reason/error are not guaranteed for every failure; inspect calls and events too. |
| `:created-at`, `:started-at`, `:finished-at`, `:heartbeat` | Available timing data. A stale timestamp alone is not proof the owner died. |
| `:calls`, `:interactions` | Compact calls and pending `tool-approval` or `question` interactions. |
| `:outputs`, `:outputs-file`, `:nodes-file`, `:artifacts` | Named value keys, their data file, node outcomes file, and retained artifact descriptors. |

Run states include running/paused and terminal succeeded/failed/blocked/stalled/
cancelled. Job-layer outcomes also include `skipped` with reason `overlap`,
`startup-error`, `worker-error`, `storage-error`, and `launch-uncertain`.
An `interrupted` listing is a derived inspection state; `invocation-get` can
still return the last stored run state. Check phase and liveness together.

`succeeded` with `:phase closed` means the worker completed its durable close.
It does not alone prove the user's artifact requirements were met. A terminal
state while still open/closing is not permission to remove its worker service.

## Outputs, transcripts, and artifacts

```elisp
(let* ((gptel-runner-job-directory job-store)
       (invocation (gptel-runner-invocation-get invocation-id))
       (call (car (last (plist-get invocation :calls)))))
  (list :outputs (gptel-runner-outputs invocation)
        :call (when call (gptel-runner-invocation-call invocation call))
        :artifacts (gptel-runner-artifacts invocation)))
```

Call descriptors include `:id`, `:epoch`, `:node`, `:kind`, `:agent`, `:state`,
`:generation`, `:iteration`, timing, `:attempts`, and `:record`. For a published node chat,
`:chat` and `:chat-format` identify its saved conversation. `:children` lists
captured child records with IDs, kinds, parent IDs and their published chat
fields. Older call records may only provide a text `:transcript`.
The full record adds `:prompt`, `:workspace`, `:result`, and `:error`.
Opaque runtime objects in inspection data can appear as `(:unavailable TYPE)`;
this is not executable state. Older worker epochs remain in call history.

`gptel-runner-invocation-outputs` remains supported for existing clients; prefer
`gptel-runner-outputs` in new code. The four node inspection helpers read exported
outcomes without loading the workflow. Histories created before node exports
report those outcomes unavailable; do not reconstruct them from old calls.

The invocation directory contains `manifest.el`, `checkpoint.el`, `outputs.el`,
`nodes.el`, `calls/`, `chats/`, `child-chats/`, `events.el`, `commands/`,
`receipts/`, and published `artifacts/` as applicable. The append-only event
journal includes `node-handoff`, `node-follow-up`, and `node-reply` messages.
launchd workers also have `stdout.log`, `stderr.log`, and registration files;
generic CLI output follows the caller's redirection. Read history as data,
never `load` it. Prefer public readers or dashboard views. For published
artifacts use `gptel-runner-artifact-file`; it validates registration, readability,
and containment. Do not rebuild its path checks in each pipeline.

Read a published report with
`(gptel-runner-read-artifact invocation (gptel-runner-get invocation 'report))`.
Use the [same publishers and readers](../../gptel-runner-pipelines/references/runner-api.md#managed-outputs-in-every-launch-mode)
in local and background workflows.

## Submit a command and inspect its receipt

```elisp
(let* ((gptel-runner-job-directory job-store)
       (invocation (gptel-runner-invocation-get invocation-id))
       (receipt (gptel-runner-job-command
                 invocation 'resume '(:feedback "Prefer the smaller change."))))
  ;; Recheck later; the returned receipt only acknowledges submission.
  (gptel-runner-job-command-status invocation (plist-get receipt :id)))
```

`(gptel-runner-job-command invocation operation &optional arguments)` accepts
a record or ID and returns a queued receipt. Arguments are a data-only keyword
plist with no duplicate or unsupported keys. Submission validates the schema;
the worker checks ownership, current call identity, and operation state.
At startup the worker processes queued commands in order before dispatch.
Pause holds the first step. Cancel skips the body but honors explicit
`:on-cancel 'finalize` cleanup. Stale controls can be rejected.

| Receipt `:status` | Meaning |
| --- | --- |
| `queued` | Persisted for the worker, not yet applied. |
| `processing` | Worker began processing; effect is not yet acknowledged. |
| `applied` | Operation returned successfully and checkpoint/history were flushed. The workflow or feedback request may still be running. |
| `rejected` | Rejected before operation dispatch, e.g. stale identity. Inspect `:error`. |
| `indeterminate` | Dispatch began but failed, or an earlier worker died while processing. Some effects may have happened. Inspect history/state before any retry. |

Receipts also carry `:id`, `:operation`, `:sequence`, `:invocation`, `:epoch`,
and eventually `:finished-at` and possibly `:error`. Ordering uses submission
sequence. A storage failure after dispatch can leave `processing`; recovery
marks abandoned processing receipts `indeterminate`. Do not assume an error
means no action occurred or resubmit blindly after a timeout.

`gptel-runner-job-poll-interval` controls the worker's command and external-lock
checks (default 0.2 seconds). Controllers should use bounded, spaced receipt
checks that let Emacs process events; timeout is not a failed-command receipt.

## Operation arguments

In the table, **budgets** means optional `:additional-requests`,
`:additional-calls`, and `:additional-duration`. Counts must be positive integers;
duration is a positive number of seconds. **Call address** means required
`:call-id` (nonempty string) and `:call-epoch` (positive integer copied from the
observed call). Node IDs are symbols, strings, or integers, as used by the workflow.

| Operation | Accepted arguments | Effect / prerequisite |
| --- | --- | --- |
| `pause` | None | Pause the whole run; stop active work and preserve completed results. |
| `resume` | Optional `:feedback` string | Resume a paused run; feedback reaches the next unfinished prompt. |
| `cancel` | None | Abort the run. Disabling its schedule is separate. |
| `retry` | Optional `:from-node`, `:feedback` | Retry at the safe checkpoint, or from an executed agent or Elisp node. Select by node ID, not a historical call ID. Does not change the goal. |
| `rerun` | Optional `:reset-budget` t/nil | In-place restart with existing chats and decisions. Counters reset unless nil. For a separate invocation use `gptel-runner-job-rerun`. |
| `continue` | Required `:observation` string, optional `:context` list of nonblank strings, `:reset-budget` and budgets | Replace the goal and append context. Success starts a new cycle. Other terminal outcomes resume at the checkpoint. |
| `extend` | Budgets | Increase live limits or restart after increasing every exhausted budget, including a provider failure on the last call or request. |
| `extend-repeat` | Required `:node`, `:additional-iterations`; optional budgets | Restart a failed run whose named repeat exhausted its iteration limit. Does not change the saved workflow. |
| `decision` | Required nonempty `:text`; optional `:reason` string | Record an accepted decision and rationale for future prompts. |
| `pause-call` | Call address | Suspend one active call for human feedback. |
| `cancel-call` | Call address | Cancel the selected call; enclosing workflow policy determines propagation. |
| `steer` | Call address, `:generation`, nonblank `:text` | Queue instructions for the active agent's next request after pending tools. |
| `answer` | Call address, `:generation`, `:interaction-id`, `:answers` | Supply one nonblank string per question in order for a `:kind question` batch. |
| `cancel-questions` | Call address, `:generation`, `:interaction-id` | Dismiss only that question batch and let the agent continue. |
| `feedback` | Call address and required nonblank `:feedback` string | Send a turn to the worker chat of a paused/waiting-feedback call. An open discussion can hand off or ask the preceding node. At a human review gate the revision waits for acceptance. |
| `accept` | Call address, optional `:result` string | Accept a paused/waiting-feedback call. Wait for feedback to finish. Default to the panel's last complete proposal, excluding partial replies and drafts. |
| `approve` | Call address, `:interaction-id`, optional `:generation` and one grant | Send the observed generation. For remembered access choose `:allow-folder` from `:outside-folders` or `:allow-outside t`, never both. |
| `approve-all` | Call address, required `:interaction-ids` and `:generation`, optional `:allow-outside` | Approve exactly the displayed set of distinct pending IDs for this call. The optional grant applies to eligible conversations in that set. |
| `deny` | Call address, required `:interaction-ids` and `:generation` | Decline exactly these distinct pending requests, returning tool-denial results to their source conversations so the agents can continue. Does not cancel the node. |
| `reject` | Call address, required `:interaction-id`, optional `:generation` | Reject the interaction and cancel the owning call and its descendants. |
| `revoke-outside` | Call address and required `:generation` | Revoke outside-path access granted through this call. |

Optional feedback/result/reason fields accept nil where the operation permits
omission. `:generation` is a nonnegative integer. `:additional-iterations` is a
positive integer. There is no remote arbitrary-eval command or callback argument.

Budget changes, continuation, retry, rerun, resume, feedback, and approval can dispatch
work. Apply the user's existing execution authority and intended budget.
Continuation preserves consumed budgets unless explicitly reset; extending an
unlimited budget leaves it unlimited. Changing a goal does not automatically
invalidate every earlier result on an unsuccessful run.

## Address the observed call or interaction

Calls from different worker epochs can share a call ID. Use the epoch from the
call you inspected, never replace an old call's epoch with the invocation's newest
epoch to make an action pass. For example, after selecting and inspecting a current
waiting call:

```elisp
(gptel-runner-job-command
 invocation 'accept
 (list :call-id (plist-get selected-call :id)
       :call-epoch (plist-get selected-call :epoch)
       :result accepted-text))
```

For a pending tool interaction selected from fresh `:interactions`, inspect its
actual tool request before answering it. Entries include `:source-buffer` and
`:tools`; approvals from subagents/discussions share the outer runner `:call-id`
but have distinct interaction IDs. Several can be pending at once. Select the
specific source/tool request, not merely the first entry for a waiting node:

```elisp
(gptel-runner-job-command
 invocation 'approve
 (list :call-id (plist-get interaction :call-id)
       :call-epoch (plist-get interaction :epoch)
       :interaction-id (plist-get interaction :id)
       :generation (plist-get interaction :generation)))
```

Interaction ID, worker epoch, and call generation identify different things.
A stale approval cannot authorize a subsequent tool request. An accepted child
approval runs in that child's request context; its siblings may still await
approval. Use `deny` with the selected IDs to return denials without cancelling
the node; use `reject` only when cancellation is intended. Denial can trigger a
new model turn, so inspect the refreshed state and remaining budget.
Closed/cancelled children lose their approvals even if the
outer call continues. Re-read `:interactions` after commands or lifecycle changes.
For a handoff-mode node that stopped on ordinary prose, use `feedback` to
continue that discussion or `accept` to submit its current answer. At an
explicit human gate (for example `:pause-after t`), use `feedback` for a
revision and `accept` when ready. Whole-run `resume` schedules unfinished work.

Omit both grants for one-time approval. Remembering a folder covers its
subtree. All-path access covers every local outside path, including writes.
Grants apply to the requesting conversation only, expire on pause, completion,
restart, directory change or revocation, and leave tool policies and reviews active.

## Worker recovery

Workers stay alive while paused or waiting for feedback/approval. Pausing the
whole run stops its active-duration clock; waiting on a call or tool approval
continues consuming the duration limit. Closing a dashboard does not stop work
or answer a gate.

If the owner is gone, only `resume`, `retry`, `rerun`, `continue`, `extend`, `extend-repeat`,
and `cancel` can launch recovery, and a readable checkpoint must exist. These
commands claim the job lock, advance the invocation epoch, rerun the embedded
job's bootstrap, and restore inside a new worker under the same invocation ID.
The core operation's state requirements still apply. Another active invocation
of the job prevents recovery. Recovery uses the configured launcher; a generic
CLI initial run alone does not configure a portable detached recovery launcher.

Checkpoints include node chats, child transcripts, inter-node messages, and the
outstanding question's return path. Older snapshots may omit some of this data;
inspect what was actually saved rather than assuming missing history is recoverable.
Live provider requests, child supervision handles, and pending tool approvals
expire with the worker. After recovery,
the workflow schedules fresh turns using the saved context. Refresh the manifest
for the new epoch before addressing calls or approvals.

Use `resume` for interrupted work restored as paused, `retry` for a retryable
failure, and `extend` or `extend-repeat` for the appropriate exhausted limit.
Choose the source deliberately.

- `(gptel-runner-job-rerun invocation)` or `? R` starts a separate invocation
  from a closed pipeline outcome, reusing the captured job and inputs with
  the latest goal, context and limits. It leaves the old checkpoint intact.
- `(gptel-runner-job-command invocation 'rerun)` restarts in place.
- `(gptel-runner-job-run job-id)` uses the latest saved definition, including
  after correcting a startup failure that left no checkpoint.

For `launch-uncertain` or abandoned startup, refresh the jobs view. Runner
can release the reservation once it confirms the worker service is absent.
Never bypass unresolved ownership by deleting locks or duplicating the job.

## Dashboard access

`M-x gptel-runner-show-dashboard` combines local and external history. Select
a background run or node row for these actions.

| Keys | Action |
| --- | --- |
| `RET` | Open pending interactions first, then a successful final result when available, otherwise the published chat or worker controls. |
| `? v` | Open the node's published chat directly, including when approvals are pending. Use worker commands to change the running invocation. |
| `? m` / `? j` | Inspect handoffs, questions, and replies / open a child transcript. On a run row these span the invocation. On a node row they are scoped to that node. Discussion chats can be reopened as local copies. Delegated worker transcripts are read-only. |
| `? w` | Open worker controls for the selected row. In the panel, `y` approves and `d` denies the request at point or requests in the active region; `a` approves all shown and `D` denies all shown. `A` also grants all local outside paths to eligible requesting conversations. Denial lets the agent continue; **Reject & cancel node** cancels it. |
| `? S` / `? f` / `? a` | Steer a running node, send feedback to a waiting node, or accept its answer. |
| `? P` / `? r` / `? K` | Pause, resume, or cancel the invocation. |
| `? t` / `? R` / `? c` | Retry a checkpoint or node, start a separate invocation, or continue with a new goal and optional context. |
| `? h` / `? o` / `? A` | Inspect command receipts, saved outputs, or a published artifact. |

For automation, use `gptel-runner-job-command` with explicit data and inspect
its receipt.
