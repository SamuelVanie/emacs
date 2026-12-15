# Pipeline runtime integrations

## Drivers and deterministic execution checks

Agent workflows load the gptel driver when no driver is configured.
Elisp-only workflows need none. For offline control-flow checks use
`gptel-runner-fake-driver-create`. A fake
driver does not resolve presets or run tools. Queue outcomes before starting:

```elisp
(setq my-driver (gptel-runner-fake-driver-create))
(gptel-runner-fake-queue my-driver 'my-worker
                         '(:value "Initial report" :manual t)
                         '(:value "Revised report"))
;; Start your workflow with :driver my-driver, then inspect its pending call.
;; (gptel-runner-fake-release my-driver selected-call)
```

`gptel-runner-fake-queue (driver agent &rest outcomes)` queues by registered
runner agent name, not node ID or preset. Each outcome is a plist: `:status`
(default `success`), `:value`, `:metadata`, optional `:manual t` or `:delay`
seconds, `:observations` alist, and `:duplicate` for callback checks. An outcome
can also be a function of the call returning a plist. `gptel-runner-fake-release
(driver call-or-id &optional outcome)` completes a manual outcome, optionally
replacing it. Missing queued outcomes are errors, not implicit success.
Inspect `gptel-runner-fake-driver-starts` for actual calls/prompts and
`gptel-runner-fake-driver-max-active` for observed concurrency. Yield to Emacs's
event loop when using delayed responses or snapshot writes.

Only implement a custom driver when the supplied drivers do not fit:

| Generic | Contract |
| --- | --- |
| `gptel-runner-driver-start (driver call complete observe)` | Start asynchronous work; call `complete` at most once with status, value, optional metadata; call `observe` with event type/data. |
| `gptel-runner-driver-cancel (driver call)` | Stop provider work and arrange cleanup. |
| `gptel-runner-driver-pause (driver call)` | Optional; defaults to driver cancellation of external work while the core keeps the call nonterminal. |
| `gptel-runner-driver-await-feedback (driver call)` | Optional; prepare a completed provider transcript for human feedback; default is no-op. |
| `gptel-runner-driver-counts-requests-p (driver)` | Optional; return non-nil to account for each provider send in the driver instead of the core charging once per driver-start. |

A driver opting into request accounting must check and charge the request budget
before every provider send, including tool continuations and retries, report
`request-started`, and finish the call on exhaustion. Preparing a prompt alone
does not consume a request. Follow the standard adapter's implementation and
request-budget tests when building such a driver; do not merely opt out of the
core's dispatch charge.

For a conversational node, return `success` with the submitted handoff string,
`follow-up` with a question for the preceding agent, or `discussion` with
assistant prose that leaves the call waiting for feedback. In response mode
`success` carries the final response. The fake driver accepts these same
statuses in its queued outcomes, so exercise the return path by queueing a
`follow-up` for the requester, a reply for its predecessor, then a final result
for the requester. To exercise errors use `cancelled`, `blocked`, `transient`, or
a failure status. Transient metadata can contain `:http-status`, `:retry-after`,
`:retryable`, and `:permanent`. Core owns budget limits, state transitions,
parsing, validation, and retry decisions; an opting-in driver owns per-send
request accounting. Keep private gptel API adaptation in
`gptel-runner-gptel.el`, not in generated pipelines. Consult that adapter and its
mocked-transport tests before integrating provider-specific behavior.

`gptel-runner-gptel-restore-worker-buffer (call transcript)` reconstructs a
legacy plain-text transcript as a node chat. For normal workflows,
`(gptel-runner-node-buffer run node)` opens the retained conversation,
including one restored from a current session. See [feedback and explicit
acceptance](operations.md#human-gates-and-pausing).

## gptel-agent presets and nested work

Plain gptel works independently. For delegated agents and discussions
the standard driver needs these supervision APIs in the process doing the work.

| Public gptel-agent API | Responsibility |
| --- | --- |
| `gptel-agent-supervise` | Create an opaque buffer-owned handle, with state and tool-approval callbacks. |
| `gptel-agent-supervision-request-live-p` | Check that a retained request still belongs to a live supervisor. |
| `gptel-agent-supervision-retry` | Rearm the failed root request's gate before the host resumes that FSM. |
| `gptel-agent-supervision-stop` | Release supervision and cancel descendants; the host owns root transport cancellation. |

With `:allow-unconfirmed-tools t`, the runner uses the optional
`gptel-agent-supervision-allow-outside-reads` API. During the run, `Read`,
`Glob`, `Grep`, and `PathInfo` can inspect local paths outside the working
directory of a node, delegated worker, or discussion without an outside-path
prompt, subject to the preset's tool policy. Outside writes, edits, and other
file mutations still require approval unless outside access was explicitly
granted to the requesting conversation; see [tool interactions](#tool-interactions-and-headless-workers).

For a loaded integration, this read-only query checks actual API availability
and the source of the loaded implementation, without sending model requests:

```elisp
(list :agent-loaded (featurep 'gptel-agent-tools)
      :agent-runtime (symbol-file 'gptel-agent-supervise 'defun)
      :runner-runtime (symbol-file 'gptel-runner-gptel-driver-create 'defun)
      :supervised-outside-reads (fboundp 'gptel-agent-supervision-allow-outside-reads)
      :agent-api
      (mapcar (lambda (name) (cons name (fboundp name)))
              '(gptel-agent-supervise gptel-agent-supervision-request-live-p
                gptel-agent-supervision-retry gptel-agent-supervision-stop)))
```

An unloaded package is not proof of an incompatible version. Load the selected
setup normally, then check it. Resolve missing APIs or mismatched library paths;
do not recreate the former private-agent advice or periodic supervision timer.
A fresh process clears advice left by the old workaround; reloading new function
definitions alone does not remove that old advice.

Use companion versions that support externally managed sessions when
gptel-agent session support is loaded. The runner marks the node chat with
`gptel-agent-session-managed-externally` before gptel initializes it. Child
discussions and delegated worker transcripts also belong to the run. Leave the
user's global `gptel-agent-session-mode` setting intact. Use the runner save/open
commands for pipeline work. See [save and restore](operations.md#save-and-restore).

The runner manages handles automatically for calls and feedback requests. It
owns root scheduling and retries; gptel-agent owns descendant lifecycle and
event-driven settlement. Ordinary workflows should not call these four APIs
themselves. Only a custom host/driver needs their docstring-level contracts.

Completion and information flow:

- `Agent` workers, including `background: true` workers, finish and deliver their
  outcomes before the owning request completes.
- Active discussion turns, nested discussions, and queued discussion follow-ups
  hold a runner-owned request open. Idle discussions do not. A silent completion
  releases the held parent answer.
- `RunnerHandoff` and `RunnerAskPrevious` connect pipeline nodes in the
  workflow. `Discussion` and `DiscussionReport` operate inside a node's
  supervised request. Ordinary child discussion replies remain in the child. Request `DiscussionReport`
  explicitly when the findings must reach the parent for synthesis; it resumes
  the same request. Raw reports belong in the transcript, not the final node value.
- Pausing/cancelling the node stops its descendant work and invalidates pending
  approvals. Recovery restarts unfinished nodes rather than restoring live child
  callbacks. Inspect effects already performed before restarting.

Nested work is internal to a node, not additional runner nodes. Its calls and
concurrency are not separately charged against the runner's budgets. The standard
driver charges each outer provider send, including tool rounds, retries, feedback,
and synthesis after child results, to `:max-requests`. Independently managed child
requests are outside that counter, so it is not a total provider spend cap. Set
child `:task-timeout` and `:max-request-rounds` as needed; an omitted value uses
the corresponding gptel-agent fallback, which may be unlimited. Register the
outer node as a writer when its children can write; runner locks cover its
declared workspace, not every directory a
child might choose. Prefer explicit pipeline nodes when separate scheduling,
workspace locking, results, or budgets are required for each participant.

The checkout's `make integration-test INTEGRATION_LOAD_PATH="..."` exercises the
plain gptel adapter and agent delegation separately, using real state machines
with mocked transport, including a background process. Supply load paths for
gptel, gptel-agent and their dependencies. These checks complement fake-driver
workflow tests; neither proves live-provider or arbitrary custom-tool behavior.

## Call admission and release

`gptel-runner-call-admission-functions` is a hook of functions taking one call.
All must return non-nil after normal concurrency/workspace checks for dispatch to
proceed. They may acquire resources. A nil return leaves the call queued (`ready`);
inspect an external lock/admission constraint before assuming the provider hung.
Do not busy-wait inside these functions.

`gptel-runner-call-release-hook` receives the call when it is deactivated and
when an admission attempt is refused or signals. Release functions must be
idempotent and tolerate partial acquisition or no acquisition. Use these hooks
only when integrating an actual resource controller; ordinary pipeline code
should not invoke private queue/drain functions. A custom controller must arrange
another scheduling opportunity when a resource becomes available; changing its
flag alone is not a public wake-up API.

Core writer serialization still covers equal canonical directories **within one
run**. The background jobs worker installs additional hooks for cross-process
writer coordination; direct interactive runs do not automatically participate.
Neither mechanism detects overlapping parent/child directories or shared external
resources, and neither provisions isolation. Preserve `write` registrations for
actual writers even when their worktrees are separate.

## Tool interactions and headless workers

`gptel-runner-interaction-hook` receives `(call interaction)`. Match
`:id`, `:call-id` and `:generation`. Several children can share the outer
call. `:source-buffer` is a label. A `tool-approval` carries `:tools` and
eligible outside grants. With compatible Agent supervision, a headless
`question` carries an ordered `:questions` batch. Foreground questions
use the usual Agent form.

Use these APIs in the owning process.

| API | Behavior |
| --- | --- |
| `gptel-runner-gptel-pending-interactions (call)` | List current approvals and question batches. |
| `gptel-runner-gptel-interaction-pending-p (call id)` | Check whether this interaction remains actionable. |
| `gptel-runner-gptel-approve-interactions (call ids &optional allow-outside)` | Approve exactly the selected IDs, validating the full set before executing any tools. Newly generated requests are not included. |
| `gptel-runner-gptel-deny-interactions (call ids)` | Return rejection results for the selected requests and let their agents continue. |
| `gptel-runner-gptel-answer-interaction (call id approve &optional allow-outside folder)` | Approve one request or pass nil for `approve` to cancel the outer call and its descendants. |
| `gptel-runner-gptel-answer-questions (call id answers)` | Supply one nonblank string per question in order, or nil to dismiss that batch. |
| `gptel-runner-gptel-revoke-outside-access (call)` | Revoke outside-file grants issued through this call's runner controls. |

For one-time approval, omit both grants. To remember one offered directory
tree, pass `t nil folder` after the ID, selecting from `:outside-folders`.
`allow-outside` grants all outside local paths, including writes, to the
requesting conversation. Policies, ordinary confirmations and reviews still
apply. Grants expire on directory change or supervision end.

Use [job commands](../../gptel-runner-jobs/references/invocations-and-commands.md#operation-arguments)
for a remote worker. Refresh interaction IDs before replying. Separate file
reviews and synchronous minibuffer tools still need a headless adapter.

## Pipeline file outputs

Publishing is a core pipeline API, not a background-only integration. Use
`gptel-runner-write-artifact` for generated text or `gptel-runner-publish-artifact`
for an existing file. See [managed outputs](runner-api.md#managed-outputs-in-every-launch-mode)
for signatures, descriptors, context handoffs, and retention. The runner owns
storage selection; custom drivers and workflow functions should not inspect
`gptel-runner-jobs--invocation` or duplicate output storage.

## Dashboard integrations

`gptel-runner-dashboard-entry-functions` adds externally owned rows without
registering their runs in the local scheduler. Row identifiers must be distinct.
`gptel-runner-dashboard-row-action-functions` receives `(action row-id)` for
`open` or `menu`; non-nil means handled. These are adapter hooks, not workflow
nodes. Use the installed jobs dashboard support for background invocations.
