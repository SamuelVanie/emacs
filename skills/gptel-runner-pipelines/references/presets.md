# Discover and select available presets

Choose presets before finalizing a workflow. A runner agent registration stores
a reference; it neither creates the referenced gptel preset nor checks all its
tools. Keep these names distinct:

| Name | Meaning |
| --- | --- |
| Step `:agent 'reviewer` | A runner agent registered with `gptel-runner-register-agent` |
| Registration `:preset 'mayuri-reviewer` | A gptel preset providing instructions and settings |
| A gptel-agent file/subagent name | A separately discovered definition; not necessarily a registered gptel preset |

## 1. Inspect the running Emacs

Use an available Emacs Lisp evaluation tool, such as gptel-agent's `Eval` when
enabled, or `emacsclient --eval`. Query the target Emacs session; if there are
multiple servers, use the intended socket/server. A fresh `emacs -Q` session
does not load the user's presets. Do not start a second Emacs or reload the
whole init file just to discover settings.

Start with this read-only query (no provider request or preset application):

```elisp
(list :gptel-loaded (featurep 'gptel)
      :source (locate-library "gptel")
      :presets
      (when (boundp 'gptel--known-presets)
        (mapcar (lambda (entry)
                  (list :name (car entry)
                        :description (plist-get (cdr entry) :description)
                        :parents (plist-get (cdr entry) :parents)))
                gptel--known-presets)))
```

For a shell-capable agent, the shorter names-only query is:

```sh
emacsclient --eval '(and (boundp (quote gptel--known-presets)) (mapcar (function car) gptel--known-presets))'
```

`gptel--known-presets` is a private alist for guarded, read-only discovery.
It can include Agent presets published by a different project. Use
`gptel-get-preset` in the receiving node's directory to confirm each candidate
and its parents. Keep the private registry out of generated workflow code.
Define native presets with `gptel-make-preset`.

An unavailable server, an unloaded gptel, and an empty registry are different
outcomes. If runtime access is unavailable, inspect definition files and report
availability as unverified; do not label those files as loaded presets. If gptel
is unloaded, load the intended package/configuration through the user's normal
setup before relying on the registry. `require` alone does not load personal
preset files.

## 2. Inspect candidates, including inheritance

Use a discovered symbol in place of this example name. Run the query in a
buffer with the target project's `default-directory` and Agent settings.

```elisp
(let* ((name 'mayuri-reviewer)
       (spec (gptel-get-preset name)))
  (unless spec (user-error "Preset is not loaded: %S" name))
  (mapcar (lambda (key) (cons key (plist-get spec key)))
          '(:description :parents :system :model :use-tools :confirm-tool-calls :agent-tool-policy)))
```

Read the candidate's `:tools` definition too. For actual tool objects, inspect
`gptel-tool-name` and its description rather than dumping function bodies.
For a literal tool name, category, or category/name path, `gptel-get-tool` resolves
the registration and signals an error if missing. Categories can expand to more
than one tool; inspect their actual capabilities. Do not assume a read-mode runner
agent has a read-only toolset.

`gptel-get-preset` resolves Agent's project-specific presets in the current
buffer and can return nil for an unavailable name. It leaves inheritance
unexpanded. Follow each `:parents` reference in order and inspect the child's
overrides. Distinguish an omitted field from explicit nil using `plist-member`:
omitted model, backend, or tools can fall through to parent/current defaults.
Inspect `:append`/`:prepend` composition and dependencies before treating a tools
list or system prompt as complete.

Settings can contain `:eval`, `:function`, dynamic system functions, and
`:pre`/`:post` hooks. Reading them does not evaluate them. Do not apply every preset
or use `gptel-with-preset` as a supposedly read-only inventory: application can run
hooks, connect services, or change state. Inspect the definitions, mark unresolved
settings as dynamic, and validate selected runtime behavior only as needed.

Check the backend by name and model choice without printing backend objects or
authentication fields. `gptel-get-backend` resolves a backend name; return its
presence/name, not the object. For defaults, inspect the intended worker's relevant
settings rather than assuming the current chat's buffer-local values carry over.

Match the preset against the node's job:

- Instructions permit the intended role and preserve the shared goal/decisions.
- Read, edit, execution, and external-access tools fit the assignment.
- Required tool registrations and optional packages are available.
- The model/backend supports tool calls for handoff completion. Runner adds
  `RunnerHandoff` and, when applicable, `RunnerAskPrevious` at request time
  even if the preset disables ordinary tools. Leave workflow tools out of
  static tool registrations.
- For a text-only provider or a preset requiring ordinary final text, opt in to
  `:completion 'response` on that step and supply downstream context explicitly.
- Model/backend and dynamic setup dependencies are identified.
- Output instructions agree with the node parser/schema and gate behavior.

A reviewer preset may insist on a prose report while the starter requires JSON.
An additional task prompt does not reliably override conflicting system
instructions. Adapt the consuming parser or define a compatible preset explicitly;
do not silently overwrite an existing user preset. Inheriting a parent with
`:system "..."` can replace its full prompt; preserve required role instructions
deliberately when composing a new one.

### Tool argument policies

To restrict a node's tool calls, select a named policy on its gptel preset.
Use the tool's exact argument names in trusted Lisp.

```elisp
(gptel-agent-define-tool-policy 'workspace-reader
  :allow '((:tool "Read" :args (:file_path (under workspace)))))
(gptel-make-preset 'read-files :use-tools t :tools '("Read")
                   :agent-tool-policy 'workspace-reader)
```

Unmatched calls and matching `:deny` rules are blocked. Children inherit the
restrictions with each policy's original workspace; changing a child's directory
does not relocate its parent's permitted roots. A child policy can narrow the
permissions further. Runner admits its own `RunnerHandoff`. Allow
`RunnerAskPrevious` if the node needs to ask follow-up questions.

Policies apply with `:allow-unconfirmed-tools t`, `:auto-approve-tools t` and
outside-access grants. Compare their [approval scopes](runtime-integrations.md#tool-interactions-and-headless-workers).
A path-constrained policy can authorize a built-in outside read, but does not
preapprove outside mutations. Live requests retain their policy definitions
through retries and child work. Saved chats retain policy names and roots, so
load the named definitions again before restoring them; do not assume editing a
policy changes requests already in flight. A restored chat keeps its saved
selection even if its preset has since gained a policy. Start a fresh run to
pick up a new policy selection.

### Presets using gptel-agent features

With compatible gptel-agent and runner versions, normal agent nodes can use
presets containing `Agent`, `AgentControl`, `Discussion`, and `DiscussionControl`.
Keep their inherited prompt transforms and setup hooks: the standard driver
passes the worker's `gptel-prompt-transform-functions` into requests and feedback.
Registering tool names alone does not attach their request-local dispatchers.
Do not replace required transforms with an empty list or add private localizers,
advice, or supervision handles to each pipeline definition.

Inspect the parent's allowed subagents and the actual child definitions too;
a registered `Agent` tool does not imply every discovered worker is enabled.
An omitted `:agents` allows all eligible subagents; explicit `:agents nil` allows
none. Per-chat selections and inherited restrictions can narrow this further.
Only worker definitions are eligible for delegation. Main presets, including
the bundled `gptel-agent`, `gptel-plan` and `ask`, are excluded, as is
self-delegation.
Confirm child tools, model settings, task limits, and any directory overrides
fit the node's purpose. The outer runner's workspace mode and budgets do not
independently constrain each nested worker. Use a compatible gptel-agent that
recognizes runner-owned sessions. The runner owns node chats, child discussions,
and delegated agent transcripts even when global agent session saving is enabled.
See
[runtime integration](runtime-integrations.md#gptel-agent-presets-and-nested-work)
for API compatibility, completion/report semantics, and headless limits.

## 3. Find definitions that are not loaded

On this machine, check these sources against the intended Emacs session.

- `~/.emacs.d/init.el` adds `~/.emacs.d/agents/` to Agent discovery and calls
  `gptel-agent-update`. The local `mayuri-reviewer.md` declares
  `user-invocable: true`, so it can provide a main review preset.
- `~/.emacs.d/config/gptel-custom-functions.el` loads
  `~/.emacs.d/presets/task_summarizer.el`, which defines `mayuri-task-summarizer`.
- `~/.emacs.d/pipelines/pipeline.el` loads `.dev-gen-pipeline.el`. Its role
  presets inherit the selected parents and override the backend and model
  from `myproject/plan-implement-review-models`. Reload the definition after
  changing that option. Existing node chats retain their settings.

For gptel-agent, inspect the configured `gptel-agent-dirs`, its Markdown/Org
definitions, and calls to `gptel-agent-register` in the intended setup. Elisp
registrations take precedence over same-named files. The public
`gptel-agent-read-file` reads one file and returns `(NAME . PLIST)`; optional
template bindings resolve prompt placeholders, and its metadata-only argument
omits the prompt.

`gptel-agent-update` publishes definitions marked `user-invocable: true` in
Markdown, `:user-invocable: true` in Org or `:user-invocable t` in Lisp as
main presets. It preserves existing user-defined gptel presets of the same
name. A false or omitted flag defines a worker, even when overriding a bundled
main definition. A worker such as `researcher` needs a separate main preset
if it should also run directly as a pipeline node.

For a new nested worker defined in Lisp, use `gptel-agent-register` with a
nonempty `:description` and its inspected settings, then
`gptel-agent-add-subagent` if a parent's allowlist needs that worker. These
registrations last for the Emacs session; include them in the worker init for
background jobs. Refresh existing chats with `gptel-agent-update` or by
reapplying a main preset. Requests already running keep their captured definitions.
Registering a subagent still does not create a same-named gptel preset.

If a suitable definition exists but is unloaded, inspect it and load the intended
definition or arrange its normal load dependency within the authorized workflow
setup. Loading Lisp executes code; avoid bulk-loading all configuration files.
Refresh gptel-agent definitions only when needed, then query the preset registry
again. For an unregistered agent file, explicitly construct a supported preset
or inline preset plist from its inspected definition, resolving templates and
agent-specific dependencies; do not copy private registry internals blindly.

When nothing suitable exists, define a workflow-specific preset with verified
tools/model settings, or identify the missing capability if it requires user
input. Do not invent tool names or leave starter placeholders in a live workflow.

## 4. Register and verify the mapping

Once a compatible preset is loaded, the runner name can be different:

```elisp
(unless (gptel-get-preset 'mayuri-reviewer)
  (user-error "Load the mayuri-reviewer preset definition first"))
(gptel-runner-register-agent
 'reviewer :preset 'mayuri-reviewer :workspace-mode 'read)
;; Set the step's parser/output contract to match this preset's inspected output.
```

Keep a concise mapping of node, runner agent, preset symbol, purpose, capabilities,
and load prerequisites. Reuse a runner registration only after confirming its
preset, mode, parser, and context match; do not overwrite unrelated registrations.
For diagnosis, a guarded read of `gptel-runner--agents` can inspect existing
registrations, but generated workflows should use the public registration API.

Keep load order explicit: load gptel and required tools, load/define selected
presets, register runner agents, then define/start the workflow. Durable resume
needs those definitions again in the new Emacs session. Fake-driver tests validate
routing and prompts; they do not prove preset existence, tool resolution, backend
credentials, or provider availability. Do not use paid live requests for discovery.

Continue with [operational preflight and start](operations.md#load-and-preflight)
once the mappings are verified. Loading definitions and starting provider work
are separate actions; inspect a definition file for top-level start forms first.
