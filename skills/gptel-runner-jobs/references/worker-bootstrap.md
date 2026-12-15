# Prepare a fresh worker

## Reuse configuration without launching work

Every launch and recovery loads the saved `:init-file` in `emacs -Q --batch`.
Keep it at a stable path. Load only the backend setup, presets, tools and
named workflow it needs. Keep registration of jobs, scheduling and workflow
starts in the controlling Emacs.

```elisp
(require 'gptel-runner)
(load "/absolute/path/to/backend-and-tool-setup.el" nil t)
(load "/absolute/path/to/existing-pipeline.el" nil t)
```

Runner selects the gptel driver for agent steps. Set
`gptel-runner-default-driver` in init only for a different driver.
Elisp-only workflows need none. Configure noninteractive credential lookup
without copying secrets into the job. For external tools, use absolute paths
or set `:environment` with a suitable `PATH`, which also updates `exec-path`.

## Captured bootstrap settings

- The default `gptel-runner-job-preload-features` value `auto` resolves to
  `(gptel)`. For self-contained workers, `:preload-features nil` skips preloads.
- `:preload-features '(gptel gptel-agent)` runs `gptel-agent-update` before init.
  If init changes `gptel-agent-dirs`, refresh again before preset overrides.
  Load any named tool policy in the worker too. For delegation check the
  [supervision APIs](../../gptel-runner-pipelines/references/runtime-integrations.md#gptel-agent-presets-and-nested-work).
- Automatic capture preserves library order and package.el roots and holds.
  Workers resolve installed versions at startup. Set `gptel-runner-job-load-path`
  before saving to prioritize a checkout. An explicit `:load-path` list replaces
  discovery, so include dependencies. Nil keeps the initial batch path.
- Updates preserve saved settings. To refresh paths and remove an old Agent
  preload for a plain gptel workflow, run this in the configured editor.

```elisp
(gptel-runner-register-job job-id :load-path 'auto :preload-features '(gptel))
```

This affects future invocations. Recovery uses the embedded job revision.
A missing preload fails before init can repair the path.

## Preflight without provider calls

Inspect top-level forms first. In a separate batch process use the saved
executable, environment and library settings. Set `default-directory` to
the saved workspace or base directory, enable `gptel-runner-headless` and
`load-prefer-newer`, then load preloads and init in worker order. Check the
loaded library paths, workflow registration, [selected presets](../../gptel-runner-pipelines/references/presets.md),
tools, workspaces and input files. Avoid starting work to test setup.

Check that handoff nodes can call tools and that required input can reach
the user. Compatible Agent question batches and approvals use the
[worker command channel](invocations-and-commands.md#operation-arguments).
Interactive file reviews and synchronous minibuffer prompts still need an
adapter. Preserve confirmations when scheduling unattended work.
