---
name: gptel-runner-jobs
description: Register, launch, schedule, inspect, and recover background gptel-runner jobs in Emacs. Use for batch worker setup, remote approvals, questions, and feedback.
---

# Background jobs

A job is a saved launch configuration for a named workflow. Each invocation
runs in a separate `emacs -Q --batch` worker. Use the job ID for configuration
and the invocation ID for execution history and commands.

## Choose the operation

- **Existing work.** Find the job with `gptel-runner-job-list` or the invocation
  with `gptel-runner-invocation-list`. Refresh by ID before acting. Use
  [worker commands](references/invocations-and-commands.md#operation-arguments)
  and check the receipt. A local chat copy cannot change the worker.
- **New or updated job.** Reuse the named workflow in `~/.emacs.d/pipelines/`.
  Inspect its actual inputs, workspace, prompts, and limits. Use
  [pipelines](../gptel-runner-pipelines/SKILL.md) if the definition needs work.
  Keep registration and scheduling in the controlling Emacs.
- **Launch or schedule.** Follow [launch and verification](references/launch-and-verify.md)
  only for the requested action. Saving a job alone starts nothing.

## Register and verify

Check the [worker init](references/worker-bootstrap.md) in a fresh batch Emacs.
It loads backend setup, presets and the workflow on every start and recovery.
New jobs preload only gptel by default. For Agent tools or presets, specify
`:preload-features '(gptel gptel-agent)`. Keep credentials out of saved records.

```elisp
(require 'gptel-runner-jobs)
(gptel-runner-register-job
 "project-review" :workflow selected-workflow :init-file worker-init-file
 :base-directory task-directory :arguments (list :goal task-goal))
(gptel-runner-job-get "project-review")
```

Use the existing string ID for updates. Supplying `:arguments` replaces the
whole plist. Check [job fields and defaults](references/job-api.md) before
overriding inherited settings. Writers need `:allow-writes t`. Preserve the
user's confirmation policy and plan for human gates.

Report the saved ID and verified state. For a launch, retain the invocation
ID and check `:phase closed`, `:state succeeded` and the required outputs.
Use `M-x gptel-runner-show-jobs` for definitions and
`M-x gptel-runner-show-dashboard` for [controls and recovery](references/invocations-and-commands.md#worker-recovery).
