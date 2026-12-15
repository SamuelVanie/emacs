# Launch, schedule, and verify a saved job

## Run now

```elisp
(setq my-invocation (gptel-runner-job-run my-job-id))
(setq my-invocation-id (plist-get my-invocation :id))
```

Use the ID for the latest saved configuration. Passing a saved record launches
that revision. One invocation per job can be active in a store. Overlap produces
a closed `skipped` invocation with reason `overlap`. Background writers in the
same store coordinate equal canonical directories across jobs.

For a blocking shell run use the saved executable and actual store.

```sh
/absolute/path/to/emacs -Q --batch -L /path/to/gptel-runner \
  -l gptel-runner-jobs -f gptel-runner-jobs-batch-main -- \
  run JOB-ID --root /absolute/path/to/job-store/
```

`run` stays alive through human waits. Exit 0 includes skipped duplicates,
1 means another pipeline outcome, and 2 means startup or storage failure.
`scheduled-run` also runs directly but checks `:enabled`. `trigger` checks
`:enabled` and dispatches a separate worker. Reserve `worker` for the launcher's
handoff of an existing invocation.

## Install a recurring schedule

Saving a rule alone leaves the scheduler unchanged. Install the saved rule
with `(gptel-runner-job-schedule my-job-id)` or supply a replacement.

```elisp
(gptel-runner-job-schedule my-job-id '(:calendar ((:weekday 1 :hour 9 :minute 0))))
```

Times are local to the host. Monday is 1 and Sunday is 0 or 7. Use
`(:interval 900)` for every 15 minutes. A one-off delay can use
`(run-at-time "2 hours" nil #'gptel-runner-job-run my-job-id)` if the editor
will stay open until launch.

| Host | Native behavior |
| --- | --- |
| macOS | launchd user agents need a login session. Missed calendar triggers can coalesce on wake. |
| GNU/Linux | systemd user timers and services require a running user manager. Without one, use the blocking CLI. |
| Windows | Task Scheduler runs while logged in. Manual launches use detached Emacs. Use whole-minute intervals from one minute to 31 days, or up to 48 rules with `:hour` and `:minute` and optional `:weekday`. |

Linux and macOS accept positive integer intervals in seconds. Calendar fields
are `:minute`, `:hour`, `:day`, `:month` and `:weekday`. Omitted fields are
wildcards. If both day and weekday are specified, either can match.

Check `:scheduler` and use `? i` on the jobs row for diagnostics. Reapply the
schedule after changing the rule or its launch command. For a custom scheduler
see `docs/guide.md` in the Runner checkout. Unschedule before switching backends.
`(gptel-runner-job-unschedule my-job-id)` disables the trigger and retains its
rule, history and running workers.

## Read back the outcome

Bind `gptel-runner-job-directory` to the saved `:root` for a non-default store.
Refresh the record with `(gptel-runner-invocation-get my-invocation-id)`.
For monitoring, yield between bounded checks. Inspect pending interactions
or errors instead of submitting another run. Confirm `:phase closed` and
`:state succeeded`, then verify the required outputs or artifacts.
Use [worker commands](invocations-and-commands.md) for remote changes.

For an offline check, register the checkout's `examples/artifact-pipeline.el`
as the init file with workflow `artifact-pipeline` and `:preload-features nil`
in a temporary store. Use the blocking CLI and verify `report-text`. This
checks worker startup and publication without installing a schedule.
