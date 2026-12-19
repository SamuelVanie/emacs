;;; .dev-gen-pipeline.el --- Plan, implement, review and deliver -*- lexical-binding: t; -*-

(defcustom myproject/plan-implement-review-models
  '((plan "Copilot" gpt-6.2-sol)
    (dev "Copilot" mai-code-2)
    (review "Copilot" gpt-6.2-sol)
    (summarizer "Copilot" gpt-6.1-terra))
  "Backend and model for each role in `plan-implement-review'.
After changing this option, reload this file before starting a new run.
Existing node chats keep their own model settings."
  :type '(alist :key-type (choice (const plan) (const dev) (const review)
                                  (const summarizer))
               :value-type (list (string :tag "Backend") (symbol :tag "Model")))
  :group 'gptel-runner)

(defun myproject/plan-implement-review-preset (name parent role)
  "Register and return preset NAME, inheriting PARENT with ROLE's model."
  (let ((selection (alist-get role myproject/plan-implement-review-models)))
    (unless selection
      (user-error "No model configured for the %s pipeline role" role))
    (gptel-make-preset name
      :parents parent :backend (car selection) :model (cadr selection))
    name))

(defconst myproject/pir-plan-schema
  '(:type "object" :required ["status" "plan" "paths" "commit"]
    :properties (:status (:enum ["ready" "blocked"])
                 :plan (:type "string")
                 :paths (:type "array" :items (:type "string"))
                 :commit (:type "boolean"))))

(defconst myproject/pir-review-schema
  (let ((schema (copy-tree gptel-runner-review-schema)))
    (plist-put schema :required
               ["verdict" "summary" "issues" "route" "requirements_verified" "commit_messages"])
    (plist-put schema :properties
               (append (plist-get schema :properties)
                       '(:route (:enum ["none" "fix" "replan"])
                         :requirements_verified (:type "boolean")
                         :commit_messages
                         (:type "array" :items
                          (:type "object" :required ["repo" "subject" "body"]
                           :properties (:repo (:type "string") :subject (:type "string")
                                        :body (:type "string")))))))))

(defun myproject/pir-json (text)
  (json-parse-string text :object-type 'plist :array-type 'array
                     :null-object :null :false-object :false))

(defun myproject/pir-parse-plan (text)
  (let* ((plan (myproject/pir-json text)) (paths (plist-get plan :paths)))
    (unless (and (member (plist-get plan :status) '("ready" "blocked"))
                 (stringp (plist-get plan :plan))
                 (not (string-empty-p (string-trim (plist-get plan :plan))))
                 (vectorp paths) (cl-every #'stringp paths)
                 (memq (plist-get plan :commit) '(t :false)))
      (error "Plan requires status, nonempty plan text, a paths array, and boolean commit"))
    plan))

(defun myproject/pir-commit-message (entry)
  "Validate a review ENTRY and format its Git message."
  (let ((repo (plist-get entry :repo))
        (subject (plist-get entry :subject))
        (body (plist-get entry :body)))
    (unless (and (stringp repo) (not (string-empty-p repo))
                 (stringp subject) (not (string-empty-p (string-trim subject)))
                 (not (string-match-p "[[:cntrl:]]" subject))
                 (not (string-match-p "Implement reviewed changes\\|run-[[:xdigit:]]+-[0-9]+" subject))
                 (stringp body) (not (string-search (string 0) body)))
      (error "Each commit needs a repo, a specific single-line subject without a run ID, and a string body"))
    (string-trim-right (concat (string-trim subject) "\n\n" (string-trim body)))))

(defun myproject/pir-parse-review (text)
  (let* ((raw (myproject/pir-json text))
         (review (gptel-runner-parse-review text))
         (route (plist-get raw :route))
         (verified (plist-get raw :requirements_verified))
         (messages (plist-get raw :commit_messages))
         seen)
    (unless (and (memq verified '(t :false))
                 (pcase (plist-get review :verdict)
                   ('pass (and (equal route "none") (eq verified t)
                               (cl-every (lambda (issue)
                                           (equal (plist-get issue :severity) "suggestion"))
                                         (plist-get review :issues))))
                   ('revise (and (member route '("fix" "replan"))
                                 (plist-get review :issues)))
                   ('blocked (equal route "none"))))
      (error "Inconsistent review: pass requires verified requirements and only suggestions; revise requires findings and fix/replan; blocked uses route none"))
    (unless (and (vectorp messages)
                 (or (eq (plist-get review :verdict) 'pass) (zerop (length messages))))
      (error "Provide a commit_messages array, empty unless the review passes"))
    (cl-loop for entry across messages do
      (myproject/pir-commit-message entry)
      (when (member (plist-get entry :repo) seen)
        (error "Duplicate commit message for %s" (plist-get entry :repo)))
      (push (plist-get entry :repo) seen))
    review))

(defconst myproject/pir-preflight-schema
  '(:type "object" :required ["status" "report"]
    :properties (:status (:enum ["pass" "blocked"])
                 :report (:type "string"))))

(defun myproject/pir-parse-preflight (text)
  (let* ((result (myproject/pir-json text)) (report (plist-get result :report)))
    (unless (and (member (plist-get result :status) '("pass" "blocked"))
                 (stringp report) (not (string-empty-p (string-trim report))))
      (error "Preflight requires pass or blocked and a nonempty evidence report"))
    result))

(defconst myproject/pir-dev-schema
  '(:type "object" :required ["report" "adopted" "unrestored_stashes"]
    :properties (:report (:type "string")
                 :adopted (:type "array" :items (:type "string"))
                 :unrestored_stashes (:type "array" :items (:type "string")))))

(defun myproject/pir-parse-dev (text)
  (let ((result (myproject/pir-json text)))
    (unless (and (stringp (plist-get result :report))
                 (vectorp (plist-get result :adopted))
                 (cl-every #'stringp (plist-get result :adopted))
                 (vectorp (plist-get result :unrestored_stashes))
                 (cl-every #'stringp (plist-get result :unrestored_stashes)))
      (error "Implementation requires a report and adopted and unrestored_stashes arrays"))
    result))

(gptel-runner-register-agent
 'plan :workspace-mode 'read
 :schema myproject/pir-plan-schema :parser #'myproject/pir-parse-plan
 :preset (myproject/plan-implement-review-preset
          'plan-implement-review-plan 'gptel-plan 'plan))

(gptel-runner-register-agent
 'dev :workspace-mode 'write
 :schema myproject/pir-dev-schema :parser #'myproject/pir-parse-dev
 :preset (myproject/plan-implement-review-preset
          'plan-implement-review-dev 'gptel-agent 'dev))

(gptel-runner-register-agent
 'preflight :workspace-mode 'write
 :schema myproject/pir-preflight-schema :parser #'myproject/pir-parse-preflight
 :preset 'plan-implement-review-dev)

(gptel-runner-register-agent
 'review :workspace-mode 'read
 :preset (myproject/plan-implement-review-preset
          'plan-implement-review-review 'mayuri-reviewer 'review)
 :schema myproject/pir-review-schema :parser #'myproject/pir-parse-review)

(gptel-runner-register-agent
 'summarizer :workspace-mode 'read
 :preset (myproject/plan-implement-review-preset
          'plan-implement-review-summarizer 'mayuri-task-summarizer 'summarizer))

(defvar myproject/pir-index nil "Temporary Git index used only during delivery.")

(defun myproject/pir-git (directory &rest args)
  "Run Git with literal paths in DIRECTORY, failing closed on errors."
  (let ((default-directory (file-name-as-directory directory))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix)
        (process-environment (copy-sequence process-environment)))
    (dolist (name '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_COMMON_DIR" "GIT_NAMESPACE"))
      (setenv name (and (equal name "GIT_INDEX_FILE") myproject/pir-index)))
    (with-temp-buffer
      (let ((status (apply #'process-file "git" nil
                           (if (equal (car args) "commit") '(t t) '(t nil)) nil
                           "--no-optional-locks" "--literal-pathspecs" args)))
        (unless (eq status 0)
          (error "Git %s in %s failed (%s): %s" (car args) directory status
                 (string-trim (buffer-string))))
        (buffer-string)))))

(defun myproject/pir-path (workspace path)
  "Return a validated explicit file PATH relative to WORKSPACE."
  (unless (and (not (string-empty-p path)) (not (file-name-absolute-p path))
               (not (string-search (string 0) path))
               (not (cl-intersection (split-string path "/") '("" "." ".." ".git")
                                     :test #'string-equal-ignore-case)))
    (error "Expected a workspace-relative file path, got %S" path))
  (let* ((file (expand-file-name path workspace))
         (parent (file-name-directory file)))
    (unless (and (string-prefix-p (file-name-as-directory workspace) file)
                 (equal (file-truename parent) parent)
                 (not (file-directory-p file))
                 (or (not (file-symlink-p file))
                     (file-in-directory-p (file-truename file) workspace)))
      (error "Directory or escaping symlink in planned file: %s" path))
    file))

(defun myproject/pir-file-state (file)
  "Fingerprint FILE's type, executable bit and contents without following links."
  (cond ((file-symlink-p file) (list 'link (file-symlink-p file)))
        ((file-regular-p file)
         (list 'file (logand (file-modes file) #o111)
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (secure-hash 'sha256 (current-buffer)))))
        ((file-exists-p file) (error "Unsupported file type: %s" file))))

(defun myproject/pir-repo (file)
  "Find FILE's nearest enclosing Git worktree, if any."
  (let ((directory (file-name-directory file)))
    (when-let* ((root (locate-dominating-file directory ".git")))
      (file-name-as-directory
       (file-truename (string-trim-right
                       (myproject/pir-git root "rev-parse" "--show-toplevel") "\n"))))))

(defun myproject/pir-repo-state (repo paths)
  "Fingerprint only the explicit REPO-relative files in PATHS, plus Git metadata."
  ;; An empty pathspec would ask Git about the entire worktree.
  (unless paths (error "No task paths for %s" repo))
  (let ((status (apply #'myproject/pir-git repo "status" "--porcelain=v2" "-z"
                       "--branch" "--no-ahead-behind" "--no-renames"
                       "--untracked-files=all" "--ignore-submodules=none" "--" paths))
        head branch dirty)
    (dolist (record (split-string status (string 0) t))
      (cond
       ((string-prefix-p "# branch.oid " record) (setq head (substring record 13)))
       ((string-prefix-p "# branch.head " record) (setq branch (substring record 14)))
       ((string-prefix-p "# " record) nil)
       ((string-prefix-p "? " record)
        (let ((path (substring record 2)))
          (when (member path paths)
            (push (list path "?" (myproject/pir-file-state (expand-file-name path repo))) dirty))))
       ((string-match "\\`1 \\([^ ]+\\) N\\.\\.\\. \\(?:[^ ]+ \\)\\{5\\}\\(\\(?:.\\|\n\\)+\\)\\'" record)
        (let ((path (match-string 2 record)))
          (when (member path paths)
            (push (list path (substring record 0 (match-beginning 2))
                        (myproject/pir-file-state (expand-file-name path repo))) dirty))))
       (t (error "Unsupported Git state in %s (e.g. conflict or changed submodule)" repo))))
    (unless (and head branch (not (member head '("(initial)"))))
      (error "Repository must have a starting commit: %s" repo))
    (list :head head :branch branch
          :stashes (split-string (myproject/pir-git repo "stash" "list" "--format=%H") "\n" t)
          :dirty (sort dirty (lambda (a b) (string< (car a) (car b)))))))

(defun myproject/pir-initialize (run _node)
  "Clear workflow-owned scratch state when starting a fresh body."
  (dolist (key '(accepted-plan preflight repo-baselines file-baselines targets adopted commits scope-blocker))
    (when (gptel-runner-get run key)
      (gptel-runner-put run key nil))))

(defun myproject/pir-needs-plan-p (run)
  (or (not (gptel-runner-get run 'accepted-plan))
      (equal (plist-get (gptel-runner-get run 'review) :route) "replan")))

(defun myproject/pir-accept-plan (run _node)
  "Accept the current plan and capture baselines once per newly admitted target."
  (let* ((plan (gptel-runner-get run 'candidate-plan))
         (workspace (gptel-runner-run-workspace run))
         (repos (copy-tree (gptel-runner-get run 'repo-baselines)))
         (files (copy-tree (gptel-runner-get run 'file-baselines)))
         additions targets)
    ;; A new planning handoff needs fresh preflight evidence, even on a replan.
    (gptel-runner-put run 'preflight nil)
    (when (equal (plist-get plan :status) "ready")
      (dolist (path (delete-dups (append (plist-get plan :paths) nil)))
        (let* ((file (myproject/pir-path workspace path))
               (repo (myproject/pir-repo file)))
          (when (and repo (not (or (equal workspace repo) (file-in-directory-p repo workspace))))
            (error "Launch from the repository root or a common parent: %s" repo))
          (unless (assoc path files)
            (when repo
              (push (file-relative-name file repo) (alist-get repo additions nil nil #'equal)))
            (push (cons path (myproject/pir-file-state file)) files))
          (push (cons path repo) targets)))
      ;; Replanning can admit a dirty file in an already known repository.
      ;; Preserve earlier targets' baselines and the original HEAD and branch.
      (pcase-dolist (`(,repo . ,paths) additions)
        (let ((state (myproject/pir-repo-state repo paths))
              (baseline (assoc repo repos)))
          (if baseline
              (setf (plist-get (cdr baseline) :dirty)
                    (append (plist-get state :dirty)
                            (cl-remove-if (lambda (entry) (member (car entry) paths))
                                          (plist-get (cdr baseline) :dirty))))
            (push (cons repo state) repos))))
      (gptel-runner-put run 'repo-baselines repos)
      (gptel-runner-put run 'file-baselines files)
      (gptel-runner-put run 'targets (nreverse targets))
      (gptel-runner-put run 'accepted-plan plan))
    (plist-get plan :status)))

(defun myproject/pir-repo-paths (run repo)
  "Return RUN's current task files relative to REPO."
  (let ((workspace (gptel-runner-run-workspace run)))
    (cl-loop for (path . root) in (gptel-runner-get run 'targets)
             when (equal repo root)
             collect (file-relative-name (expand-file-name path workspace) repo))))

(defun myproject/pir-task-baselines (run)
  "Limit saved baselines to the current plan, including on older snapshots."
  (cl-loop with baselines = (gptel-runner-get run 'repo-baselines)
           for repo in (delete-dups (delq nil (mapcar #'cdr (gptel-runner-get run 'targets))))
           for state = (or (cdr (assoc repo baselines)) (error "Missing Git baseline for %s" repo))
           for paths = (myproject/pir-repo-paths run repo)
           collect (list repo :paths paths :head (plist-get state :head)
                         :branch (plist-get state :branch) :stashes (plist-get state :stashes)
                         :dirty (cl-remove-if-not (lambda (entry) (member (car entry) paths))
                                                  (plist-get state :dirty)))))

(defun myproject/pir-observe (run)
  "Compare the work against RUN's original baselines, without mutating Git."
  (let ((workspace (gptel-runner-run-workspace run))
        (targets (gptel-runner-get run 'targets))
        (files (gptel-runner-get run 'file-baselines))
        (adopted (gptel-runner-get run 'adopted))
        repos shared problems)
    (dolist (baseline (myproject/pir-task-baselines run))
      (let* ((repo (car baseline)) (before (cdr baseline))
             (paths (plist-get before :paths))
             (now (myproject/pir-repo-state repo paths))
             (old (plist-get before :dirty)) (dirty (plist-get now :dirty))
             selected)
        (unless (and (equal (plist-get before :head) (plist-get now :head))
                     (equal (plist-get before :branch) (plist-get now :branch)))
          (push (format "HEAD or branch changed before delivery: %s" repo) problems))
        (unless (equal (plist-get before :stashes) (plist-get now :stashes))
          (push (format "Stash list changed in %s; verify restoration before delivery (current refs: %S)"
                        repo (plist-get now :stashes)) problems))
        (dolist (name paths)
          (let* ((path (file-relative-name (expand-file-name name repo) workspace))
                 (prior (assoc name old)) (current (assoc name dirty)))
            (cond
             ((and prior (not (member path adopted)))
              (unless (equal prior current)
                (push (format "Existing work changed without adoption or verified restoration: %s" path) problems)))
             (current (push current selected)))))
        (push (list repo :state now :selected (sort selected (lambda (a b) (string< (car a) (car b)))))
              repos)))
    (dolist (target targets)
      (let* ((path (car target)) (file (myproject/pir-path workspace path))
             (state (myproject/pir-file-state file)))
        (unless (equal (cdr target) (myproject/pir-repo file))
          (push (format "Repository ownership changed: %s" path) problems))
        (unless (cdr target)
          (push (list path (cdr (assoc path files)) state) shared))
        (when (and (cdr target)
                   (not (equal state (cdr (assoc path files))))
                   (let ((name (file-relative-name file (cdr target))))
                     (and (not (assoc name (plist-get (plist-get (cdr (assoc (cdr target) repos)) :state) :dirty)))
                          (string-empty-p (myproject/pir-git (cdr target) "ls-files" "-z" "--" name)))))
          (push (format "Changed file is not visible to Git: %s" path) problems))))
    (list :repos (nreverse repos) :shared (nreverse shared) :problems (nreverse problems))))

(defun myproject/pir-observe-round (run _node)
  (let* ((implementation (gptel-runner-get run 'implementation))
         (targets (gptel-runner-get run 'targets))
         (adopted (cl-remove-if-not (lambda (path) (cdr (assoc path targets)))
                                    (gptel-runner-get run 'adopted))))
    (cl-loop for path across (plist-get implementation :adopted) do
      (unless (cdr (assoc path targets))
        (error "Cannot adopt a path outside the current Git task scope: %s" path))
      (cl-pushnew path adopted :test #'equal))
    (gptel-runner-put run 'adopted adopted)
    (let ((observed (myproject/pir-observe run)))
      (dolist (stash (append (plist-get implementation :unrestored_stashes) nil))
        (push (format "Unrestored stash: %s" stash) (plist-get observed :problems)))
      observed)))

(defun myproject/pir-forward-p (run)
  (and (not (equal (gptel-runner-get run 'plan-status) "blocked"))
       (gptel-runner-get run 'accepted-plan)))

(defun myproject/pir-preflight-passed-p (run)
  (equal (plist-get (gptel-runner-get run 'preflight) :status) "pass"))

(defun myproject/pir-needs-preflight-p (run)
  (and (myproject/pir-forward-p run)
       (not (myproject/pir-preflight-passed-p run))))

(defun myproject/pir-implementable-p (run)
  (and (myproject/pir-forward-p run)
       (myproject/pir-preflight-passed-p run)))

(defun myproject/pir-reviewable-p (run)
  (not (plist-get (gptel-runner-get run 'observed) :problems)))

(defun myproject/pir-round-result (run _node)
  (let* ((review (gptel-runner-node-result run 'review))
         (verdict (plist-get review :verdict))
         (observed (gptel-runner-get run 'observed)))
    (gptel-runner-put run 'scope-blocker nil)
    (cond
     ((not (myproject/pir-implementable-p run)) 'blocked)
     ((not (myproject/pir-reviewable-p run)) 'blocked)
     ((not verdict) (error "No valid current-round review"))
     ((not (eq verdict 'pass)) verdict)
     ((not (equal observed (myproject/pir-observe run)))
      (gptel-runner-put run 'scope-blocker "Change set moved during review; pass not accepted")
      'blocked)
     (t 'pass))))

(defun myproject/pir-passed-p (run)
  (eq (gptel-runner-node-result run 'round-result) 'pass))

(defun myproject/pir-blocked-p (run)
  (eq (gptel-runner-node-result run 'round-result) 'blocked))

(defun myproject/pir-progress (run)
  (when (eq (gptel-runner-get run 'round-status) 'revise)
    (let ((review (gptel-runner-get run 'review))
          (observed (gptel-runner-get run 'observed)))
      (list (gptel-runner-normalize-review review) (plist-get review :route)
            (sort (mapcar (lambda (repo) (cons (car repo) (plist-get (cdr repo) :selected)))
                          (plist-get observed :repos))
                  (lambda (a b) (string< (car a) (car b))))
            (sort (copy-sequence (plist-get observed :shared))
                  (lambda (a b) (string< (car a) (car b))))))))

(defun myproject/pir-commit-tree (repo paths)
  "Build a candidate tree from the explicit reviewed PATHS in a temporary index."
  (myproject/pir-git repo "read-tree" "HEAD")
  (apply #'myproject/pir-git repo "add" "-A" "--" paths)
  (let* ((tree (string-trim (myproject/pir-git repo "write-tree")))
         (changed (split-string (myproject/pir-git repo "diff-tree" "-r" "--no-renames"
                                                   "--name-only" "-z" "HEAD" tree)
                                (string 0) t)))
    (unless (equal (sort (copy-sequence paths) #'string<) (sort changed #'string<))
      (error "Candidate does not contain exactly the reviewed paths in %s" repo))
    tree))

(defun myproject/pir-with-index (function)
  "Call FUNCTION with a private Git index and remove it afterward."
  (let* ((directory (make-temp-file "pir-index-" t))
         (myproject/pir-index (expand-file-name "index" directory)))
    (unwind-protect
        (funcall function)
      (delete-directory directory t))))

(defun myproject/pir-commit-targets (run)
  "Pair each reviewed repository ID with its trusted directory in RUN."
  (unless (or (eq (gptel-runner-get run 'commit) :false)
              (eq (plist-get (gptel-runner-get run 'accepted-plan) :commit) :false))
    (cl-loop for (repo . state) in (plist-get (gptel-runner-get run 'observed) :repos)
             when (plist-get state :selected)
             collect (cons (directory-file-name
                            (file-relative-name repo (gptel-runner-run-workspace run)))
                           repo))))

(defun myproject/pir-reviewed-messages (run targets)
  "Match the current review to all TARGETS before committing anything in RUN."
  (let ((messages (plist-get (gptel-runner-node-result run 'review) :commit_messages)))
    (unless (= (length messages) (length targets))
      (error "Retry review with one commit message per repository: %S" (mapcar #'car targets)))
    (cl-loop for (id . repo) in targets
             for entry = (seq-find (lambda (item) (equal (plist-get item :repo) id)) messages)
             unless entry do (error "Retry review with a commit message for %s" id)
             collect (cons repo (myproject/pir-commit-message entry)))))

(defun myproject/pir-deliver (run _node)
  "Recheck the reviewed state and commit only selected paths when enabled."
  (let* ((reviewed (gptel-runner-get run 'observed))
         (now (myproject/pir-observe run))
         candidates)
    (unless (and (myproject/pir-passed-p run) (not (plist-get now :problems))
                 (equal reviewed now))
      (error "Change set moved after review; no commits made by this delivery attempt"))
    (when-let* ((targets (myproject/pir-commit-targets run))
                (messages (myproject/pir-reviewed-messages run targets)))
      ;; Check every candidate before the first irreversible operation.
      (dolist (entry (plist-get now :repos))
        (let ((repo (car entry)) (state (plist-get (cdr entry) :state))
              (paths (mapcar #'car (plist-get (cdr entry) :selected))))
          (when paths
            (when (equal (plist-get state :branch) "(detached)")
              (error "Refusing automatic commit on detached HEAD: %s" repo))
            (dolist (marker '("MERGE_HEAD" "CHERRY_PICK_HEAD" "REVERT_HEAD" "rebase-merge" "rebase-apply" "sequencer"))
              (when (file-exists-p (expand-file-name
                                    (string-trim-right (myproject/pir-git repo "rev-parse" "--git-path" marker) "\n") repo))
                (error "Git operation in progress in %s (%s)" repo marker)))
            (dolist (key '("GIT_AUTHOR_IDENT" "GIT_COMMITTER_IDENT"))
              (myproject/pir-git repo "var" key))
            (push (list repo state paths
                        (myproject/pir-with-index
                         (lambda () (myproject/pir-commit-tree repo paths))))
                  candidates))))
      (dolist (candidate (sort candidates (lambda (a b) (string< (car a) (car b)))))
        (pcase-let ((`(,repo ,state ,paths ,tree) candidate))
          (unless (equal state (myproject/pir-repo-state repo (myproject/pir-repo-paths run repo)))
            (error "Repository changed since preflight: %s" repo))
          (myproject/pir-with-index
           (lambda ()
             (unless (equal tree (myproject/pir-commit-tree repo paths))
               (error "Candidate tree changed since preflight in %s" repo))
             (myproject/pir-git repo "commit" "-m" (cdr (assoc repo messages)))))
          (let ((head (string-trim (myproject/pir-git repo "rev-parse" "HEAD"))))
            (gptel-runner-put run 'commits
                              (append (gptel-runner-get run 'commits) (list (cons repo head))))
            (unless (and (equal tree (string-trim (myproject/pir-git repo "rev-parse" "HEAD^{tree}")))
                         (equal (plist-get state :head)
                                (string-trim (myproject/pir-git repo "rev-parse" "HEAD^"))))
              (error "Commit %s did not match the reviewed candidate in %s; inspect manually" head repo))
            ;; Reconcile just the committed entries in the real index. This is
            ;; a path-only index operation; it does not change the worktree or HEAD.
            (apply #'myproject/pir-git repo "restore" "--source" head "--staged" "--" paths)))))
    (gptel-runner-get run 'commits)))

(defun myproject/pir-brief (run node)
  (let ((completed (gptel-runner-iteration run 'review-cycle)))
    (format "Goal: %s\nWorkspace: %s\n%s\n"
            (gptel-runner-run-goal run) (gptel-runner-node-workspace run node)
            (if (eq (gptel-runner-node-id node) 'summarize)
                (format "Completed rounds: %d" completed)
              (format "Round: %d\nIf you cannot resolve a blocker, ask the user how to proceed before stopping or handing off." (1+ completed))))))

(defun myproject/plan-prompt (run node)
  (concat (myproject/pir-brief run node)
          (format "Prior accepted plan: %S\nMaterial review findings: %S\nRecorded decisions: %S\n"
                  (gptel-runner-get run 'accepted-plan) (gptel-runner-get run 'review)
                  (gptel-runner-decisions run))
          "Follow the applicable AGENTS.md for each affected scope. Draft the smallest actionable change with acceptance criteria, required verification and dependency order. On replan, include still-in-scope work from earlier rounds. Do not edit files.\n"
          "Before handing off any new or replacement plan, call Skill with skill=review-plan (explicitly requested by the user). Review the draft within this planning step: follow the skill's read-only review procedure, launch its Regression, Security, and Standards researcher workers in parallel, and wait for all three reports. Keep review and revision distinct: once the review reports its findings, resume your planner role and revise the plan text and proposed paths to address verified findings. Settle consequential changes to scope, contracts, compatibility, or prior decisions with the user. Recheck the affected review areas if the revisions materially change the plan.\n"
          "Take verification requirements from the user and the affected project's instructions or documented workflow. List only checks that must happen before the planned edits, why they are prerequisites, and which result would invalidate the plan. List post-edit checks separately. Do not invent prerequisite checks, assume a toolchain, or search machine-local caches by default. You and the read-only reviewers do not execute builds or preflight commands.\n"
          "Send only the final plan via RunnerHandoff JSON: status ready means reviewed and ready for preflight, not permission to edit. If a settled design depends on a fact that the execution step can check, specify what to verify and when to stop, and hand off as ready. An unchecked prerequisite or historical error is not itself a blocker. Use blocked for an unresolved decision requiring user input, an established obstacle that preflight cannot resolve, or incomplete plan review. In plan, include the rationale and a brief summary of the review and resulting changes (or blockers). Keep paths as explicit workspace-relative files (no directories or globs), and commit as true unless the user opted out. Never hand off an unreviewed draft as ready."))

(defun myproject/preflight-prompt (run node)
  (concat (myproject/pir-brief run node)
          (format "Accepted plan: %S\nAffected paths and repository roots (nil means shared/non-Git): %S\nRecorded decisions: %S\n"
                  (gptel-runner-get run 'accepted-plan) (gptel-runner-get run 'targets)
                  (gptel-runner-decisions run))
          "Run only the pre-edit checks required by the accepted plan or applicable project instructions, using the affected project's documented commands and environment. If none apply, return pass and say so without running unrelated diagnostics. You may run commands that write only to normal build-output and tool-managed cache locations. Do not edit source, configuration, or tracked files; do not stage, stash, commit, deploy, or modify external systems. Use only authorized access without exposing secrets. Leave post-edit checks to implementation.\n"
          "Use current project-tool results. Do not treat missing cache entries, old logs, or historical failures as evidence of a current blocker. If a required check needs a prerequisite, try the project's documented, authorized way to obtain it before stopping. Defer advisory or post-edit checks; do not turn them into preflight gates. Do not silently downgrade required checks or change accepted scope.\n"
          "Send RunnerHandoff JSON: status pass when all applicable pre-edit requirements are satisfied (or none apply); otherwise return blocked only for a required check that currently fails, a concrete prerequisite that cannot be obtained or checked within the available authorization, or evidence that invalidates an accepted decision. In report, record actual commands and results or the exact obstacle, why it prevents safe progress, and what would unblock it."))

(defun myproject/implementation-prompt (run node)
  (concat (myproject/pir-brief run node)
          (format "Accepted plan: %S\nValidated paths and their repo roots (nil means shared/non-Git): %S\nStarting Git state: %S\nPre-edit verification: %S\nPrevious review: %S\nRecorded decisions: %S\n"
                  (gptel-runner-get run 'accepted-plan) (gptel-runner-get run 'targets)
                  (myproject/pir-task-baselines run) (gptel-runner-get run 'preflight)
                  (gptel-runner-get run 'review) (gptel-runner-decisions run))
          "Implement only the accepted scope and run the required checks. Use TDD where it fits. Ask the user about unresolved consequential choices. Do not silently expand scope. Do not commit, push, or stage task edits. For one repo work directly. For multiple repos load the managed-discussions skill; open one Discussion per affected repo using its real checkout as directory, no worktree, and an implementation-capable gptel-agent preset. Start independent repos in parallel with no fixed discussion-count cap; sequence actual dependencies. Reuse an existing discussion on revisions when available. Give each child a self-contained assignment with its paths, baseline, accepted contracts, dependencies and mandatory checks. Keep one writer per repo; you own shared non-Git paths. Do not allow children to commit, push, or spawn another layer of repo writers. Require DiscussionReport with changed paths, checks and results, contract changes, and blockers. Use DiscussionControl to coordinate and verify settled work; silence is not success. Verify the combined changes and cross-repo behavior. If delegation is unavailable, work directly where safe; never take over from a started child until it has stopped editing and you have inspected its effects.\n"
          "Preserve unrelated changes. Before handoff, verify that any pre-existing work you changed, including untracked files, was safely restored or explicitly adopted for review. Adopt only clearly related work. Ask if unsure. Only if unrelated work obstructs implementation or required checks, you may use a targeted named stash with explicit literal paths. Before stashing, verify you can preserve staged and untracked work and restore safely; otherwise ask. Record the exact stash object ID immediately in the chat and report, and restore without dropping until restoration (including index state) is confirmed. After confirming restoration, remove only the exact stash you created; do not touch pre-existing stash entries. Never use a broad stash, reset, or clean to recover. If restoration conflicts, ask the user how to proceed, identifying the stash and affected paths. Do not commit.\n"
          "Send RunnerHandoff JSON with report (changes, tests with actual results and limits, integration, and any stash/restoration details) and adopted (workspace-relative paths whose existing edits are explicitly proposed for inclusion; [] if none). Include unrestored_stashes as an array of repo and exact stash references still needing restoration ([] if none). A file containing unrelated hunks is not safe to adopt wholesale."))

(defun myproject/review-prompt (run node)
  (concat (myproject/pir-brief run node)
          (format "Commit repository IDs: %s\n"
                  (json-serialize (vconcat (mapcar #'car (myproject/pir-commit-targets run)))))
          "On pass, write one commit_messages entry per listed ID. Copy the ID exactly into repo. Read the actual reviewed diff for that repository and follow its commit conventions. Write a concise, specific subject naming the behavior changed. Use the body to explain why it changed or a non-obvious constraint, or an empty string if the subject suffices. Preserve a relevant ticket reference when supplied. Omit run IDs, generic summaries and claims about other repositories. For revise, blocked, or no listed IDs, return commit_messages as []. Do not stage or commit anything.\n"
          (format "Accepted plan and acceptance criteria: %S\nBaseline: %S\nObserved candidate paths and fingerprints: %S\nExplicitly adopted paths: %S\nPreflight: %S\nImplementation report: %S\n"
                  (gptel-runner-get run 'accepted-plan) (myproject/pir-task-baselines run)
                  (gptel-runner-get run 'observed) (gptel-runner-get run 'adopted)
                  (gptel-runner-get run 'preflight) (gptel-runner-get run 'implementation))
          "The complete change set for this review consists of :selected files in each repository and :shared non-Git targets. Limit Git diffs and status to those paths. Ignore all other working-tree and index changes, including build outputs. Do not inventory, classify, or block on them. Independently inspect the selected working-tree files against HEAD, including staged changes and new files. Verify adopted changes are related and no unrelated hunks are included. Flag missing work required by the ticket. Verify applicable AGENTS.md and mandatory checks per affected scope. Review the exact candidate (working-tree versions, not only the index), including cross-repo compatibility. Do not write. For this workflow, replace the fixed five-specialist routine with risk-based delegation: review small changes directly; delegate only relevant aspects for high-risk changes. Return JSON via RunnerHandoff. Pass requires requirements_verified=true and no issue except severity suggestion; use route none. For fixable findings use revise and route fix; use revise and route replan only for changes to accepted decisions, public contracts, or scope. Use blocked/none for missing external prerequisites or unavailable required verification. State evidence and uncertainty; do not treat a developer report as proof."))

(defun myproject/pir-commit-records (run)
  "Include the subject Git recorded in RUN, even if a hook edited it."
  (cl-loop for (repo . hash) in (gptel-runner-get run 'commits)
           collect (list :repo repo :hash hash
                         :subject (ignore-errors
                                    (string-trim-right
                                     (myproject/pir-git repo "show" "-s" "--no-show-signature"
                                                        "--format=%s" hash "--"))))))

(defun myproject/summarizer-prompt (run node)
  (concat (myproject/pir-brief run node)
          "For each completed commit, include its repository, hash and recorded Git subject when available. Do not list proposed messages as completed commits.\n"
          (format "Body outcome: %S\nCandidate plan: %S\nAccepted plan: %S\nPre-edit verification: %S\nRound status: %S\nScope blocker: %S\nObserved scope/changes: %S\nLatest implementation: %S\nLatest review: %S\nRound outputs: %S\nDecision log: %S\nCompleted commits (including partial delivery): %S\n"
                  (plist-get (gptel-runner-finalization-outcome run) :body)
                  (gptel-runner-get run 'candidate-plan) (gptel-runner-get run 'accepted-plan)
                  (gptel-runner-get run 'preflight) (gptel-runner-get run 'round-status) (gptel-runner-get run 'scope-blocker)
                  (gptel-runner-get run 'observed)
                  (gptel-runner-get run 'implementation) (gptel-runner-get run 'review)
                  (gptel-runner-get run 'history) (gptel-runner-decisions run)
                  (myproject/pir-commit-records run))
          "These are partial records, not a complete conversation. Report the actual outcome, evidence, changes and checks per repo, separately listing non-Git changes, unresolved issues, and any unrestored stash or commit failure. If scope checks prevented review, state that explicitly. Verify live state read-only if needed. Leave unknown rationale unknown. Return the Org document via RunnerHandoff; do not write into the source workspace."))

(defun myproject/pir-publish (run _node)
  (gptel-runner-write-artifact run "engineering-task-record.org"
                               (gptel-runner-get run 'final-report) "text/org"))

(gptel-runner-defworkflow plan-implement-review
    (:max-requests 240 :max-calls 64 :max-concurrency 2 :max-duration 14400)
  (gptel-runner-finalize
   :id 'delivery-report :max-duration 1200 :max-calls 3 :max-requests 30
   :on-budget-exhausted 'defer
   :body
   (gptel-runner-sequence
    :id 'delivery
    (gptel-runner-elisp-step :id 'initialize :function #'myproject/pir-initialize)
    (gptel-runner-repeat-until
     :id 'review-cycle :max 8 :until #'myproject/pir-passed-p
     :stop-when #'myproject/pir-blocked-p :progress-key #'myproject/pir-progress
     :collect-keys '(candidate-plan plan-status preflight implementation observed review round-status)
     :save-history-as 'history
     :body
     (gptel-runner-sequence
      :id 'review-round
      (gptel-runner-branch
       :id 'plan-or-reuse :predicate #'myproject/pir-needs-plan-p
       :then (gptel-runner-sequence
              :id 'prepare-plan
              (gptel-runner-agent-step :id 'plan :agent 'plan
                                       :prompt #'myproject/plan-prompt :save-as 'candidate-plan)
              (gptel-runner-elisp-step :id 'baseline :function #'myproject/pir-accept-plan
                                       :save-as 'plan-status)))
      (gptel-runner-branch
       :id 'preflight-gate :predicate #'myproject/pir-needs-preflight-p
       :then (gptel-runner-agent-step :id 'preflight :agent 'preflight
                                    :prompt #'myproject/preflight-prompt :save-as 'preflight))
      (gptel-runner-branch
       :id 'implementation-gate :predicate #'myproject/pir-implementable-p
       :then (gptel-runner-sequence
              :id 'implementation-and-review
              (gptel-runner-agent-step :id 'implement :agent 'dev
                                       :prompt #'myproject/implementation-prompt :save-as 'implementation)
              (gptel-runner-elisp-step :id 'scope-check :function #'myproject/pir-observe-round
                                       :save-as 'observed)
              (gptel-runner-branch
               :id 'review-gate :predicate #'myproject/pir-reviewable-p
               :then (gptel-runner-agent-step :id 'review :agent 'review
                                             :prompt #'myproject/review-prompt :save-as 'review))))
      (gptel-runner-elisp-step :id 'round-result :function #'myproject/pir-round-result
                               :save-as 'round-status)))
    (gptel-runner-elisp-step :id 'commit :function #'myproject/pir-deliver :workspace-mode 'write))
   :finally
   (gptel-runner-sequence
    :id 'report
    (gptel-runner-agent-step :id 'summarize :agent 'summarizer
                             :prompt #'myproject/summarizer-prompt :save-as 'final-report)
    (gptel-runner-elisp-step :id 'publish :function #'myproject/pir-publish
                             :save-as 'report-artifact))))

;; (gptel-runner-start 'plan-implement-review :goal "Describe the task"
;;                     :workspace "/path/to/project/" :allow-writes t :persist t)
;; Optional hard commit opt-out: :inputs '((commit . :false))
