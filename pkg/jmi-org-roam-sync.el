;;; jmi-org-roam-sync.el --- Keep org-roam notes in sync via git  -*- lexical-binding: t; -*-

;;; Commentary:
;;; Treats the org-roam notes directory as a git working tree backed
;;; by a remote (e.g. a private GitHub repo), so notes can be shared
;;; between machines without Dropbox/iCloud.  Git is driven through
;;; Magit, so every command shows up in the repo's Magit process
;;; buffer (`$' from `jmi/org-roam-sync-status').
;;;
;;; Setup: set `jmi/org-roam-sync-remote-url', then run
;;; `jmi/org-roam-sync-init' once on the machine that has the notes;
;;; it seeds the (empty) remote.  On another machine whose notes
;;; directory is missing or empty, `jmi/org-roam-sync-now' clones.
;;;
;;; The notes directory can also be synced by iCloud, so the git
;;; directory is `.git.nosync' (iCloud skips `.nosync' items), with
;;; `.git' a pointer file to it.  Other Macs then receive only the
;;; pointer, which dangles there.  Such a directory is an iCloud
;;; mirror and is left alone, since a second git writer on
;;; iCloud-synced files would fight the first.
;;;
;;; Hook up:
;;; - `jmi/org-roam-sync-after-save' to `after-save-hook': saving a
;;;   note commits it right away, arms a sync for when Emacs has been
;;;   idle for `jmi/org-roam-sync-push-idle-delay', and arms a
;;;   commit-and-push on exit;
;;; - `jmi/org-roam-sync-maybe-pull' to `org-roam-find-file-hook' and
;;;   as `:before' advice on `org-roam-node-find': syncs if the last
;;;   fetch is older than `jmi/org-roam-sync-pull-interval'.
;;; `jmi/org-roam-sync-now' syncs on demand.
;;;
;;; A commit is: git add -A; git commit --no-verify if anything is
;;; staged.  A sync is: a commit; git pull --rebase --autostash; git
;;; push if ahead.  After remote changes land, Magit refreshes (which
;;; auto-reverts note buffers under `magit-auto-revert-mode') and the
;;; org-roam DB is re-synced from a timer, outside the git chain.  A
;;; failed pull that leaves no rebase behind (offline) ends the sync,
;;; noting it in *Messages*; a conflicting rebase is aborted, automatic
;;; syncing pauses, and a warning is shown.  Run
;;; `jmi/org-roam-sync-now' after resolving to resume.
;;;
;;; Each step is one Magit git process, and the next step starts from
;;; its sentinel.  Whether a commit or sync is in progress is read off
;;; the current process (`jmi/org-roam-sync--process') rather than
;;; kept in a flag, so nothing can be left "running": if a chain dies
;;; without finishing (e.g. `C-g' at a prompt), the next request says
;;; so in *Messages* and starts afresh.
;;;
;;; Automatic commits and syncs run quietly: Magit's echo-area and
;;; mode-line error reporting and its saving of modified note buffers
;;; are suppressed, and ssh runs in BatchMode, so nothing prompts
;;; mid-typing.  `jmi/org-roam-sync-now' reports normally and lets
;;; Magit handle passphrase prompts.  The hooks load this package on
;;; any save; Magit is loaded on the first save of a note.

;;; Code:

(require 'seq)

(defvar magit-inhibit-refresh)
(defvar magit-process-display-mode-line-error)
(defvar magit-save-repository-buffers)
(defvar magit-auto-revert-mode)

(declare-function magit-run-git-async "magit-process")
(declare-function magit-process-sentinel "magit-process")
(declare-function magit-call-git "magit-process")
(declare-function magit-process-buffer "magit-process")
(declare-function magit-git-string "magit-git")
(declare-function magit-get "magit-git")
(declare-function magit-rev-parse "magit-git")
(declare-function magit-get-upstream-branch "magit-git")
(declare-function magit-anything-staged-p "magit-git")
(declare-function magit-rebase-in-progress-p "magit-sequence")
(declare-function magit-status-setup-buffer "magit-status")
(declare-function magit-turn-on-auto-revert-mode-if-desired "magit-autorevert")
(declare-function org-roam-db-sync "org-roam-db")

(defgroup jmi-org-roam-sync nil
  "Sync org-roam notes via a git remote."
  :group 'org)

(defcustom jmi/org-roam-sync-directory nil
  "Notes directory to keep in sync.
When nil, use `org-roam-directory'."
  :type '(choice (const :tag "Use org-roam-directory" nil) directory)
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-remote-url nil
  "URL of the git remote, e.g. git@github.com:user/notes.git."
  :type '(choice (const nil) string)
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-remote-name "origin"
  "Name of the git remote."
  :type 'string
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-branch "main"
  "Branch to sync."
  :type 'string
  :group 'jmi-org-roam-sync)

(defconst jmi/org-roam-sync--git-dir-name ".git.nosync"
  "Name of the git directory inside the notes directory.
iCloud doesn't sync items ending in `.nosync'; `.git' is a pointer
file to this directory.")

(defcustom jmi/org-roam-sync-push-idle-delay 300
  "Seconds Emacs must be idle before syncing committed notes.
Saving a note arms this; see `run-with-idle-timer'."
  :type 'number
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-pull-interval (* 12 60 60)
  "Minimum seconds between pulls triggered by `jmi/org-roam-sync-maybe-pull'."
  :type 'number
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-gitignore
  '("*~" ".#*" "\\#*#" ".DS_Store")
  "Patterns written to .gitignore by `jmi/org-roam-sync-init'."
  :type '(repeat string)
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-commit-message-function
  #'jmi/org-roam-sync-default-commit-message
  "Function of no arguments returning the auto-commit message."
  :type 'function
  :group 'jmi-org-roam-sync)

(defcustom jmi/org-roam-sync-after-pull-hook nil
  "Hook run after remote changes have been applied to the notes."
  :type 'hook
  :group 'jmi-org-roam-sync)

(defvar jmi/org-roam-sync--process nil
  "The git process of the current or most recent commit or sync.
Its properties record the chain's progress: `jmi-op' (`commit' or
`sync'), `jmi-step' (git subcommand), `jmi-sentinel-ran' once its
sentinel has started, and `jmi-done' once the chain has finished.")

(defvar jmi/org-roam-sync--in-step nil
  "Non-nil while starting a chain or running a step's sentinel.
Covers prompts (e.g. Magit offering to save buffers) where no live
process exists yet or any more.  Only ever let-bound, so it can't
outlive the code it covers.")

(defvar jmi/org-roam-sync--quiet t
  "Non-nil if the current operation was not started interactively.
Only ever let-bound; each git process carries the value it was
started with into its sentinel.")

(defvar jmi/org-roam-sync--pending nil
  "Operation (`commit' or `sync') requested while one was running.")

(defvar jmi/org-roam-sync--pending-interactive nil
  "Non-nil if the pending operation was requested interactively.")

(defvar jmi/org-roam-sync--blocked nil
  "Non-nil (a reason string) if syncing is paused awaiting manual fix.")

(defvar jmi/org-roam-sync--push-timer nil
  "Idle timer armed by saving a note, or nil.")

(defvar jmi/org-roam-sync--last-pull-attempt nil
  "Time of the last pull started by `jmi/org-roam-sync-maybe-pull'.
Covers failed (e.g. offline) attempts, which leave FETCH_HEAD alone.")

(defun jmi/org-roam-sync-default-commit-message ()
  "Return a commit message naming this host and the current time."
  (format "Sync from %s at %s"
          (system-name) (format-time-string "%F %T %z")))

(defun jmi/org-roam-sync--dir ()
  "Return the expanded notes directory, with trailing slash."
  (let ((dir (or jmi/org-roam-sync-directory
                 (bound-and-true-p org-roam-directory)
                 (user-error "Set `jmi/org-roam-sync-directory'"))))
    (file-name-as-directory (expand-file-name dir))))

(defun jmi/org-roam-sync--state ()
  "Return the notes directory's state: `repo', `mirror' or nil.
`mirror' means `.git' is a pointer file whose target is missing, i.e.
an iCloud copy of a repo whose git directory lives on another Mac.
Deliberately doesn't use Magit, so the hooks don't load it."
  (let* ((dir (jmi/org-roam-sync--dir))
         (dotgit (expand-file-name ".git" dir)))
    (cond
     ((file-directory-p dotgit) 'repo)
     ((file-exists-p dotgit)
      (let ((gitdir (with-temp-buffer
                      (insert-file-contents dotgit)
                      (when (looking-at "gitdir: *\\(.*\\)$")
                        (match-string 1)))))
        (if (and gitdir (file-directory-p (expand-file-name gitdir dir)))
            'repo
          'mirror))))))

(defun jmi/org-roam-sync--repo-p ()
  "Return non-nil if the notes directory is a usable git work tree."
  (eq (jmi/org-roam-sync--state) 'repo))

(defun jmi/org-roam-sync--git-dir ()
  "Return the notes repo's git directory."
  (expand-file-name jmi/org-roam-sync--git-dir-name (jmi/org-roam-sync--dir)))

(defun jmi/org-roam-sync--git-dir-arg ()
  "Return the `--separate-git-dir' argument for init/clone."
  (concat "--separate-git-dir=" (jmi/org-roam-sync--git-dir)))

(defun jmi/org-roam-sync--upstream ()
  "Return the upstream ref, e.g. origin/main."
  (concat jmi/org-roam-sync-remote-name "/" jmi/org-roam-sync-branch))

(defun jmi/org-roam-sync--environment ()
  "Return `process-environment' for git commands.
Quiet syncs run from timers with nowhere to answer a prompt, so they
disable git and ssh prompting.  The ssh timeouts bound how long a
stalled push can hold up `kill-emacs'."
  (append (list "GIT_LITERAL_PATHSPECS=1"
                (concat "GIT_SSH_COMMAND=ssh -o ConnectTimeout=15 \
-o ServerAliveInterval=5 -o ServerAliveCountMax=3"
                        (when jmi/org-roam-sync--quiet " -o BatchMode=yes")))
          (when jmi/org-roam-sync--quiet
            (list "GIT_TERMINAL_PROMPT=0"))
          process-environment))

(defmacro jmi/org-roam-sync--with-repo (&rest body)
  "Run BODY in the notes directory with Magit loaded and set up for syncing.
For quiet syncs, suppress Magit's echo-area and mode-line reporting,
and its offer to save modified note buffers before running git."
  (declare (indent 0) (debug t))
  `(progn
     (require 'magit)
     (let* ((default-directory (jmi/org-roam-sync--dir))
            (process-environment (jmi/org-roam-sync--environment))
            (inhibit-message (or inhibit-message jmi/org-roam-sync--quiet))
            (magit-process-display-mode-line-error
             (and (not jmi/org-roam-sync--quiet)
                  magit-process-display-mode-line-error))
            (magit-save-repository-buffers
             (and (not jmi/org-roam-sync--quiet)
                  magit-save-repository-buffers)))
       ,@body)))

(defun jmi/org-roam-sync--busy-p ()
  "Return non-nil if a commit or sync is in progress.
Read off `jmi/org-roam-sync--process', so it can't get stuck.  A
chain whose process has exited and whose sentinel ran without
finishing the chain (e.g. `C-g' at a prompt) is reported and treated
as idle."
  (let ((proc jmi/org-roam-sync--process))
    (cond
     (jmi/org-roam-sync--in-step t)
     ((not (processp proc)) nil)
     ((process-live-p proc) t)
     ;; Exited, but Emacs hasn't run its sentinel yet.
     ((not (process-get proc 'jmi-sentinel-ran)) t)
     ((process-get proc 'jmi-done) nil)
     (t
      (process-put proc 'jmi-done t)
      (message "jmi-org-roam-sync: %s died after git %s (exit %s); \
starting afresh"
               (process-get proc 'jmi-op) (process-get proc 'jmi-step)
               (process-exit-status proc))
      nil))))

(defun jmi/org-roam-sync--git (args callback &optional refresh directory)
  "Run git with ARGS asynchronously via Magit in the notes directory.
The process becomes `jmi/org-roam-sync--process', carrying the
previous step's `jmi-op' when called from a step.  When it exits, call
CALLBACK with the exit status, with `jmi/org-roam-sync--quiet' as it
is now.  Magit refreshes its
buffers afterwards, auto-reverting note buffers, only if REFRESH is
non-nil.  If DIRECTORY is non-nil, run there instead."
  (let ((quiet jmi/org-roam-sync--quiet)
        (op (and (processp jmi/org-roam-sync--process)
                 jmi/org-roam-sync--in-step
                 (process-get jmi/org-roam-sync--process 'jmi-op))))
    (jmi/org-roam-sync--with-repo
      ;; Start from a temp buffer so Magit's post-process refresh
      ;; targets the notes repo rather than whatever buffer is current.
      (let ((default-directory (or directory default-directory)))
        (with-temp-buffer
          (let* ((magit-inhibit-refresh (not refresh))
                 (process (magit-run-git-async args)))
            (process-put process 'jmi-op op)
            (process-put process 'jmi-step (car args))
            (setq jmi/org-roam-sync--process process)
            (set-process-sentinel
             process
             (lambda (proc event)
               (when (memq (process-status proc) '(exit signal))
                 (process-put proc 'jmi-sentinel-ran t)
                 (let ((jmi/org-roam-sync--in-step t)
                       (jmi/org-roam-sync--quiet quiet))
                   ;; Errors in a sentinel are swallowed; end the
                   ;; chain properly instead.  `quit' is only
                   ;; possible at a prompt, sentinels inhibit it
                   ;; otherwise.
                   (condition-case err
                       (progn
                         (let ((inhibit-message (or inhibit-message quiet))
                               (magit-process-display-mode-line-error
                                (and (not quiet)
                                     magit-process-display-mode-line-error))
                               (magit-save-repository-buffers
                                (and (not quiet)
                                     magit-save-repository-buffers)))
                           (magit-process-sentinel proc event))
                         (funcall callback (process-exit-status proc)))
                     (error
                      (jmi/org-roam-sync--finish
                       (format "Sync error: %s"
                               (error-message-string err))))
                     (quit
                      (message "jmi-org-roam-sync: interrupted")
                      (jmi/org-roam-sync--finish)))))))
            process))))))

(defun jmi/org-roam-sync--finish (&optional blocked-reason)
  "End the current operation, pausing with BLOCKED-REASON if non-nil.
Then start any pending operation."
  (when (processp jmi/org-roam-sync--process)
    (process-put jmi/org-roam-sync--process 'jmi-done t))
  (when blocked-reason
    (setq jmi/org-roam-sync--blocked blocked-reason)
    (display-warning 'jmi-org-roam-sync
                     (format "%s; syncing paused.  Fix it via \
`jmi/org-roam-sync-status', then run `jmi/org-roam-sync-now'."
                             blocked-reason)))
  (when (and jmi/org-roam-sync--pending (not jmi/org-roam-sync--blocked))
    (let ((op jmi/org-roam-sync--pending)
          (jmi/org-roam-sync--quiet
           (not jmi/org-roam-sync--pending-interactive)))
      (setq jmi/org-roam-sync--pending nil
            jmi/org-roam-sync--pending-interactive nil)
      (jmi/org-roam-sync--start op))))

(defun jmi/org-roam-sync--refresh-after-pull ()
  "Re-sync the org-roam DB and run `jmi/org-roam-sync-after-pull-hook'.
Note buffers are reverted by Magit's refresh, not here.  Run from a
timer after the pull step, outside its sentinel, so it doesn't hold up
the chain."
  (when (featurep 'org-roam)
    (org-roam-db-sync))
  (run-hooks 'jmi/org-roam-sync-after-pull-hook))

(defun jmi/org-roam-sync--start (op)
  "Start OP: `commit' commits; `sync' also pulls and pushes.
Uses the current `jmi/org-roam-sync--quiet'."
  ;; Busy until the first process exists, e.g. while Magit asks to
  ;; save buffers before starting it.
  (let ((jmi/org-roam-sync--in-step t))
    (condition-case err
        (if (jmi/org-roam-sync--with-repo (magit-rebase-in-progress-p))
            (jmi/org-roam-sync--finish "A rebase is in progress")
          (jmi/org-roam-sync--commit op))
      (error
       (jmi/org-roam-sync--finish
        (format "Sync error: %s" (error-message-string err)))))))

(defun jmi/org-roam-sync--commit (op)
  "Commit all changes as the first step of OP.
For a `sync', pull afterwards."
  (let ((then (if (eq op 'sync)
                  #'jmi/org-roam-sync--pull
                #'jmi/org-roam-sync--finish)))
    (process-put
     (jmi/org-roam-sync--git
      '("add" "-A")
      (lambda (status)
        (cond
         ((not (eq 0 status))
          (jmi/org-roam-sync--finish "git add failed"))
         ((jmi/org-roam-sync--with-repo (magit-anything-staged-p))
          (jmi/org-roam-sync--git
           (list "commit" "-q" "--no-verify" "-m"
                 (funcall jmi/org-roam-sync-commit-message-function))
           (lambda (status)
             (if (eq 0 status)
                 (funcall then)
               (jmi/org-roam-sync--finish "git commit failed")))))
         (t
          (funcall then)))))
     'jmi-op op)))

(defun jmi/org-roam-sync--pull ()
  "Pull with rebase from the remote, then push."
  (let ((before (jmi/org-roam-sync--with-repo (magit-rev-parse "HEAD"))))
    (jmi/org-roam-sync--git
     ;; --autostash covers a note saved after our commit step.
     (list "pull" "-q" "--rebase" "--autostash"
           jmi/org-roam-sync-remote-name jmi/org-roam-sync-branch)
     (lambda (status)
       (cond
        ((and (not (eq 0 status))
              (jmi/org-roam-sync--with-repo (magit-rebase-in-progress-p)))
         (jmi/org-roam-sync--git
          '("rebase" "--abort")
          (lambda (_status)
            (jmi/org-roam-sync--finish
             "Notes conflict with the remote (rebase aborted)"))
          t))
        ((not (eq 0 status))
         ;; No rebase left behind, so the fetch failed: most likely
         ;; offline.  Local commits are safe; try again later.
         (let ((inhibit-message jmi/org-roam-sync--quiet))
           (message "jmi-org-roam-sync: pull failed (offline?); see %s"
                    (buffer-name (magit-process-buffer t))))
         (jmi/org-roam-sync--finish))
        (t
         (unless (equal before
                        (jmi/org-roam-sync--with-repo (magit-rev-parse "HEAD")))
           (run-at-time 0 nil #'jmi/org-roam-sync--refresh-after-pull))
         (jmi/org-roam-sync--push))))
     t)))

(defun jmi/org-roam-sync--push ()
  "Push to the remote if there are local commits."
  (let ((ahead (jmi/org-roam-sync--with-repo
                 (magit-git-string "rev-list" "--count"
                                   (concat (jmi/org-roam-sync--upstream)
                                           "..HEAD")))))
    (if (or (null ahead) (zerop (string-to-number ahead)))
        (jmi/org-roam-sync--finish)
      (jmi/org-roam-sync--git
       (list "push" "-q" jmi/org-roam-sync-remote-name
             (concat "HEAD:" jmi/org-roam-sync-branch))
       (lambda (status)
         ;; A rejected push means the remote moved since our pull;
         ;; the next sync rebases and retries.
         (unless (eq 0 status)
           (let ((inhibit-message jmi/org-roam-sync--quiet))
             (message "jmi-org-roam-sync: push failed, will retry")))
         (jmi/org-roam-sync--finish))))))

;;;###autoload
(defun jmi/org-roam-sync-now (&optional interactive)
  "Commit, pull and push the notes directory now.
If the notes directory is missing or empty, clone the remote into it.
When called interactively (INTERACTIVE non-nil), report progress and
errors, allow passphrase prompts, and clear a paused state left by an
earlier conflict."
  (interactive (list t))
  (when (and interactive jmi/org-roam-sync--blocked)
    (setq jmi/org-roam-sync--blocked nil))
  (let ((dir (jmi/org-roam-sync--dir))
        (state (jmi/org-roam-sync--state)))
    (cond
     ((eq state 'repo)
      (jmi/org-roam-sync--run interactive))
     ((not interactive)
      nil)
     ((eq state 'mirror)
      (user-error "%s is an iCloud mirror of a repo on another Mac" dir))
     ((or (not (file-directory-p dir)) (directory-empty-p dir))
      (jmi/org-roam-sync--clone))
     (t
      (user-error "%s isn't a git repo yet; run `jmi/org-roam-sync-init' \
to seed the remote from it" dir)))))

(defun jmi/org-roam-sync--run (interactive &optional op)
  "Start OP (default `sync') on the notes repo.
Queue it if an operation is already running; do nothing if paused.
INTERACTIVE is as for `jmi/org-roam-sync-now'."
  (let ((op (or op 'sync)))
    (cond
     (jmi/org-roam-sync--blocked
      nil)
     ((jmi/org-roam-sync--busy-p)
      ;; A queued sync also commits, so it covers a queued commit.
      (unless (eq jmi/org-roam-sync--pending 'sync)
        (setq jmi/org-roam-sync--pending op))
      (when interactive
        (setq jmi/org-roam-sync--pending-interactive t)
        (message "jmi-org-roam-sync: queued behind the current %s"
                 (if (processp jmi/org-roam-sync--process)
                     (process-get jmi/org-roam-sync--process 'jmi-op)
                   "operation"))))
     (t
      (let ((jmi/org-roam-sync--quiet (not interactive)))
        (jmi/org-roam-sync--start op))))))

;;;###autoload
(defun jmi/org-roam-sync-maybe-pull (&rest _)
  "Sync if the last fetch is older than `jmi/org-roam-sync-pull-interval'.
For `org-roam-find-file-hook' and as `:before' advice on
`org-roam-node-find'; ignores any arguments."
  (when (and (jmi/org-roam-sync--repo-p)
             (not (jmi/org-roam-sync--busy-p)))
    (let* ((fetch-head (expand-file-name "FETCH_HEAD" (jmi/org-roam-sync--git-dir)))
           (last (max (if (file-exists-p fetch-head)
                          (float-time (file-attribute-modification-time
                                       (file-attributes fetch-head)))
                        0)
                      (or jmi/org-roam-sync--last-pull-attempt 0))))
      (when (> (- (float-time) last) jmi/org-roam-sync-pull-interval)
        (setq jmi/org-roam-sync--last-pull-attempt (float-time))
        (jmi/org-roam-sync--run nil)))))

;;;###autoload
(defun jmi/org-roam-sync-status ()
  "Show the notes repo in Magit."
  (interactive)
  (require 'magit)
  (magit-status-setup-buffer (jmi/org-roam-sync--dir)))

(defun jmi/org-roam-sync--call-git-or-error (&rest args)
  "Run git with ARGS synchronously via Magit; signal on failure."
  (unless (eq 0 (apply #'magit-call-git args))
    (user-error "git %s failed; see %s"
                (string-join (flatten-tree args) " ")
                (buffer-name (magit-process-buffer t)))))

;;;###autoload
(defun jmi/org-roam-sync-init ()
  "Seed the empty remote from this machine's notes.
Run once, on the machine that has the notes.  Creates the repo,
writes a .gitignore, commits everything and pushes.  Safe to re-run
if an earlier attempt failed partway through."
  (interactive)
  (unless jmi/org-roam-sync-remote-url
    (user-error "Set `jmi/org-roam-sync-remote-url' first"))
  (let ((dir (jmi/org-roam-sync--dir))
        (jmi/org-roam-sync--quiet nil))
    (pcase (jmi/org-roam-sync--state)
      ('mirror
       (user-error "%s is an iCloud mirror of a repo on another Mac" dir))
      ((guard (not (file-directory-p dir)))
       (user-error "%s doesn't exist; nothing to seed" dir)))
    (jmi/org-roam-sync--with-repo
      (when (and (jmi/org-roam-sync--repo-p) (magit-get-upstream-branch))
        (user-error "%s is already set up; use `jmi/org-roam-sync-now'" dir))
      (unless (yes-or-no-p (format "Commit %s and push it to %s? "
                                   dir jmi/org-roam-sync-remote-url))
        (user-error "Aborted"))
      (unless (jmi/org-roam-sync--repo-p)
        (jmi/org-roam-sync--call-git-or-error
         "init" "-q" "-b" jmi/org-roam-sync-branch
         (jmi/org-roam-sync--git-dir-arg)))
      (let ((gitignore (expand-file-name ".gitignore" dir)))
        (unless (file-exists-p gitignore)
          (with-temp-file gitignore
            (insert (string-join
                     (append jmi/org-roam-sync-gitignore
                             (list (concat "/" jmi/org-roam-sync--git-dir-name "/")))
                     "\n")
                    "\n"))))
      (unless (magit-get "remote" jmi/org-roam-sync-remote-name "url")
        (jmi/org-roam-sync--call-git-or-error
         "remote" "add" jmi/org-roam-sync-remote-name
         jmi/org-roam-sync-remote-url))
      (jmi/org-roam-sync--call-git-or-error "add" "-A")
      (when (magit-anything-staged-p)
        (jmi/org-roam-sync--call-git-or-error
         "commit" "-q" "-m" "Initial import of org-roam notes"))
      (message "jmi-org-roam-sync: pushing to %s..." jmi/org-roam-sync-remote-url)
      (jmi/org-roam-sync--call-git-or-error
       "push" "-q" "-u" jmi/org-roam-sync-remote-name
       jmi/org-roam-sync-branch)
      ;; Note buffers opened before the repo existed weren't eligible
      ;; for `magit-auto-revert-mode'; turn it on for them now.
      (when (bound-and-true-p magit-auto-revert-mode)
        (dolist (buf (buffer-list))
          (with-current-buffer buf
            (when (and buffer-file-name
                       (string-prefix-p dir (expand-file-name buffer-file-name)))
              (magit-turn-on-auto-revert-mode-if-desired))))))
    (message "jmi-org-roam-sync: %s seeded to %s"
             dir jmi/org-roam-sync-remote-url)))

(defun jmi/org-roam-sync--clone ()
  "Clone the remote into the missing or empty notes directory."
  (when (jmi/org-roam-sync--busy-p)
    (user-error "jmi-org-roam-sync: a clone is already running"))
  (let* ((dir (directory-file-name (jmi/org-roam-sync--dir)))
         (parent (file-name-directory dir))
         (jmi/org-roam-sync--quiet nil)
         (jmi/org-roam-sync--in-step t))
    (make-directory parent t)
    (message "jmi-org-roam-sync: cloning %s into %s..."
             jmi/org-roam-sync-remote-url dir)
    (process-put
     (jmi/org-roam-sync--git
      (list "clone" "-q" "-b" jmi/org-roam-sync-branch
            (jmi/org-roam-sync--git-dir-arg)
            jmi/org-roam-sync-remote-url dir)
      (lambda (status)
        (jmi/org-roam-sync--finish)
        (if (not (eq 0 status))
            (message "jmi-org-roam-sync: clone failed; see %s"
                     (buffer-name (magit-process-buffer t)))
          (run-at-time 0 nil #'jmi/org-roam-sync--refresh-after-pull)
          (message "jmi-org-roam-sync: cloned notes into %s" dir)))
      nil parent)
     'jmi-op 'clone)))

;;;###autoload
(defun jmi/org-roam-sync-after-save ()
  "Commit if the saved buffer is a note; for `after-save-hook'.
Also arms a sync for when Emacs is next idle for
`jmi/org-roam-sync-push-idle-delay', and a commit-and-push on exit."
  (when (and buffer-file-name
             (string-prefix-p (jmi/org-roam-sync--dir)
                              (expand-file-name buffer-file-name))
             (jmi/org-roam-sync--repo-p))
    (add-hook 'kill-emacs-hook #'jmi/org-roam-sync--on-exit)
    (jmi/org-roam-sync--run nil 'commit)
    (unless (timerp jmi/org-roam-sync--push-timer)
      (setq jmi/org-roam-sync--push-timer
            (run-with-idle-timer jmi/org-roam-sync-push-idle-delay nil
                                 #'jmi/org-roam-sync--idle-sync)))))

(defun jmi/org-roam-sync--idle-sync ()
  "Sync once Emacs has been idle; run by `jmi/org-roam-sync--push-timer'."
  (setq jmi/org-roam-sync--push-timer nil)
  (jmi/org-roam-sync-now))

(defun jmi/org-roam-sync--on-exit ()
  "Commit and push outstanding changes synchronously before exiting."
  (when (and (jmi/org-roam-sync--repo-p)
             (not jmi/org-roam-sync--blocked))
    (with-timeout (10 nil)
      (while (jmi/org-roam-sync--busy-p)
        (accept-process-output nil 0.2)))
    (unless (jmi/org-roam-sync--busy-p)
      (let ((jmi/org-roam-sync--quiet t))
        (jmi/org-roam-sync--with-repo
          (magit-call-git "add" "-A")
          (when (magit-anything-staged-p)
            (magit-call-git "commit" "-q" "--no-verify" "-m"
                            (funcall jmi/org-roam-sync-commit-message-function)))
          ;; Don't pull here: a conflict can't be handled while exiting.
          ;; If the remote is ahead the push is rejected and the next
          ;; session's sync rebases and pushes.
          (magit-call-git "push" "-q" jmi/org-roam-sync-remote-name
                          (concat "HEAD:" jmi/org-roam-sync-branch)))))))

(provide 'jmi-org-roam-sync)

;;; jmi-org-roam-sync.el ends here
