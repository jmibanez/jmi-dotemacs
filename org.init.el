;;; org.init.el -- Configuration for org-mode tasks and notes  -*- lexical-binding: t; -*-

;;; Commentary:

;;; I'm trying out org-mode after a hiatus of over a decade; I'll be
;;; seeing if I can use it to maintain a digital copy of notes and
;;; quick links (which I can later transform to wiki pages)

;;; Code:

(use-package holidays
  :ensure nil
  :config
  ;; Remove holiday sets we don't care about
  (setopt holiday-bahai-holidays nil)
  (setopt holiday-islamic-holidays nil)
  (setopt holiday-hebrew-holidays nil))

(use-package australia-holidays
  :ensure nil
  :config
  ;; Fallback location -- updated dynamically by jmi-location.
  ;; These remain in effect if the location lookup fails (e.g. offline).
  (setopt calendar-latitude      -33.8
          calendar-longitude     151.2
          calendar-location-name "Sydney, NSW, Australia")

  (setopt australia-holidays-january-26-label "Invasion Day")
  (setopt calendar-holidays
          (append australia-holidays-for-nsw
                  holiday-oriental-holidays
                  holiday-solar-holidays))

  :after holidays
  :vc-or-local (:url "https://github.com/jmibanez/australia-holidays.el"
                :local-path "~/projects/personal/australia-holidays.el/"
                :branch "main"))

(use-package jmi-location
  :ensure nil
  :demand t
  :config
  (jmi/location-mode 1))

(use-package org
  :config
  (defun jmi/org-clock-in-switch-to-in-progress (task-state)
    (if (string= task-state "TODO")
        "INPROGRESS"
      task-state))

  (defun jmi/org-clock-out-switch-to-todo (task-state)
    (if (string= task-state "INPROGRESS")
        "TODO"
      task-state))

  (setq jmi/org-task-dir "~/Documents/org")

  (setopt org-startup-indented                   t
          ;; Let's not hide the leading stars, it gets annoying quickly
          org-indent-mode-turns-on-hiding-stars  nil

          ;; Enforce that parent tasks can only be marked DONE if all
          ;; child tasks are also DONE
          org-enforce-todo-dependencies          t
          org-enforce-todo-checkbox-dependencies t

          ;; Default TODO states
          org-todo-keywords '((sequence "TODO(t)" "INPROGRESS(i)" "BLOCKED(b@/!)" "|" "DONE(d!)" "CANCELLED(c)"))

          ;; Automatically switch to INPROGRESS when clocking in
          org-clock-in-switch-to-state #'jmi/org-clock-in-switch-to-in-progress
          org-clock-out-switch-to-state #'jmi/org-clock-out-switch-to-todo

          ;; Agenda config -------
          ;; See org-roam config

          ;; Include diary into agenda, so I get anniversaries and appointments
          org-agenda-include-diary               t

          ;; ;; DEFUNCT: org-capture templates
          ;; org-capture-templates
          ;; '(("t" "General task" entry (file+headline "~/Documents/org/inbox.org" "Tasks")
          ;;    "* TODO %?\n%i\n%a")
          ;;   ("T" "Ticket/Issue task" entry (file+headline "~/Documents/org/inbox.org" "Tasks")
          ;;    "* TODO [%^{SIM ID?}] %?\n[[issue:%\\1][%\\1]]\n%i\n%a")
          ;;   ("n" "Note" entry (file+headline "~/Documents/org/inbox.org" "Notes")
          ;;    "* %?\n%i\n%a")
          ;;   ("b" "WikiBlog" entry (file+datetree "~/Documents/org/blog.org")
          ;;    "* %?"
          ;;    :empty-lines 1))

          org-refile-targets '((org-agenda-files . (:level . 1))))

  ;; Archiving
  (setopt org-archive-location "~/Documents/org-archive/%s::")

  ;; Helper fns for opening various org task files
  (defun jmi/open-org-inbox ()
    (interactive)
    (find-file (concat jmi/org-task-dir "/inbox.org")))

  (defun jmi/open-org-notes ()
    (interactive)
    (find-file (concat jmi/org-task-dir "/notes.org")))

  (defun jmi/tick-gnus-message-if-linked ()
    (if (string= "gnus" (plist-get org-store-link-plist :type))
        (let* ((message-id   (plist-get org-store-link-plist :message-id))
               (group        (plist-get org-store-link-plist :group))
               (group-buffer (concat "*Summary " group "*")))
          (message message-id)
          (with-current-buffer group-buffer
            (gnus-summary-goto-article message-id)
            (gnus-summary-tick-article)))
      (message "Not a gnus link")))

  (defun jmi/gnus-message-in-inbox-p (message-id)
    "Return non-nil if MESSAGE-ID can be found in INBOX.
MESSAGE-ID may be with or without angle brackets.
Requires Gnus to be running (`gnus-alive-p')."
    (and (gnus-alive-p)
         (ignore-errors
           (let ((bracketed (if (string-prefix-p "<" message-id)
                                message-id
                              (format "<%s>" message-id))))
             (gnus-request-head bracketed "INBOX")))))

  (defun jmi/org-repoint-gnus-link-to-archive-if-necessary ()
    "If point is on a Gnus link to INBOX and the message is no longer
there, rewrite the link to point to archive.jmibanez instead."
    (interactive)
    (when-let* ((link       (org-element-lineage (org-element-context) '(link) t))
                (_ (string= "gnus" (org-element-property :type link)))
                (path       (org-element-property :path link))
                (_ (string-match "^\\(.*\\)#\\(.*\\)$" path))
                (group      (match-string 1 path))
                (message-id (match-string 2 path))
                (_ (string= "INBOX" group))
                (_ (not (jmi/gnus-message-in-inbox-p message-id))))
      (let* ((contents-begin (org-element-property :contents-begin link))
             (contents-end   (org-element-property :contents-end link))
             (description    (when (and contents-begin contents-end)
                               (buffer-substring-no-properties
                                contents-begin contents-end)))
             (new-link       (org-link-make-string
                              (format "gnus:nnml+archive:archive.jmibanez#%s" message-id)
                              description))
             (begin          (org-element-property :begin link))
             (end            (org-element-property :end link)))
        (goto-char begin)
        (delete-region begin end)
        (insert new-link)
        (goto-char begin)
        (message "Repointed link from INBOX to archive.jmibanez"))))

  (advice-add 'org-open-at-point :before
              #'jmi/org-repoint-gnus-link-to-archive-if-necessary)

  ;; Custom link: projects
  (declare-function projectile-switch-project-by-name "projectile")
  (defun jmi/org-project-open (path _)
    (if (not (featurep 'projectile))
        (require 'projectile))
    (projectile-switch-project-by-name path))

  (defun jmi/org-project-store-link ()
    (when (and (memq major-mode '(dired-mode))
               (project-current))
      (let* ((current-project (project-current))
             (current-project-path (cdr current-project))
             (description (format "Project %s" current-project-path))
             (link (format "project:%s" current-project-path)))
        (org-link-store-props
         :type "project"
         :link link
         :description description))))

  (defun jmi/org-project-export (link description format _)
    (let ((desc (or description link)))
      (pcase format
        (`html (format "<a href=\"file://%s\">%s</a>" path desc))
        (`latex (format "\\href{file://%s}{%s}" path desc))
        (`ascii (format "%s (%s)" desc path))
        (_ path))))

  (org-link-set-parameters "project"
                           :follow #'jmi/org-project-open
                           :export #'jmi/org-project-export
                           :store  #'jmi/org-project-store-link)


  (defun jmi/org-summary-todo (n-done n-not-done)
    "Switch entry to DONE when all subentries are done, to TODO otherwise."
    (let (org-log-done org-log-states)   ; turn off logging
      (org-todo (if (= n-not-done 0) "DONE" "TODO"))))

  (defun jmi/org-update-statusbar-clock-in ()
    (do-applescript (format "tell application %S to clock in %S"
                            "org-clock-statusbar"
                            (substring-no-properties org-clock-current-task))))

  (defun jmi/org-update-statusbar-clock-out ()
    (do-applescript (format "tell application %S to clock out"
                            "org-clock-statusbar")))

  :hook
  ;; I use windmove (with custom keybindings), so in general I don't
  ;; need this, but it's a good idea nonetheless to avoid conflict
  ;; with windmove's regular keybindings
  ;; ((org-shiftup-final    .  windmove-up)
  ;;  (org-shiftleft-final  .  windmove-left)
  ;;  (org-shiftdown-final  .  windmove-down)
  ;;  (org-shiftright-final .  windmove-right))

  ((org-capture-before-finalize . jmi/tick-gnus-message-if-linked)
   (org-after-todo-statistics   . jmi/org-summary-todo)
   (org-clock-in                . jmi/org-update-statusbar-clock-in)
   (org-clock-out               . jmi/org-update-statusbar-clock-out))

  ;; Global key bindings
  :bind ((:map jmi/my-jump-keys-map
               ("l"      .  org-store-link)
               ("g c"    .  org-clock-goto)
               ("a"      .  org-agenda)))
  :defer t)

;; org-roam as my KB on top of org in general
(use-package org-roam
  :commands (org-roam-dailies-capture-yesterday org-roam-dailies-capture-tomorrow)

  :init
  (setopt org-roam-directory "~/Documents/org-roam")

  (defun jmi/org-roam-buffer-p ()
    "Return non-nil if the current buffer is in the org-roam directory."
    (and (not (file-remote-p default-directory))
         (file-in-directory-p default-directory org-roam-directory)))

  :config
  (require 'org-roam-dailies)
  (setopt org-roam-dailies-directory          "journal/"

          org-roam-dailies-capture-templates
          '(("d" "default" entry
             "* %<%H:%M>: %?"
             :if-new (file+head "%<%Y-%m-%d>.org"
                                "#+title: %<%Y-%m-%d>\n")))

          org-roam-node-display-template
          (concat "${title:*} "
                  (propertize "${tags:10}" 'face 'org-tag)))


  ;; functions borrowed from `vulpea' library
  ;; https://github.com/d12frosted/vulpea/blob/6a735c34f1f64e1f70da77989e9ce8da7864e5ff/vulpea-buffer.el
  (defun vulpea-buffer-tags-get ()
    "Return filetags value in current buffer."
    (vulpea-buffer-prop-get-list "filetags" "[ :]"))

  (defun vulpea-buffer-tags-set (&rest tags)
    "Set TAGS in current buffer.
If filetags value is already set, replace it."
    (if tags
        (vulpea-buffer-prop-set
         "filetags" (concat ":" (string-join tags ":") ":"))
      (vulpea-buffer-prop-remove "filetags")))

  (defun vulpea-buffer-tags-add (tag)
    "Add a TAG to filetags in current buffer."
    (let* ((tags (vulpea-buffer-tags-get))
           (tags (append tags (list tag))))
      (apply #'vulpea-buffer-tags-set tags)))

  (defun vulpea-buffer-tags-remove (tag)
    "Remove a TAG from filetags in current buffer."
    (let* ((tags (vulpea-buffer-tags-get))
           (tags (delete tag tags)))
      (apply #'vulpea-buffer-tags-set tags)))

  (defun vulpea-buffer-prop-set (name value)
    "Set a file property called NAME to VALUE in buffer file.
If the property is already set, replace its value."
    (setq name (downcase name))
    (org-with-point-at 1
      (let ((case-fold-search t))
        (if (re-search-forward (concat "^#\\+" name ":\\(.*\\)")
                               (point-max) t)
            (replace-match (concat "#+" name ": " value) 'fixedcase)
          (while (and (not (eobp))
                      (looking-at "^[#:]"))
            (if (save-excursion (end-of-line) (eobp))
                (progn
                  (end-of-line)
                  (insert "\n"))
              (forward-line)
              (beginning-of-line)))
          (insert "#+" name ": " value "\n")))))

  (defun vulpea-buffer-prop-set-list (name values &optional separators)
    "Set a file property called NAME to VALUES in current buffer.
VALUES are quoted and combined into single string using
`combine-and-quote-strings'.
If SEPARATORS is non-nil, it should be a regular expression
matching text that separates, but is not part of, the substrings.
If nil it defaults to `split-string-default-separators', normally
\"[ \f\t\n\r\v]+\", and OMIT-NULLS is forced to t.
If the property is already set, replace its value."
    (vulpea-buffer-prop-set
     name (combine-and-quote-strings values separators)))

  (defun vulpea-buffer-prop-get (name)
    "Get a buffer property called NAME as a string."
    (org-with-point-at 1
      (when (re-search-forward (concat "^#\\+" name ": \\(.*\\)")
                               (point-max) t)
        (buffer-substring-no-properties
         (match-beginning 1)
         (match-end 1)))))

  (defun vulpea-buffer-prop-get-list (name &optional separators)
    "Get a buffer property NAME as a list using SEPARATORS.
If SEPARATORS is non-nil, it should be a regular expression
matching text that separates, but is not part of, the substrings.
If nil it defaults to `split-string-default-separators', normally
\"[ \f\t\n\r\v]+\", and OMIT-NULLS is forced to t."
    (let ((value (vulpea-buffer-prop-get name)))
      (when (and value (not (string-empty-p value)))
        (split-string-and-unquote value separators))))

  (defun vulpea-buffer-prop-remove (name)
    "Remove a buffer property called NAME."
    (org-with-point-at 1
      (when (re-search-forward (concat "\\(^#\\+" name ":.*\n?\\)")
                               (point-max) t)
      (replace-match ""))))

  ;; Cribbed from https://d12frosted.io/posts/2021-01-16-task-management-with-roam-vol5.html
  (defun jmi/org-roam-note-is-project-p ()
    "Return non-nil if current buffer has any TODO entries.

TODO entries marked as done are ignored, meaning this function returns
nil if the current buffer contains only completed tasks."

    (org-element-map
        (org-element-parse-buffer 'headline)
        'headline
      (lambda (h)
        (eq (org-element-property :todo-type h)
            'todo))
      nil 'first-match))

  (defun jmi/org-project-update-tag ()
    "Update PROJECT tag in the current buffer, if it is an org-roam buffer."

    (when (and (not (active-minibuffer-window))
               (org-roam-file-p))
      (save-excursion
        (goto-char (point-min))
        (let* ((tags (vulpea-buffer-tags-get))
               (original-tags tags))
          (if (jmi/org-roam-note-is-project-p)
              (setq tags (cons "project" tags))
            (setq tags (remove "project" tags)))

          (setq tags (seq-uniq tags))

          (when (or (seq-difference tags original-tags)
                    (seq-difference original-tags tags))
            (apply #'vulpea-buffer-tags-set tags))))))


  (defun jmi/org-project-files ()
    "Return a list of org-roam notes containing 'project' tag."
    (seq-uniq
     (seq-map
      #'car
      (org-roam-db-query
       [:select [nodes:file]
        :from tags
        :left-join nodes
        :on (= tags:node-id nodes:id)
        :where (or
                (like tag (quote "%\"project\"%"))
                (like tag (quote "%\"diary\"%")))]))))

  (defun jmi/update-agenda-files (&rest _)
    "Keep `org-agenda-files' up to date."
    (setq org-agenda-files (jmi/org-project-files)))

  (advice-add 'org-agenda :before #'jmi/update-agenda-files)
  (advice-add 'org-todo-list :before #'jmi/update-agenda-files)

  (setq org-agenda-files (jmi/org-project-files))

  ;; Archiving: in org-roam buffers, archive the whole node by tagging
  ;; it with `org-archive-tag' instead of moving the subtree to
  ;; `org-archive-location'. Archived nodes are hidden from the node
  ;; pickers below unless explicitly asked for.
  (defun jmi/org-roam-node-archived-p (node)
    "Return non-nil if NODE is tagged with `org-archive-tag'."
    (member org-archive-tag (org-roam-node-tags node)))

  (defun jmi/org-roam-node-unarchived-p (node)
    "Return non-nil if NODE is not tagged with `org-archive-tag'."
    (not (jmi/org-roam-node-archived-p node)))

  (defun jmi/org-roam-node-toggle-archive ()
    "Toggle `org-archive-tag' on the file-level org-roam node of this buffer."
    (interactive)
    (save-excursion
      (goto-char (point-min))
      (org-roam-node-at-point 'assert)
      (if (member org-archive-tag (vulpea-buffer-tags-get))
          (vulpea-buffer-tags-remove org-archive-tag)
        (vulpea-buffer-tags-add org-archive-tag))))

  (defun jmi/org-roam-archive-setup ()
    "Make `org-archive-subtree-default' archive this buffer's org-roam node."
    (setq-local org-archive-default-command #'jmi/org-roam-node-toggle-archive))

  (defun jmi/org-roam-node-find (&optional other-window)
    "Like `org-roam-node-find', but exclude archived nodes."
    (interactive current-prefix-arg)
    (org-roam-node-find other-window nil #'jmi/org-roam-node-unarchived-p))

  (defun jmi/org-roam-node-find-archived (&optional other-window)
    "Like `org-roam-node-find', but only offer archived nodes."
    (interactive current-prefix-arg)
    (org-roam-node-find other-window nil #'jmi/org-roam-node-archived-p))

  (defun jmi/org-roam-node-insert ()
    "Like `org-roam-node-insert', but exclude archived nodes."
    (interactive)
    (org-roam-node-insert #'jmi/org-roam-node-unarchived-p))

  (defun jmi/org-roam-capture (&optional goto)
    "Like `org-roam-capture', but exclude archived nodes."
    (interactive "P")
    (org-roam-capture goto nil :filter-fn #'jmi/org-roam-node-unarchived-p))

  :bind ((:map jmi/my-jump-keys-map
               ("r r"   . org-roam-buffer-toggle)
               ("C-*"   . jmi/org-roam-capture)
               ("<f8>"  . jmi/org-roam-capture)
               ("r f"   . jmi/org-roam-node-find)
               ("r F"   . jmi/org-roam-node-find-archived)
               ("r i"   . jmi/org-roam-node-insert)
               ("r d"   . org-roam-dailies-map)
               ("d"     . org-roam-dailies-capture-today))
         (:map org-roam-dailies-map
               ("Y"   . org-roam-dailies-capture-yesterday)
               ("T"   . org-roam-dailies-capture-tomorrow)))


  :hook
  ((find-file     . jmi/org-project-update-tag)
   (before-save   . jmi/org-project-update-tag)
   (org-roam-mode . auto-revert-mode)
   (org-roam-find-file . jmi/org-roam-archive-setup))

  :after (org))

(use-package jmi-org-roam-sync
  :ensure nil
  :init
  (advice-add 'org-roam-node-find :before #'jmi/org-roam-sync-maybe-pull)

  :config
  (setopt jmi/org-roam-sync-directory   "~/Documents/org-roam"
          jmi/org-roam-sync-remote-url  "git@github.com:jmibanez/jmi-orgroam-notes.git")

  :hook ((after-save         . jmi/org-roam-sync-after-save)
         (org-roam-find-file . jmi/org-roam-sync-maybe-pull))

  :bind ((:map jmi/my-jump-keys-map
               ("r s"   . jmi/org-roam-sync-now)
               ("r S"   . jmi/org-roam-sync-status)))

  :fetch-dwim ((jmi/in-org-roam-related-buffer-p "Sync notes" jmi/org-roam-sync-now)))

(use-package ob-eshell
  :defer t
  :ensure nil
  :after (org))

(use-package ob-shell
  :defer t
  :ensure nil
  :after (org))

(use-package org-bullets
  :defer t
  :hook ((org-mode  .  org-bullets-mode)))

;; Presentations
(use-package org-present
  :defer t
  :config
  (defun jmi/org-present-setup ()
    (visual-fill-column-mode 1)
    (visual-line-mode 1)
    (org-present-big)
    (org-display-inline-images)
    (internal-show-cursor (selected-window) nil))

  (defun jmi/org-present-teardown ()
    (visual-fill-column-mode 0)
    (visual-line-mode 0)
    (org-present-small)
    (org-remove-inline-images)
    (internal-show-cursor (selected-window) t))

  (defun jmi/org-present-prepare-slide (buffer-name heading)
    ;; Show only top-level headlines
    (org-overview)
    ;; Unfold the current entry
    (org-fold-show-entry)
    ;; Show only direct subheadings of the slide, but don't expand them
    (org-fold-show-children))

  ;; Because Reasons (use-package), we need to explicitly hook it
  ;; here, instead of using the :hook section
  (add-hook 'org-present-after-navigate-functions 'jmi/org-present-prepare-slide)

  :hook
  ((org-present-mode                     . jmi/org-present-setup)
   (org-present-quit                     . jmi/org-present-teardown))

  :after (org))

;; Not org-related, but useful nonetheless. I probably should rename this module...
;; (use-package hyperbole
;;   :config
;;   (hyperbole-mode 1))

;;; org.init.el ends here
