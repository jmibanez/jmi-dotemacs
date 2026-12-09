;;; 001-keymap.init.el -- Global keymap definitions and keybindings  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Loads before the other *.init.el files, so they can use what's
;;; defined here directly: the <f8>/C-* prefix map
;;; `jmi/my-jump-keys-map', global key translations, and
;;; `jmi/fetch-dwim' (<f8> f f) which allows me to fetch DWIMly: check
;;; that the current buffer matches, and if so run a specific fetch
;;; command. For instance, this would allow me to run work-specific
;;; "heavy" fetches while inside a Magit buffer for a work codebase.
;;;
;;; To add specific handlers, add a tuple to the list of
;;; `fetch-dwim-targets' of the shape (CONDITION LABEL COMMAND).
;;; CONDITION is a predicate, with the special-case of mode symbols
;;; ending in -mode that match if the buffer is in that mode (or a
;;; derived mode). LABEL is used to differentiate between matches if
;;; two or more CONDITIONs are true for a buffer. COMMAND is what to
;;; run if selected.
;;;
;;;    (add-to-list 'jmi/fetch-dwim-targets
;;;                 (list 'elfeed-search-mode
;;;                       "Update feeds" #'elfeed-update))

;;; Alternatively, in a use-package stanza, with the :fetch-dwim
;;; keyword
;;;
;;;    :fetch-dwim ((elfeed-search-mode
;;;                  "Update feeds" #'elfeed-update))
;;;
;;; If nothing matches, run `jmi/fetch-dwim-default'.

;;; Code:

(use-package bind-key
  :ensure nil
  :demand t

  :preface
  ;; Bind both F8 and C-* to my jump keys; bind C-* first so that F8 is
  ;; what shows up in help text
  (bind-keys :prefix-map jmi/my-jump-keys-map
             :prefix "C-*")
  (bind-key "<f8>" 'jmi/my-jump-keys-map nil nil)

  ;; :fetch-dwim ((CONDITION LABEL COMMAND) ...) adds entries to
  ;; `jmi/fetch-dwim-targets'.  COMMAND is autoloaded from the package,
  ;; as for :bind.
  (unless (memq :fetch-dwim use-package-keywords)
    (let ((pos (cl-position :commands use-package-keywords)))
      (setq use-package-keywords
            (append (seq-take use-package-keywords pos)
                    '(:fetch-dwim)
                    (seq-drop use-package-keywords pos)))))

  (defun use-package-normalize/:fetch-dwim (_name keyword args)
    (use-package-only-one (symbol-name keyword) args
      (lambda (label entries)
        (mapcar
         (lambda (entry)
           (pcase entry
             (`(,_condition ,(pred stringp) ,(pred symbolp))
              entry)
             (_ (use-package-error
                 (format "%s wants (CONDITION LABEL COMMAND), got %S"
                         label entry)))))
         entries))))

  (defun use-package-autoloads/:fetch-dwim (_name _keyword entries)
    (mapcar (lambda (entry) (cons (nth 2 entry) 'command)) entries))

  (defun use-package-handler/:fetch-dwim (name _keyword entries rest state)
    (use-package-concat
     (use-package-process-keywords name rest state)
     (mapcar
      (lambda (entry)
        (pcase-let ((`(,condition ,label ,command) entry))
          `(add-to-list 'jmi/fetch-dwim-targets
                        (list ,(if (eq (car-safe condition) 'lambda)
                                   `#',condition
                                 `',condition)
                              ,label #',command))))
      entries)))

  :init
  ;; On keyboards which don't have Super (e.g. my Model M) bind C-& to
  ;; event-apply-super-modifier so I can reach my bindings that use Super
  (define-key function-key-map (kbd "C-&") 'event-apply-super-modifier)

  (defun jmi/in-org-roam-related-buffer-p ()
    (or (and (fboundp 'jmi/org-roam-buffer-p)
             (jmi/org-roam-buffer-p))
        (eq major-mode 'org-agenda-mode)))

  (defun jmi/projectile-find-file-or-org-roam-node-find-dwim (prefix-arg)
    "Either do projectile-find-file or or do org-roam-find; DWIM."
    (interactive "P")

    (if (jmi/in-org-roam-related-buffer-p)
        (org-roam-node-find prefix-arg)

      ;; Else, default to projectile-find-file (subproject-aware; autoloaded
      ;; from jmi-projectile-subprojects)
      (jmi/projectile-find-file-in-project-or-subproject-dwim prefix-arg)))

  (defgroup jmi-fetch-dwim nil
    "Context-sensitive fetch/sync command."
    :group 'convenience)

  (defvar jmi/fetch-dwim-targets nil
    "List of (CONDITION LABEL COMMAND) entries consulted by `jmi/fetch-dwim'.
CONDITION is a `buffer-match-p' condition matched against the current
buffer, except that a function is called with no arguments and a bare
symbol ending in -mode matches a major mode derived from it or an
enabled minor mode of that name, at any depth of and/or/not.  LABEL is
a string describing COMMAND, used to choose between entries when more
than one matches.")

  (defcustom jmi/fetch-dwim-default nil
    "Command `jmi/fetch-dwim' runs when no entry in `jmi/fetch-dwim-targets' matches.
If nil, `jmi/fetch-dwim' signals an error instead."
    :type '(choice (const :tag "None" nil) function)
    :group 'jmi-fetch-dwim)

  (defun jmi/fetch-dwim--condition (condition)
    "Return CONDITION from `jmi/fetch-dwim-targets' as a `buffer-match-p' condition."
    (pcase condition
      ((and (pred symbolp)
            (guard (string-suffix-p "-mode" (symbol-name condition))))
       (list 'or (cons 'derived-mode condition)
             (lambda (&rest _) (and (boundp condition) (symbol-value condition)))))
      ((pred functionp)
       (lambda (&rest _) (funcall condition)))
      (`(,(and op (or 'and 'or)) . ,conditions)
       (cons op (mapcar #'jmi/fetch-dwim--condition conditions)))
      (`(not ,inner)
       (list 'not (jmi/fetch-dwim--condition inner)))
      (_ condition)))

  (defun jmi/fetch-dwim ()
    "Fetch/sync whatever the current buffer is about.
Runs the COMMAND of the entry in `jmi/fetch-dwim-targets' whose
CONDITION matches, or `jmi/fetch-dwim-default' if none do.  If several
match, prompts for one by LABEL.  The prefix argument is passed through."
    (interactive)
    (let* ((matches (seq-filter (lambda (entry)
                                  (buffer-match-p (jmi/fetch-dwim--condition (car entry))
                                                  (current-buffer)))
                                jmi/fetch-dwim-targets))
           (command (pcase matches
                      ('() (or jmi/fetch-dwim-default
                               (user-error "Nothing to fetch here")))
                      (`(,entry) (nth 2 entry))
                      (_ (let ((choices (mapcar #'cdr matches)))
                           (car (alist-get (completing-read "Fetch: " choices nil t)
                                           choices nil nil #'string=)))))))
      (setq this-command command)
      (call-interactively command)))

  :bind
  (("s-t"   . jmi/projectile-find-file-or-org-roam-node-find-dwim)
   (:map jmi/my-jump-keys-map
         ("f f" . jmi/fetch-dwim))))

;;; 001-keymap.init.el ends here
