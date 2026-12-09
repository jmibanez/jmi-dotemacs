;;; 001-keymap.init.el -- Global keymap definitions and keybindings  -*- lexical-binding: t; -*-

;;; Commentary:
;;; Loads before the other *.init.el files, so they can use what's
;;; defined here directly: the <f8>/C-* prefix map
;;; `jmi/my-jump-keys-map' and global key translations.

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

  :bind
  (("s-t"   . jmi/projectile-find-file-or-org-roam-node-find-dwim)))

;;; 001-keymap.init.el ends here
