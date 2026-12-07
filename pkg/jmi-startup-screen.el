;;; jmi-startup-screen.el -- Startup screen hook  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Provides a function that we can put in the emacs-startup-hook. Use
;;; with `use-package` so that the startup hook can depend on specific
;;; packages being loaded first (e.g. org-mode)
;;;
;;; The window layout can be chosen per frame (e.g. per monitor) via
;;; `jmi/startup-screen-layouts'.

;;; Code:

(require 'seq)

(defgroup jmi/startup-screen nil
  "Startup screen layouts."
  :group 'initialization
  :prefix "jmi/startup-screen-")

(defcustom jmi/startup-screen-layouts nil
  "Alist of (PREDICATE . LAYOUT) choosing a per-frame startup layout.
PREDICATE is called with the frame; the LAYOUT of the first match is
called with no arguments and that frame selected.  Frames matching
nothing use `jmi/startup-screen-default-layout'."
  :type '(alist :key-type function :value-type function)
  :group 'jmi/startup-screen)

(defun jmi/startup-screen-default-layout ()
  "Agenda on the left; weather above eshell on the right."
  ;; Trigger loading org roam
  (org-roam-list-files)
  (org-todo-list)
  (eshell)
  (wttrin calendar-location-name)
  (switch-to-buffer (get-buffer "*Org Agenda*"))
  (delete-other-windows)
  (split-window-horizontally)
  (other-window 1)
  (switch-to-buffer (get-buffer "*wttr.in*"))
  (split-window-vertically)
  (other-window 1)
  (switch-to-buffer (get-buffer "*eshell*")))

(defun jmi/startup-screen-sole-external-monitor-p (frame)
  "Return non-nil if FRAME is on the only connected non-built-in monitor."
  (let ((external (seq-remove
                   (lambda (m) (string-prefix-p "Built-in" (alist-get 'name m)))
                   (display-monitor-attributes-list))))
    (and (length= external 1)
         (equal (alist-get 'geometry (car external))
                (alist-get 'geometry (frame-monitor-attributes frame))))))

(defun jmi/startup-screen--body (frame)
  "Show the startup screen in FRAME."
  (with-selected-frame frame
    (benchmark-init/activate)
    (funcall (or (cdr (seq-find (lambda (e) (funcall (car e) frame))
                                jmi/startup-screen-layouts))
                 #'jmi/startup-screen-default-layout))
    (message (concat "Emacs started in " (emacs-init-time)))
    (org-roam-db-autosync-mode)
    (benchmark-init/deactivate)))

(defun jmi/startup-screen ()
  "Function to be used as emacs-startup-hook for startup screen.
Shows the startup screen in the selected frame."
  (let ((frame (selected-frame)))
    (with-eval-after-load 'jmi-dotemacs
      (when (frame-live-p frame)
        (jmi/startup-screen--body frame)))))

(provide 'jmi-startup-screen)

;;; jmi-startup-screen.el ends here
