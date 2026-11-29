;;; editor.init.el -- Make Emacs the default editor on Linux  -*- lexical-binding: t; -*-

;;; Commentary:
;;; Registers emacsclient.desktop (via xdg-mime) as the default handler
;;; for text and source-code MIME types, so files opened from the
;;; desktop or `xdg-open' go to the running Emacs server.

;;; Code:

(use-package emacs
  :ensure nil
  :ensure-system-package (xdg-mime . xdg-utils)
  :config
  (defvar jmi/default-editor-desktop-file "emacsclient.desktop"
    "Desktop entry registered as the default handler for text/source types.")

  (defvar jmi/default-editor-mime-types
    '("text/plain"
      "application/json"
      "application/sql"
      "application/toml"
      "application/vnd.coffeescript"
      "application/x-php"
      "application/x-ruby"
      "application/x-shellscript"
      "application/x-tiled-tsx"
      "application/x-yaml"
      "application/xml"
      "application/yaml"
      "text/css"
      "text/javascript"
      "text/markdown"
      "text/rust"
      "text/vnd.trolltech.linguist"
      "text/x-c++hdr"
      "text/x-c++src"
      "text/x-chdr"
      "text/x-common-lisp"
      "text/x-csrc"
      "text/x-emacs-lisp"
      "text/x-go"
      "text/x-gradle"
      "text/x-groovy"
      "text/x-java"
      "text/x-kotlin"
      "text/x-lua"
      "text/x-makefile"
      "text/x-objc++src"
      "text/x-objcsrc"
      "text/x-patch"
      "text/x-python"
      "text/x-python3"
      "text/x-scala"
      "text/x-tex")
    "MIME types for which Emacs should be the default handler.
shared-mime-info gives TypeScript .ts and .tsx files
text/vnd.trolltech.linguist and application/x-tiled-tsx.  Source
files with no MIME type of their own are typed by content, usually
as text/plain.")

  (defvar jmi/default-editor-offered-file
    (locate-user-emacs-file "jmi-default-editor-offered")
    "File listing MIME types offered to, or found set to, the desktop file.
See `jmi/default-editor-desktop-file'.  A listed type whose handler
now differs was changed away, and is not set again unless forced.")

  (defun jmi/set-default-editor (&optional force)
    "Make Emacs the default handler for `jmi/default-editor-mime-types'.
Registers `jmi/default-editor-desktop-file', skipping types it already
handles and types changed away before (see
`jmi/default-editor-offered-file').  With prefix arg FORCE, set those
types again."
    (interactive "P")
    (when (executable-find "xdg-mime")
      (make-process
       :name "jmi-default-editor"
       :command (append
                 (list "sh" "-c"
                       "desktop=$1 offered=$2 force=$3; shift 3
for type in \"$@\"; do
  if [ \"$(xdg-mime query default \"$type\")\" = \"$desktop\" ]; then
    grep -qxF \"$type\" \"$offered\" 2>/dev/null || echo \"$type\" >> \"$offered\"
    continue
  fi
  if grep -qxF \"$type\" \"$offered\" 2>/dev/null; then
    [ -n \"$force\" ] || continue
  else
    echo \"$type\" >> \"$offered\"
  fi
  xdg-mime default \"$desktop\" \"$type\"
done"
                       "sh" jmi/default-editor-desktop-file
                       (expand-file-name jmi/default-editor-offered-file)
                       (if force "1" ""))
                 jmi/default-editor-mime-types)
       :noquery t)))

  (jmi/set-default-editor))

;;; editor.init.el ends here
