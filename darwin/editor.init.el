;;; editor.init.el -- Make Emacs the default editor on macOS  -*- lexical-binding: t; -*-

;;; Commentary:
;;; Registers Emacs.app with Launch Services (via duti) as the default
;;; handler for text and source-code types, so files opened from Finder
;;; or `open' go to the running Emacs.  Launch Services hands documents
;;; to a running Emacs.app instead of starting another, whereas Emacs
;;; Client.app runs `emacsclient -a ""', which starts a separate daemon
;;; when no server is up.

;;; Code:

(use-package emacs
  :ensure nil
  :ensure-system-package duti
  :config
  (defvar jmi/default-editor-bundle-id "org.gnu.Emacs"
    "Bundle ID registered as the default handler for text/source types.")

  (defvar jmi/default-editor-utis
    '("public.plain-text"
      "public.script"
      "public.source-code"
      "com.netscape.javascript-source"
      "com.sun.java-source"
      "net.daringfireball.markdown"
      "org.gnu.emacs-lisp"
      "public.c-header"
      "public.c-plus-plus-header"
      "public.c-plus-plus-source"
      "public.c-source"
      "public.css"
      "public.json"
      "public.make-source"
      "public.objective-c-plus-plus-source"
      "public.objective-c-source"
      "public.patch-file"
      "public.php-script"
      "public.python-script"
      "public.ruby-script"
      "public.swift-source"
      "public.xml"
      "public.yaml")
    "Uniform Type Identifiers for which Emacs should be the default handler.")

  (defvar jmi/default-editor-extensions
    '("bazel"
      "bzl"
      "cjs"
      "clj"
      "cljc"
      "cljs"
      "coffee"
      "erb"
      "gemspec"
      "go"
      "gradle"
      "groovy"
      "jsx"
      "kt"
      "kts"
      "lisp"
      "lua"
      "pp"
      "proto"
      "pyi"
      "rake"
      "rbi"
      "rs"
      "sbt"
      "scala"
      "sql"
      "tex"
      "tf"
      "thrift"
      "toml"
      "ts"
      "tsx")
    "Filename extensions for which Emacs should be the default handler.
These have no source-code UTI, so `jmi/default-editor-utis' cannot
cover them: most get a dynamic UTI, and \"ts\" maps to
public.mpeg-2-transport-stream.  Each is registered under the UTI
`mdls' reports for a file with it, since duti's own extension
handling derives a different dynamic UTI that never matches.")

  (defvar jmi/default-editor-offered-file
    (locate-user-emacs-file "jmi-default-editor-offered")
    "File listing UTIs offered to, or found set to, the default editor.
See `jmi/default-editor-bundle-id'.  A listed type whose handler now
differs was declined or changed away, and is not offered again unless
forced.")

  (defun jmi/set-default-editor (&optional force)
    "Offer Emacs as default handler for `jmi/default-editor-utis'.
Registers `jmi/default-editor-bundle-id', skipping types it already
handles and types declined before (see
`jmi/default-editor-offered-file').  With prefix arg FORCE, offer
declined types again.  Filename extensions in
`jmi/default-editor-extensions' are offered the same way."
    (interactive "P")
    (when (executable-find "duti")
      (make-process
       :name "jmi-default-editor"
       :command (append
                 (list "sh" "-c"
                       "id=$1 offered=$2 force=$3; shift 3
probe=$(mktemp -d)
for uti in \"$@\"; do
  type=$uti
  case $uti in .*) touch \"$probe/x$uti\"; type=$(mdls -raw -name kMDItemContentType \"$probe/x$uti\") ;; esac
  if [ \"$(duti -d \"$type\")\" = \"$id\" ]; then
    grep -qxF \"$uti\" \"$offered\" 2>/dev/null || echo \"$uti\" >> \"$offered\"
    continue
  fi
  if grep -qxF \"$uti\" \"$offered\" 2>/dev/null; then
    [ -n \"$force\" ] || continue
  else
    echo \"$uti\" >> \"$offered\"
  fi
  duti -s \"$id\" \"$type\" all
done
rm -rf \"$probe\""
                       "sh" jmi/default-editor-bundle-id
                       (expand-file-name jmi/default-editor-offered-file)
                       (if force "1" ""))
                 jmi/default-editor-utis
                 (mapcar (lambda (ext) (concat "." ext))
                         jmi/default-editor-extensions))
       :noquery t)))

  (jmi/set-default-editor))

;;; editor.init.el ends here
