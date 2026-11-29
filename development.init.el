;;; development.init.el -- Various config for programming  -*- lexical-binding: t; -*-

;;; Commentary:
;;; This contains all of the config for various modes I use for
;;; writing software (including version control stuff); some of the
;;; Lisp modes stuff were shamelessly taken from Aaron Bedra's config
;;; (see http://aaronbedra.com/emacs.d/).

;;; Code:

;; Tree Sitter

(require 'cl-lib)

(use-package treesit
  :config
  (setq treesit-language-source-alist
        '((bash          "https://github.com/tree-sitter/tree-sitter-bash")
          (java          "https://github.com/tree-sitter/tree-sitter-java")
          (json          "https://github.com/tree-sitter/tree-sitter-json")
          (python        "https://github.com/tree-sitter/tree-sitter-python")
          (html          "https://github.com/tree-sitter/tree-sitter-html")
          (csharp        "https://github.com/tree-sitter/tree-sitter-c-sharp")
          (go            "https://github.com/tree-sitter/tree-sitter-go")
          (go-mod        "https://github.com/camdencheek/tree-sitter-go-mod")
          (rust          "https://github.com/tree-sitter/tree-sitter-rust")
          (toml          "https://github.com/tree-sitter/tree-sitter-toml")
          (tsx           "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (typescript    "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (swift         "https://github.com/alex-pinkus/tree-sitter-swift")
          (groovy        "https://github.com/murtaza64/tree-sitter-groovy")))

  (defun jmi/treesit-install-language-grammar--swift-advice (orig-fn lang &optional out-dir)
    "Intercept swift grammar installation to pre-generate parser.c.

tree-sitter-swift does not commit parser.c to the repository; it
must be generated from grammar.js via the tree-sitter CLI.  This
advice handles the full build pipeline for swift (clone → npm install
→ npx tree-sitter generate → compile → link) in a temporary
directory, then installs the resulting library to OUT-DIR.  All other
languages are delegated to ORIG-FN unchanged."
    (if (not (eq lang 'swift))
        (funcall orig-fn lang out-dir)
      (let* ((source   (alist-get 'swift treesit-language-source-alist))
             (url      (car source))
             (work-dir (make-temp-file "ts-swift-build-" t))
             (src-dir  (expand-file-name "src" work-dir))
             (out-dir  (or out-dir
                           (car treesit-extra-load-path)
                           (locate-user-emacs-file "tree-sitter")))
             (lib-name (if (eq system-type 'darwin)
                           "libtree-sitter-swift.dylib"
                         "libtree-sitter-swift.so"))
             (out-file (expand-file-name lib-name out-dir))
             (buf      (get-buffer-create "*swift-grammar-build*"))
             (npm      (or (executable-find "npm")
                           (error "npm not found in PATH; ensure node is installed")))
             (npx      (or (executable-find "npx")
                           (error "npx not found in PATH; ensure node is installed")))
             (cc       (or (executable-find "cc") "cc"))
             (c++      (or (executable-find "c++") "c++")))
        (make-directory out-dir t)
        (with-current-buffer buf
          (erase-buffer)
          (display-buffer buf))
        (unwind-protect
            (progn
              ;; 1. Clone
              (message "swift grammar [1/4]: cloning %s..." url)
              (unless (zerop (call-process "git" nil buf t
                                           "clone" "--depth=1" "--quiet"
                                           url work-dir))
                (error "swift grammar: git clone failed; see *swift-grammar-build*"))
              ;; 2. npm install (fetches tree-sitter CLI as a devDependency)
              (message "swift grammar [2/4]: npm install...")
              (let ((default-directory work-dir))
                (unless (zerop (call-process npm nil buf t "install"))
                  (error "swift grammar: npm install failed; see *swift-grammar-build*")))
              ;; 3. Generate parser.c via locally installed tree-sitter CLI
              (message "swift grammar [3/4]: npx tree-sitter generate...")
              (let ((default-directory work-dir))
                (unless (zerop (call-process npx nil buf t "tree-sitter" "generate"))
                  (error "swift grammar: tree-sitter generate failed; see *swift-grammar-build*")))
              ;; 4. Compile and link — mirrors treesit--install-language-grammar-1
              (message "swift grammar [4/4]: compiling and linking...")
              (let ((default-directory src-dir))
                (unless (zerop (call-process cc nil buf t "-fPIC" "-c" "-I." "parser.c"))
                  (error "swift grammar: parser.c compilation failed; see *swift-grammar-build*"))
                (when (file-exists-p (expand-file-name "scanner.c" src-dir))
                  (unless (zerop (call-process cc nil buf t "-fPIC" "-c" "-I." "scanner.c"))
                    (error "swift grammar: scanner.c compilation failed; see *swift-grammar-build*")))
                (when (file-exists-p (expand-file-name "scanner.cc" src-dir))
                  (unless (zerop (call-process c++ nil buf t "-fPIC" "-c" "-I." "scanner.cc"))
                    (error "swift grammar: scanner.cc compilation failed; see *swift-grammar-build*")))
                (let* ((obj-files  (directory-files src-dir t "\\.o\\'"))
                       (link-flags (if (eq system-type 'darwin)
                                       '("-dynamiclib")
                                     '("-shared"))))
                  (unless (zerop (apply #'call-process cc nil buf t
                                        "-fPIC"
                                        (append link-flags obj-files (list "-o" out-file))))
                    (error "swift grammar: linking failed; see *swift-grammar-build*"))))
              (message "Swift tree-sitter grammar installed: %s" out-file))
          ;; unwind: always delete the temp build directory
          (when (file-directory-p work-dir)
            (delete-directory work-dir t))))))

  (advice-add 'treesit-install-language-grammar
              :around
              #'jmi/treesit-install-language-grammar--swift-advice)

  :ensure-system-package ((npm . node))
  :ensure nil
  :defer t)

(use-package treesit-auto
  :config
  (setopt treesit-auto-install 'prompt)
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

(use-package editorconfig
  :config
  (editorconfig-mode))

;; Lisp Modes
(setq lisp-modes '(lisp-mode
                   emacs-lisp-mode
                   common-lisp-mode
                   scheme-mode
                   clojure-mode))

(use-package rainbow-delimiters
  :defer t)
(use-package paredit
  :config

  (defun jmi/paredit-C-j-if-not-lisp-interaction (&optional eval-last-sexp-arg-internal)
    "Run paredit-C-j unless we're in Lisp Interaction mode"
    (interactive "P")
    (if (eq 'lisp-interaction-mode
            major-mode)
        (eval-print-last-sexp eval-last-sexp-arg-internal)
      (paredit-C-j)))

  :bind
  (:map paredit-mode-map
        ("C-j" .  jmi/paredit-C-j-if-not-lisp-interaction)))

(defvar lisp-power-map (make-keymap))
(define-minor-mode lisp-power-mode "Fix keybindings; add power."
  :lighter " (power)"
  :keymap lisp-power-map
  (rainbow-delimiters-mode t)
  (paredit-mode t))
(define-key lisp-power-map [delete] 'paredit-forward-delete)
(define-key lisp-power-map [backspace] 'paredit-backward-delete)

(defun abedra/engage-lisp-power ()
  "Fix keybindings; add power for Lisp-adjacent modes."
  (lisp-power-mode t))

(dolist (mode lisp-modes)
  (add-hook (intern (format "%s-hook" mode))
            #'abedra/engage-lisp-power))

(setopt scheme-program-name "mzscheme")

;; SLIME config: SBCL + QuickLisp
(use-package slime
  :config
  (if (file-exists-p "~/.quicklisp/slime-helper.el")
      (load-file "~/.quicklisp/slime-helper.el"))

  (setopt inferior-lisp-program "sbcl")
  :defer t)

(use-package slime-company
  :defer t)


(use-package clojure-mode
  :config
  (define-clojure-indent
    (defroutes 'defun)
    (GET 2)
    (POST 2)
    (PUT 2)
    (DELETE 2)
    (HEAD 2)
    (ANY 2)
    (context 2))
  :mode "\\.clj$")

(use-package cider
  :init
  (setopt nrepl-hide-special-buffers      t
          cider-popup-stacktraces         nil
          cider-repl-popup-stacktraces    t
          cider-auto-select-buffer        '(error)
          cider-jack-in-cljs-dependencies '(("cider/piggieback" "0.5.3")))

  :defer t
  :after
  (jmi-init-platform-paths clojure-mode))

(use-package clj-refactor
  :defer t
  :after cider)

;; JS2 mode
(use-package js2-mode
  :mode "\\.js$")

(use-package flymake
  :bind
  (("C-s-n"     . flymake-goto-next-error)
   ("C-s-p"     . flymake-goto-prev-error))

  :defer t
  :ensure nil)

(use-package flymake-popon
  :functions (jmi/flymake-popon-diagnostic-severity
              jmi/flymake-popon-severity-face
              jmi/flymake-popon-format-diagnostic
              jmi/flymake-popon-match-severity-background)
  :config
  ;; Per-severity popup faces: inherit flymake's fringe faces, which
  ;; modus styles with its bg-prominent-*/fg-prominent-* colors
  (defface jmi/flymake-popon-info
    '((t :inherit flymake-note-fringe))
    "Flymake popon face for notes/info diagnostics.")

  (defface jmi/flymake-popon-warning
    '((t :inherit flymake-warning-fringe))
    "Flymake popon face for warning diagnostics.")

  (defface jmi/flymake-popon-error
    '((t :inherit flymake-error-fringe))
    "Flymake popon face for error diagnostics.")

  (defun jmi/flymake-popon-diagnostic-severity (diagnostic)
    "Return the numeric severity of DIAGNOSTIC, per `warning-numeric-level'."
    (flymake--severity (flymake-diagnostic-type diagnostic)))

  (defun jmi/flymake-popon-severity-face (severity)
    "Return the popon face for numeric SEVERITY."
    (cond ((>= severity (warning-numeric-level :error)) 'jmi/flymake-popon-error)
          ((>= severity (warning-numeric-level :warning)) 'jmi/flymake-popon-warning)
          (t 'jmi/flymake-popon-info)))

  (defun jmi/flymake-popon-format-diagnostic (diagnostic)
    "Format DIAGNOSTIC for flymake-popon, tinted by severity."
    (let* ((face (jmi/flymake-popon-severity-face
                  (jmi/flymake-popon-diagnostic-severity diagnostic)))
           ;; Both the "➤ " prefix and the continuation indent are 2 columns
           (text (car (split-string (flymake-diagnostic-text diagnostic)
                                    "[\n\r]")))
           (lines (split-string
                   (string-fill text (- flymake-popon-width 2)) "\n")))
      (propertize (concat "➤ " (string-join lines "\n  "))
                  'face face)))

  ;; Make the popup's own background (padding past the end of each
  ;; line) match the most severe diagnostic at point; the posframe
  ;; border is colored the same, so it acts as padding
  (defun jmi/flymake-popon-match-severity-background (&rest _)
    "Make `flymake-popon' inherit the face of the most severe diagnostic at point."
    (when-let* ((diagnostics (flymake-diagnostics (point)))
                (face (jmi/flymake-popon-severity-face
                       (apply #'max (mapcar #'jmi/flymake-popon-diagnostic-severity
                                            diagnostics)))))
      (set-face-attribute 'flymake-popon nil :inherit face)
      (set-face-foreground 'flymake-popon-posframe-border
                           (face-background face nil t))))
  (advice-add 'flymake-popon--show :before #'jmi/flymake-popon-match-severity-background)

  (setopt flymake-popon-width 80
          flymake-popon-delay 0.5
          flymake-popon-posframe-border-width 6
          flymake-popon-diagnostic-formatter #'jmi/flymake-popon-format-diagnostic)

  :custom-face
  (flymake-popon ((((type graphic))
                   :slant italic
                   :family "Berkeley Mono")))

  :hook
  ((flymake-mode . flymake-popon-mode))
  :after flymake)


(use-package rust-mode
  :defer t
  :config
  (setq rust-format-on-save t))

(setq jmi/java-format-settings-file
      (expand-file-name "intellijCompatFormatter.xml" (expand-file-name "conf" jmi/my-emacs-init-path)))

(defun jmi/python-venv-python ()
  (let* ((root (locate-dominating-file default-directory ".venv"))
         (py   (and root (expand-file-name ".venv/bin/python" root))))
    (if (and py (file-executable-p py))
        py
      "python")))

(use-package eglot
  :defer t

  :functions (jmi/ensure-lombok-jar-exists
              jmi/jdk-version-to-jdk-name
              jmi/eglot-jdtls-args)

  :init
  ;; Increase read-process size
  (setopt read-process-output-max (* 1024 1024))

  :config
  ;; -- Some perf tweaks to make Eglot work "better"
  (setopt eglot-connect-timeout nil)

  (setq jmi/java-agent-lombok-arg (concat "-javaagent:" jmi/lombok-jar))

  ;; For downloading Lombok, url-copy-file in url
  (require 'url)
  (defun jmi/ensure-lombok-jar-exists ()
    (if (not (file-exists-p jmi/lombok-jar))
        (progn
          (mkdir (file-name-directory jmi/lombok-jar) t)
          (url-copy-file "https://projectlombok.org/downloads/lombok.jar" jmi/lombok-jar t))))

  (defun jmi/jdk-version-to-jdk-name (jdk-version-string)
    (let ((jdk-version-number (string-to-number jdk-version-string)))
      (cond ((>= jdk-version-number 9)
             (format "JavaSE-%s" (truncate jdk-version-number)))
            ((>= jdk-version-number 6)
             (format "JavaSE-1.%s" (truncate jdk-version-number)))
            (t (format "J2SE-%s" jdk-version-string)))))

  (defvar jmi/java-langserv-heap-min "100m"
    "Minimum heap size for Java language server instance")
  (defvar jmi/java-langserv-heap-max "8G"
    "Maximum heap size for Java language server instance")

  (defvar jmi/java-langserv-jvm-args
    `("--jvm-arg=-XX:+UseParallelGC"
      "--jvm-arg=-XX:GCTimeRatio=4"
      "--jvm-arg=-XX:AdaptiveSizePolicyWeight=90"
      "--jvm-arg=-Dsun.zip.disableMemoryMapping=true"
      ,(concat "--jvm-arg=-Xms" jmi/java-langserv-heap-min)
      ,(concat "--jvm-arg=-Xmx" jmi/java-langserv-heap-max))
    "JVM args for Java language server")

  (defvar jmi/java-langserv-init-options
    `(:settings
      (:java
       (:configuration
        (:runtimes ,(vconcat (mapcar (lambda (jvm-home-tuple)
                                       `(:name ,(jmi/jdk-version-to-jdk-name (car jvm-home-tuple))
                                               :path ,(cdr jvm-home-tuple)))
                                     jmi/jvm-homes-alist)))
        :updateBuildConfiguration t
        :format (:enabled t :settings (:url ,(concat "file://" jmi/java-format-settings-file)
                                            :profile "IntelliJStyle"))))
      :extendedClientCapabilities (:classFileContentsSupport t)))

  (defun jmi/eglot-workspace-config (server)
    (when-let ((py (jmi/python-venv-python)))
      `(:python (:pythonPath ,py)
        :pylsp  (:plugins (:jedi (:environment ,py)))
        :pyls   (:plugins (:jedi (:environment ,py))))))

  (setq-default eglot-workspace-configuration #'jmi/eglot-workspace-config)

  (defun jmi/eglot-jdtls-args (interactive-p project)
    (append '("jdtls")
            jmi/java-langserv-jvm-args
            `(:initializationOptions ,jmi/java-langserv-init-options)))

  ;; Additional Eglot LSP config, specifically for -ts-mode variants
  (add-to-list 'eglot-server-programs
               `(java-ts-mode . ,#'jmi/eglot-jdtls-args))
  (add-to-list 'eglot-server-programs
               '(ruby-ts-mode "solargraph" "socket" "--port" :autoport))
  (add-to-list 'eglot-server-programs
               `(python-ts-mode
                 .  ,(eglot-alternatives
                     '("pylsp" "pyls" ("pyright-langserver" "--stdio") "jedi-language-server"))))

  (defun jmi/eglot-ensure-if-not-decompiled ()
    "Only ensure eglot is enabled if we're not opening a buffer in .eglot-java"
    (unless (string=
             ".eglot-java"
             (cl-first (last (file-name-split
                           (file-name-directory default-directory)) 2)))
      (jmi/ensure-lombok-jar-exists)
      (eglot-ensure)))

  :ensure-system-package (jdtls pyright solargraph gopls)

  :bind ((:map eglot-mode-map
               ("C-c C-c"   .   eglot-code-actions)))

  :hook
  ((java-ts-mode     . jmi/eglot-ensure-if-not-decompiled)
   (python-ts-mode   . eglot-ensure)
   (rust-ts-mode     . eglot-ensure)
   (go-ts-mode       . eglot-ensure)
   (ruby-ts-mode     . eglot-ensure)))

(use-package eglot-java
  :config
  (setopt eglot-java-eglot-server-programs-manual-updates t)
  (eglot-java--jdthandler-patch-eglot)

  ;; Override eglot-java--find-server to just use eglot--current-server-or-lose
  (advice-add 'eglot-java--find-server :override
              #'eglot--current-server-or-lose)

  :after eglot)

(use-package agent-shell
  :init
  (defun jmi/agent-shell-send-shipit (&optional arg)
    "Stamp commit sigil and send LGTM to allow commits to go through."
    (interactive "P")
    (let* ((current-prj-root     (project-root (project-current nil default-directory)))
           (claude-commit-sigil  (expand-file-name ".claude/commit-authorized" current-prj-root))
           (touched-sigil        (or (file-exists-p claude-commit-sigil)
                                     (make-empty-file claude-commit-sigil)))
           (shell-buffer         (agent-shell-shell-buffer :no-create t)))
      (agent-shell-insert :text "LGTM." :submit t :shell-buffer shell-buffer)
      (when arg
        (pop-to-buffer shell-buffer))))

  :config
  (defun jmi/agent-shell-default-claude-or-choose (&optional arg)
    "Start agent-shell defaulting to Claude. With a single
\\[universal-argument] prefix ARG, open a new shell. With two
prefix (\\[universal-argument] \\[universal-argument]) ARG, trigger the
agent shell chooser."
    (interactive "P")
    (cond
     ((equal arg '(4))   (agent-shell--dwim :config (agent-shell-anthropic-make-claude-code-config)
                                            :new-shell t))
     ((equal arg '(16))  (agent-shell))
     (t  (let ((agent-shell-preferred-agent-config 'claude-code))
           (agent-shell)))))

  (defun jmi/agent-shell-set-buffer-title (title)
    "Set the agent shell buffer's TITLE in its buffer name.
TITLE is truncated to 100 characters. This function sets the buffer name
to the pattern \"AGENT @ PROJECT: TITLE\", however if TITLE is nil it
sets the buffer name to the pattern \"AGENT @ PROJECT\"."
    (let ((agent (map-nested-elt agent-shell--state
                                 '(:agent-config :buffer-name))))
      (if title
          (shell-maker-set-buffer-name (current-buffer)
                                       (format "%s @ %s: %s"
                                               agent
                                               (agent-shell--project-name)
                                               (truncate-string-to-width title 100 nil nil t)))
        (shell-maker-set-buffer-name (current-buffer)
                                     (format "%s @ %s"
                                             agent
                                             (agent-shell--project-name))))))

  (defun jmi/agent-shell-sync-buffer-name (event)
    "Hook on to session-title-changed events to update the buffer with an agent-derived title.
EVENT is the payload from `session-title-changed'."
    (when-let* ((title (map-nested-elt event '(:data :title))))
      (jmi/agent-shell-set-buffer-title title)))

  (defun jmi/agent-shell-resync-buffer-name ()
    "Re-apply the title of the current agent-shell buffer to its buffer name."
    (interactive nil agent-shell-mode)
    (jmi/agent-shell-set-buffer-title (map-nested-elt agent-shell--state '(:session :title))))

  (defun jmi/agent-shell-resync-buffer-names ()
    "Re-apply the titles of all agent-shell buffers to their respective buffer names."
    (interactive)
    (dolist (buf (agent-shell-buffers))
      (with-current-buffer buf
        (jmi/agent-shell-resync-buffer-name))))


  (defun jmi/register-agent-shell-hook-session-title ()
    (agent-shell-subscribe-to
     :shell-buffer (current-buffer)
     :event 'session-title-changed
     :on-event #'jmi/agent-shell-sync-buffer-name))

  (setopt agent-shell-opencode-default-model-id "ollama/qwen2.5-coder:32b")
  (setopt agent-shell-anthropic-default-session-mode-id "auto")
  (setopt agent-shell-session-restore-verbosity 'full)

  (setopt agent-shell-confirm-interrupt nil)

  :hook ((agent-shell-mode . jmi/register-agent-shell-hook-session-title))
  :bind ((:map jmi/my-jump-keys-map
               ("f C-M-c"  . jmi/agent-shell-send-shipit)
               ("f c"      . jmi/agent-shell-default-claude-or-choose))
         (:map agent-shell-mode-map
               ("C-c s-c"  . jmi/agent-shell-send-shipit)
               ("C-c C-b"  . agent-shell-switch-buffer)
               ("C-c s-r"  . jmi/agent-shell-resync-buffer-name))))

(use-package agent-shell-dashboard
  :vc (:url "https://github.com/wandersoncferreira/agent-shell-dashboard"
            :rev :newest)
  :after agent-shell)

(use-package kotlin-ts-mode
  :mode "\\.kts$")

(use-package java-ts-mode
  :config
  ;; Define custom java style
  (defconst jmi/intellij-java-style
    '("java"  ;; inherit from built-in java style as base
      (c-basic-offset . 4)              ;; Base indent = 4 spaces
      (tab-width . 4)
      (indent-tabs-mode . nil)          ;; Spaces only, no tabs

      ;; Comment indentation: no extra offset for comment-only lines
      (c-comment-only-line-offset . 0)

      ;; IntelliJ keeps else/catch/finally/while on same line as closing brace
      (c-cleanup-list . (brace-else-brace
                         brace-elseif-brace
                         brace-catch-brace
                         empty-defun-braces
                         defun-close-semi))

      ;; Brace placement: opening brace on same line (K&R / "Egyptian brackets")
      (c-hanging-braces-alist
       . ((class-open after)
          (class-close before after)
          (defun-open after)
          (defun-close before after)
          (inline-open after)
          (inline-close before after)
          (block-open after)
          (block-close . c-snug-do-while)
          (substatement-open after)
          (statement-case-open after)
          (brace-list-open after)
          (brace-list-close before after)
          (annotation-open after)
          (annotation-close before after)))

      ;; Semicolons/colons: no newlines inserted after these
      (c-hanging-semi&comma-criteria . nil)

      (c-offsets-alist
       . (
          ;; Top-level constructs
          (topmost-intro           . 0)
          (topmost-intro-cont      . +)

          ;; Class/interface body
          (inclass                 . +)
          (access-label            . -)   ;; public/private/protected back one level
          (inline-open             . 0)

          ;; Inheritance: implements/extends continuation
          (inher-intro             . +)
          (inher-cont              . c-lineup-java-inher)

          ;; Method body
          (defun-block-intro       . +)
          (defun-open              . 0)
          (defun-close             . 0)
          (func-decl-cont          . c-lineup-java-throws) ;; throws clause alignment

          ;; Statements
          (statement               . 0)
          (statement-cont          . ++)  ;; continuation = 8 spaces (double indent)
          (statement-block-intro   . +)
          (statement-case-intro    . +)   ;; code inside case indented
          (statement-case-open     . +)

          ;; Substatements (bodies of if/for/while etc.)
          (substatement            . +)
          (substatement-open       . 0)   ;; opening brace not extra-indented
          (substatement-label      . 0)

          ;; Labels
          (label                   . 0)
          (case-label              . 0)   ;; case label itself at block level

          ;; Brace lists (array initializers etc.)
          (brace-list-intro        . +)
          (brace-list-entry        . 0)
          (brace-list-close        . 0)
          (brace-list-open         . 0)

          ;; Argument/parameter lists: continuation indent when wrapping
          (arglist-intro           . ++)  ;; first wrapped arg = 8 spaces
          (arglist-cont            . ++)  ;; subsequent wrapped args = 8 spaces
          (arglist-cont-nonempty   . c-lineup-arglist) ;; align to opening paren if practical
          (arglist-close           . c-lineup-close-paren)

          ;; Annotations
          (annotation-top-cont     . 0)
          (annotation-var-cont     . +)

          ;; Lambda/catch/do-while
          (catch-clause            . 0)
          (do-while-closure        . 0)
          (else-clause             . 0)
          (finally-clause          . 0))))
    "IntelliJ IDEA default Java formatting style for Emacs CC Mode.")
  (c-add-style "intellij-java" jmi/intellij-java-style)

  (defconst jmi/hercules-java
    '((c-basic-offset . 4)     ; Guessed value
      (c-comment-only-line-offset . (0 . 0))
      (c-offsets-alist . ((inline-open . 0)
                          (topmost-intro-cont     . +)
                          (statement-block-intro  . +)
                          (knr-argdecl-intro      . 5)
                          (substatement-open      . +)
                          (substatement-label     . +)
                          (label                  . +)
                          (statement-case-open    . +)
                          (statement-cont         . +)
                          (arglist-intro          . ++)
                          (arglist-cont           . ++)
                          (arglist-close          . c-lineup-arglist)
                          (access-label           . 0)
                          (inher-cont             . c-lineup-java-inher)
                          (func-decl-cont         . c-lineup-java-throws)
                          (arglist-cont-nonempty  . ++))))
    "Eclipse Java Programming Style")
  (c-add-style "hercules-java" jmi/hercules-java)

  (defun jmi/java-mode-config ()
    ;; Set java-mode specific vars
    (setq-local fill-column 120)
    (setq-local whitespace-line-column 120)
    ;; Truncate lines, instead of wrapping
    (toggle-truncate-lines 1)
    (setq-local tab-width 4)
    ;; Use the Emacs 30 name, which remains an alias in Emacs 31.
    (setq-local java-ts-mode-indent-offset 4)
    (setq-local indent-tabs-mode nil)

    ;; Match the JDT profile's continuation indent for wrapped arguments
    ;; and parameters. Leave other syntax to the built-in rules and use
    ;; JDT for full-buffer formatting.
    (setq-local treesit-simple-indent-rules
                (cons
                 `(java
                   ((match ")" "\\`\\(?:argument_list\\|formal_parameters\\|annotation_argument_list\\)\\'")
                    parent-bol 0)
                   ((parent-is "\\`\\(?:argument_list\\|formal_parameters\\|annotation_argument_list\\)\\'")
                    parent-bol 8)
                   ,@(alist-get 'java treesit-simple-indent-rules))
                 (assq-delete-all 'java (copy-tree treesit-simple-indent-rules)))))

  ;; Shadow java style
  (add-to-list 'c-default-style '(java-mode . "intellij-java"))

  (add-to-list 'major-mode-remap-alist '(java-mode . java-ts-mode))


  :hook
  (java-ts-mode . jmi/java-mode-config)

  :defer t
  :ensure nil) ;; built-in as of 29.1

;; Scala
(use-package scala-mode
  :defer t)

;; Autocompletion helpers
;; NB: Because we're switching to company-mode, we need to swap out some
;; stuff...

(use-package company
  :config
  (setopt company-frontends
          '(company-pseudo-tooltip-unless-just-one-frontend
            company-preview-frontend
            company-echo-metadata-frontend))

  :hook
  (after-init . global-company-mode))

(use-package dape
  :config
  (setopt dape-buffer-window-arrangement 'right)

  (defun jmi/python-uv-project-p ()
    (locate-dominating-file default-directory "uv.lock"))

  (defun jmi/python-debug-command ()
    (if (jmi/python-uv-project-p)
        "uv"
      (jmi/python-venv-python)))

  (defun jmi/python-debug-command-args ()
    (if (jmi/python-uv-project-p)
        '("run" "--with" "debugpy" "python3" "-m" "debugpy.adapter")
      '("-m" "debugpy.adapter")))

  (add-to-list 'dape-configs
               `(debugpy-pytest
                 modes (python-ts-mode python-mode)
                 command "uv"
                 command-args ("run" "--with" "debugpy" "python3" "-m" "debugpy.adapter")
                 :request "launch"
                 :type "python"
                 :python jmi/python-venv-python
                 :cwd dape-cwd
                 :module "pytest"
                 :args []
                 :justMyCode nil
                 :console "integratedTerminal"
                 :showReturnValue t
                 :stopOnEntry nil))
  (add-to-list 'dape-configs
               `(debugpy
                 modes (python-ts-mode python-mode)
                 command "uv"
                 command-args ("run" "--with" "debugpy" "python3" "-m" "debugpy.adapter")
                 :request "launch"
                 :type "python"
                 :python jmi/python-venv-python
                 :cwd dape-cwd
                 :program dape-buffer-default
                 :args []
                 :justMyCode nil
                 :console "integratedTerminal"
                 :showReturnValue t
                 :stopOnEntry nil))

  :after eglot)

;; Company backends
(use-package company-dict
  :defer t)
(use-package company-shell
  :defer t)
(use-package company-web
  :defer t)

(use-package company-quickhelp
  :defer t
  :config
  (company-quickhelp-mode))

;; Go
(use-package go-mode
  :defer t)

(use-package go-ts-mode
  :config

  (defun jmi/go-eglot-organize-imports-and-format ()
    "Organize imports and format the buffer via gopls before saving."
    (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
      ;; gopls offers no organize-imports action when the imports are
      ;; already in order, and Eglot signals an error for that
      (ignore-errors
        (eglot-code-action-organize-imports (point-min) (point-max)))
      (eglot-format-buffer)))

  (defun jmi/go-mode-setup ()
    (add-hook 'before-save-hook #'jmi/go-eglot-organize-imports-and-format nil t))

  :hook (go-ts-mode . jmi/go-mode-setup)
  :ensure-system-package (dlv . delve)
  :ensure nil)

(use-package gotest
  :bind (:map go-ts-mode-map
              ("C-c C-t t" . go-test-current-test)
              ("C-c C-t f" . go-test-current-file)
              ("C-c C-t p" . go-test-current-project)
              ("C-c C-t l" . go-test-current-test-cache))
  :after go-ts-mode)

;; Python
(use-package python-django
  :defer t)
(use-package pyvenv
  :defer t)

(use-package python
  :defer t
  :ensure nil)

(use-package ruby-ts-mode
  :defer t
  :ensure nil) ;; built-in as of 29.1

;; Other languages/modes
(use-package groovy-mode
  :mode "\\.groovy$")

(use-package lua-mode
  :mode "\\.lua$")

(use-package coffee-mode
  :mode "\\.coffee$")

(use-package swift-mode)
(use-package swift-ts-mode
  :config
  (add-to-list 'eglot-server-programs
               '((swift-mode swift-ts-mode) "xcrun" "sourcekit-lsp"))

  (defun jmi/swift-eglot-format-on-save ()
    "Format Swift buffer via sourcekit-lsp before saving."
    (when (eglot-managed-p)
      (eglot-format-buffer)))

  (defun jmi/swift-mode-setup ()
    (add-hook 'before-save-hook #'jmi/swift-eglot-format-on-save nil t))

  :hook ((swift-mode    . eglot-ensure)
         (swift-ts-mode . eglot-ensure)
         (swift-mode    . jmi/swift-mode-setup)
         (swift-ts-mode . jmi/swift-mode-setup))
  :mode "\\.swift$"
  :after (eglot swift-mode)
  :ensure-system-package (xcode-build-server))

(use-package thrift
  :mode "\\.thrift$")

(use-package protobuf-mode
  :mode "\\.proto")


;; Typescript IDE
(use-package tide
  :defer t)


;; Docker
(use-package dockerfile-mode
  :mode "Dockerfile")

;; Other text/config file modes

(use-package yaml-mode
  :mode "\\.yaml$")

(use-package perl-mode
  :defer t
  :ensure nil ;; System package
)

;; Version control packages

;; Magit - Emacs interface to Git
(use-package magit
  :init
  ;; Point Magit to locally installed git (not system)
  (setopt magit-git-executable jmi/git)

  :config
  (defun jmi/magit-clean-stale-branches ()
    "Delete local branches whose configured push branch no longer exists.
Fetches all remotes with --prune first, so remote-tracking refs reflect
the remotes.  Skips the current branch and any branch checked out in
another worktree."
    (interactive)
    (magit-with-toplevel
      (magit-call-git "fetch" "--all" "--prune")
      (let* ((current (magit-get-current-branch))
             (worktree-branches (delq nil (mapcar (lambda (wt) (nth 2 wt))
                                                  (magit-list-worktrees))))
             (stale (seq-filter
                     (lambda (branch)
                       (let ((push (magit-get-push-branch branch)))
                         (and push
                              (not (equal branch current))
                              (not (member branch worktree-branches))
                              (not (magit-rev-verify
                                    (concat "refs/remotes/" push))))))
                     (magit-list-local-branch-names))))
        (when (and stale
                   (magit-confirm t "Delete stale branch %s"
                     "Delete %d stale branches" nil stale))
          (mapc #'magit-branch-maybe-delete-pr-remote stale)
          (magit-run-git "branch" "-D" stale))
        (unless stale
          (message "No stale branches")))))

  (transient-append-suffix 'magit-branch "k"
    '("K" "delete stale" jmi/magit-clean-stale-branches))

  :commands (jmi/magit-clean-stale-branches)
  :defer t
  :after
  'jmi-init-platform-paths)

(use-package git-link
  :bind
  ((:map jmi/my-jump-keys-map
         ("f l" .  git-link-dispatch))))

(use-package bug-reference
  :config

  :hook
  ((prog-mode   . bug-reference-mode))

  :ensure nil)

(use-package bug-reference-github
  :hook
  ((prog-mode   . bug-reference-github-set-url-format))
  :after (bug-reference))

(use-package git-gutter-fringe
  :config
  (setopt git-gutter-fr:side 'left-fringe)
  (global-git-gutter-mode t))

(use-package magit-gitflow
  :after magit)

(use-package git-timemachine
  :defer t)

(use-package github-notifier
  :config
  ;; github-notifier
  (setq github-notifier-token
        (funcall
         (plist-get (car (auth-source-search :host "api.github.com"
                                             :user "jmibanez^ghnotifier"
                                             :max 1
                                             :require '(:user :secret)
                                             :create t))
                    :secret)))
  :commands github-notifier)


;; SQL interaction stuff

(use-package sql
  :ensure nil
  :defer t

  :config
  ;; Set up things so that doing M-x sql-postgres works the way I like
  (setq sql-postgres-login-params
	'((user :default "jmibanez")
          (database :default "jmibanez")
          (port :default 5432)))

  ;; Handle psql prompts where DB name has an underscore
  ;; \\(^\\w*=[#>] \\|^\\w*[-(][#>] \\)
  (sql-set-product-feature
   'postgres :prompt-regexp "^\\(\\w\\|_\\)*=[#>]")
  (sql-set-product-feature
   'postgres :prompt-cont-regexp "^\\(\\w\\|_\\)*[-(][#>]"))

;;; allow-line-as-region-for-function adds an "-or-line" version of
;;; the given comment function which (un)comments the current line is
;;; the mark is not active.  This code comes from Aquamac's osxkeys.el
;;; and is licensed under the GPL

;; (taken from textmate.el -- jmibanez)

(defmacro allow-line-as-region-for-function (orig-function)
  "Add an `-or-line` version to a ORIG-FUNCTION."
  `(defun ,(intern (concat (symbol-name orig-function) "-or-line"))
       ()
     ,(format "Like `%s', but acts on the current line if mark is not active."
              orig-function)
     (interactive)
     (if mark-active
         (call-interactively (function ,orig-function))
       (save-excursion
         ;; define a region (temporarily) -- so any C-u prefixes etc. are preserved.
         (beginning-of-line)
         (set-mark (point))
         (end-of-line)
         (call-interactively (function ,orig-function))))))

(unless (fboundp 'comment-or-uncomment-region-or-line)
  (allow-line-as-region-for-function comment-or-uncomment-region))

(global-set-key [(super /)] #'comment-or-uncomment-region-or-line)

;;; development.init.el ends here
