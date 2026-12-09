;;; -*- lexical-binding: t; -*-
(require 'early-init (expand-file-name "early-init" user-emacs-directory))

(defun jds/tangle-jds-config-on-save ()
  "Tangle `jds-config.org' when it is saved."
  (when (equal (buffer-file-name)
               (expand-file-name "jds-config.org" user-emacs-directory))
    (let ((org-confirm-babel-evaluate nil)
          (prog-mode-hook nil))
      (org-babel-tangle))))

(add-hook 'after-save-hook #'jds/tangle-jds-config-on-save)

(defun jds/normalize-tangled-init ()
  "Normalize indentation of the freshly tangled init.el.
Runs in the tangled file's buffer; does nothing for other files."
  (when (equal (buffer-file-name)
               (expand-file-name "init.el" user-emacs-directory))
    (let ((indent-tabs-mode nil)
          (tab-width 8)
          (delay-mode-hooks t))
      (unless (derived-mode-p 'emacs-lisp-mode)
        (emacs-lisp-mode))
      ;; Leading tabs -> spaces, skipping multi-line strings.
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*\t[ \t]*" nil t)
          (unless (nth 3 (syntax-ppss (match-beginning 0)))
            (let ((col (current-column)))
              (replace-match (make-string col ?\s))))))
      (indent-region (point-min) (point-max))
      (delete-trailing-whitespace)
      (save-buffer))))

(add-hook 'org-babel-post-tangle-hook #'jds/normalize-tangled-init)

(defvar jds/cheatsheet-file
  (expand-file-name "jds-config.org" user-emacs-directory)
  "Source file for `jds/tip'; expects a top-level `* Cheatsheet' heading.")

(defun jds/cheatsheet-bullets ()
  "Return bulleted items from the `* Cheatsheet' section as strings.
Multi-line bullets are joined with spaces; sub-bullets are folded
into their parent. Returns nil if the section can't be found."
  (when (file-readable-p jds/cheatsheet-file)
    (with-temp-buffer
      (insert-file-contents jds/cheatsheet-file)
      (goto-char (point-min))
      (when (re-search-forward "^\\* Cheatsheet" nil t)
        (let (bullets current)
          (cl-flet ((flush ()
                      (when current
                        (push (mapconcat #'identity
                                         (nreverse current) " ")
                              bullets)
                        (setq current nil))))
            (forward-line 1)
            (catch 'done
              (while (not (eobp))
                (let ((line (buffer-substring-no-properties
                             (line-beginning-position)
                             (line-end-position))))
                  (cond
                   ((string-match "\\`\\* " line)   ; next top-level
                    (flush) (throw 'done nil))
                   ((string-match "\\`- " line)     ; new bullet
                    (flush)
                    (setq current (list (substring line 2))))
                   ((and current (string-match "\\`[ \t]" line))
                    (push (string-trim line) current))
                   ((string-empty-p (string-trim line))
                    (flush))
                   (t (flush))))
                (forward-line 1))
              (flush)))
          (nreverse bullets))))))

(defun jds/tip ()
  "Show a random tip drawn from the `* Cheatsheet' section."
  (interactive)
  (let ((bullets (jds/cheatsheet-bullets)))
    (if (null bullets)
        (message "jds/tip: no cheatsheet bullets found in %s"
                 jds/cheatsheet-file)
      (let ((tip (nth (random (length bullets)) bullets)))
        (with-current-buffer (get-buffer-create "*emacs-tip*")
          (let ((inhibit-read-only t))
            (erase-buffer)
            (when (fboundp 'org-mode) (org-mode))
            (insert "* Try this\n\n")
            (insert "- " tip "\n\n")
            (insert (format "/=M-x jds/tip= for another — %d tips total/\n"
                            (length bullets)))
            (goto-char (point-min))
            (read-only-mode 1))
          (display-buffer (current-buffer)
                          '((display-buffer-pop-up-window)
                            (window-height . 14))))))))

;; Show a tip on startup, briefly after Emacs is idle so it doesn't
;; race the startup sequence.
(add-hook 'emacs-startup-hook
          (lambda ()
            (run-with-idle-timer 2 nil #'jds/tip)))

(straight-use-package 'use-package)

(dolist (pkg '(project xref seq map eldoc flymake jsonrpc eglot))
  (straight-use-package `(,pkg :type built-in)))

(straight-use-package
 '(org :host github :repo "emacs-straight/org-mode"))

(require 'server)
(unless (server-running-p)
  (server-start))

(setq user-full-name "Jason Sewall"
      user-mail-address "jasewall@nvidia.com")

(setq calendar-location-name "Pemaquid, ME")

(setq calendar-time-zone (* 60 5)
      calendar-standard-time-zone-name "EST"
      calendar-daylight-time-zone-name "EDT")

(use-package emacs
  :straight (:type built-in)
  :init
  (setq use-package-verbose t
        load-prefer-newer t
        inhibit-startup-message t
        ;; Backups
        backup-directory-alist '(("." . "~/.emacs.d/backups"))
        delete-old-versions -1
        version-control t
        vc-make-backup-files t
        auto-save-file-name-transforms '((".*" "~/.emacs.d/auto-save-list/" t))
        ;; Uniquify
        uniquify-buffer-name-style 'reverse
        uniquify-after-kill-buffer-p t
        ;; Editing
        sentence-end-double-space t
        require-final-newline t
        read-quoted-char-radix 16
        ;; Diffs
        diff-switches "-u"
        vc-diff-switches '("-b" "-B" "-u")
        vc-git-diff-switches nil
        vc-follow-symlinks t
        ;; Font lock
        font-lock-maximum-decoration t)
  (setq-default tab-width 2
                indent-tabs-mode nil)
  :config
  (column-number-mode 1)
  (display-time-mode 1)
  (show-paren-mode 1)
  (global-font-lock-mode 1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (repeat-mode 1)
  (tab-bar-mode 1)
  (when (fboundp 'pixel-scroll-precision-mode)
    (pixel-scroll-precision-mode 1))
  (setq use-short-answers t))

(when (eq system-type 'darwin)
  (setq ns-command-modifier  'meta
        mac-command-modifier 'meta
        ns-option-modifier   'meta
        mac-option-modifier  'meta))

(use-package exec-path-from-shell
  :straight t
  :if (or (memq window-system '(mac ns x pgtk pure-gtk))
          (daemonp))
  :config
  (dolist (var '("PATH"
                 "MANPATH"
                 "GITHUB_TOKEN"))
    (add-to-list 'exec-path-from-shell-variables var))
  (exec-path-from-shell-initialize))

(use-package hydra
  :straight t)

(defun jds/flymake-eldoc-on-line (report-doc &rest _)
  "Like `flymake-eldoc-function' but for the whole current line.
Returns a string suitable for eldoc when there is at least one
flymake diagnostic anywhere between =line-beginning-position= and
=line-end-position=."
  (let ((diags (flymake-diagnostics
                (line-beginning-position) (line-end-position))))
    (when diags
      (funcall report-doc
               (mapconcat
                (lambda (d)
                  (format "[%s] %s"
                          (flymake-diagnostic-type d)
                          (flymake-diagnostic-text d)))
                diags "\n")))))

(defun jds/flymake-line-message ()
  "Echo flymake diagnostics for the current line, if any."
  (interactive)
  (let ((diags (flymake-diagnostics
                (line-beginning-position) (line-end-position))))
    (if diags
        (message "%s"
                 (mapconcat
                  (lambda (d)
                    (format "[%s] %s"
                            (flymake-diagnostic-type d)
                            (flymake-diagnostic-text d)))
                  diags "\n"))
      (message "No flymake diagnostics on this line"))))

(defun jds/setup-flymake-eldoc ()
  "Swap flymake's point-only eldoc reporter for a line-aware one."
  (remove-hook 'eldoc-documentation-functions
               #'flymake-eldoc-function t)
  (add-hook 'eldoc-documentation-functions
            #'jds/flymake-eldoc-on-line nil t))

(use-package flymake
  :straight (:type built-in)
  :hook ((prog-mode . flymake-mode)
         (flymake-mode . jds/setup-flymake-eldoc))
  :bind (:map flymake-mode-map
              ("M-n" . flymake-goto-next-error)
              ("M-p" . flymake-goto-prev-error)
              ("C-c ! l" . flymake-show-buffer-diagnostics)
              ("C-c !"   . jds/flymake-line-message)))

(use-package key-chord
  :straight t
  :init (key-chord-mode 1))

(use-package dash
  :straight t)

(setq savehist-file "~/.emacs.d/savehist"
      history-length t
      history-delete-duplicates t
      savehist-save-minibuffer-history 1
      savehist-additional-variables
      '(kill-ring search-ring regexp-search-ring))
(savehist-mode 1)

(desktop-save-mode 1)
(setq desktop-restore-eager 10)

(defhydra hydra-desktop (:color blue)
          "desktop"
          ("c" desktop-clear "clear")
          ("s" desktop-save "save")
          ("r" desktop-revert "revert")
          ("d" desktop-change-dir "dir"))

(when window-system
  (global-unset-key "\C-z"))
(when window-system
  (global-unset-key "\C-x\C-z"))

(global-unset-key "\C-x\C-c")
(global-set-key "\C-x\C-c\C-v" 'save-buffers-kill-emacs)

(setq frame-title-format
      (concat  "emacs@" (system-name)))
(unless window-system
  (send-string-to-terminal (concat "\ek" frame-title-format "\e\\")))

(use-package ace-window
  :straight t)
(defhydra hydra-window (global-map "C-x w")
          "
Movement^^        ^Split^         ^Switch^      ^Resize^
----------------------------------------------------------------
_h_ ←         _v_ertical      _b_uffer        _q_ X←
_j_ ↓         _x_ horizontal  _f_ind files    _w_ X↓
_k_ ↑         _z_ undo        _a_ce 1     _e_ X↑
_l_ →         _Z_ reset       _s_wap      _r_ X→
_F_ollow        _D_lt Other     _S_ave      max_i_mize
_SPC_ cancel    _o_nly this     _d_elete
"
          ("h" windmove-left )
          ("j" windmove-down )
          ("k" windmove-up )
          ("l" windmove-right )
          ("q" hydra-move-splitter-left)
          ("w" hydra-move-splitter-down)
          ("e" hydra-move-splitter-up)
          ("r" hydra-move-splitter-right)
          ("F" follow-mode)
          ("a" (lambda ()
                 (interactive)
                 (ace-window 1)
                 (add-hook 'ace-window-end-once-hook
                           'hydra-window/body))
           )
          ("v" (lambda ()
                 (interactive)
                 (split-window-right)
                 (windmove-right))
           )
          ("x" (lambda ()
                 (interactive)
                 (split-window-below)
                 (windmove-down))
           )
          ("s" (lambda ()
                 (interactive)
                 (ace-window 4)
                 (add-hook 'ace-window-end-once-hook
                           'hydra-window/body)))
          ("S" save-buffer)
          ("d" delete-window)
          ("D" (lambda ()
                 (interactive)
                 (ace-window 16)
                 (add-hook 'ace-window-end-once-hook
                           'hydra-window/body))
           )
          ("b" switch-to-buffer :exit t)
          ("f" find-file :exit t)
          ("o" delete-other-windows)
          ("i" ace-maximize-window)
          ("z" (progn
                 (winner-undo)
                 (setq this-command 'winner-undo))
           )
          ("Z" winner-redo)
          ("SPC" nil))

;;; -*- lexical-binding: t; -*-

(use-package vertico
  :straight (vertico :files (:defaults "extensions/*"))
  :bind (("C-x M-r" . vertico-repeat)
         :map vertico-map
         ("C-l" . vertico-directory-delete-word)
         ("M-g" . vertico-multiform-grid)
         ("M-q" . vertico-multiform-flat))
  :init (vertico-mode 1)
  :config (progn
            (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)
            (vertico-mouse-mode 1)
            (vertico-multiform-mode 1)
            (setq vertico-multiform-categories '((consult-grep buffer))
                  vertico-multiform-commands '((tmm-menubar flat)
                                               (tmm-shortcut flat)))))

(use-package orderless
  :straight t
  :after vertico
  :config (progn
            (setq orderless-matching-styles '(orderless-regexp
                                              orderless-initialism
                                              orderless-prefixes)
                  orderless-component-separator #'orderless-escapable-split-on-space)

            ;; Use the built-in "partial-completion" style to complete
            ;; file inputs such as "/e/ni/co.nix" into
            ;; "/etc/nixos/configuration.nix".  The "basic" style is
            ;; needed to support the hostname completion in the TRAMP
            ;; inputs such as "/sshx:HOSTNAME".
            (setq completion-category-defaults nil
                  completion-category-overrides '((file (styles basic partial-completion))))

            (setq completion-styles '(orderless))

            (defun vifon/orderless-without-if-bang (pattern index total)
              (when (string-prefix-p "!" pattern)
                `(orderless-without-literal . ,(substring pattern 1))))
            (defun vifon/orderless-literal-if-equal (pattern index total)
              (when (string-suffix-p "=" pattern)
                `(orderless-literal . ,(substring pattern 0 -1))))
            (setq orderless-style-dispatchers '(vifon/orderless-without-if-bang
                                                vifon/orderless-literal-if-equal))))

(use-package embark
  :straight t
  :bind (("C-c o" . embark-act)
         ("C-."   . embark-act)
         :map minibuffer-local-map
         ("M-o"   . embark-act)
         :map embark-command-map
         ;; Unbind the dangerous `global-set-key' and `local-set-key'
         ;; actions.  It's far too easy to accidentally bind over some
         ;; `self-insert-command' binding or even over
         ;; \\[keyboard-quit].
         ("g" . nil)
         ("l" . nil))
  :config (progn
            (setq embark-mixed-indicator-delay 2)

            ;; Make the eval action editable.  Evaluating code
            ;; in-place is simple enough without Embark, if I invoke
            ;; it with Embark, I almost definitely want to edit the
            ;; expression beforehand.  And even if not, I can
            ;; just confirm.
            (cl-pushnew 'embark--allow-edit
                        (alist-get 'pp-eval-expression embark-target-injection-hooks))

            ;; Reload the project list after using
            ;; C-u `embark-act' with `project-forget-project'.
            (cl-pushnew 'embark--restart
                        (alist-get 'project-forget-project embark-post-action-hooks))

            (defun embark-act-with-eval (expression)
              "Evaluate EXPRESSION and call `embark-act' on the result."
              (interactive "sExpression: ")
              (with-temp-buffer
                (let ((expr-value (eval (read expression))))
                  (insert (if (stringp expr-value)
                              expr-value
                            (format "%S" expr-value))))
                (embark-act)))

            (dolist (keymap (list embark-variable-map embark-expression-map))
              (define-key keymap (kbd "v") #'embark-act-with-eval))

            ;; Source: https://github.com/oantolin/embark/wiki/Additional-Actions#attaching-file-to-an-email-message
            (autoload 'gnus-dired-attach "gnus-dired" nil t)
            (defun embark-attach-file (file)
              "Attach FILE to an email message."
              (interactive "fAttach: ")
              (gnus-dired-attach (list file)))
            (bind-key "a" #'embark-attach-file embark-file-map)))

(use-package embark-consult
  :straight t
  :after (embark consult))

(use-package marginalia
  :straight t
  :after vertico
  :demand t                     ; :demand applies to :bind but not
                                        ; :after.  We want to eagerly load
                                        ; marginalia once vertico is loaded.
  :bind (:map minibuffer-local-map
              ("C-o" . marginalia-cycle))
  :config (marginalia-mode 1))

(use-package consult
  :straight t
  :bind (("M-s f" . consult-line)
         ("M-g g" . consult-line)
         ("M-g o" . consult-outline)
         ("M-g i" . consult-imenu)
         ("M-g r" . consult-ripgrep)
         ("C-x C-r" . consult-recent-file)
         ([remap switch-to-buffer] . consult-buffer)
         ([remap yank-pop] . consult-yank-pop)
         ([remap goto-line] . consult-goto-line)
         :map minibuffer-local-map
         ([remap previous-matching-history-element] . consult-history)
         :map isearch-mode-map
         ("TAB" . vifon/isearch-to-consult-line))
  :config (progn
            (setq consult-project-root-function #'vc-root-dir)
            (consult-customize
             consult-ripgrep consult-grep
             consult-buffer consult-recent-file
             :preview-key "M-.")

            (defun vifon/orderless-fix-consult-tofu (pattern index total)
              "Ignore the last character which is hidden and used only internally."
              (when (string-suffix-p "$" pattern)
                `(orderless-regexp . ,(concat (substring pattern 0 -1)
                                              "[\x200000-\x300000]*$"))))

            (dolist (command '(consult-buffer consult-line))
              (advice-add command :around
                          (lambda (orig &rest args)
                            (let ((orderless-style-dispatchers (cons #'vifon/orderless-fix-consult-tofu
                                                                     orderless-style-dispatchers)))
                              (apply orig args)))))

            ;; Disable consult-buffer project-related capabilities as
            ;; they are very slow in TRAMP.
            ;; (Consult renamed these from `consult--source-*' to the public
            ;; `consult-source-*', and the defaults are now the -hidden
            ;; project variants.)
            (setq consult-buffer-sources
                  (seq-remove (lambda (src)
                                (string-prefix-p "consult-source-project-"
                                                 (symbol-name src)))
                              consult-buffer-sources))

            (setq consult-source-hidden-buffer
                  (plist-put consult-source-hidden-buffer :narrow ?h))

            (defun vifon/isearch-to-consult-line ()
              "Search using `consult-line' what was being searched with `isearch'."
              (interactive)
              (isearch-exit)
              (let ((query (if isearch-regexp
                               isearch-string
                             (regexp-quote isearch-string))))
                (consult-line query)))))

(use-package corfu
  :straight (corfu :files (:defaults "extensions/*"))
  :init (global-corfu-mode 1)
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-cycle t)
  :config
  (require 'corfu-popupinfo)
  (corfu-popupinfo-mode 1))

;; Completion-at-point extensions. Plays the role company-backends did
;; for company-mode: dabbrev, file paths, keywords, abbrevs, etc.
(use-package cape
  :straight t
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-keyword))


;;; https://with-emacs.com/posts/tutorials/customize-completion-at-point/
(autoload 'ffap-file-at-point "ffap")
(add-hook 'completion-at-point-functions
          (defun complete-path-at-point+ ()
            (let ((fn (ffap-file-at-point))
                  (fap (thing-at-point 'filename)))
              (when (and (or fn (equal "/" fap))
                         (save-excursion
                           (search-backward fap (line-beginning-position) t)))
                (list (match-beginning 0)
                      (match-end 0)
                      #'completion-file-name-table :exclusive 'no))))
          'append)

;;; Add prompt indicator to `completing-read-multiple'.
;;; We display [CRM<separator>], e.g., [CRM,] if the separator is a comma.
;;;
;;; Taken from the Vertico docs.
(defun crm-indicator (args)
  (cons (format "[CRM%s] %s"
                (replace-regexp-in-string
                 "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                 crm-separator)
                (car args))
        (cdr args)))
(advice-add #'completing-read-multiple :filter-args #'crm-indicator)

(setq enable-recursive-minibuffers t)
(minibuffer-depth-indicate-mode 1)

;;; Use the completing-read UI for the M-tab completion unless
;;; overridden (for example by `corfu').
(setq-default completion-in-region-function
              (lambda (&rest args)
                (apply (if vertico-mode
                           #'consult-completion-in-region
                         #'completion--in-region)
                       args)))

(use-package ef-themes
  :straight t
  :config
  (setq ef-themes-to-toggle '(ef-dream ef-frost))
  (load-theme 'ef-dream :no-confirm))

(use-package minions
  :straight t
  :config (minions-mode 1))

(use-package breadcrumb
  :straight t
  :hook ((prog-mode . breadcrumb-local-mode)
         (text-mode . breadcrumb-local-mode)))

(prefer-coding-system 'utf-8)
(setq-default buffer-file-coding-system 'utf-8-unix)
(set-default-coding-systems 'utf-8-unix)
(setq-default default-buffer-file-coding-system 'utf-8-unix)
(define-coding-system-alias 'UTF-8 'utf-8)

(defmacro my/insert-unicode (unicode-name)
  `(lambda () (interactive)
     (insert-char (cdr (assoc-string ,unicode-name (ucs-names))))))

(when (display-graphic-p)
  (setq x-select-request-type '(UTF8_STRING COMPOUND_TEXT TEXT STRING)))

(bind-key "M-/" 'hippie-expand)

(defun sanityinc/dabbrev-friend-buffer (other-buffer)
  (< (buffer-size other-buffer) (* 1 1024 1024)))
(setq dabbrev-friend-buffer-function 'sanityinc/dabbrev-friend-buffer)

(setq hippie-expand-try-functions-list
      '(try-expand-all-abbrevs
        try-complete-file-name-partially
        try-complete-file-name
        try-expand-dabbrev
        try-expand-dabbrev-from-kill
        try-expand-dabbrev-all-buffers
        try-expand-list
        try-expand-line
        try-complete-lisp-symbol-partially
        try-complete-lisp-symbol))

(use-package diminish
  :straight t
  :init (diminish 'eldoc-mode))

(use-package eglot
  :straight (:type built-in)
  :config
  (add-to-list 'eglot-server-programs
               '(c-mode c++-mode cuda-mode
                        . ("clangd"
                           "-j=4"
                           "--malloc-trim"
                           "--log=error"
                           "--background-index"
                           "--clang-tidy"
                           "--cross-file-rename"
                           "--completion-style=detailed"
                           "--pch-storage=memory"
                           "--header-insertion=never"
                           "--header-insertion-decorators=0")))
  ;; basedpyright for type-aware completion, hover docs, and rename.
  ;; Ruff is handled separately by apheleia (format) and could also
  ;; be run as a flymake lint via flymake-ruff if you wanted, but
  ;; basedpyright's diagnostics + mypy + ty already cover lots.
  (add-to-list 'eglot-server-programs
               '(python-ts-mode . ("basedpyright-langserver" "--stdio"))))

(defvar jds/tool-requirements
  `((latex "LaTeX"
           ("latexmk" "latexmk"  "default build command"  "apt install latexmk  |  brew install latexmk")
           ("evince"  "evince"   "PDF viewer with SyncTeX" "apt install evince (optional; falls back to xdg-open/open)")
           ("texlab"  "texlab"   "LSP: completion/diagnostics" "cargo install --locked --git https://github.com/latex-lsp/texlab"))
    (markdown "Markdown"
              ("marksman" "marksman" "LSP: hover/refs/links" "brew install marksman  |  release binary: https://github.com/artempyanykh/marksman/releases")
              ("pandoc"   "pandoc"   "export & live preview"  "apt install pandoc  |  brew install pandoc"))
    (toml "TOML"
          ("taplo" "taplo" "schema-aware LSP" "cargo install --locked taplo-cli --features lsp"))
    (yaml "YAML"
          ("yaml-language-server" "yaml-language-server" "schema validation LSP" "npm install -g yaml-language-server"))
    (rust "Rust"
          ("rustup"         "rustup"         "toolchain manager (rust-analyzer is run via it)" "https://rustup.rs")
          ("rust-analyzer"  ,(lambda () (and (executable-find "rustup")
                                             (zerop (call-process "rustup" nil nil nil
                                                                  "which" "rust-analyzer"))))
           "LSP" "rustup component add rust-analyzer")
          ("cargo-clippy"   "cargo-clippy"   "lints (flymake backend)" "rustup component add clippy"))
    (c "C/C++/CUDA"
       ("clangd" "clangd" "LSP" "apt install clangd  |  brew install llvm"))
    (spell "Spell checking"
           ("aspell or hunspell" ,(lambda () (or (executable-find "aspell")
                                                 (executable-find "hunspell")))
            "flyspell backend" "apt install aspell aspell-en  |  brew install aspell")
           ("jinx (faster than flyspell)" ,(lambda () jds/jinx-available)
            "needs enchant-2 headers + a C compiler; flyspell is used instead"
            "apt install libenchant-2-dev  |  brew install enchant pkgconf")))
  "Per-feature external requirements: (KEY LABEL (NAME TEST WHY HINT)...).")

(defvar jds/tools--warned nil
  "Feature keys already warned about this session.")

(defun jds/tools--missing (key)
  "Return the missing requirements (list of entries) for feature KEY."
  (let (missing)
    (dolist (req (cddr (assq key jds/tool-requirements)))
      (let ((test (nth 1 req)))
        (unless (if (functionp test) (funcall test) (executable-find test))
          (push req missing))))
    (nreverse missing)))

(defun jds/tools--format (label missing)
  (concat (format "%s: missing local tools\n" label)
          (mapconcat (lambda (r)
                       (format "  • %s — %s\n      install: %s" (nth 0 r) (nth 2 r) (nth 3 r)))
                     missing "\n")))

(defun jds/tools-warn (key)
  "Warn once per session about missing tools for feature KEY."
  (unless (or (memq key jds/tools--warned)
              (file-remote-p default-directory))
    (push key jds/tools--warned)
    (when-let* ((missing (jds/tools--missing key)))
      (display-warning
       'jds-tools
       (jds/tools--format (nth 1 (assq key jds/tool-requirements)) missing)
       :warning))))

(defun jds/check-tools ()
  "Report on every external tool this config can use, on this machine."
  (interactive)
  (with-current-buffer (get-buffer-create "*jds-tools*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (entry jds/tool-requirements)
        (let ((missing (jds/tools--missing (car entry))))
          (insert (if missing
                      (concat (jds/tools--format (cadr entry) missing) "\n\n")
                    (format "%s: all found\n\n" (cadr entry))))))
      (insert "Python: run M-x jds/python-check-tools (C-u to force).\n")
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(dolist (pair '((LaTeX-mode-hook     . latex)
                (markdown-mode-hook  . markdown)
                (toml-ts-mode-hook   . toml)
                (yaml-ts-mode-hook   . yaml)
                (rustic-mode-hook    . rust)
                (rust-ts-mode-hook   . rust)
                (c-mode-hook         . c)
                (c++-mode-hook       . c)
                (cuda-mode-hook      . c)
                (text-mode-hook      . spell)))
  (let ((key (cdr pair)))
    (add-hook (car pair) (lambda () (jds/tools-warn key)))))

(defun jds/check-shadowed-builtins ()
  "Warn if straight-managed copies shadow libraries built into Emacs."
  (let (shadowed)
    (dolist (lib '("eglot" "flymake" "project" "xref" "eldoc" "jsonrpc"
                   "seq" "map" "tramp" "which-key"))
      (let ((file (locate-library lib)))
        (when (and file (string-match-p "/straight/" file))
          (push (format "%s (%s)" lib (abbreviate-file-name file)) shadowed))))
    (when shadowed
      (display-warning
       'jds-tools
       (format "Straight copies shadow built-in libraries:\n  %s\nRun M-x straight-remove-unused-repos, delete the stale dirs in straight/build, and restart."
               (string-join (nreverse shadowed) "\n  "))
       :warning))))

(add-hook 'emacs-startup-hook #'jds/check-shadowed-builtins)

(use-package treesit-auto
  :straight t
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

(use-package eldoc-box
  :straight t
  :hook (eglot-managed-mode . eldoc-box-hover-mode)
  :custom
  (eldoc-box-max-pixel-width 600)
  (eldoc-box-max-pixel-height 400))

(use-package tramp
  :straight (:type built-in)
  :init (setq tramp-unified-filename t))

(add-hook 'term-mode-hook
          (lambda ()
            (setq term-buffer-maximum-size 100000)))

;; Use this for remote so I can specify command line arguments
(defun my/remote-term (new-buffer-name cmd &rest switches)
  (setq term-ansi-buffer-name (concat "*" new-buffer-name "*"))
  (setq term-ansi-buffer-name (generate-new-buffer-name term-ansi-buffer-name))
  (setq term-ansi-buffer-name (apply 'make-term term-ansi-buffer-name cmd nil switches))
  (set-buffer term-ansi-buffer-name)
  (term-mode)
  (term-char-mode)
  (let (term-escape-char)
    ;; I wanna have find-file on C-x C-f -mm
    ;; your mileage may definitely vary, maybe it's better to put this in your
    ;; .emacs ...
    (term-set-escape-char ?\C-x))

  (switch-to-buffer term-ansi-buffer-name))

(use-package pcomplete
  :straight (:type built-in)
  :init (progn (require 'pcmpl-unix) (defun my/ssh-remote-term (hostname)
                                       (interactive (list (completing-read "Hostname: " (pcmpl-ssh-hosts))))
                                       (my/remote-term hostname "ssh" hostname))))

;; (defun helm-source-ssh-remote-term ()
;;   (helm-build-sync-source "SSH hostname"
;;     :candidates (lambda () (pcmpl-ssh-hosts))
;;     :filtered-candidate-transformer '(helm-adaptive-sort)
;;     :nomark t
;;     :action '(("Select host" . my/ssh-remote-term))))

;; (defun my/helm-ssh-remote-term ()
;;   (interactive)
;;   (helm :sources (helm-source-ssh-remote-term)
;;         :buffer "*helm-ssh-remote-term*"))

(defun my/local-term ()
  (interactive)
  (ansi-term "bash" "localhost"))

(straight-use-package
 '(eat :type git
       :host codeberg
       :repo "akib/emacs-eat"
       :files ("*.el" ("term" "term/*.el") "*.texi"
               "*.ti" ("terminfo/e" "terminfo/e/*")
               ("terminfo/65" "terminfo/65/*")
               ("integration" "integration/*")
               (:exclude ".dir-locals.el" "*-tests.el"))))

(add-hook 'shell-mode-hook 'ansi-color-for-comint-mode-on)
(add-hook 'comint-output-filter-functions 'comint-watch-for-password-prompt)

(use-package ibuffer
  :straight (:type built-in)
  :bind (("<f9>" . ibuffer))
  :init (setq ibuffer-shrink-to-minimum-size t
              ibuffer-always-show-last-buffer nil
              ibuffer-sorting-mode 'recency
              ibuffer-use-header-line t))

(add-to-list 'vc-handled-backends 'GIT)

(use-package git-link
  :straight t
  :init (global-set-key (kbd "C-c m l") 'git-link))

(add-to-list 'tramp-methods
             '("yadm"
               (tramp-login-program "yadm")
               (tramp-login-args (("enter")))
               (tramp-remote-shell "/bin/sh")
               (tramp-remote-shell-args ("-c"))))

(use-package magit
  :straight t
  :init (setq magit-auto-revert-mode t)
  :bind (("C-x C-g" . magit-status)))

(use-package project
  :straight (:type built-in))

(global-set-key "\C-cg" 'goto-line)

(use-package avy
  :straight t
  :init (defhydra hydra-avy (global-map "M-g" :color blue)
                  "avy-goto"
                  ("c" avy-goto-char "char")
                  ("C" avy-goto-char-2 "char-2")
                  ("w" avy-goto-word-1 "word")
                  ("s" avy-goto-subword-1 "subword")
                  ("u" link-hint-open-link "open-URI")
                  ("U" link-hint-copy-link "copy-URI"))
  :bind (("M-g g" . avy-goto-line)))

(defhydra hydra-goto-line (goto-map ""
                                    :pre (display-line-numbers-mode 1)
                                    :post (display-line-numbers-mode -1))
          "goto-line"
          ("g" goto-line "go")
          ("m" set-mark-command "mark" :bind nil)
          ("q" nil "quit"))

(global-set-key (kbd "<f10>") #'consult-menu-bar)

(use-package windmove
  :straight (:type built-in)
  :init (windmove-default-keybindings))
(global-set-key "\M-o" 'other-window)

(defun my/smarter-move-beginning-of-line (arg)
  "Move point back to indentation of beginning of line.

Move point to the first non-whitespace character on this line.
If point is already there, move to the beginning of the line.
Effectively toggle between the first non-whitespace character and
the beginning of the line.

If ARG is not nil or 1, move forward ARG - 1 lines first.  If
point reaches the beginning or end of the buffer, stop there."
  (interactive "^p")
  (setq arg (or arg 1))

  ;; Move lines first
  (when (/= arg 1)
    (let ((line-move-visual nil))
      (forward-line (1- arg))))

  (let ((orig-point (point)))
    (back-to-indentation)
    (when (= orig-point (point))
      (move-beginning-of-line 1))))

;; remap C-a to `smarter-move-beginning-of-line'
(global-set-key [remap move-beginning-of-line]
                'my/smarter-move-beginning-of-line)

(use-package rg
  :straight t
  :init (rg-enable-default-bindings))

(use-package phi-search
  :straight t
  :diminish phi-search
  :after multiple-cursors
  :bind (:map mc/keymap
              ("C-s" . phi-search)
              ("C-r" . phi-search-backward))
  :config
  ;; phi-search remembers the (window . buffer) it was started from.  If
  ;; that window gets deleted while the prompt is open, every phi-search
  ;; command -- including RET and C-g -- errors with "target window is
  ;; deleted", so the minibuffer can't be exited.  Before each command in
  ;; the prompt, point the search at a live window instead.
  (defun my/phi-search-repair-target ()
    (when (and phi-search--target
               (not (window-live-p (car phi-search--target))))
      (let* ((buf (cdr phi-search--target))
             (win (or (and (buffer-live-p buf) (get-buffer-window buf))
                      (let ((w (minibuffer-selected-window)))
                        (and (window-live-p w) w))
                      (next-window (minibuffer-window) 'nomini))))
        (setcar phi-search--target win)
        (unless (buffer-live-p buf)
          (setcdr phi-search--target (window-buffer win))))))
  (add-hook 'phi-search-hook
            (lambda ()
              (add-hook 'pre-command-hook #'my/phi-search-repair-target nil t))))

(use-package yasnippet
  :straight t
  :init (yas-global-mode 1))

(use-package which-key
  :straight (:type built-in)   ; built in since Emacs 30
  :init (which-key-mode))

(use-package aggressive-indent
  :straight t)

(use-package multiple-cursors
  :straight t
  :init (defhydra multiple-cursors-hydra (global-map "C-x m")
                  "
     ^Up^            ^Down^        ^Other^
----------------------------------------------
[_p_]   Next    [_n_]   Next    [_l_] Edit lines
[_P_]   Skip    [_N_]   Skip    [_a_] Mark all
[_M-p_] Unmark  [_M-n_] Unmark  [_r_] Mark by regep
^ ^             ^ ^             [_i_] Insert numbers
^ ^             ^ ^             [_h_] Hide unmatched
^ ^             ^ ^             [_s_] Sort regions
^ ^             ^ ^             [_q_] Quit
"
                  ("i" mc/insert-numbers)
                  ("h" mc-hide-unmatched-lines-mode)
                  ("s" mc/sort-regions)
                  ("l" mc/edit-lines :exit t)
                  ("a" mc/mark-all-like-this :exit t)
                  ("n" mc/mark-next-like-this)
                  ("N" mc/skip-to-next-like-this)
                  ("M-n" mc/unmark-next-like-this)
                  ("p" mc/mark-previous-like-this)
                  ("P" mc/skip-to-previous-like-this)
                  ("M-p" mc/unmark-previous-like-this)
                  ("r" mc/mark-all-in-region-regexp :exit t)
                  ("q" nil))
  :bind (("C-^" . set-rectangular-region-anchor)
         ("M-3" . mc/mark-next-like-this)
         ("M-4" . mc/mark-previous-like-this)
         ("M-#" . mc/unmark-next-like-this)
         ("M-$" . mc/unmark-previous-like-this)))

(use-package expand-region
  :straight t
  :defer t
  :bind (("M-2" . er/expand-region)))

(defun my/forward-transpose-whitespace (begin end)
  "If mark is active, swap leading whitespace with region between
      point and mark. If mark isn't active, find the first
      non-whitespace character after point and swap it with the
      whitespace before it. To start, place point on character or at
      start of region."
  (interactive "*r")
  (let* ((string-to-be-switched
          (if (use-region-p)
              (delete-and-extract-region begin end)
            (progn
              (skip-chars-forward "[:space:]")
              (delete-and-extract-region (point) (1+ (point))))))
         (right-anchor (point))
         (whitespace
          (progn
            (skip-chars-backward "[:space:]")
            (delete-and-extract-region (point) right-anchor))))
    (insert string-to-be-switched whitespace)))

(global-set-key (kbd "C-c t") 'my/forward-transpose-whitespace)

(defun my/unfill-paragraph (&optional region)
  "Takes a multi-line paragraph and makes it into a single line of text."
  (interactive (progn
                 (barf-if-buffer-read-only)
                 (list t)))
  (let ((fill-column (point-max)))
    (fill-paragraph nil region)))
(bind-key "C-x M-q" 'my/unfill-paragraph)

(defun my/fill-or-unfill-paragraph (&optional unfill region)
  "Fill paragraph (or REGION).
  With the prefix argument UNFILL, unfill it instead."
  (interactive (progn
                 (barf-if-buffer-read-only)
                 (list (if current-prefix-arg 'unfill) t)))
  (let ((fill-column (if unfill (point-max) fill-column)))
    (fill-paragraph nil region)))
(bind-key "M-q" 'my/fill-or-unfill-paragraph)

(remove-hook 'text-mode-hook #'turn-on-auto-fill)
(add-hook 'text-mode-hook 'turn-on-visual-line-mode)

(bind-key "M-SPC" 'cycle-spacing)

(use-package ws-butler
  :straight t
  :hook (prog-mode . ws-butler-mode))

(use-package vundo
  :straight t
  :bind (("C-x u" . vundo))
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))

(setq org-src-window-setup 'current-window)

(use-package org-modern
  :straight t
  :hook (org-mode . org-modern-mode))

(use-package org-appear
  :straight t
  :hook (org-mode . org-appear-mode))

(defun my/copy-code-as-org-block-and-gist (beg end)
  (interactive "r")
  (let ((filename (file-name-base))
        (mode (symbol-name major-mode))
        (contents
         (if (use-region-p) (buffer-substring beg end) (buffer-string)))
        (gist (if (use-region-p) (gist-region beg end) (gist-buffer))))
    (kill-new
     (format "\n[[%s][Gist: %s]]\n#+begin_src %s\n%s\n#+end_src\n"
             (oref (oref gist :data) :html-url) filename
             (replace-regexp-in-string "-mode$" "" mode)
             contents))))

(use-package compile
  :straight (:type built-in)
  :init (progn
          (add-hook 'c-mode-common-hook (lambda () (local-set-key "\C-c\C-m" 'compile)))
          (add-hook 'fortran-mode-hook (lambda () (local-set-key "\C-c\C-m" 'compile)))
          (add-hook 'f90-mode-hook (lambda () (local-set-key "\C-c\C-m" 'compile)))
          (add-hook 'makefile-gmake-mode-hook (lambda () (local-set-key "\C-c\C-m" 'compile)))
          (add-hook 'compilation-mode-hook (lambda () (local-set-key "\C-c\C-m" 'compile))))
  (setq compilation-scroll-output 'first-error))

(defhydra hydra-next-error
          (global-map "C-x")
          "
Compilation errors:
_j_: next error        _h_: first error    _q_uit
_k_: previous error    _l_: last error
"
          ("`" next-error     nil)
          ("j" next-error     nil :bind nil)
          ("k" previous-error nil :bind nil)
          ("h" first-error    nil :bind nil)
          ("l" (condition-case err
                   (while t
                     (next-error))
                 (user-error nil))
           nil :bind nil)
          ("q" nil            nil :color blue))

(defvar jds/jinx-available
  (and (executable-find "pkg-config")
       (executable-find "cc")
       (zerop (call-process "pkg-config" nil nil nil "--exists" "enchant-2")))
  "Non-nil when jinx's build requirements (enchant-2 headers, a C compiler) exist.")

;; `:if' alone would still let straight clone jinx (the straight form is
;; emitted outside the conditional), so guard the whole form.
(when jds/jinx-available
  (use-package jinx
    :straight t
    :defer t))

(defun jds/spellcheck-enable ()
  "Enable `jinx-mode' if usable, otherwise fall back to `flyspell-mode'."
  (unless (and jds/jinx-available
               (require 'jinx nil t)
               (condition-case err
                   (progn (jinx-mode 1) t)
                 (error
                  (message "jinx failed (%s); falling back to flyspell"
                           (error-message-string err))
                  (ignore-errors (jinx-mode -1))
                  nil)))
    (flyspell-mode 1)))

(defun jds/spell-correct ()
  "Correct the word at point with jinx or flyspell, whichever is active."
  (interactive)
  (if (bound-and-true-p jinx-mode)
      (call-interactively #'jinx-correct)
    (call-interactively #'ispell-word)))

(add-hook 'text-mode-hook #'jds/spellcheck-enable)
(global-set-key (kbd "C-c $") #'jds/spell-correct)

(defun jds/latex-setup ()
  "Per-buffer LaTeX setup."
  (visual-line-mode 1)
  (when (executable-find "latexmk")
    (setq TeX-command-default "LatexMk"))
  (when (executable-find "texlab")
    (eglot-ensure)))

(use-package auctex
  :straight t
  :defer t
  :hook (LaTeX-mode . jds/latex-setup)
  :custom
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-source-correlate-method 'synctex)
  (TeX-source-correlate-start-server t)
  :config
  ;; Only force Evince when it exists; otherwise AUCTeX's own viewer
  ;; defaults (xdg-open / open) apply, without SyncTeX.
  (when (executable-find "evince")
    (setq TeX-view-program-selection '((output-pdf "Evince"))))
  (TeX-source-correlate-mode 1))

(use-package auctex-latexmk
  :straight t
  :after tex
  :custom (auctex-latexmk-inherit-TeX-PDF-mode t)
  :config (auctex-latexmk-setup))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((LaTeX-mode latex-mode bibtex-mode) . ("texlab"))))

(use-package reftex
  :straight (:type built-in)
  :hook (LaTeX-mode . turn-on-reftex)
  :custom (reftex-plug-into-AUCTeX t))

(use-package sly
  :straight t
  :custom
  (inferior-lisp-program "sbcl"))

(defun my/eval-and-replace ()
  "Replace the preceding sexp with its value."
  (interactive)
  (backward-kill-sexp)
  (condition-case nil
      (prin1 (eval (read (current-kill 0)))
             (current-buffer))
    (error (message "Invalid expression")
           (insert (current-kill 0)))))

(global-set-key (kbd "C-x C-e") 'my/eval-and-replace)

(use-package python
  :straight (:type built-in)
  :hook (python-ts-mode . eglot-ensure)
  :mode (("\\.py\\'" . python-ts-mode)))

;; pyvenv supplies the activation primitives that pet drives.
(use-package pyvenv
  :straight t
  :after python
  :config
  (add-to-list 'global-mode-string
               '(pyvenv-virtual-env-name (" venv:" pyvenv-virtual-env-name " "))
               'append))

;; pet (Python Environment Tool) auto-detects the right venv per
;; project — looks at .venv/, .python-version, pyproject.toml. Works
;; with uv, poetry, pipenv, rye out of the box, no per-project setup.
;; pet-mode wires its findings into pyvenv, eglot, flymake-mypy, etc.
(use-package pet
  :straight t
  :config
  (add-hook 'python-base-mode-hook #'pet-mode -10))

(defvar jds/python-required-tools
  '(("basedpyright-langserver" "basedpyright" "type-aware LSP (eglot)")
    ("ruff"                    "ruff"         "formatter & linter (apheleia)")
    ("mypy"                    "mypy"         "static type checker (flymake-mypy)")
    ("ty"                      "ty"           "Astral type checker (flymake)"))
  "List of (EXECUTABLE UV-PACKAGE DESCRIPTION) for Python tooling.")

(defvar jds/python-tools--checked nil
  "Non-nil once we've reported on missing Python tools this session.")

(defun jds/python--find-tool (exe)
  "Locate EXE, preferring the project venv via pet when available."
  (or (and (fboundp 'pet-executable-find) (pet-executable-find exe))
      (executable-find exe)))

(defun jds/python-check-tools (&optional force)
  "Report any of `jds/python-required-tools' that aren't on PATH.
With prefix arg, re-check even if already reported this session."
  (interactive "P")
  (when (or force (not jds/python-tools--checked))
    (setq jds/python-tools--checked t)
    (let (missing)
      (dolist (entry jds/python-required-tools)
        (unless (jds/python--find-tool (car entry))
          (push entry missing)))
      (cond
       (missing
        (with-current-buffer (get-buffer-create "*python-tools*")
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "Python tools not found on PATH (or in project venv):\n\n")
            (dolist (m (nreverse missing))
              (insert (format "  • %s\n      %s\n      install: uv tool install %s\n\n"
                              (car m) (nth 2 m) (nth 1 m))))
            (insert "After installing, run M-x jds/python-check-tools to re-verify.\n")
            (insert "Or for project-local tools: uv add --dev <pkg> then uv sync.\n")
            (special-mode))
          (display-buffer (current-buffer))))
       (force
        (message "Python: all expected tools found"))))))

(add-hook 'python-base-mode-hook #'jds/python-check-tools)

(use-package apheleia
  :straight (apheleia
             :type git
             :host github
             :repo "radian-software/apheleia")
  :hook (python-ts-mode . apheleia-mode)
  :config
  ;; Use ruff format (apheleia knows ruff already; this makes sure
  ;; python-ts-mode buffers route to it).
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) 'ruff))

(with-eval-after-load 'apheleia
  (setf (alist-get 'jds-latexindent apheleia-formatters)
        '("latexindent" "--logfile=/dev/null"
          (when-let ((root (locate-dominating-file default-directory
                                                   "latexindent.yaml")))
            (concat "-l=" (expand-file-name "latexindent.yaml" root)))
          input))
  (setf (alist-get 'jds-tex-trailing-nl apheleia-formatters)
        '("perl" "-0pe" "s/\\n+\\z/\\n/"))
  (setf (alist-get 'LaTeX-mode apheleia-mode-alist)
        '(jds-latexindent jds-tex-trailing-nl)))

(add-hook 'LaTeX-mode-hook #'apheleia-mode)

(use-package flymake-mypy
  :straight (flymake-mypy :type git :host github :repo "com4/flymake-mypy")
  :hook (python-base-mode . flymake-mypy-enable))

(defvar-local jds/flymake-ty--proc nil)

(defun jds/flymake-ty-backend (report-fn &rest _args)
  "Flymake backend running =ty check= on the current buffer's file."
  (let ((file (buffer-file-name))
        (source (current-buffer)))
    (when (and file (executable-find "ty"))
      (when (process-live-p jds/flymake-ty--proc)
        (kill-process jds/flymake-ty--proc))
      (setq
       jds/flymake-ty--proc
       (make-process
        :name "flymake-ty" :noquery t :connection-type 'pipe
        :buffer (generate-new-buffer " *flymake-ty*")
        :command (list "ty" "check" "--output-format" "concise" file)
        :sentinel
        (lambda (proc _event)
          (when (memq (process-status proc) '(exit signal))
            (unwind-protect
                (when (buffer-live-p source)
                  (with-current-buffer (process-buffer proc)
                    (goto-char (point-min))
                    (let (diags)
                      ;; concise format: "file:line:col: severity[code]: message"
                      (while (re-search-forward
                              "^.+:\\([0-9]+\\):\\([0-9]+\\):? *\\(error\\|warning\\|info\\)[^:]*: *\\(.+\\)$"
                              nil t)
                        (let* ((line (string-to-number (match-string 1)))
                               (col  (string-to-number (match-string 2)))
                               (sev  (match-string 3))
                               (msg  (match-string 4))
                               (type (pcase sev
                                       ("error"   :error)
                                       ("warning" :warning)
                                       (_         :note)))
                               (region (with-current-buffer source
                                         (flymake-diag-region source line col))))
                          (when region
                            (push (flymake-make-diagnostic
                                   source (car region) (cdr region)
                                   type (concat "[ty] " msg))
                                  diags))))
                      (funcall report-fn diags))))
              (kill-buffer (process-buffer proc))))))))))

(defun jds/enable-ty-flymake ()
  (add-hook 'flymake-diagnostic-functions #'jds/flymake-ty-backend nil t))

(add-hook 'python-base-mode-hook #'jds/enable-ty-flymake)

(defun my/cargo-workspace-root-p (dir)
  (let ((toml (expand-file-name "Cargo.toml" dir)))
    (and (file-exists-p toml)
         (with-temp-buffer
           (insert-file-contents toml)
           (re-search-forward "^\\[workspace\\]" nil t)))))

(defun my/cargo-root (dir)
  "Cargo workspace root above DIR, else its nearest crate root, else nil."
  (or (locate-dominating-file dir #'my/cargo-workspace-root-p)
      (locate-dominating-file dir "Cargo.toml")))

(defun my/project-try-cargo (dir)
  (when (derived-mode-p 'rustic-mode 'rust-mode 'rust-ts-mode)
    (when-let* ((root (my/cargo-root dir)))
      (cons 'cargo (expand-file-name root)))))

(with-eval-after-load 'project
  (cl-defmethod project-root ((project (head cargo)))
    (cdr project))
  (add-hook 'project-find-functions #'my/project-try-cargo))

(with-eval-after-load 'eglot
  (setq-default eglot-workspace-configuration
                (plist-put (copy-tree (default-value 'eglot-workspace-configuration))
                           :rust-analyzer '(:check (:command "clippy")))))

;; Apply every machine-applicable clippy/compiler suggestion to the
;; current crate.  rustic's own `rustic-cargo-clippy-fix' rewrites files
;; on disk without reverting buffers (stale buffers / "changed on disk"
;; prompts) and runs from the workspace root, fixing every crate.
(defun my/rust-clippy-fix ()
  "Save, run `cargo clippy --fix' on this crate, then revert its buffers."
  (interactive)
  (let* ((crate (or (and buffer-file-name
                         (locate-dominating-file buffer-file-name "Cargo.toml"))
                    (user-error "Not in a Cargo crate")))
         (crate (expand-file-name crate))
         (out (get-buffer-create "*clippy-fix*")))
    (save-some-buffers t (lambda ()
                           (and buffer-file-name
                                (string-prefix-p crate buffer-file-name))))
    (with-current-buffer out (let ((inhibit-read-only t)) (erase-buffer)))
    (message "Running clippy --fix in %s..." (abbreviate-file-name crate))
    (let* ((default-directory crate)
           (status (call-process "cargo" nil out nil
                                 "clippy" "--fix" "--allow-dirty"
                                 "--allow-staged" "--all-targets"
                                 "--message-format" "short")))
      (dolist (b (buffer-list))
        (with-current-buffer b
          (when (and buffer-file-name
                     (string-prefix-p crate buffer-file-name)
                     (not (buffer-modified-p))
                     (not (verify-visited-file-modtime b)))
            (revert-buffer t t t))))
      (if (zerop status)
          (message "clippy --fix done; remaining warnings are in the buffer.")
        (display-buffer out)
        (message "clippy --fix failed (exit %s); see *clippy-fix*" status)))))

;; Disassembly via cargo-show-asm (`cargo install cargo-show-asm').
;; C-c C-c D shows release-mode asm for the function at point, with each
;; Rust source line (including inlined callees) above its instructions.
;; C-u C-c C-c D also asks for the output kind (LLVM IR, MIR, llvm-mca...).
;; In the output: RET on a "// file:line" comment jumps to that source,
;; n/p move between source annotations, g rebuilds after you edit.
(defvar my/rust-asm-formats
  '(("asm" . "--asm") ("llvm-ir" . "--llvm") ("llvm-ir (pre-opt)" . "--llvm-input")
    ("mir" . "--mir") ("llvm-mca" . "--mca")))

(defvar-local my/rust-asm--args nil "cargo asm args used for this buffer.")
(defvar-local my/rust-asm--crate nil "Crate root this output came from.")
(defvar-local my/rust-asm--title nil "Function shown in this buffer.")

(defun my/rust-asm--artifact (crate file)
  "cargo asm target-selection args for FILE in CRATE."
  (let ((rel (file-relative-name file crate)))
    (cond ((string-match "\\`src/bin/\\([^/]+\\)\\.rs\\'" rel)
           (list (concat "--bin=" (match-string 1 rel))))
          ((string-match "\\`src/bin/\\([^/]+\\)/" rel)
           (list (concat "--bin=" (match-string 1 rel))))
          ((and (file-exists-p (expand-file-name "src/lib.rs" crate))
                (not (equal rel "src/main.rs")))
           (list "--lib"))
          (t (list (concat "--bin="
                           (with-temp-buffer
                             (insert-file-contents (expand-file-name "Cargo.toml" crate))
                             (if (re-search-forward "^name *= *\"\\([^\"]+\\)\"" nil t)
                                 (match-string 1)
                               (user-error "Can't find package name in Cargo.toml")))))))))

(defun my/rust-asm--run (crate args)
  "Run cargo asm in CRATE with ARGS; return (EXIT . STDOUT), stderr in *rust-asm-log*."
  (let ((default-directory crate)
        (err (make-temp-file "rust-asm-err")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process "cargo" nil (list t err) nil
                               "asm" "-s" "--no-color" args)))
            (with-current-buffer (get-buffer-create "*rust-asm-log*")
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert-file-contents err)))
            (cons status (buffer-string))))
      (delete-file err))))

(defun my/rust-asm (&optional choose-format)
  "Show generated code for the Rust function at point.
With prefix arg CHOOSE-FORMAT, pick asm / LLVM IR / MIR / llvm-mca."
  (interactive "P")
  (let* ((file (or buffer-file-name (user-error "Buffer has no file")))
         (crate (expand-file-name
                 (or (locate-dominating-file file "Cargo.toml")
                     (user-error "Not in a Cargo crate"))))
         (fmt (if choose-format
                  (cdr (assoc (completing-read "Output: " my/rust-asm-formats nil t)
                              my/rust-asm-formats))
                "--asm"))
         (base (append (my/rust-asm--artifact crate file) (list fmt)))
         (fn (save-excursion
               (end-of-line)
               (and (re-search-backward "\\_<fn[ \t]+\\([A-Za-z0-9_]+\\)" nil t)
                    (match-string-no-properties 1))))
         (_ (when (buffer-modified-p) (save-buffer)))
         (_ (message "Building %s..." (abbreviate-file-name crate)))
         (listing (my/rust-asm--run crate (append base (list "--json"))))
         (items (condition-case nil
                    (append (json-parse-string (cdr listing) :object-type 'alist) nil)
                  (error (pop-to-buffer "*rust-asm-log*")
                         (user-error "cargo asm failed; see *rust-asm-log*"))))
         (names (mapcar (lambda (i) (cons (alist-get 'name i) (alist-get 'id i))) items))
         (re (and fn (concat "\\(\\`\\|::\\)" (regexp-quote fn) "\\(\\'\\|::<\\|>\\)")))
         (matches (and re (seq-filter (lambda (n) (string-match-p re (car n))) names)))
         (pick (cond ((= (length matches) 1) (car matches))
                     (t (assoc (completing-read
                                (format "Function%s: "
                                        (if (and fn (null matches))
                                            (format " (`%s' not found, probably inlined)" fn)
                                          ""))
                                (mapcar #'car (or matches names)) nil t)
                               names))))
         (args (append base (list (number-to-string (cdr pick))))))
    (my/rust-asm--show crate args (car pick))))

(defun my/rust-asm--show (crate args title)
  (let ((result (my/rust-asm--run crate (cons "--rust" args)))
        (buf (get-buffer-create "*rust-asm*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (cdr result))
        (if (member "--asm" args) (asm-mode) (fundamental-mode))
        (my/rust-asm-output-mode 1)
        (setq my/rust-asm--args args
              my/rust-asm--crate crate
              my/rust-asm--title title
              header-line-format (format " %s   [g rebuild, RET jump to source, n/p next/prev source line]" title))
        (goto-char (point-min))
        (setq buffer-read-only t)))
    (display-buffer buf '(display-buffer-in-side-window (side . right) (window-width . 0.5)))
    (message "%s" title)))

(defun my/rust-asm-rebuild ()
  (interactive)
  (my/rust-asm--show my/rust-asm--crate my/rust-asm--args my/rust-asm--title))

(defconst my/rust-asm--loc-re "^[ \t]*// \\(.+\\.rs\\):\\([0-9]+\\)$")

(defun my/rust-asm-jump-to-source ()
  "Jump to the source line that produced the instructions at point."
  (interactive)
  (save-excursion
    (end-of-line)
    (unless (re-search-backward my/rust-asm--loc-re nil t)
      (user-error "No source annotation above point")))
  (let* ((path (match-string 1)) (line (string-to-number (match-string 2)))
         (file (expand-file-name path my/rust-asm--crate)))
    (unless (file-exists-p file) (user-error "Source not found: %s" path))
    (let* ((known (string-prefix-p
                   (expand-file-name (my/cargo-root my/rust-asm--crate))
                   (expand-file-name file)))
           (buf (or (get-file-buffer file)
                    ;; stdlib / registry sources: open read-only and
                    ;; don't start eglot on them.
                    (let ((rustic-lsp-client (and known rustic-lsp-client)))
                      (with-current-buffer (find-file-noselect file)
                        (unless known (view-mode 1))
                        (current-buffer)))))
           (win (display-buffer buf '(display-buffer-use-some-window))))
      (with-selected-window win
        (goto-char (point-min)) (forward-line (1- line))
        (pulse-momentary-highlight-one-line (point))))))

(defun my/rust-asm-next-source (n)
  (interactive "p")
  (end-of-line)
  (if (re-search-forward my/rust-asm--loc-re nil t n)
      (beginning-of-line)
    (user-error "No more source annotations")))

(defun my/rust-asm-prev-source (n)
  (interactive "p")
  (beginning-of-line)
  (if (re-search-backward my/rust-asm--loc-re nil t n)
      (beginning-of-line)
    (user-error "No earlier source annotations")))

(define-minor-mode my/rust-asm-output-mode
  "Keys for the *rust-asm* buffer."
  :keymap (let ((m (make-sparse-keymap)))
            (define-key m (kbd "RET") #'my/rust-asm-jump-to-source)
            (define-key m (kbd "g") #'my/rust-asm-rebuild)
            (define-key m (kbd "n") #'my/rust-asm-next-source)
            (define-key m (kbd "p") #'my/rust-asm-prev-source)
            (define-key m (kbd "q") #'quit-window)
            m)
  (when my/rust-asm-output-mode
    (font-lock-add-keywords nil `((,my/rust-asm--loc-re 0 'font-lock-doc-face t)))
    (font-lock-flush)))

(defun my/rust-gdb ()
  "Build the current crate and start rust-gdb on its binary."
  (interactive)
  (let* ((crate (or (locate-dominating-file default-directory "Cargo.toml")
                    (user-error "Not in a Cargo crate")))
         (root (or (my/cargo-root crate) crate))
         (name (with-temp-buffer
                 (insert-file-contents (expand-file-name "Cargo.toml" crate))
                 (if (re-search-forward "^name *= *\"\\([^\"]+\\)\"" nil t)
                     (match-string 1)
                   (user-error "No package name in Cargo.toml"))))
         (bin (expand-file-name (concat "target/debug/" name) root)))
    (let ((default-directory crate))
      (with-current-buffer (get-buffer-create "*cargo-build*") (erase-buffer))
      (unless (zerop (call-process "cargo" nil "*cargo-build*" nil "build"))
        (pop-to-buffer "*cargo-build*")
        (user-error "cargo build failed")))
    (unless (file-executable-p bin)
      (user-error "No binary at %s" bin))
    (let ((default-directory crate))
      (gdb (format "rust-gdb -i=mi %s" (shell-quote-argument bin))))))

(use-package rustic
  :straight t
  :bind (:map rustic-mode-map
              ("M-j" . imenu)
              ("M-?" . xref-find-references)
              ("C-c C-c l" . flymake-show-buffer-diagnostics)
              ("C-c C-c a" . eglot-code-actions)
              ("C-c C-c r" . eglot-rename)
              ("C-c C-c q" . eglot-reconnect)
              ("C-c C-c Q" . eglot-shutdown)
              ("C-c C-c f" . my/rust-clippy-fix)
              ("C-c C-c D" . my/rust-asm)
              ("C-c C-c g" . my/rust-gdb))
  :custom
  (rustic-lsp-client 'eglot)
  (rustic-lsp-server 'rust-analyzer)
  (rustic-analyzer-command '("rustup" "run" "stable" "rust-analyzer"))
  (rustic-format-trigger nil)
  :config
  (setq rustic-format-on-save nil)
  (add-hook 'rustic-mode-hook
            (lambda ()
              (add-hook 'before-save-hook
                        (lambda ()
                          (when (eglot-managed-p)
                            (ignore-errors (eglot-format-buffer))))
                        nil t))))

(setq fortran-comment-region "!"
      fortran-line-length 200)

(use-package markdown-mode
  :straight t
  :mode (("\\.md\\'"       . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :hook ((markdown-mode . pandoc-mode)
         (markdown-mode . visual-line-mode))
  :custom
  (markdown-fontify-code-blocks-natively t)
  (markdown-header-scaling t)
  (markdown-hide-urls nil)
  (markdown-command "pandoc --standalone --css ~/.pandoc/preview.css"))

(use-package pandoc-mode
  :straight t)

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(markdown-mode . ("marksman"))))

(use-package olivetti
  :straight t
  :custom (olivetti-body-width 80))

(use-package mixed-pitch
  :straight t
  :config
  ;; Keep tables, code blocks, inline code, and anything else
  ;; alignment-sensitive in monospace, even with mixed-pitch on.
  (dolist (face '(markdown-table-face
                  markdown-code-face
                  markdown-inline-code-face
                  markdown-pre-face
                  markdown-language-keyword-face
                  markdown-language-info-face
                  markdown-url-face))
    (add-to-list 'mixed-pitch-fixed-pitch-faces face)))

(define-minor-mode jds/markdown-reading-mode
  "Toggle prose-friendly rendering for a markdown buffer."
  :lighter " 📖"
  (if jds/markdown-reading-mode
      (progn
        (markdown-toggle-markup-hiding 1)
        (mixed-pitch-mode 1)
        (olivetti-mode 1))
    (markdown-toggle-markup-hiding -1)
    (mixed-pitch-mode -1)
    (olivetti-mode -1)))

(with-eval-after-load 'markdown-mode
  (setq markdown-command "pandoc -f gfm -t html5 --standalone"))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(toml-ts-mode . ("taplo" "lsp" "stdio"))))

(add-hook 'toml-ts-mode-hook #'eglot-ensure)

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(yaml-ts-mode . ("yaml-language-server" "--stdio"))))

(add-hook 'yaml-ts-mode-hook #'eglot-ensure)
(add-hook 'yaml-ts-mode-hook
          (lambda ()
            (setq-local tab-width 2
                        yaml-indent-offset 2)))

(add-hook 'c-mode-hook #'eglot-ensure)
(add-hook 'c++-mode-hook #'eglot-ensure)

(with-eval-after-load 'cc-mode
  (define-key c-mode-map   (kbd "C-c f") #'align-current)
  (define-key c++-mode-map (kbd "C-c f") #'align-current)
  (key-chord-define c-mode-map   ";;" "\C-e;")
  (key-chord-define c++-mode-map ";;" "\C-e;"))

(use-package cuda-mode
  :straight t
  :init (progn
          (add-to-list 'auto-mode-alist '("\\.cuh\\'" . cuda-mode))))

(add-hook 'cuda-mode-hook #'eglot-ensure)

(use-package plantuml-mode
  :straight t
  :init
  (setq plantuml-executable-path (or (executable-find "plantuml")
                                     "plantuml")
        plantuml-default-exec-mode 'executable))

(use-package lua-mode
  :straight t
  :config (add-to-list 'auto-mode-alist '("\\.lua$" . lua-mode)))

(provide 'dot-emacs)
;;; dot-emacs ends here
