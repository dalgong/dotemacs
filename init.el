;; -*- lexical-binding: t -*-
(advice-add 'custom-save-all :override 'ignore)
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

(require 'package)
(eval-and-compile (setq use-package-always-ensure t))
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

(use-package emacs
  :bind (([remap list-buffers]   . ibuffer)
         ([remap kill-buffer]    . kill-current-buffer)
         ([remap dabbrev-expand] . hippie-expand)
         ("RET"                  . newline-and-indent)
         ("M-K"                  . kill-current-buffer)
         ("M-O"                  . M-O-dwim)
         ("C-x \\"               . align-regexp)
         ("C-c c"                . calendar)
         ("C-c w"                . world-clock)
         ("C-h C-o"              . proced))
  :custom
  (async-shell-command-buffer 'rename-buffer)
  (auto-save-interval 0)
  (bidi-inhibit-bpa t)
  (bidi-paragraph-direction 'left-to-right)
  (completion-auto-select t)
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-eager-update t)
  (completions-format 'vertical)
  (completions-sort 'historical)
  (create-lockfiles nil)
  (cursor-in-non-selected-windows nil)
  (disabled-command-function nil)
  (display-buffer-alist '(("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                           display-buffer-at-bottom
                           (window-parameters (mode-line-format . none)))
                          ("\\*hermes.*" display-buffer-same-window)))
  (eldoc-echo-area-prefer-doc-buffer t)
  (eldoc-help-at-pt t)
  (electric-pair-mode t)
  (enable-recursive-minibuffers t)
  (exchange-point-and-mark-highlight-region nil)
  (ffap-machine-p-known 'reject)
  (help-window-select t)
  (hippie-expand-try-functions-list '(try-expand-dabbrev
                                      try-expand-dabbrev-all-buffers
                                      try-expand-dabbrev-from-kill
                                      try-complete-file-name-partially
                                      try-complete-file-name
                                      try-expand-all-abbrevs
                                      try-expand-list
                                      try-expand-line
                                      try-complete-lisp-symbol-partially
                                      try-complete-lisp-symbol))
  (ibuffer-expert t)
  (ibuffer-human-readable-size t)
  (indent-tabs-mode nil)
  (inhibit-startup-screen t)
  (initial-scratch-message nil)
  (inhibit-startup-echo-area-message (user-login-name))
  (isearch-yank-on-move 'shift)
  (isearch-lazy-count t)
  (kill-do-not-save-duplicates t)
  (kill-region-dwim 'unix-word)
  (kill-whole-line t)
  (large-file-warning-threshold 100000000)
  (make-backup-files nil)
  (max-mini-window-height 0.2)
  (minibuffer-depth-indicate-mode t)
  (minibuffer-visible-completions 'up-down)
  (mode-line-collapse-minor-modes t)
  (mode-line-end-spaces nil)
  (mode-line-frame-identification nil)
  (mode-line-position '("%l:%c"))
  (mode-line-modified '("%* "))
  (mode-line-mule-info nil)
  (mode-line-remote nil)
  (process-adaptive-read-buffering t)
  (read-buffer-completion-ignore-case t)
  (read-process-output-max (* 4 1024 1024))
  (recentf-mode t)
  (recentf-max-saved-items 1000)
  (redisplay-skip-fontification-on-input t)
  (repeat-mode t)
  (require-final-newline t)
  (revert-without-query '(""))
  (ring-bell-function 'ignore)
  (savehist-additional-variables '(search-ring regexp-search-ring kill-ring))
  (save-interprogram-paste-before-kill t)
  (scroll-conservatively 101)
  (select-active-regions nil)
  (sentence-end-double-space nil)
  (set-mark-command-repeat-pop t)
  (shell-command-switch "-lc")
  (split-height-threshold nil)
  (tab-always-indent 'complete)
  (treesit-auto-install-grammar 'always)
  (treesit-enabled-modes t)
  (treesit-font-lock-level 4)
  (truncate-lines t)
  (use-dialog-box nil)
  (use-short-answers t)
  (vc-follow-symlinks nil)
  (vc-auto-revert-mode t)
  (vc-allow-rewriting-published-history t)
  (vc-dir-auto-hide-up-to-date 'revert) 
  (view-read-only t)
  (window-combination-resize t)
  (xref-search-program 'ripgrep)
  :config
  (when-let* ((secret (auth-source-pick-first-password
                       :host "openrouter.ai" :login "apikey")))
    (setenv "OPENROUTER_API_KEY" secret))
  (dolist (m '(delete-selection-mode global-visual-wrap-prefix-mode minibuffer-regexp-mode
               save-place-mode winner-mode savehist-mode))
    (add-hook 'after-init-hook m))
  (defun strip-string-properties ()
    (require 'cl-lib nil t)
    (setq kill-ring (mapcar #'substring-no-properties (cl-remove-if-not #'stringp kill-ring))))
  (add-hook 'savehist-save-hook 'strip-string-properties)
  (windmove-default-keybindings 'control)
  (or standard-display-table (setq standard-display-table (make-display-table)))
  (set-display-table-slot standard-display-table 'vertical-border ?\u2502)
  (set-display-table-slot standard-display-table 'truncation ?\u2192)
  (defun toggle-delete-other-windows ()
    (interactive)
    (if (and winner-mode (equal (selected-window) (next-window)))
      (with-no-warnings (winner-undo))
    (delete-other-windows)))
  (define-key global-map [remap delete-other-windows] 'toggle-delete-other-windows)
  (defvar set-mark-dwim-timeout 0.5)
  (defvar set-mark-dwim-repeat-action 'embark-act)
  (defvar set-mark-dwim-timeout-action 'completion-at-point)
  (defvar-keymap set-mark-dwim-map
    :doc "An briefly active keymap after set-mark-command"
    :repeat t
    "SPC" #'hippie-expand)
  (advice-add 'set-mark-command :around 'set-mark-dwim)
  (defun set-mark-dwim (o &rest args)
    (cond ((or (not (called-interactively-p 'interactive))
               current-prefix-arg
               (memq last-command '(pop-to-mark-command pop-global-mark)))
           (apply o args))
          ((not (sit-for set-mark-dwim-timeout))
           (let ((keyseq (read-key-sequence ""))
                 cmd)
             (cond ((and (setq cmd (lookup-key set-mark-dwim-map keyseq))
                         (commandp cmd))
                    (call-interactively (setq this-command cmd)))
                   ((and (setq cmd (lookup-key (current-active-maps) keyseq))
                         (memq cmd '(set-mark-command cua-set-mark)))
                    (call-interactively set-mark-dwim-repeat-action))
                   (t
                    (apply o args)
                    (call-interactively cmd)))))
          (t
           (call-interactively set-mark-dwim-timeout-action))))
  (defvar M-O-cmd 'ff-find-other-file)
  (defun M-O-dwim ()
    (interactive)
    (if (sit-for 0.1)
        (call-interactively (setq this-command M-O-cmd))
      (when (and (boundp 'xterm-function-map) (keymapp xterm-function-map))
        (set-transient-map xterm-function-map))
      (setq unread-command-events (append '(?\e ?O) unread-command-events))))
  (defun call-other-window-if-interactive (&rest _)
    (when (called-interactively-p 'any)
      (other-window 1)))
  (advice-add 'split-window-right :after 'call-other-window-if-interactive)
  (advice-add 'split-window-below :after 'call-other-window-if-interactive)
  (advice-add 'electric-pair-open-newline-between-pairs-psif :after
              (lambda ()
                (when (eq last-command-event ?\n)
                  (indent-according-to-mode)))))
(use-package avy
  :bind (("C-'" . avy-goto-char-timer) :map isearch-mode-map ("C-'" . avy-isearch))
  :custom
  (avy-background t)
  :config
  (advice-add 'avy-goto-char-timer :before-until
              (lambda (&optional _) (when current-prefix-arg (call-interactively 'avy-pop-mark)))))
(use-package browse-url
  :defer t
  :config
  (when-let* ((browser (getenv "BROWSER")))
    (setq browse-url-browser-function
          (lambda (url &rest _)
            (apply #'start-process "browse-url" nil
                   (append (split-string-and-unquote browser) (list url)))))))
(use-package clipetty :hook (after-init . global-clipetty-mode))
(defun move-to-project-root (o &rest args)
  (let* ((p (project-current))
         (default-directory (or (and p (project-root p)) default-directory)))
    (apply o args)))
(use-package compile
  :bind (("M-C" . compile) ("M-R" . recompile))
  :custom
  (compilation-environment '("TERM=xterm-256color"))
  (compilation-save-buffers-predicate 'ignore)
  :config
  (advice-add 'compilation-start :around 'move-to-project-root))
(use-package consult
  :bind (("C-;" . consult-register-load)
         ("C-:" . consult-register-store)
         ("M-T" . consult-imenu)
         ([remap yank-pop] . consult-yank-pop)
         ("C-x b"     . consult-buffer)
         ("C-h SPC"   . consult-mark)
         ("C-h C-SPC" . consult-global-mark)
         :map minibuffer-local-map
         ("M-r"   . consult-history)
         :map goto-map
         ("M-f" . consult-focus-lines)
         ("M-m" . consult-flymake)
         ("M-k" . consult-keep-lines)
         ("M-g" . consult-goto-line)
         ("M-o" . consult-outline)
         :map search-map
         ("M-s"  . consult-isearch-history)
         ("M-g"  . consult-grep)
         ("M-r"  . consult-ripgrep)
         :map isearch-mode-map
         ("M-o"  . consult-line)
         ("M-l"  . consult-line-multi)
         ("M-h"  . consult-isearch-history)
         ("M-q"  . isearch-query-replace)
         ("M-Q"  . isearch-query-replace-regexp))
  :custom
  (completion-in-region-function 'consult-completion-in-region)
  (consult-async-input-debounce 0.1)
  (consult-async-input-throttle 0.15)
  (consult-async-refresh-delay 0.05)
  (consult-narrow-key "<")
  (xref-show-definitions-function 'consult-xref)
  (xref-show-xrefs-function 'consult-xref)
  :config
  (advice-add 'register-preview :override 'consult-register-window)
  (advice-add 'consult-imenu :before-until
              (lambda ()
                (when current-prefix-arg
                  (call-interactively 'consult-imenu-multi)
                  t))))
(defvar-local consult-toggle-preview-orig nil)
(defun consult-toggle-preview ()
  "Command to enable/disable preview."
  (interactive)
  (if consult-toggle-preview-orig
      (setq consult--preview-function consult-toggle-preview-orig
            consult-toggle-preview-orig nil)
    (setq consult-toggle-preview-orig consult--preview-function
          consult--preview-function #'ignore)))
(use-package completion-preview
  :hook (after-init . global-completion-preview-mode)
  :bind ( :map completion-preview-active-mode-map
          ("M-n" . completion-preview-next-candidate)
          ("M-p" . completion-preview-prev-candidate)))
(use-package display-line-numbers :hook ((text-mode prog-mode) . display-line-numbers--turn-on))
(defvar diff-mode-map)
(use-package diffview :after diff-mode :bind (:map diff-mode-map ("|" . diffview-current)))
(use-package easy-kill
  :bind ([remap kill-ring-save] . easy-kill)
  :config
  (defun embark-target-easy-kill-region ()
    "Target the region if active. easy-kill region."
    (let ((r (ignore-errors (with-no-warnings (easy-kill-get bounds)))))
      (when (and r (car r))
        (let ((start (car r))
            (end (cdr r)))
        `(region ,(buffer-substring start end) . ,r)))))
  (with-eval-after-load 'embark
    (add-to-list 'embark-target-finders 'embark-target-easy-kill-region)))
(use-package eglot
  :defer t
  :custom
  (eglot-code-action-indications nil)
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-stay-out-of '(imenu)))
(use-package embark
  :bind (("C-." . embark-act)
         ("M-." . embark-dwim)
         :map minibuffer-local-map
         ("M-E" . embark-export)
         :map embark-region-map
         ("x" . compile))
  :custom
  (prefix-help-command 'embark-prefix-help-command)
  :config
  (setq embark-indicators (delq 'embark-mixed-indicator embark-indicators))
  (add-to-list 'embark-indicators 'embark-minimal-indicator)
  (add-to-list 'embark-post-action-hooks '(kill-current-buffer embark--restart))
  (push 'embark--xref-push-marker (alist-get 'find-file embark-pre-action-hooks)))
(use-package embark-consult :after (embark consult))
(use-package exec-path-from-shell
  :if (display-graphic-p)
  :hook (after-init . exec-path-from-shell-initialize))
(use-package ghostel
  :bind (("C-`" . ghostel)
         :map ghostel-mode-map
         ("C-." . ghostel-copy-mode)
         :map ghostel-readonly-mode-map
         ("C-." . ghostel-readonly-exit)
         ("M-w" . nil))
  :hook ((after-init . ghostel-comint-global-mode)
         (after-init . ghostel-compile-global-mode)
         (after-init . ghostel-shell-command-global-mode))
  :custom
  (ghostel-enable-osc52 t)
  :config
  (advice-add 'ghostel-compile--compilation-start-advice :around 'move-to-project-root))
(use-package hermit
  :vc (:url "https://github.com/joaotavora/hermit.git" :rev :newest)
  :hook (after-init . global-hermit-mode))
(use-package hl-line :hook (prog-mode conf-mode compilation-mode text-mode))
(use-package icomplete
  :hook (after-init . icomplete-vertical-mode)
  :custom
  (icomplete-compute-delay 0)
  (icomplete-matches-format nil)
  (icomplete-show-matches-on-no-input t)
  (icomplete-tidy-shadowed-file-names t)
  :bind ( :map icomplete-minibuffer-map
          ("C-."    . embark-act)
	  ("DEL"    . icomplete-fido-backward-updir)
	  ("RET"    . icomplete-force-complete-and-exit)
          ("C-j"    . icomplete-ret)
          ("TAB"    . icomplete-force-complete)
          ("<down>" . icomplete-forward-completions) ("C-n"    . icomplete-forward-completions)
          ("<up>"   . icomplete-backward-completions)("C-p"    . icomplete-backward-completions)
	  ("M-/"    . (lambda () (interactive) (command-here 'consult-find)))
          ("M-P"    . consult-toggle-preview))
  :config
  (setq icomplete-scroll t)
  (advice-add 'icomplete-ret :before
              (lambda ()
                (when (equal (icomplete--field-string) icomplete--initial-input)
                  (exit-minibuffer))))
  (advice-add 'completion-at-point :after 'minibuffer-hide-completions)
  (dolist (k '("M-!" "M-&" "M-C" "C-`" "M-s M-g" "M-s M-r"))
    (keymap-set icomplete-minibuffer-map k 'command-here))
  (defun command-here (&optional cmd)
    (interactive)
    (icomplete-force-complete)
    (run-at-time
     0 nil
     (lambda (cmd dir) (let ((default-directory dir)) (call-interactively (setq this-command cmd))))
     (or cmd (lookup-key global-map (this-command-keys)))
     (file-name-directory (substitute-in-file-name (minibuffer-contents-no-properties))))
    (abort-recursive-edit)))
(use-package iedit :bind (:map isearch-mode-map ("M-e" . iedit-mode-from-isearch)))
(use-package marginalia :hook (after-init . marginalia-mode))
(use-package mlscroll :hook (after-init . mlscroll-mode))
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (orderless-component-separator 'orderless-escapable-split)
  (orderless-matching-styles '(orderless-literal orderless-regexp orderless-initialism)))
(use-package org
  :bind (:map org-mode-map ("C-TAB" . nil) ("C-c ;" . nil) ("C-," . nil))
  :custom
  (org-confirm-babel-evaluate nil)
  (org-hide-emphasis-markers t)
  (org-hide-leading-stars t)
  (org-modules nil)
  (org-return-follows-link t)
  (org-startup-indented t)
  (org-use-speed-commands t)
  :config
  (require 'org-tempo nil t)
  (require 'ob-compile nil)
  (advice-add 'org-babel-execute-src-block :before
              (lambda (&rest _)
                (when-let* ((lang (with-no-warnings
                                    (org-element-property :language (org-element-at-point)))))
                  (when (or (string= lang "bash") (string= lang "sh")) (setq lang "shell"))
                  (unless (cdr (assoc (intern lang) org-babel-load-languages))
                    (add-to-list 'org-babel-load-languages (cons (intern lang) t))
                    (org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages))))))
(use-package outline-indent
  :bind (:map outline-indent-minor-mode-map ("S-<tab>" . outline-toggle-children))
  :hook (prog-mode . outline-indent-minor-mode))
(use-package python
  :hook
  (python-base-mode . maybe-set-python-shell-virtualenv-root)
  :custom
  (python-shell-interpreter "uv")
  (python-shell-interpreter-args "run ipython -i")
  (python-shell-prompt-detect-failure-warning nil)
  :config
  (defun maybe-set-python-shell-virtualenv-root ()
    (when-let* ((dir (and (null python-shell-virtualenv-root)
                          (locate-dominating-file default-directory ".venv/"))))
      (setq-local python-shell-virtualenv-root (expand-file-name ".venv/" dir)))))
(use-package wgrep :defer t)
