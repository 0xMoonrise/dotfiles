;;; init.el --- All configuration in one file  -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration only: settings, packages and keybindings.  Code lives
;; in user-lisp/ (Emacs 31 compiles it and loads its autoloads before
;; this file runs):
;;   my-utils.el      helpers and hook functions
;;   my-funcs.el      interactive commands
;;   my-org-noweb.el  <<name>> overlays and src block frames for Org
;;   command-mode.el  highlighting for shell commands (Org "command" blocks)
;;   nmap-mode.el     highlighting for nmap output
;;
;; Packages: package.el + use-package, both built in.  Everything is
;; deferred by default (`use-package-always-defer'); packages that must
;; load at startup say `:demand t'.
;;
;; Navigate the sections with `outline-minor-mode' or `imenu'.

;;; Code:

;;;; user-lisp safety net

;; Emacs 31 prepares user-lisp/ before this file.  If that didn't happen
;; (older Emacs, or `user-lisp-auto-scrape' set to nil), do the minimum
;; here so the autoloaded commands below exist.

(unless (fboundp 'my/open-file)
  (let* ((dir (locate-user-emacs-file "user-lisp/"))
         (autoloads (expand-file-name ".user-lisp-autoloads.el" dir)))
    (add-to-list 'load-path dir)
    (loaddefs-generate dir autoloads)
    (load autoloads nil t)))

;;;; Package manager

(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/"))
      ;; Prefer stable ELPA releases; MELPA only for what isn't there.
      package-archive-priorities '(("gnu" . 3) ("nongnu" . 2) ("melpa" . 1))
      ;; Native-compile at install time, not on first load.
      package-native-compile t)

(setq use-package-always-ensure t       ; install missing packages
      use-package-always-defer t        ; load lazily unless :demand
      use-package-enable-imenu-support t)

;;;; Core defaults

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror 'nomessage)

(setq read-process-output-max (* 1024 1024) ; faster LSP I/O
      scroll-step 1
      scroll-conservatively 10000
      sentence-end-double-space nil)

(setq-default fill-column 80
              indent-tabs-mode nil
              tab-width 2)

;; Turn off terminal focus reporting (stray escape codes in some terminals).
(add-hook 'tty-setup-hook
          (lambda () (send-string-to-terminal "\e[?1004l")))

(electric-pair-mode 1)
(electric-indent-mode -1)
(savehist-mode 1)
(repeat-mode 1)

;;;; Files: backups and auto-saves

;; Under ~/.emacs.d/var/, not /tmp: /tmp is wiped on reboot (auto-saves
;; exist to survive crashes) and is shared with other users.
(let ((backup-dir    (locate-user-emacs-file "var/backups/"))
      (auto-save-dir (locate-user-emacs-file "var/auto-save/")))
  (dolist (dir (list backup-dir auto-save-dir))
    (make-directory dir t)
    (set-file-modes dir #o700))
  (setq backup-directory-alist `(("." . ,backup-dir))
        auto-save-file-name-transforms `((".*" ,auto-save-dir t))))

(setq create-lockfiles nil
      vc-follow-symlinks t
      backup-by-copying t
      vc-make-backup-files t)

(use-package recentf
  :ensure nil
  :init (recentf-mode 1))

(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  :init (global-auto-revert-mode 1))

(use-package exec-path-from-shell
  ;; Only for GUI/daemon frames: a terminal Emacs already inherits the
  ;; shell's environment.  Probably unneeded on GNOME if these variables
  ;; are set in ~/.bash_profile rather than ~/.bashrc.
  :if (or (daemonp) (display-graphic-p))
  :demand t
  :custom
  (exec-path-from-shell-arguments '("-l")) ; login shell, no -i: faster
  (exec-path-from-shell-variables '("PATH" "MANPATH" "GOPATH" "GOROOT"))
  :config
  (exec-path-from-shell-initialize))

;;;; UI

(setq-default line-spacing nil)

(global-display-line-numbers-mode 1)
(dolist (hook '(org-mode-hook
                completion-list-mode-hook
                term-mode-hook
                vterm-mode-hook
                shell-mode-hook
                eshell-mode-hook
                ielm-mode-hook
                treemacs-mode-hook))
  (add-hook hook #'my/disable-line-numbers))

(use-package sublime-themes
  :demand t
  :config
  (load-theme 'spolsky t)
  (set-face-background 'vertical-border "gray20")
  (set-face-attribute 'default nil :background "black" :foreground "white")
  (unless (display-graphic-p)
    (set-terminal-parameter nil 'background-mode 'dark)))

;;;; Completion

(use-package vertico
  :custom (vertico-count 10)
  :init (vertico-mode))

(use-package marginalia
  :init (marginalia-mode))

(use-package orderless
  :demand t                             ; must exist before the first prompt
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package consult
  :config
  (add-to-list 'consult-buffer-filter "\\*.*\\*"))

(use-package consult-eglot)             ; for C-c f

(use-package corfu
  :custom
  (tab-always-indent 'complete)
  (corfu-auto nil)
  (corfu-cycle t)
  (corfu-preselect 'prompt)
  (corfu-position 'point)
  :hook ((prog-mode ielm-mode eval-expression-minibuffer-setup) . corfu-mode)
  :bind
  (:map corfu-map
        ("TAB"     . corfu-next)
        ([tab]     . corfu-next)
        ("S-TAB"   . corfu-previous)
        ([backtab] . corfu-previous)
        ("RET"     . corfu-insert)))

(use-package cape
  :init
  (add-hook 'completion-at-point-functions #'cape-file t))

(use-package yasnippet
  :hook ((prog-mode text-mode) . yas-minor-mode)
  :config
  (yas-reload-all))

;;;; Org

(use-package org
  :ensure nil
  :custom
  (org-archive-location "./Archive/done.org::* Archived")
  (org-return-follows-link t)
  (org-hide-emphasis-markers t)
  (org-hide-block-startup t)
  (org-ellipsis " [...]")
  ;; The next two are not standard Org options: check with C-h v.
  (org-ellipsis-with-spaces t)
  (org-ellipsis-after-blank-lines 1)
  (org-startup-indented t)
  (org-src-fontify-natively t)
  (org-src-preserve-indentation nil)
  (org-edit-src-content-indentation 0)
  (org-startup-align-all-tables t)
  (org-support-shift-select t)
  :init
  ;; Depth 90: after other hooks, so nothing overrides it.
  (add-hook 'org-mode-hook #'my/org-complete-in-minibuffer 90)
  (add-hook 'org-mode-hook #'my/org-noweb-mode)
  :config
  (require 'org-tempo)
  (set-face-underline 'org-ellipsis nil)
  ;; "http" src blocks are edited in verb-mode.
  (add-to-list 'org-src-lang-modes '("http" . verb)))

(with-eval-after-load 'ob-core
  ;; Never execute "command" blocks by accident.
  (setq org-babel-default-header-args:command '((:eval . "no"))))

(use-package verb)

;;;; Programming

(use-package eglot
  :ensure nil
  :hook ((go-mode go-ts-mode python-mode python-ts-mode) . eglot-ensure)
  :custom
  (eglot-autoshutdown t)
  (eglot-connect-timeout 120)
  (eglot-sync-connect nil)
  (eglot-verbose nil)                   ; not a standard option: check with C-h v
  (eglot-ignored-server-capabilities '(:signatureHelpProvider))
  (eglot-events-buffer-config '(:size 0 :format full))
  :config
  (add-to-list 'eglot-server-programs
               '((go-mode go-ts-mode) . ("env" "GOMEMLIMIT=1536MiB" "gopls")))
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("pyright-langserver" "--stdio")))
  (setq-default eglot-workspace-configuration
                '(:gopls (:symbolScope "workspace"
                          :hoverKind "SynopsisDocumentation"
                          :staticcheck :json-false
                          :semanticTokens :json-false))))

(with-eval-after-load 'jsonrpc
  (setq jsonrpc-default-request-timeout 30))

(use-package go-mode
  :hook ((go-mode go-ts-mode) . my/go-mode-setup))

(use-package python
  :ensure nil
  :hook ((python-mode python-ts-mode) . my/python-mode-setup))

(use-package php-mode)
(use-package yaml-mode)
(use-package markdown-mode)

(use-package compile
  :ensure nil
  :custom (compilation-scroll-output t)
  :hook (compilation-filter . ansi-color-compilation-filter)
  :config
  (add-to-list 'display-buffer-alist
               '("\\*compilation\\*"
                 (display-buffer-reuse-window display-buffer-at-bottom)
                 (window-height . 0.3))))

;;;; Tools

(use-package magit
  :custom
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-topleft-v1)
  (magit-bury-buffer-function #'magit-restore-window-configuration))

(use-package vterm
  ;; First run compiles a module: sudo dnf install cmake libtool libvterm-devel
  :commands vterm
  :custom
  (vterm-max-scrollback 10000)
  (vterm-buffer-name "terminal"))

(use-package ibuffer-project
  :hook (ibuffer . my/ibuffer-project-groups))

(use-package dired
  :ensure nil
  :bind (:map dired-mode-map
              ("C-w" . dired-up-directory))
  :config
  (put 'dired-find-alternate-file 'disabled nil))

(use-package move-text
  :commands (move-text-up move-text-down))

;;;; Keybindings
;; M-x describe-personal-keybindings lists them all, including the
;; previous binding each one replaced.

(require 'bind-key)
(keymap-global-unset "C-d")

(bind-keys
 ;; Editing
 ("M-/"      . comment-line)
 ("M-l"      . duplicate-dwim)
 ("M-y"      . consult-yank-pop)
 ("M-<up>"   . move-text-up)
 ("M-<down>" . move-text-down)
 ("C-a"      . move-beginning-of-line)
 ("C-e"      . move-end-of-line)
 ("C-k"      . kill-whole-line)
 ("C-w"      . backward-kill-word)
 ("C-v"      . yank)
 ("C-c v"    . yank-pop)
 ("C-c c"    . my/copy-region-to-clipboard-osc52)
 ("C-c 1"    . my/insert-parens)
 ("C-c 2"    . my/insert-braces)
 ("C-c 3"    . my/insert-brackets)

 ;; Navigation
 ("C-s"      . consult-line)
 ("C-n"      . isearch-repeat-forward)
 ("C-l"      . my/jump-toggle)
 ("C-c l"    . my/jump-to-line)
 ("C-<down>" . forward-paragraph)
 ("C-<up>"   . backward-paragraph)

 ;; Files, buffers, windows
 ("C-o"         . save-buffer)
 ("C-p"         . my/open-file)
 ("C-q"         . save-buffers-kill-terminal)
 ("C-]"         . my/open-config-file)
 ("C-c a"       . my/consult-buffer)
 ("C-c k"       . kill-current-buffer)
 ("C-x a"       . my/ibuffer-files)
 ("C-x l"       . my/switch-to-last-buffer)
 ("C-x e"       . other-window)
 ("C-x q"       . delete-window)
 ("C-c <left>"  . windmove-left)
 ("C-c <right>" . windmove-right)
 ("C-c <up>"    . windmove-up)
 ("C-c <down>"  . windmove-down)

 ;; Code: xref, Eglot, Flymake
 ("C-r"   . xref-find-definitions)
 ("C-x s" . xref-find-references)
 ("C-x r" . xref-go-back)               ; replaces the whole C-x r prefix
 ("C-x f" . eglot-find-implementation)
 ("M-f"   . eglot-format-buffer)
 ("C-c f" . consult-eglot-symbols)
 ("M-k"   . eldoc)
 ("C-c d" . eldoc-doc-buffer)
 ("C-c p" . consult-flymake)
 ("C-c e" . flymake-show-project-diagnostics)
 ("C-c P" . flymake-show-project-diagnostics)
 ("C-c g" . my/dlv-breakpoint)
 ("C-c x" . compile)

 ;; Misc
 ("C-t"   . vterm)
 ("C-c q" . keyboard-escape-quit)
 ("C-c r" . my/reload-config)
 ("C-c ]" . my/log-entry)
 ("C-c [" . my/open-daily-log))

(bind-keys :map org-mode-map :package org
 ("C-c i"   . org-insert-item)
 ("C-c s"   . org-insert-heading)
 ("C-c w"   . org-meta-return)
 ("C-c d"   . my/org-insert-date)
 ("C-c f"   . my/org-mark-done-with-date)
 ("C-l"     . org-insert-link)
 ("C-j"     . completion-at-point)
 ("C-x c"   . my/org-src-block-copy-osc52)
 ("C-c RET" . my/org-insert-entry)
 ("C-x RET" . my/org-insert-journal-entry)
 ("C-b"     . my/org-bold)
 ("C-c 2"   . my/org-underline)
 ("C-c 3"   . my/org-italic))

(bind-keys :map magit-status-mode-map :package magit-status
 ("C-c d" . my/magit-copy-diff))

;;; init.el ends here
