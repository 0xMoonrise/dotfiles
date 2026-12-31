;;; config.el --- Packages and their configuration  -*- lexical-binding: t; -*-

;;; Commentary:
;; Every package and built-in feature configured with use-package,
;; grouped by area.  Everything is deferred by default
;; (`use-package-always-defer' in init.el); packages that must load at
;; startup say `:demand t'.  Functions referenced here live in utils.el
;; and lisp/custom/, and are autoloaded.

;;; Code:

;;;; Environment and files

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

(use-package recentf
  :ensure nil
  :init (recentf-mode 1))

(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  :init (global-auto-revert-mode 1))

;;;; Theme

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

(use-package corfu-terminal
  :ensure t
  :if (not (featurep 'tty-child-frames)) ; built into Emacs 31
  :hook (corfu-mode . corfu-terminal-mode))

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

(use-package req-mode
  :ensure nil
  :load-path "lisp/custom"
  :mode "\\.req\\'"
  :commands (req-mode req-response-mode req-scratch)
  :init
  (with-eval-after-load 'org-src
    (add-to-list 'org-src-lang-modes '("request" . req))
    (add-to-list 'org-src-lang-modes '("response" . req-response))))

(provide 'config)
;;; config.el ends here
