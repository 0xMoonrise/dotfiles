;;; config.el --- Packages and their configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Every package and built-in feature configured with use-package,
;; grouped by area.

;;; Code:

(eval-when-compile
  (setq byte-compile-warnings '(not free-vars unresolved)))

(with-eval-after-load 'ob-core
  (setq org-babel-default-header-args:command '((:eval . "no"))))

(use-package exec-path-from-shell
  :custom
  (exec-path-from-shell-variables '("PATH" "MANPATH" "GOPATH" "GOROOT"))
  :config
  (exec-path-from-shell-initialize))

(use-package recentf
  :straight nil
  :init (recentf-mode 1))

(use-package autorevert
  :straight nil
  :custom
  (auto-revert-verbose nil)
  (global-auto-revert-non-file-buffers t)
  :config
  (global-auto-revert-mode 1))

(use-package sublime-themes
  :config
  (load-theme 'spolsky t)
  (set-face-background 'vertical-border "gray20")
  (set-face-attribute 'default nil :background "black" :foreground "white")
  (unless (display-graphic-p)
    (set-terminal-parameter nil 'background-mode 'dark)))

(use-package org
  :straight nil
  :custom
  (org-archive-location "./Archive/done.org::* Archived")
  (org-return-follows-link t)
  (org-hide-emphasis-markers t)
  (org-hide-block-startup t)
  (org-ellipsis " [...]")
  (org-ellipsis-with-spaces t)
  (org-ellipsis-after-blank-lines 1)
  (org-startup-indented t)
  (org-src-fontify-natively t)
  (org-src-preserve-indentation nil)
  (org-edit-src-content-indentation 0)
  (org-startup-align-all-tables t)
  (org-support-shift-select t)
  :init
  (defun my/org-complete-in-minibuffer ()
    "Use Consult for in-buffer completion in this buffer."
    (setq-local completion-in-region-function #'consult-completion-in-region))
  (add-hook 'org-mode-hook #'my/org-complete-in-minibuffer 90)
  :config
  (require 'org-tempo)
  (set-face-underline 'org-ellipsis nil))

(use-package vertico
  :custom (vertico-count 10)
  :init (vertico-mode))

(use-package marginalia
  :init (marginalia-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package consult
  :config
  (add-to-list 'consult-buffer-filter "\\*.*\\*"))

(use-package corfu
  :init
  (setq tab-always-indent 'complete)
  :custom
  (corfu-auto nil)
  (corfu-cycle t)
  (corfu-preselect 'prompt)
  (corfu-position 'point)
  :hook (eldoc-mode . corfu-mode)
  :bind
  (:map corfu-map
        ("TAB"     . corfu-next)
        ([tab]     . corfu-next)
        ("S-TAB"   . corfu-previous)
        ([backtab] . corfu-previous)
        ("RET"     . corfu-insert)))

(use-package corfu-terminal
  :if (and (< emacs-major-version 31) (not (display-graphic-p)))
  :after corfu
  :config
  (corfu-terminal-mode 1))

(use-package cape
  :init
  (add-hook 'completion-at-point-functions #'cape-file t))

(use-package yasnippet
  :config
  (yas-global-mode 1))

(use-package markdown-mode)

(use-package eglot
  :straight nil
  :hook ((go-mode python-mode) . eglot-ensure)
  :custom
  (eglot-autoshutdown t)
  (eglot-connect-timeout 120)
  (eglot-sync-connect nil)
  (eglot-verbose nil)
  (eglot-ignored-server-capabilities '(:signatureHelpProvider))
  (eglot-events-buffer-config '(:size 0 :format full))
  :config
  (add-to-list 'eglot-server-programs
               '(go-mode . ("env" "GOMEMLIMIT=1536MiB" "gopls")))
  (add-to-list 'eglot-server-programs
               '(python-mode . ("pyright-langserver" "--stdio")))
  (setq-default eglot-workspace-configuration
                '(:gopls (:symbolScope "workspace"
                          :hoverKind "SynopsisDocumentation"
                          :staticcheck :json-false
                          :semanticTokens :json-false))))

(with-eval-after-load 'jsonrpc
  (setq jsonrpc-default-request-timeout 30))

(defun my/go-mode-setup ()
  "Tabs for indentation and format with Eglot on save."
  (setq-local tab-width 2
              indent-tabs-mode t)
  (add-hook 'before-save-hook #'eglot-format-buffer nil t))

(use-package go-mode
  :hook (go-mode . my/go-mode-setup))

(defun my/python-mode-setup ()
  "Four-space indentation, no tabs."
  (setq-local indent-tabs-mode nil
              tab-width 4
              python-indent-offset 4))

(use-package python
  :straight nil
  :hook (python-mode . my/python-mode-setup))

(use-package php-mode)

(use-package yaml-mode)

(use-package verb
  :after org
  :config
  (add-to-list 'org-src-lang-modes '("http" . verb)))

(use-package magit
  :custom
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-topleft-v1)
  (magit-bury-buffer-function #'magit-restore-window-configuration))

(use-package vterm
  :commands vterm
  :custom
  (vterm-max-scrollback 10000)
  (vterm-buffer-name "terminal"))

(use-package compile
  :straight nil
  :custom (compilation-scroll-output t)
  :hook (compilation-filter . ansi-color-compilation-filter)
  :config
  (add-to-list 'display-buffer-alist
               '("\\*compilation\\*"
                 (display-buffer-reuse-window display-buffer-at-bottom)
                 (window-height . 0.3))))

(defun my/ibuffer-project-groups ()
  "Group ibuffer by project, without the plain `Directory:' groups."
  (setq ibuffer-filter-groups
        (seq-remove (lambda (group) (string-match-p "^Directory:" (car group)))
                    (ibuffer-project-generate-filter-groups)))
  (unless (eq ibuffer-sorting-mode 'project-file-relative)
    (ibuffer-do-sort-by-project-file-relative)))

(use-package ibuffer-project
  :hook (ibuffer . my/ibuffer-project-groups))

(use-package ido
  :straight nil
  :custom (ido-enable-flex-matching t)
  :config (ido-mode 'buffers))

(use-package dired
  :straight nil
  :bind (:map dired-mode-map
              ("C-w" . dired-up-directory))
  :config
  (put 'dired-find-alternate-file 'disabled nil))

(use-package drag-stuff)
(use-package easy-kill)

(load "nmap-mode" nil t)
(load "command-mode" nil t)

(provide 'config)
;;; config.el ends here
