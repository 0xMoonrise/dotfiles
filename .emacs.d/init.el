;;; init.el --- Main entry for Emacs config -*- lexical-binding: t; -*-

;;; Commentary:
;; Entry point: load path, package manager, core editor defaults,
;; then the modules under lisp/.

;;; Code:

(dolist (dir '("lisp" "lisp/custom"))
  (add-to-list 'load-path (expand-file-name dir user-emacs-directory)))

(setq load-prefer-newer t
      read-process-output-max (* 1024 1024))

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(straight-use-package 'use-package)
(setq straight-use-package-by-default t)

(setq custom-file (expand-file-name "faces.el" user-emacs-directory))
(load custom-file 'noerror 'nomessage)

(add-hook 'tty-setup-hook
          (lambda () (send-string-to-terminal "\e[?1004l")))

(setq-default fill-column 80
              indent-tabs-mode nil
              tab-width 2)

(setq scroll-step 1
      scroll-conservatively 10000
      sentence-end-double-space nil)

(let ((auto-save-dir "/tmp/emacs-autosaves/"))
  (make-directory auto-save-dir t)
  (setq auto-save-file-name-transforms `((".*" ,auto-save-dir t))))

(setq create-lockfiles nil
      vc-follow-symlinks t
      backup-by-copying t
      vc-make-backup-files t
      backup-directory-alist '(("." . "/tmp/emacs-backups")))

(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(when (fboundp 'tool-bar-mode)   (tool-bar-mode -1))

(defun my/disable-line-numbers ()
  "Turn off line numbers in the current buffer."
  (display-line-numbers-mode -1))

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

(electric-pair-mode 1)
(electric-indent-mode -1)
(savehist-mode 1)
(repeat-mode 1)

(require 'utils)
(require 'my-org)
(require 'my-org-noweb)
(require 'keybindings)
(require 'config)

;;; init.el ends here
