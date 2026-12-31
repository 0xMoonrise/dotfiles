;;; keybindings.el --- All keybindings  -*- lexical-binding: t; -*-

;;; Commentary:
;; Every custom binding, grouped by keymap, using `bind-keys' (built in
;; since Emacs 29).  `:package' defers a map's bindings until the
;; feature that defines it is loaded.  Only bindings live here: the
;; commands are in user-lisp/, autoloaded.  The one exception is a mode
;; of our own, which defines its keymap in its own file.
;; M-x describe-personal-keybindings lists them all, including the
;; previous binding each one replaced.

;;; Code:

(require 'bind-key)

;;;; Global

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
 ("C-w"      . kill-region)             ; or the last word: `kill-region-dwim'
 ("C-v"      . yank)
 ("C-c v"    . yank-pop)
 ("C-c c"    . my/copy-region-to-clipboard)
 ("C-c 1"    . my/insert-parens)
 ("C-c 2"    . my/insert-braces)
 ("C-c 3"    . my/insert-brackets)
 ("C-c w"    . duplicate-line)
 ("C-c s"    . my/sed)                  ; C-x w is the window layout prefix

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
 ("C-r"   . xref-find-definitions)      ; M-, goes back
 ("C-x r" . xref-go-back)
 ("C-x s" . xref-find-references)
 ("C-x f" . eglot-find-implementation)
 ("M-f"   . eglot-format-buffer)
 ("C-c f" . consult-eglot-symbols)
 ("M-k"   . eldoc)
 ("C-c d" . eldoc-doc-buffer)
 ("C-c p" . consult-flymake)
 ("C-c e" . flymake-show-project-diagnostics)
 ("C-c g" . my/dlv-breakpoint)
 ("C-c x" . compile)

 ;; Misc
 ("C-t"   . vterm)
 ("C-c q" . keyboard-escape-quit)
 ("C-c r" . my/reload-config)
 ("C-c ]" . my/log-entry)
 ("C-c [" . my/open-daily-log))

;;;; Completion popup

(bind-keys :map corfu-map :package corfu
 ("TAB"     . corfu-next)
 ([tab]     . corfu-next)
 ("S-TAB"   . corfu-previous)
 ([backtab] . corfu-previous)
 ("RET"     . corfu-insert))

;;;; Dired

(bind-keys :map dired-mode-map :package dired
 ("C-w" . dired-up-directory))

;;;; Org

(bind-keys :map org-mode-map :package org
 ("C-c i"   . org-insert-item)
 ("C-c s"   . org-insert-heading)
 ("C-c w"   . org-meta-return)
 ("C-c d"   . my/org-insert-date)
 ("C-c f"   . my/org-mark-done-with-date)
 ("C-c z"   . my/org-noweb-copy-property)
 ("C-l"     . org-insert-link)
 ("C-j"     . completion-at-point)
 ("C-x c"   . my/org-src-block-copy)
 ("C-c RET" . my/org-insert-entry)
 ("C-x RET" . my/org-insert-journal-entry)
 ("C-b"     . my/org-bold)
 ("C-c 2"   . my/org-underline)
 ("C-c 3"   . my/org-italic)
 ("C-c x"   . tempo-template-org-src)
 ;; Global keys that Org hides behind its own.
 ("C-c t"   . my/sed)                   ; C-c s inserts a heading here
 ("C-c ]"   . my/log-entry)
 ("C-c ["   . my/open-daily-log))

;;;; Magit

(bind-keys :map magit-status-mode-map :package magit-status
 ("C-c d" . my/magit-copy-diff))

(provide 'keybindings)
;;; keybindings.el ends here
