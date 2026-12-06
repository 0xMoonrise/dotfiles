;;; keybindings.el --- All keybindings -*- lexical-binding: t; -*-

;;; Commentary:
;; Every custom binding, grouped by keymap, using `bind-keys' (built in
;; since Emacs 29).  `:package' defers a map's bindings until the
;; feature that defines it is loaded.
;; M-x describe-personal-keybindings lists them all, including the
;; previous binding each one replaced.

;;; Code:

(require 'bind-key)
(require 'utils)

(defun my/insert-parens ()   "Insert or wrap with ()." (interactive) (my-insert-pair "()"))
(defun my/insert-braces ()   "Insert or wrap with {}." (interactive) (my-insert-pair "{}"))
(defun my/insert-brackets () "Insert or wrap with []." (interactive) (my-insert-pair "[]"))

(defun my/org-bold ()      "Wrap in *bold*."      (interactive) (org-surround "*"))
(defun my/org-underline () "Wrap in _underline_." (interactive) (org-surround "_"))
(defun my/org-italic ()    "Wrap in /italic/."    (interactive) (org-surround "/"))

(defun my/ibuffer-files ()
  "Open ibuffer showing only buffers without `*' in their name."
  (interactive)
  (ibuffer nil "*Ibuffer*" '((not (name . ".*\\*.*")))))

(defun my/switch-to-last-buffer ()
  "Switch to the most recently used other buffer."
  (interactive)
  (switch-to-buffer (other-buffer)))

(defvar consult--buffer-display)
(declare-function vertico-exit "vertico")

(defvar my/consult-buffer-split nil
  "Side for `my/consult-buffer' to split on: `left', `right', `above', `below'.
When nil, switch to the buffer in the current window.")

(defun my/consult-buffer-split (side)
  "Confirm the current candidate and open it in a split on SIDE."
  (setq my/consult-buffer-split side)
  (if (bound-and-true-p vertico-mode)
      (vertico-exit)
    (exit-minibuffer)))

(defun my/consult-buffer-split-left ()  "Open candidate in a left split."  (interactive) (my/consult-buffer-split 'left))
(defun my/consult-buffer-split-right () "Open candidate in a right split." (interactive) (my/consult-buffer-split 'right))
(defun my/consult-buffer-split-up ()    "Open candidate in a split above." (interactive) (my/consult-buffer-split 'above))
(defun my/consult-buffer-split-down ()  "Open candidate in a split below." (interactive) (my/consult-buffer-split 'below))

(defvar-keymap my/consult-buffer-map
  :doc "Extra keymap active only during `my/consult-buffer'."
  "C-<left>"  #'my/consult-buffer-split-left
  "C-<right>" #'my/consult-buffer-split-right
  "C-<up>"    #'my/consult-buffer-split-up
  "C-<down>"  #'my/consult-buffer-split-down)

(defun my/consult-buffer ()
  "Run `consult-buffer'.
RET switches to the buffer; C-<arrow> opens it in a split on that side."
  (interactive)
  (let ((my/consult-buffer-split nil)
        (consult--buffer-display
         (lambda (buf &rest args)
           (if my/consult-buffer-split
               (progn
                 (select-window (split-window nil nil my/consult-buffer-split))
                 (switch-to-buffer buf))
             (apply #'switch-to-buffer buf args)))))
    (minibuffer-with-setup-hook
        (:append (lambda ()
                   (use-local-map
                    (make-composed-keymap my/consult-buffer-map
                                          (current-local-map)))))
      (consult-buffer))))

;;;; Global

(global-unset-key (kbd "C-d"))

(bind-keys
 ;; Editing
 ("M-/"      . comment-line)
 ("M-l"      . duplicate-dwim)
 ("M-y"      . consult-yank-pop)
 ("M-<up>"   . drag-stuff-up)
 ("M-<down>" . drag-stuff-down)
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
 ("C-]"         . open-config-file)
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
 ("C-x r" . xref-go-back)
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
 ("C-c r" . reload-init-file)
 ("C-c ]" . my/log-entry)
 ("C-c [" . my/open-daily-log))

;;;; Org

(bind-keys :map org-mode-map :package org
 ("C-c i"   . org-insert-item)
 ("C-c s"   . org-insert-heading)
 ("C-c w"   . org-meta-return)
 ("C-c d"   . insert-org-date-with-brackets)
 ("C-c f"   . org-mark-done-with-date)
 ("C-l"     . org-insert-link)
 ("C-j"     . completion-at-point)
 ("C-x c"   . my/org-src-block-copy-osc52)
 ("C-c RET" . org-insert-entry)
 ("C-x RET" . org-insert-journal-entry)
 ("C-b"     . my/org-bold)
 ("C-c 2"   . my/org-underline)
 ("C-c 3"   . my/org-italic))

;;;; Magit

(bind-keys :map magit-status-mode-map :package magit-status
 ("C-c d" . my/magit-copy-diff))

(provide 'keybindings)
;;; keybindings.el ends here
