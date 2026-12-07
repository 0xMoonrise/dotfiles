;;; my-funcs.el --- Interactive commands  -*- lexical-binding: t; -*-

;;; Commentary:
;; Every personal command bound in init.el.  All of them are autoloaded:
;; this file loads the first time one of them runs, not at startup.
;; Org commands require Org themselves, so loading this file stays cheap.

;;; Code:

(require 'my-utils)
(require 'subr-x)

;;;; Clipboard

;;;###autoload
(defun my/copy-region-to-clipboard-osc52 (start end)
  "Copy the region from START to END to the system clipboard."
  (interactive "r")
  (let ((text (buffer-substring-no-properties start end)))
    (my/clipboard-copy-smart text)
    (deactivate-mark)
    (message "Copied to clipboard (%d chars)" (length text))))

;;;; Editing

;;;###autoload
(defun my/surround (str)
  "Wrap the active region, or the word at point, in STR."
  (interactive "sSurround with: ")
  (when-let* ((bounds (if (use-region-p)
                          (cons (region-beginning) (region-end))
                        (bounds-of-thing-at-point 'word))))
    (save-excursion
      (goto-char (cdr bounds))
      (insert str)
      (goto-char (car bounds))
      (insert str))))

;;;###autoload
(defun my/insert-pair (pair)
  "Insert PAIR (a two-character string) around the region or at point."
  (interactive "sPair (two chars): ")
  (unless (= (length pair) 2)
    (user-error "PAIR must be exactly two characters: %S" pair))
  (let ((open (substring pair 0 1))
        (close (substring pair 1 2)))
    (if (use-region-p)
        (let ((beg (region-beginning))
              (end (region-end)))
          (save-excursion
            (goto-char end)
            (insert close)
            (goto-char beg)
            (insert open)))
      (insert open close)
      (backward-char 1))))

;;;###autoload
(defun my/insert-parens ()   "Insert or wrap with ()." (interactive) (my/insert-pair "()"))
;;;###autoload
(defun my/insert-braces ()   "Insert or wrap with {}." (interactive) (my/insert-pair "{}"))
;;;###autoload
(defun my/insert-brackets () "Insert or wrap with []." (interactive) (my/insert-pair "[]"))

;;;###autoload
(defun my/org-bold ()      "Wrap in *bold*."      (interactive) (my/surround "*"))
;;;###autoload
(defun my/org-underline () "Wrap in _underline_." (interactive) (my/surround "_"))
;;;###autoload
(defun my/org-italic ()    "Wrap in /italic/."    (interactive) (my/surround "/"))

;;;###autoload
(defun my/select-to-end-of-line ()
  "Select from point to the end of the line."
  (interactive)
  (set-mark (point))
  (end-of-line))

;;;; Navigation

;;;###autoload
(defun my/open-file (filename)
  "Open FILENAME, jumping to a line when it ends in `:N'."
  (interactive "GFile: ")
  (if (string-match "\\`\\(.*\\):\\([0-9]+\\)\\'" filename)
      (let ((file (match-string 1 filename))
            (line (string-to-number (match-string 2 filename))))
        (find-file file)
        (when (> line 0) (my/--goto-line line)))
    (find-file filename)))

(defvar-local my/jump-other-line nil
  "The other side of the jump pair in this buffer.")

;;;###autoload
(defun my/jump-to-line (line)
  "Jump to LINE, remembering where we came from for `my/jump-toggle'."
  (interactive "nLine: ")
  (setq my/jump-other-line (line-number-at-pos))
  (my/--goto-line line))

;;;###autoload
(defun my/jump-toggle ()
  "Toggle between the current line and the last jump target."
  (interactive)
  (if-let* ((return-to my/jump-other-line))
      (progn
        (setq my/jump-other-line (line-number-at-pos))
        (my/--goto-line return-to))
    (message "No jump target set")))

;;;; Buffers and windows

;;;###autoload
(defun my/ibuffer-files ()
  "Open ibuffer showing only buffers without `*' in their name."
  (interactive)
  (ibuffer nil "*Ibuffer*" '((not (name . ".*\\*.*")))))

;;;###autoload
(defun my/switch-to-last-buffer ()
  "Switch to the most recently used other buffer."
  (interactive)
  (switch-to-buffer (other-buffer)))

;; Declared special so the `let' in `my/consult-buffer' binds it dynamically.
(defvar consult--buffer-display)
(declare-function consult-buffer "consult")
(declare-function vertico-exit "vertico")

(defvar my/consult-buffer-split nil
  "Side for `my/consult-buffer' to split on: `left', `right', `above', `below'.
When nil, switch to the buffer in the current window.")

(defun my/--consult-buffer-split-to (side)
  "Confirm the current candidate and open it in a split on SIDE."
  (setq my/consult-buffer-split side)
  (if (bound-and-true-p vertico-mode)
      (vertico-exit)
    (exit-minibuffer)))

(defun my/consult-buffer-split-left ()  "Open candidate in a left split."  (interactive) (my/--consult-buffer-split-to 'left))
(defun my/consult-buffer-split-right () "Open candidate in a right split." (interactive) (my/--consult-buffer-split-to 'right))
(defun my/consult-buffer-split-up ()    "Open candidate in a split above." (interactive) (my/--consult-buffer-split-to 'above))
(defun my/consult-buffer-split-down ()  "Open candidate in a split below." (interactive) (my/--consult-buffer-split-to 'below))

(defvar-keymap my/consult-buffer-map
  :doc "Extra keymap active only during `my/consult-buffer'."
  "C-<left>"  #'my/consult-buffer-split-left
  "C-<right>" #'my/consult-buffer-split-right
  "C-<up>"    #'my/consult-buffer-split-up
  "C-<down>"  #'my/consult-buffer-split-down)

;;;###autoload
(defun my/consult-buffer ()
  "Run `consult-buffer'.
RET switches to the buffer; C-<arrow> opens it in a split on that side."
  (interactive)
  ;; Load Consult *before* let-binding its variable: if its `defvar' ran
  ;; inside the `let', it would be ignored and the variable left void
  ;; for every later `consult-buffer'.
  (require 'consult)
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

;;;; Config

;;;###autoload
(defun my/open-config-file ()
  "Open one of the Emacs config files, annotated with its summary."
  (interactive)
  (let* ((files (my/--config-files))
         (completion-extra-properties
          (list :annotation-function (my/--config-annotator files)))
         (choice (completing-read "Config file: " files nil t)))
    (find-file (cdr (assoc choice files)))))

;;;###autoload
(defun my/reload-config ()
  "Reload init.el and every library in user-lisp/.
Libraries are loaded explicitly because `require' skips features that
are already provided.  Reloading is best effort: removed settings and
hooks stay active until Emacs restarts."
  (interactive)
  (load user-init-file nil t)
  (dolist (file (directory-files (expand-file-name "user-lisp" user-emacs-directory)
                                 t "\\`[^.#].*\\.el\\'"))
    (load file nil t))
  (message "Config reloaded"))

;;;; Development

;;;###autoload
(defun my/magit-copy-diff ()
  "Copy the full git diff (staged + unstaged) to the clipboard."
  (interactive)
  (let* ((root (or (locate-dominating-file default-directory ".git")
                   (user-error "Not inside a git repository")))
         (default-directory root)
         (staged (shell-command-to-string "git diff --cached"))
         (unstaged (shell-command-to-string "git diff"))
         (diff (cond
                ((and (string-empty-p staged) (string-empty-p unstaged))
                 (user-error "No changes found in the repository"))
                ((string-empty-p staged) unstaged)
                ((string-empty-p unstaged) staged)
                (t (concat "=== STAGED ===\n" staged
                           "\n=== UNSTAGED ===\n" unstaged)))))
    (my/clipboard-copy-smart diff)
    (message "Diff copied to clipboard (%d chars)" (length diff))))

;;;###autoload
(defun my/dlv-breakpoint ()
  "Copy `file:line' for the current line, relative to the Go module root."
  (interactive)
  (let* ((file (or (buffer-file-name)
                   (user-error "Buffer is not visiting a file")))
         (root (locate-dominating-file file "go.mod"))
         (breakpoint (format "%s:%d"
                             (if root
                                 (file-relative-name file root)
                               (file-name-nondirectory file))
                             (line-number-at-pos))))
    (my/clipboard-copy-smart breakpoint)
    (message "Breakpoint copied: %s" breakpoint)))

;;;; Org: dates and state

(declare-function org-read-date "org")
(declare-function org-todo "org")
(declare-function org-set-property "org")
(declare-function org-insert-link "ol")
(declare-function org-id-new "org-id")

;;;###autoload
(defun my/org-insert-date ()
  "Insert an inactive date like [2026-12-04 Fri], picked from the calendar."
  (interactive)
  (require 'org)
  (insert (format-time-string "[%Y-%m-%d %a]"
                              (org-read-date nil t nil "Select date: "))))

;;;###autoload
(defun my/org-mark-done-with-date ()
  "Mark the current entry DONE and record the date in a DONE property."
  (interactive)
  (require 'org)
  (org-todo "DONE")
  (org-set-property "DONE" (format-time-string "[%Y-%m-%d %a]")))

;;;; Org: notes and journal

;;;###autoload
(defun my/org-insert-journal-entry ()
  "Insert a journal header: file drawer, #+title, #+STARTUP and an optional target."
  (interactive)
  (require 'org-id)
  (let ((title (string-trim (read-string "Title: ")))
        (target (string-trim (read-string "Target (empty to skip): "))))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (save-excursion
      (goto-char (point-min))
      (insert (format ":PROPERTIES:\n:ID:       %s\n:CREATED:  %s\n:END:\n#+title: %s\n#+STARTUP: fold\n"
                      (org-id-new)
                      (format-time-string "[%Y-%m-%d %a]")
                      title))
      (unless (string-empty-p target)
        (insert (format "#+PROPERTY: target-01 %s\n" target))))))

;;;###autoload
(defun my/org-insert-entry ()
  "Create Notes/NAME.org next to the current file and link to it."
  (interactive)
  (require 'org-id)
  (let* ((name (string-trim (read-string "Name: ")))
         (_ (when (string-empty-p name) (user-error "Name cannot be empty")))
         (file (expand-file-name (format "Notes/%s.org" name)))
         (created (format-time-string "[%Y-%m-%d %a]")))
    (when (file-exists-p file)
      (user-error "Note already exists: %s" file))
    (make-directory (file-name-directory file) t)
    (write-region
     (format ":PROPERTIES:\n:NAME:     %s\n:ID:       %s\n:CREATED:  %s\n:END:\n"
             name (org-id-new) created)
     nil file)
    (org-insert-link nil (concat "file:" (file-relative-name file))
                     (concat created " " name))))

;;;; Org: monthly log

;;;###autoload
(defun my/open-daily-log ()
  "Open this month's log, adding today's heading if missing."
  (interactive)
  (make-directory my/log-directory t)
  (find-file (my/--log-file))
  (my/--log-ensure-today)
  (save-buffer))

;;;###autoload
(defun my/log-entry ()
  "Insert a timestamped entry under today's heading in this month's log."
  (interactive)
  (my/open-daily-log)
  (goto-char (point-max))
  (insert (format "\n** %s " (format-time-string "%H:%M")))
  (save-buffer))

(provide 'my-funcs)
;;; my-funcs.el ends here
