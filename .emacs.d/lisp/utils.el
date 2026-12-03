;; utils.el --- Functions elisp emacs utils -*- lexical-binding: t; -*-
;;; Commentary:
;;; Custom Emacs functions utils & varity.
;;; Code:

(require 'org)

(defun my/clipboard-copy-smart (text)
  "Copy TEXT to the kill-ring and system clipboard.
Uses OSC 52 in terminal, and the normal GUI clipboard mechanism
when running under a graphical display."
  (kill-new text)
  (unless (display-graphic-p)
    (let ((encoded (base64-encode-string (encode-coding-string text 'utf-8) t)))
      (send-string-to-terminal (format "\e]52;c;%s\a" encoded)))))

(defun insert-org-date-with-brackets ()
  "Insert a date in the format [YYYY-MM-DD DDD] with calendar selection."
  (interactive)
  (let* ((date (org-read-date nil nil nil "Select date: "))
         (clean-date (replace-regexp-in-string "[<>]" "" date))
         (formatted (format "[%s]" clean-date)))
    (insert formatted)))

(defun org-surround (char)
  "Wraps the selected region or word in CHAR."
  (interactive)
  (let* ((bounds (if (use-region-p)
                     (cons (region-beginning) (region-end))
                   (bounds-of-thing-at-point 'word)))
         (beg (car bounds))
         (end (cdr bounds)))
    (when bounds
      (save-excursion
        (goto-char end)
        (insert char)
        (goto-char beg)
        (insert char)))))

(defun org-mark-done-with-date ()
  "Mark the current Org entry as DONE."
  (interactive)
  (org-todo "DONE")
  (org-set-property "DONE" (format-time-string "[%Y-%m-%d %a]")))


(defun my-insert-pair (pair)
  "Insert PAIR (a string of two chars) around region or at point."
  (interactive)
  (let ((open (substring pair 0 1))
        (close (substring pair 1 2)))
    (if (region-active-p)
        (let ((beg (region-beginning))
              (end (region-end)))
          (save-excursion
            (goto-char end)
            (insert close)
            (goto-char beg)
            (insert open)))
      (insert open close)
      (backward-char 1))))

(defun reload-init-file ()
  "Reload init.el and all files in lisp/ ."
  (interactive)
  (load-file (expand-file-name "init.el" user-emacs-directory))
  (dolist (file (directory-files
                 (expand-file-name "lisp" user-emacs-directory)
                 t "\\.el$"))
    (load-file file)))


(defun select-to-end-of-line ()
  "Select from point to end of line."
  (interactive)
  (set-mark (point))
  (end-of-line))

(defun open-config-file ()
  "Open a buffer with one of the Emacs config files."
  (interactive)
  (let* ((config-files '(("init.el" . "~/.emacs.d/init.el")
                         ("config.el" . "~/.emacs.d/lisp/config.el")
                         ("keybindings.el" . "~/.emacs.d/lisp/keybindings.el")
                         ("utils.el" . "~/.emacs.d/lisp/utils.el")))
         (completion-extra-properties '(:annotation-function config-annot-fn))
         (choice (completing-read "Choose config file: " config-files))
         (file-path (expand-file-name (cdr (assoc choice config-files)))))
    (unless (file-exists-p file-path)
      (with-temp-buffer (write-file file-path)))
    (find-file file-path)))

(defun config-annot-fn (candidate)
  "Return aligned annotation for config file CANDIDATE."
  (let ((annotations '(("init.el" . "Main init file")
                       ("config.el" . "User customizations")
                       ("keybindings.el" . "Custom keybindings")
                       ("utils.el" . "Utility code")))
        (max-width 15))
    (let* ((desc (cdr (assoc candidate annotations)))
           (padding (make-string (- max-width (length candidate)) ?\s)))
      (concat padding desc))))

(defun org-insert-task-with-id()
  "Create a new TODO entry."
  (interactive)
  (require 'org-id)
  (let ((task-title (read-string "Task name: "))
        (task-id (org-id-new))
        (created-date (format-time-string "[%Y-%m-%d %a]")))
    (insert (format "
** TODO %s
:PROPERTIES:
:ID:       %s
:CREATED:  %s
:END:
" task-title task-id created-date))))

(defun org-insert-entry ()
  "Create a new org note file."
  (interactive)
  (require 'org-id)
  (let* ((name (read-string "Name: "))
        (id (org-id-new))
        (created-date (format-time-string "[%Y-%m-%d %a]"))
        (file-path (format "./Notes/%s.org" name)))
    (org-insert-link name file-path (concat created-date " " name))
    (write-region
     (format ":PROPERTIES:\n:NAME:     %s\n:ID:       %s\n:CREATED:  %s\n:END:"
             name id created-date)
     				 nil
     				 file-path
     				 nil)))

(defun my/open-daily-log ()
  "Open today's log file, creating it if it doesn't exist."
  (interactive)
  (let* ((date-str (format-time-string "%Y-%m"))
         (file-path (expand-file-name (format "~/journal/Logs/log-%s.org" date-str))))
    (find-file file-path)
    (when (= (buffer-size) 0)
      (insert (format "* %s\n"
                      (format-time-string "%A, %d %B %Y")))
      (save-buffer))))

(defun my/log-entry ()
  "Insert a timestamped log entry, creating a day heading if needed."
  (interactive)
  (find-file (expand-file-name
              (format "~/journal/Logs/log-%s.org"
                      (format-time-string "%Y-%m"))))
  (let ((today (format-time-string "* %A, %d %B %Y")))
    (goto-char (point-max))
    (unless (save-excursion
              (re-search-backward (regexp-quote today) nil t))
      (insert (format "\n%s\n" today)))
    (goto-char (point-max))
    (insert (format "\n** %s " (format-time-string "%H:%M"))))
  (save-buffer))

(defun my/magit-copy-diff ()
  "Copy the full git diff (staged + unstaged) to clipboard via OSC 52."
  (interactive)
  (let* ((root (locate-dominating-file default-directory ".git"))
         (_ (unless root (user-error "Not inside a git repository")))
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

(defun my/dlv-breakpoint ()
  "Copy current file:line to kill-ring and system clipboard via OSC 52."
  (interactive)
  (let* ((file (buffer-file-name))
         (line (line-number-at-pos))
         (project-root (locate-dominating-file file "go.mod"))
         (relative-file (if project-root
                             (file-relative-name file project-root)
                           (file-name-nondirectory file)))
         (breakpoint (format "%s:%d" relative-file line)))
    (my/clipboard-copy-smart breakpoint)
    (message "Breakpoint copied: %s" breakpoint)))

(defun my/open-file (filename)
  "Open file, jumping to line if filename contains :N suffix."
  (interactive "GFile: ")
  (let* ((parts (and (string-match "\\(.*\\):\\([0-9]+\\)$" filename)
                     (list (match-string 1 filename)
                           (match-string 2 filename))))
         (file (if parts (nth 0 parts) filename))
         (line (when parts (string-to-number (nth 1 parts)))))
    (find-file file)
    (when (and line (> line 0))
      (goto-line line)
      (recenter))))

(defvar my/jump-other-line nil
  "Stores the other side of the jump pair.")

(defun my/jump-to-line (line)
  "Jump to LINE, toggling back and forth with C-l."
  (interactive "nLine: ")
  (setq my/jump-other-line (line-number-at-pos))
  (goto-line line)
  (recenter))

(defun my/jump-toggle ()
  "Toggle between current line and last jump target."
  (interactive)
  (if my/jump-other-line
      (let ((return-to my/jump-other-line))
        (setq my/jump-other-line (line-number-at-pos))
        (goto-line return-to)
        (recenter))
    (message "No jump target set")))

(define-advice flycheck-list-errors (:after (&rest _) my-flycheck-focus-errors)
  "Focus the error list window after opening it."
  (let ((error-window (get-buffer-window flycheck-error-list-buffer)))
    (when error-window
      (select-window error-window))))

;;;  OSC 52
(require 'org-element)

(defun my/org-noweb-substitute-properties (str)
  "Replace `<<name>>' in STR with the value of `#+PROPERTY: name value'.
Leave references without a matching property unchanged."
  (replace-regexp-in-string
   "<<\\([^<>\n]+\\)>>"
   (lambda (m)
     (or (save-match-data (my/org-noweb--property (substring m 2 -2)))
         m))
   str t t))

(defun my/org-src-block-copy-osc52 ()
  "Copy the content of the `org-mode' src block at point to the clipboard.
Resolves `:var', noweb references (via `org-babel-expand-src-block'), and
`<<name>>' references defined with `#+PROPERTY: name value'.
Uses OSC 52 when running in a terminal, and the normal GUI
clipboard mechanism when running under a graphical display."
  (interactive)
  (let ((element (org-element-at-point)))
    (if (eq (org-element-type element) 'src-block)
        (let* ((expanded (org-babel-expand-src-block element))
               (resolved (my/org-noweb-substitute-properties expanded))
               (content-trimmed (string-trim-right resolved "\n")))
          (my/clipboard-copy-smart content-trimmed)
          (message "Copied resolved src block content to clipboard (%d chars)"
                   (length content-trimmed)))
      (message "Point is not inside a src block"))))

(defun my/copy-region-to-clipboard-osc52 (start end)
  "Copy the region from START to END to the system clipboard.
Uses OSC 52 when running in a terminal, and the normal GUI
clipboard mechanism when running under a graphical display."
  (interactive "r")
  (let ((text (buffer-substring-no-properties start end)))
    (my/clipboard-copy-smart text)
    (deactivate-mark)
    (message "Copied to clipboard (%d characters)" (length text))))

(defvar-local my/org-noweb--hover nil
  "Buffer position under the mouse, or nil.")

(defun my/org-noweb--sync ()
  "Display the value at each reference, except under the mouse or cursor."
  (dolist (ov (overlays-in (point-min) (point-max)))
    (when (overlay-get ov 'my-noweb)
      (let* ((beg (overlay-start ov))
             (end (overlay-end ov))
             (reveal (or (<= beg (point) end)
                         (and my/org-noweb--hover
                              (<= beg my/org-noweb--hover)
                              (< my/org-noweb--hover end))))
             (new (unless reveal (overlay-get ov 'my-value))))
        (unless (eq new (overlay-get ov 'display))
          (overlay-put ov 'display new))))))

(defun my/org-noweb--property (name)
  "Return the value of `#+PROPERTY: NAME value' in the current buffer, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (when (re-search-forward
               (format "^[ \t]*#\\+property:[ \t]+%s[ \t]+\\(.*?\\)[ \t]*$"
                       (regexp-quote name))
               nil t)
          (match-string-no-properties 1))))))

(defun my/org-noweb-overlays (&rest _)
  (remove-overlays (point-min) (point-max) 'my-noweb t)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "<<\\([^<>\n]+\\)>>" nil t)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (val (my/org-noweb--property (match-string-no-properties 1))))
        (when val
          (let ((ov (make-overlay beg end)))
            (overlay-put ov 'my-noweb t)
            (overlay-put ov 'evaporate t)
            (overlay-put ov 'my-value (propertize val 'face 'shadow))
            (overlay-put ov 'display (overlay-get ov 'my-value)))))))
  (my/org-noweb--sync))

(defun my/org-noweb-hover (event)
  (interactive "e")
  (let* ((posn (event-start event))
         (win (posn-window posn)))
    (when (window-live-p win)
      (with-current-buffer (window-buffer win)
        (setq my/org-noweb--hover
              (and (null (posn-area posn))
                   (integerp (posn-point posn))
                   (posn-point posn)))
        (my/org-noweb--sync)))))

(setq track-mouse t)
(with-eval-after-load 'org
  (define-key org-mode-map [mouse-movement] #'my/org-noweb-hover))

(add-hook 'org-mode-hook
          (lambda ()
            (add-hook 'after-change-functions #'my/org-noweb-overlays nil t)
            (add-hook 'post-command-hook #'my/org-noweb--sync nil t)))

(provide 'utils)

;;; utils.el ends here
