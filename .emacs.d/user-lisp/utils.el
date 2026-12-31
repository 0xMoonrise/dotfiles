;;; utils.el --- Helpers, hook functions and general commands  -*- lexical-binding: t; -*-

;;; Commentary:
;; Code used by config.el and keybindings.el: clipboard, editing,
;; navigation, buffers, config files and development helpers, plus the
;; hook functions named in config.el and init.el.  Org commands live in my-org.el; the <<name>>
;; overlay system in modes/my-org-noweb.el.
;;
;; Commands and hook functions carry autoload cookies, which Emacs
;; collects from user-lisp/, so this file loads on first use, not at
;; startup.

;;; Code:

(require 'subr-x)

;;;; Clipboard

(defvar my/clipboard-programs
  '((:env "WAYLAND_DISPLAY" :command ("wl-copy" "--type" "text/plain"))
    (:env "DISPLAY"         :command ("xclip" "-in" "-selection" "clipboard"))
    (:local t               :command ("pbcopy")))
  "Clipboard programs, in the order `my/clipboard-copy-smart' tries them.
:command is the program and its arguments; it gets the text on stdin.
:env names a variable that must be set for the program to be usable.
:local means skip it over SSH, where it would fill the remote clipboard.")

(defun my/--clipboard-run (program text)
  "Send TEXT to PROGRAM, an entry of `my/clipboard-programs'.
Return non-nil only if PROGRAM is usable here and succeeded."
  (let ((env (plist-get program :env))
        (command (plist-get program :command))
        (coding-system-for-write 'utf-8-unix)
        (default-directory "/"))        ; the buffer's may be gone or remote
    (and (or (null env) (not (member (getenv env) '(nil ""))))
         (not (and (plist-get program :local) (getenv "SSH_CONNECTION")))
         (executable-find (car command))
         ;; Discard output: wl-copy and xclip stay in the background, and
         ;; capturing it would block Emacs until they exit.
         (eq 0 (ignore-errors
                 (apply #'call-process-region text nil (car command)
                        nil nil nil (cdr command)))))))

(defun my/--clipboard-osc52 (text)
  "Send TEXT to the terminal's clipboard with an OSC 52 sequence."
  (send-string-to-terminal
   (format "\e]52;c;%s\a"
           (base64-encode-string (encode-coding-string text 'utf-8) t))))

(defun my/clipboard-copy-smart (text)
  "Copy TEXT to the kill ring and the system clipboard.
In a terminal, use the first of `my/clipboard-programs' that works,
or OSC 52 if none does.  Under a graphical display `kill-new' already
reaches the GUI clipboard."
  (kill-new text)
  (unless (display-graphic-p)
    ;; With emacsclient, use the client's environment, not the daemon's.
    (let ((process-environment (or (frame-parameter nil 'environment)
                                   process-environment)))
      (or (seq-some (lambda (program) (my/--clipboard-run program text))
                    my/clipboard-programs)
          (my/--clipboard-osc52 text)))))

;;;###autoload
(defun my/copy-region-to-clipboard (start end)
  "Copy the region from START to END to the system clipboard."
  (interactive "r")
  (let ((text (buffer-substring-no-properties start end)))
    (my/clipboard-copy-smart text)
    (deactivate-mark)
    (message "Copied to clipboard (%d chars)" (length text))))

;;;; Editing

(defvar my/sed-history nil)
(defvar my/sed--beg nil)
(defvar my/sed--end nil)
(defvar my/sed--orig nil)
(defvar my/sed--target nil)
(defvar my/sed--timer nil)

(defun my/sed--run (expr text)
  "Run `sed -E EXPR' on TEXT.  Return output, or nil if sed fails."
  (with-temp-buffer
    (insert text)
    (when (zerop (call-process-region (point-min) (point-max)
                                      "sed" t '(t nil) nil "-E" expr))
      (buffer-string))))

(defun my/sed--show (text)
  "Replace the target region with TEXT without recording undo."
  (with-current-buffer my/sed--target
    (unless (string= text (buffer-substring-no-properties my/sed--beg my/sed--end))
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (save-excursion
          (delete-region my/sed--beg my/sed--end)
          (goto-char my/sed--beg)
          (insert text))))))

(defun my/sed--update (mb)
  (when (buffer-live-p mb)
    (let* ((expr (with-current-buffer mb (minibuffer-contents-no-properties)))
           (out (and (not (string-empty-p expr))
                     (my/sed--run expr my/sed--orig))))
      (my/sed--show (or out my/sed--orig)))))

(defun my/sed--schedule ()
  (when (timerp my/sed--timer) (cancel-timer my/sed--timer))
  (setq my/sed--timer
        (run-with-idle-timer 0.15 nil #'my/sed--update (current-buffer))))

;;;###autoload
(defun my/sed (&optional expr)
  "Apply `sed -E EXPR' to the active region or the entire buffer, 
with live preview."
  (interactive)
  (let* ((beg (if (use-region-p) (region-beginning) (point-min)))
         (end (if (use-region-p) (region-end) (point-max)))
         (my/sed--target (current-buffer))
         (my/sed--beg (copy-marker beg))
         (my/sed--end (copy-marker end t))
         (my/sed--orig (buffer-substring-no-properties beg end))
         (modified (buffer-modified-p))
         (ok nil))
    (unwind-protect
        (progn
          (setq expr (or expr
                         (minibuffer-with-setup-hook
                             (lambda ()
                               (add-hook 'post-command-hook #'my/sed--schedule nil t))
                           (read-string "Sed: " nil 'my/sed-history))))
          (setq ok t))
      ;; Always restore the original, whether the user confirmed or cancelled.
      (when (timerp my/sed--timer) (cancel-timer my/sed--timer))
      (my/sed--show my/sed--orig)
      (set-buffer-modified-p modified))
    (when ok
      (let ((out (my/sed--run expr my/sed--orig)))
        (unless out (user-error "sed failed: %s" expr))
        (save-excursion
          (delete-region my/sed--beg my/sed--end)
          (goto-char my/sed--beg)
          (insert out))))))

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
(defun my/select-to-end-of-line ()
  "Select from point to the end of the line."
  (interactive)
  (set-mark (point))
  (end-of-line))

;;;; Navigation

(defun my/--goto-line (line)
  "Move to LINE in the current buffer and recenter."
  (goto-char (point-min))
  (forward-line (1- line))
  (recenter))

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

;;;; Config files

(defun my/--config-files ()
  "Return an alist (NAME . PATH) of every Emacs config file.
NAME is relative to `user-emacs-directory'.  The files loaded at
startup come first, in that order, then those in user-lisp/.  Generated
files, whose names start with a dot, are left out."
  (let ((root user-emacs-directory))
    (mapcar (lambda (path) (cons (file-relative-name path root) path))
            (append
             (mapcar (lambda (name) (expand-file-name name root))
                     '("early-init.el" "init.el" "config.el" "keybindings.el"))
             (directory-files-recursively user-lisp-directory
                                          "\\`[^.].*\\.el\\'")))))

(declare-function lm-summary "lisp-mnt")

(defun my/--config-annotator (files)
  "Return an annotation function for FILES, an alist (NAME . PATH).
Each annotation is the file's summary line (`;;; file --- Summary')."
  (require 'lisp-mnt)
  (let ((width (1+ (apply #'max 0 (mapcar (lambda (f) (length (car f))) files)))))
    (lambda (candidate)
      (when-let* ((path (cdr (assoc candidate files)))
                  (summary (ignore-errors (lm-summary path))))
        (concat (make-string (max 1 (- width (length candidate))) ?\s)
                summary)))))

;;;###autoload
(defun my/open-config-file ()
  "Open one of the Emacs config files, annotated with its summary.
The modes in user-lisp/modes/ are not offered."
  (interactive)
  (let* ((files (seq-remove (lambda (file)
                              (string-prefix-p "user-lisp/modes/" (car file)))
                            (my/--config-files)))
         (annotate (my/--config-annotator files))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity)
                                 (annotation-function . ,annotate))
                    (complete-with-action action files string pred))))
         (choice (completing-read "Config file: " table nil t)))
    (find-file (cdr (assoc choice files)))))

(declare-function my-user-lisp-changed-p "early-init")

;;;###autoload
(defun my/reload-config ()
  "Reload init.el, config.el, keybindings.el and the code in user-lisp/.
Code from user-lisp/ is compiled if it changed, and reloaded only if it
was in use: the rest loads fresh when needed.
Reloading is best effort: early-init.el is skipped, and removed settings
and hooks stay active until Emacs restarts."
  (interactive)
  (when (my-user-lisp-changed-p)
    (prepare-user-lisp))
  (load user-init-file nil t)           ; loads config.el and keybindings.el
  (pcase-dolist (`(,name . ,path) (my/--config-files))
    (when (and (string-prefix-p "user-lisp/" name)
               (featurep (intern (file-name-base path))))
      ;; Without the extension, so the compiled file is used.
      (load (file-name-sans-extension path) nil t)))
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

;;;; Hook functions (named in config.el and init.el)

(defvar vertico--input)
(declare-function vertico--protect "vertico")
(declare-function vertico--update "vertico")

;;;###autoload
(defun my/vertico-first-draw ()
  "Make sure that a prompt always opens with its candidates.
Advice to run before `vertico--exhibit', which draws nothing while input
is pending and waits for the next command.  Terminals send input that
never becomes a command, such as focus reports, and the list then stays
hidden until a key is pressed.  So compute the first list regardless of
pending input; later updates, while typing, remain interruptible."
  (when (eq vertico--input t)           ; t until the first list is computed
    (vertico--protect #'vertico--update)))

;;;###autoload
(defun my/disable-line-numbers ()
  "Turn off line numbers in the current buffer."
  (display-line-numbers-mode -1))

(declare-function consult-completion-in-region "consult")

;;;###autoload
(defun my/org-complete-in-minibuffer ()
  "Use Consult for in-buffer completion in this buffer."
  (setq-local completion-in-region-function #'consult-completion-in-region))

(declare-function eglot-managed-p "eglot")
(declare-function eglot-format-buffer "eglot")

(defun my/--eglot-format-if-managed ()
  "Format the buffer with Eglot, only if Eglot manages it.
Unconditional `eglot-format-buffer' in `before-save-hook' signals an
error, and aborts the save, while the server is not connected yet."
  (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (eglot-format-buffer)))

;;;###autoload
(defun my/go-mode-setup ()
  "Tabs for indentation; format with Eglot on save."
  (setq-local tab-width 2
              indent-tabs-mode t)
  (add-hook 'before-save-hook #'my/--eglot-format-if-managed nil t))

;;;###autoload
(defun my/python-mode-setup ()
  "Four-space indentation, no tabs."
  (setq-local indent-tabs-mode nil
              tab-width 4
              python-indent-offset 4))

(defvar ibuffer-filter-groups)
(defvar ibuffer-sorting-mode)
(declare-function ibuffer-project-generate-filter-groups "ibuffer-project")
(declare-function ibuffer-do-sort-by-project-file-relative "ibuffer-project")

;;;###autoload
(defun my/ibuffer-project-groups ()
  "Group ibuffer by project, without the plain `Directory:' groups."
  (setq ibuffer-filter-groups
        (seq-remove (lambda (group) (string-match-p "^Directory:" (car group)))
                    (ibuffer-project-generate-filter-groups)))
  (unless (eq ibuffer-sorting-mode 'project-file-relative)
    (ibuffer-do-sort-by-project-file-relative)))

;;;###autoload
(defun my/reindent-to-2-spaces (start end &optional from)
  "Reindent region (or whole buffer) from FROM-space levels to 2-space levels.
Tabs are converted first. FROM defaults to 4; with \\[universal-argument], ask for it."
  (interactive
   (let ((from (if current-prefix-arg
                   (read-number "Current indent width: " 4)
                 4)))
     (if (use-region-p)
         (list (region-beginning) (region-end) from)
       (list (point-min) (point-max) from))))
  (let ((from (or from 4))
        (end-marker (copy-marker end))
        (indent-tabs-mode nil))
    (save-excursion
      (let ((tab-width from))
        (untabify start end-marker))
      (goto-char start)
      (beginning-of-line)
      (while (and (< (point) end-marker) (not (eobp)))
        (let ((col (current-indentation)))
          (when (> col 0)
            (indent-line-to (+ (* 2 (/ col from))
                               (% col from)))))
        (forward-line 1)))
    (set-marker end-marker nil)
    (message "Reindented from %d to 2 spaces" from)))

(provide 'utils)
;;; utils.el ends here
