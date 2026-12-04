;;; utils.el --- General-purpose helper commands -*- lexical-binding: t; -*-

;;; Commentary:
;; Editing, navigation, clipboard, config and development helpers.
;; Org helpers live in my-org.el; the <<name>> overlay system lives in
;; custom/my-org-noweb.el.

;;; Code:

(require 'subr-x)

;;;; Clipboard

(defun my/clipboard-copy-smart (text)
  "Copy TEXT to the kill ring and the system clipboard.
Uses OSC 52 in a terminal; under a graphical display `kill-new'
already reaches the GUI clipboard."
  (kill-new text)
  (unless (display-graphic-p)
    (let ((encoded (base64-encode-string (encode-coding-string text 'utf-8) t)))
      (send-string-to-terminal (format "\e]52;c;%s\a" encoded)))))

(defun my/copy-region-to-clipboard-osc52 (start end)
  "Copy the region from START to END to the system clipboard."
  (interactive "r")
  (let ((text (buffer-substring-no-properties start end)))
    (my/clipboard-copy-smart text)
    (deactivate-mark)
    (message "Copied to clipboard (%d chars)" (length text))))

;;;; Editing

(defun org-surround (char)
  "Wrap the active region, or the word at point, in CHAR."
  (interactive "sSurround with: ")
  (when-let* ((bounds (if (use-region-p)
                          (cons (region-beginning) (region-end))
                        (bounds-of-thing-at-point 'word))))
    (save-excursion
      (goto-char (cdr bounds))
      (insert char)
      (goto-char (car bounds))
      (insert char))))

(defun my-insert-pair (pair)
  "Insert PAIR (a two-character string) around the region or at point."
  (interactive "sPair (two chars): ")
  (unless (= (length pair) 2)
    (user-error "PAIR must be exactly two characters: %S" pair))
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

(defun select-to-end-of-line ()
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

(defun my/jump-to-line (line)
  "Jump to LINE, remembering where we came from for `my/jump-toggle'."
  (interactive "nLine: ")
  (setq my/jump-other-line (line-number-at-pos))
  (my/--goto-line line))

(defun my/jump-toggle ()
  "Toggle between the current line and the last jump target."
  (interactive)
  (if-let* ((return-to my/jump-other-line))
      (progn
        (setq my/jump-other-line (line-number-at-pos))
        (my/--goto-line return-to))
    (message "No jump target set")))

;;;; Config files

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

(defun reload-init-file ()
  "Reload init.el and every file under lisp/, subdirectories included.
Files are loaded explicitly because `require' skips features that
are already provided."
  (interactive)
  (load (expand-file-name "init.el" user-emacs-directory) nil t)
  (dolist (file (directory-files-recursively
                 (expand-file-name "lisp" user-emacs-directory)
                 "\\`[^.#].*\\.el\\'"))
    (load file nil t))
  (message "Config reloaded"))

;;;; Development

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

(defvar flycheck-error-list-buffer)

(with-eval-after-load 'flycheck
  (define-advice flycheck-list-errors (:after (&rest _) my-focus-errors)
    "Focus the error list window after opening it."
    (when-let* ((win (get-buffer-window flycheck-error-list-buffer)))
      (select-window win))))

(provide 'utils)
;;; utils.el ends here
