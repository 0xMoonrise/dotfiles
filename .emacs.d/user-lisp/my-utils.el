;;; my-utils.el --- Non-interactive helpers and hook functions  -*- lexical-binding: t; -*-

;;; Commentary:
;; Helpers used by my-funcs.el and my-org-noweb.el, plus the hook
;; functions referenced from init.el.  Hook functions carry autoload
;; cookies, so init.el can name them without loading this file.
;;
;; Lives in user-lisp/: Emacs 31 byte-compiles it, native-compiles it
;; and scrapes its autoloads before init.el runs.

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

;;;; Navigation

(defun my/--goto-line (line)
  "Move to LINE in the current buffer and recenter."
  (goto-char (point-min))
  (forward-line (1- line))
  (recenter))

;;;; Monthly log

(defcustom my/log-directory "~/journal/Logs/"
  "Directory holding the monthly log files."
  :type 'directory
  :group 'org)

(defun my/--log-file ()
  "Return this month's log file."
  (expand-file-name (format-time-string "log-%Y-%m.org") my/log-directory))

(defun my/--log-ensure-today ()
  "Add today's heading at the end of the buffer unless it already exists."
  (let ((today (format-time-string "* %A, %d %B %Y")))
    (goto-char (point-max))
    (unless (save-excursion
              (re-search-backward (concat "^" (regexp-quote today) "$") nil t))
      (unless (bolp) (insert "\n"))
      (unless (bobp) (insert "\n"))
      (insert today "\n"))))

;;;; Config files

(defun my/--config-files ()
  "Return an alist (NAME . PATH) of the config files.
early-init.el, init.el and every library in user-lisp/."
  (let* ((dir user-emacs-directory)
         (lisp-dir (expand-file-name "user-lisp" dir)))
    (append
     (mapcar (lambda (f) (cons f (expand-file-name f dir)))
             '("early-init.el" "init.el"))
     (mapcar (lambda (f) (cons (concat "user-lisp/" (file-name-nondirectory f)) f))
             (and (file-directory-p lisp-dir)
                  (directory-files lisp-dir t "\\`[^.#].*\\.el\\'"))))))

(declare-function lm-summary "lisp-mnt")

(defun my/--config-annotator (files)
  "Return an annotation function for FILES, an alist (NAME . PATH).
Each annotation is the file's summary line (`;;; file --- Summary')."
  (require 'lisp-mnt)
  (let ((width (1+ (apply #'max (mapcar (lambda (f) (length (car f))) files)))))
    (lambda (candidate)
      (when-let* ((path (cdr (assoc candidate files)))
                  (summary (ignore-errors (lm-summary path))))
        (concat (make-string (max 1 (- width (length candidate))) ?\s)
                summary)))))

;;;; Eglot

(declare-function eglot-managed-p "eglot")
(declare-function eglot-format-buffer "eglot")

(defun my/--eglot-format-if-managed ()
  "Format the buffer with Eglot, only if Eglot manages it.
Unconditional `eglot-format-buffer' in `before-save-hook' signals an
error, and aborts the save, while the server is not connected yet."
  (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (eglot-format-buffer)))

;;;; Hook functions

;;;###autoload
(defun my/disable-line-numbers ()
  "Turn off line numbers in the current buffer."
  (display-line-numbers-mode -1))

(declare-function consult-completion-in-region "consult")

;;;###autoload
(defun my/org-complete-in-minibuffer ()
  "Use Consult for in-buffer completion in this buffer."
  (setq-local completion-in-region-function #'consult-completion-in-region))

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

(provide 'my-utils)
;;; my-utils.el ends here
