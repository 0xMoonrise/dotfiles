;;; my-org.el --- Org commands: dates, notes, journal and log  -*- lexical-binding: t; -*-

;;; Commentary:
;; Dates, notes, journal entries and the monthly log.  Every command is
;; autoloaded; Org is required inside the commands that need it, so
;; loading this file stays cheap.

;;; Code:

(require 'subr-x)

(declare-function org-read-date "org")
(declare-function org-todo "org")
(declare-function org-set-property "org")
(declare-function org-insert-link "ol")
(declare-function org-id-new "org-id")

;;;; Dates and state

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

;;;; Emphasis (`my/surround' is autoloaded from utils.el)

;;;###autoload
(defun my/org-bold ()      "Wrap in *bold*."      (interactive) (my/surround "*"))
;;;###autoload
(defun my/org-underline () "Wrap in _underline_." (interactive) (my/surround "_"))
;;;###autoload
(defun my/org-italic ()    "Wrap in /italic/."    (interactive) (my/surround "/"))

;;;; Notes and journal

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

(provide 'my-org)
;;; my-org.el ends here
