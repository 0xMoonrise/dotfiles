;;; command-mode.el --- Syntax highlighting for CLI commands in Org src blocks -*- lexical-binding: t -*-

;; Author: 362026
;; Version: 0.3
;; Package-Requires: ((emacs "27.1"))
;; Keywords: languages, tools, outlines

;;; Commentary:

;; Major mode (derived from `sh-mode') for highlighting one-line shell
;; commands, e.g. inside Org blocks:
;;
;;   #+begin_src command
;;   $ sudo nmap -sC -sV -p- --min-rate=5000 -oA scans/full 10.10.11.42
;;   gobuster dir -u http://<target>/ -w /usr/share/wordlists/common.txt | tee out.txt
;;   #+end_src
;;
;; What it highlights:
;;   - The command in command position: start of line (with optional
;;     `$ ' / `% ' prompt), after `|', `||', `&&', `;', `&', `$(' and
;;     backticks.  Prefix commands such as sudo, env, timeout, xargs or
;;     proxychains are skipped (and highlighted on their own), including
;;     their options and arguments: in "sudo -u www-data php x.php" the
;;     command is `php'.
;;   - Short flags (-p, -sV, -oA, -p-) and long flags (--rate,
;;     --wordlist=/path) with their `=value'.
;;   - $VAR, ${VAR} and VAR=value assignments (also inside "...").
;;   - IPv4 (with range, CIDR and port), URLs, paths, numbers and port lists.
;;   - Pipes, redirections (>, >>, 2>&1, &>), &&, ||, ; and line
;;     continuations with `\'.
;;   - Cheatsheet-style placeholders (<target>, <LHOST>) and Org noweb
;;     references (<<target-01>>), also inside URLs.
;;
;; Every element has its own face (M-x customize-group RET command-mode).

;;; Code:

(require 'sh-script)

;;;; Customization

(defgroup command-mode nil
  "Syntax highlighting for CLI commands."
  :group 'languages
  :prefix "command-mode-")

(defcustom command-mode-prefix-commands
  '("sudo" "doas" "env" "time" "nohup" "exec" "command" "builtin"
    "nice" "ionice" "timeout" "watch" "xargs" "stdbuf" "unbuffer"
    "proxychains" "proxychains4" "torsocks" "strace" "ltrace" "rlwrap"
    "if" "then" "else" "elif" "do" "while" "until" "!")
  "Words that run another command; the word after them is the real command."
  :type '(repeat string))

(defcustom command-mode-prefix-arg-flags
  '("-u" "-g" "-C" "-p" "-n" "-s" "-k" "-I" "-P" "-L" "-f" "-d")
  "Prefix-command options that take an argument (e.g. sudo -u USER).
The token after them is not treated as the command."
  :type '(repeat string))

(defface command-mode-command '((t :inherit font-lock-builtin-face :weight bold))
  "Face for the command name.")
(defface command-mode-prefix '((t :inherit font-lock-preprocessor-face))
  "Face for prefix commands like sudo, env or timeout.")
(defface command-mode-short-flag '((t :inherit font-lock-type-face))
  "Face for short flags like -p or -sV.")
(defface command-mode-long-flag '((t :inherit font-lock-keyword-face))
  "Face for long flags like --wordlist.")
(defface command-mode-flag-value '((t :inherit font-lock-constant-face))
  "Face for the value in --flag=value.")
(defface command-mode-variable '((t :inherit font-lock-variable-name-face))
  "Face for $VAR, ${VAR} and VAR= assignments.")
(defface command-mode-ip '((t :inherit font-lock-constant-face :weight bold))
  "Face for IPv4 addresses, ranges, CIDRs and ports.")
(defface command-mode-number '((t :inherit font-lock-constant-face))
  "Face for numbers, ranges and port lists.")
(defface command-mode-path '((t :inherit font-lock-doc-face))
  "Face for file paths.")
(defface command-mode-url '((t :inherit font-lock-string-face :underline nil))
  "Face for URLs.")
(defface command-mode-placeholder '((t :inherit font-lock-variable-name-face
                                       :slant italic :weight bold))
  "Face for <placeholder> tokens.")
(defface command-mode-operator '((t :inherit font-lock-warning-face))
  "Face for pipes, redirections and control operators.")
(defface command-mode-prompt '((t :inherit shadow))
  "Face for a leading $ or % prompt.")

;;;; Helpers

(defun command-mode--boundary-p (pos &optional extra)
  "Non-nil if the char before POS is blank, BOL, or one of EXTRA chars."
  (let ((c (char-before pos)))
    (or (null c) (memq c '(?\s ?\t ?\n)) (memq c extra))))

(defun command-mode--search (regexp limit &optional extra)
  "Search REGEXP up to LIMIT, only accepting matches at a token boundary.
EXTRA is a list of additional chars allowed before the match."
  (let (found)
    (while (and (not found) (re-search-forward regexp limit t))
      (setq found (command-mode--boundary-p (match-beginning 0) extra)))
    found))

;;;; Command position

(defconst command-mode--command-start-re
  (concat "\\(?:^[ \t]*\\(?:[$%][ \t]+\\)?"   ; start of line + optional prompt
          "\\|\\(?:&&\\|||\\|[|;&(`]\\)[ \t]*\\)" ; after a control operator
          "[^ \t\n]")
  "Anchor for a command position; the last char is the first char of the command.")

(defconst command-mode--token-re "[^] \t\n;|&()`<>[]+"
  "A single shell word.")

(defvar command-mode--done nil)
(defvar command-mode--after-prefix nil)
(defvar command-mode--skip-next nil)
(defvar command-mode--anchor-end nil)

(defun command-mode--continued-line-p (pos)
  "Non-nil if the line before POS ends with a backslash."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (and (not (bobp))
         (progn (backward-char)
                (skip-chars-backward " \t")
                (eq (char-before) ?\\)))))

(defun command-mode--anchor-pre ()
  "Prepare to walk the words of a command position."
  (let ((mb (match-beginning 0)))
    (setq command-mode--anchor-end (match-end 0)
          command-mode--after-prefix nil
          command-mode--skip-next nil)
    (goto-char (1- (match-end 0)))
    (let ((after-op (or (/= mb (line-beginning-position))
                        (memq (char-after) '(?| ?\; ?& ?\( ?`)))))
      (skip-chars-forward "|;&(` \t" (line-end-position))
      (setq command-mode--done
            (or (and (eq (char-after mb) ?&) (eq (char-before mb) ?>)) ; 2>&1
                (and (not after-op) (command-mode--continued-line-p mb)))))
    nil))

(defun command-mode--anchor-post ()
  "Guarantee progress after walking a command position."
  (goto-char (max (point) command-mode--anchor-end)))

(defun command-mode--match-command-token (limit)
  "Match the next interesting word of a command position, up to LIMIT.
Group 1 is a prefix command, group 2 the command, group 3 a VAR= name."
  (let (found)
    (while (and (not found) (not command-mode--done))
      (skip-chars-forward " \t" limit)
      (if (not (and (< (point) limit) (looking-at command-mode--token-re)))
          (setq command-mode--done t)
        (let* ((beg (match-beginning 0))
               (end (min (match-end 0) limit))
               (tok (buffer-substring-no-properties beg end)))
          (goto-char end)
          (cond
           (command-mode--skip-next
            (setq command-mode--skip-next nil))
           ((member tok command-mode-prefix-commands)
            (setq command-mode--after-prefix t
                  found (list beg end beg end)))
           ((string-match "\\`\\([A-Za-z_][A-Za-z0-9_]*\\)=" tok)
            (setq found (list beg end nil nil nil nil beg (+ beg (match-end 1)))))
           ((string-prefix-p "-" tok)
            (if (not command-mode--after-prefix)
                (setq command-mode--done t)
              (when (member tok command-mode-prefix-arg-flags)
                (setq command-mode--skip-next t))))
           ((and command-mode--after-prefix
                 (string-match-p "\\`[0-9][0-9.]*[smhd]?\\'" tok)))
           (t
            (setq command-mode--done t
                  found (list beg end nil nil beg end)))))))
    (when found
      (set-match-data found)
      t)))

;;;; Other matchers

(defun command-mode--match-long-flag (limit)
  "Match --flag or --flag=value up to LIMIT."
  (command-mode--search
   "\\(--[[:alnum:]][[:alnum:]_.-]*\\)\\(?:=\\([^ \t\n]*\\)\\)?" limit))

(defun command-mode--match-short-flag (limit)
  "Match -f, -sV, -oA, -p- or -p1-1000 up to LIMIT.
Group 1 is the flag, group 2 an attached numeric value (-T4, -p80,443)."
  (when (command-mode--search
         "\\(-[[:alpha:]]+\\)\\([0-9][[:alnum:],.:-]*\\)?" limit)
    ;; nmap-style "-p-" (all ports)
    (when (and (not (match-beginning 2))
               (eq (char-after) ?-)
               (memq (char-after (1+ (point))) '(nil ?\s ?\t ?\n)))
      (forward-char)
      (set-match-data (list (match-beginning 0) (point) (match-beginning 0) (point))))
    t))

(defun command-mode--match-variable (limit)
  "Match $VAR or ${VAR} up to LIMIT, except inside single quotes or comments."
  (let (found)
    (while (and (not found)
                (re-search-forward
                 "\\$\\(?:{[^}\n]*}\\|[A-Za-z_][A-Za-z0-9_]*\\|[0-9@#?*$!]\\)"
                 limit t))
      (let ((ppss (save-match-data
                    (save-excursion (syntax-ppss (match-beginning 0))))))
        (setq found (not (or (eq (nth 3 ppss) ?\') (nth 4 ppss))))))
    found))

(defun command-mode--match-path (limit)
  "Match /abs, ./rel, ../rel or ~/home paths up to LIMIT."
  (command-mode--search
   "\\(?:~\\|\\.\\.?\\)?/[^ \t\n'\"`;|&<>()]*" limit '(?=)))

;;;; Font lock

(defvar command-mode-font-lock-keywords
  `(;; Prompt
    ("^[ \t]*\\([$%]\\)[ \t]" 1 'command-mode-prompt)
    ;; <placeholder> and Org noweb references <<name>>
    ("<<[[:alpha:]_][[:alnum:]_.:/-]*>>\\|<[[:alpha:]_][[:alnum:]_.:/-]*>"
     . 'command-mode-placeholder)
    ;; URLs
    ;; `prepend' so the whole URL wins even if another mode (e.g. from
    ;; `prog-mode-hook') already fontified part of it.
    ("\\b\\(?:https?\\|s?ftp\\|smb\\|ldaps?\\|ssh\\|wss?\\|file\\)://[^ \t\n'\"`|;]*"
     0 'command-mode-url prepend)
    ;; Command position: prefixes, env assignments and the command itself
    (,command-mode--command-start-re
     (command-mode--match-command-token
      (command-mode--anchor-pre)
      (command-mode--anchor-post)
      (1 'command-mode-prefix nil t)
      (2 'command-mode-command nil t)
      (3 'command-mode-variable nil t)))
    ;; Flags
    (command-mode--match-long-flag
     (1 'command-mode-long-flag)
     (2 'command-mode-flag-value nil t))
    (command-mode--match-short-flag
     (1 'command-mode-short-flag)
     (2 'command-mode-flag-value nil t))
    ;; Variables (also inside double quotes)
    (command-mode--match-variable 0 'command-mode-variable prepend)
    ;; IPv4: 10.0.0.1, 10.0.0.1-50, 10.0.0.0/24, 10.0.0.1:8080
    ("\\b\\(?:[0-9]\\{1,3\\}\\.\\)\\{3\\}[0-9]\\{1,3\\}\\(?:-[0-9]\\{1,3\\}\\)?\\(?:/[0-9]\\{1,2\\}\\)?\\(?::[0-9]\\{1,5\\}\\)?\\b"
     . 'command-mode-ip)
    ;; Paths
    (command-mode--match-path . 'command-mode-path)
    ;; Redirections: > >> 2> 2>&1 &> < << <<<
    ("[0-9]*\\(?:>>?\\|&>\\)\\(?:&[0-9-]\\)?\\|<<<\\|<<-?\\|<" . 'command-mode-operator)
    ;; Numbers, ranges and lists: 80  1-1000  22,80,443
    ("\\b[0-9]+\\(?:[-,:][0-9]+\\)*\\b" . 'command-mode-number)
    ;; Control operators and pipes
    ("&&\\|||\\||&\\|[|;&]" . 'command-mode-operator)
    ;; Line continuation
    ("\\\\$" . 'command-mode-operator))
  "Font-lock keywords for `command-mode'.")

;;;###autoload
(define-derived-mode command-mode sh-mode "Command"
  "Major mode for highlighting shell/CLI commands, mainly in Org blocks."
  :group 'command-mode
  (setq-local font-lock-defaults '(command-mode-font-lock-keywords nil nil)))

;;;; Shell dialect

;; `sh-mode' calls `sh-set-shell' on every activation.  In a buffer with
;; no file it picks the shell from $SHELL (e.g. fish) and prints
;; "Indentation setup for shell type ...".  Org creates a temporary
;; buffer in `command-mode' each time you press TAB in a src block, so
;; the message showed up on every TAB and indentation followed fish
;; rules.  While `command-mode' is starting, force `command-mode-shell'
;; and silence those messages.

(defcustom command-mode-shell "bash"
  "Shell dialect `command-mode' uses for syntax and indentation."
  :type 'string)

(defvar command-mode--initializing nil
  "Non-nil while `command-mode' (and its parent `sh-mode') is starting.")

(defun command-mode--set-shell-advice (orig shell &rest args)
  "Call ORIG with `command-mode-shell' and no messages during setup.
Outside `command-mode' setup, call ORIG with SHELL and ARGS unchanged."
  (if command-mode--initializing
      (let ((inhibit-message t)
            (message-log-max nil))
        (apply orig command-mode-shell args))
    (apply orig shell args)))

(defun command-mode--init-advice (orig &rest args)
  "Run ORIG (`command-mode') with ARGS, marking setup as in progress."
  (let ((command-mode--initializing t))
    (apply orig args)))

(advice-add 'sh-set-shell :around #'command-mode--set-shell-advice)
(advice-add 'command-mode :around #'command-mode--init-advice)

;; Org integration: no setup needed.  Org maps a "command" src block to
;; `command-mode' by itself (LANG -> LANG-mode), and the autoload above
;; makes it available.

(provide 'command-mode)
;;; command-mode.el ends here
