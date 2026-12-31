;;; init.el --- Main entry for Emacs config  -*- lexical-binding: t; -*-

;;; Commentary:
;; Entry point: package manager and core editor defaults, then config.el
;; and keybindings.el.  Needs Emacs 31.
;;
;; Configuration, loaded at startup:
;;   early-init.el     GC, native-comp, user-lisp/, first frame
;;   init.el           this file: packages, editor defaults, files
;;   config.el         every package, with its options and hooks
;;   keybindings.el    every custom keybinding
;;
;; Code, compiled by Emacs and loaded on first use through autoloads:
;;   user-lisp/utils.el     helpers, hook functions, general commands
;;   user-lisp/my-org.el    Org commands: dates, notes, journal, log
;;   user-lisp/modes/       modes of our own:
;;     my-org-noweb.el        <<name>> overlays and src block frames
;;     command-mode.el        highlighting for shell commands
;;     nmap-mode.el           highlighting for nmap output
;;     req-mode.el            raw HTTP requests and responses
;;
;; Where does a new thing go?
;;   a package, its options and its hooks  -> its `use-package' in config.el
;;   a key, global or in someone's keymap  -> keybindings.el
;;   a key of a mode of our own            -> that mode's file
;;   a function                            -> user-lisp/, with an autoload
;;                                            cookie if a key or hook uses it

;;; Code:

;;;; Package manager

(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/"))
      ;; Prefer stable ELPA releases; MELPA only for what isn't there.
      package-archive-priorities '(("gnu" . 3) ("nongnu" . 2) ("melpa" . 1))
      ;; Native-compile at install time, not on first load.
      package-native-compile t)

(setq use-package-always-ensure t       ; install missing packages
      use-package-always-defer t        ; load lazily unless :demand
      use-package-enable-imenu-support t)

;;;; Core defaults

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror 'nomessage)

(setq read-process-output-max (* 1024 1024) ; faster LSP I/O
      scroll-step 1
      scroll-conservatively 10000
      sentence-end-double-space nil
      kill-region-dwim 'emacs-word)     ; C-w: region, or the last word

(setq-default fill-column 80
              indent-tabs-mode nil
              tab-width 2
              line-spacing nil)

;; Turn off terminal focus reporting (stray escape codes in some terminals).
(add-hook 'tty-setup-hook
          (lambda () (send-string-to-terminal "\e[?1004l")))

(electric-pair-mode 1)
(electric-indent-mode -1)
(savehist-mode 1)
(repeat-mode 1)

;;;; Files: backups and auto-saves

;; Under ~/.emacs.d/var/, not /tmp: /tmp is wiped on reboot (auto-saves
;; exist to survive crashes) and is shared with other users.
(let ((backup-dir    (locate-user-emacs-file "var/backups/"))
      (auto-save-dir (locate-user-emacs-file "var/auto-save/")))
  (dolist (dir (list backup-dir auto-save-dir))
    (make-directory dir t)
    (set-file-modes dir #o700))
  (setq backup-directory-alist `(("." . ,backup-dir))
        auto-save-file-name-transforms `((".*" ,auto-save-dir t))))

(setq create-lockfiles nil
      vc-follow-symlinks t
      backup-by-copying t
      vc-make-backup-files t)

;;;; Line numbers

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

;;;; Configuration files

;; Loaded by name: Emacs warns if ~/.emacs.d itself is in `load-path'.
(load (locate-user-emacs-file "config") nil t)
(load (locate-user-emacs-file "keybindings") nil t)

;;; init.el ends here
