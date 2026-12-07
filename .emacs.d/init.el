;;; init.el --- Main entry for Emacs config  -*- lexical-binding: t; -*-

;;; Commentary:
;; Entry point: load path and autoloads, package manager, core editor
;; defaults, then the modules under lisp/.
;;
;;   lisp/config.el       packages and their configuration
;;   lisp/keybindings.el  every custom keybinding
;;   lisp/utils.el        helpers, hook functions, general commands
;;   lisp/my-org.el       Org commands: dates, notes, journal, log
;;   lisp/custom/         custom modes only:
;;     my-org-noweb.el    <<name>> overlays and src block frames (minor mode)
;;     command-mode.el    highlighting for shell commands (major mode)
;;     nmap-mode.el       highlighting for nmap output (major mode)
;;
;; utils.el, my-org.el and lisp/custom/ are *code*: byte-compiled when
;; they change (native-comp then compiles them in the background) and
;; loaded through autoloads, so nothing in them loads until it is used.
;; config.el and keybindings.el are *configuration*: loaded at startup
;; as source.

;;; Code:

;;;; Load path, autoloads and compilation

(let* ((lisp-dir   (locate-user-emacs-file "lisp/"))
       (custom-dir (expand-file-name "custom/" lisp-dir))
       (loaddefs   (expand-file-name ".loaddefs.el" lisp-dir))
       (code       (append
                    (mapcar (lambda (f) (expand-file-name f lisp-dir))
                            '("utils.el" "my-org.el"))
                    (directory-files custom-dir t "\\`[^.#].*\\.el\\'")))
       (stale      nil))
  (add-to-list 'load-path lisp-dir)
  (add-to-list 'load-path custom-dir)
  ;; Regenerate the autoloads only when a code file changed.
  (dolist (file code)
    (when (file-newer-than-file-p file loaddefs)
      (setq stale t)))
  (when stale
    (loaddefs-generate (list lisp-dir custom-dir) loaddefs
                       (list loaddefs
                             (expand-file-name "config.el" lisp-dir)
                             (expand-file-name "keybindings.el" lisp-dir))))
  (load loaddefs nil t)
  ;; Compile code files whose .elc is missing or older than the source.
  ;; The compiler (bytecomp, not autoloaded) loads only when needed.
  (dolist (file code)
    (when (file-newer-than-file-p file (concat file "c"))
      (require 'bytecomp)
      (byte-compile-file file))))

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
      sentence-end-double-space nil)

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

;;;; Modules

(require 'config)
(require 'keybindings)

;;; init.el ends here
