;;; early-init.el --- Early init  -*- lexical-binding: t; -*-

;;; Commentary:
;; Runs before the package system and the first frame.
;; Only things that must happen that early live here: GC, native-comp
;; flags, package.el startup options, user-lisp/ and frame parameters.
;;
;; To see which microarchitecture gcc resolves:
;;   gcc -march=native -Q --help=target | grep -- '-march='
;; E15 -> tigerlake | Raspberry Pi -> cortex-a76

;;; Code:

;;;; GC during startup

;; No GC while starting; the hook sets the interactive values.

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.5)

(add-hook 'after-init-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1000 1000)
                  gc-cons-percentage 0.1)))

;;;; Native compilation

(defvar my-cpu-architecture-type nil
  "Force the architecture: the symbols `x86_64' or `arm', or nil to autodetect.")

(defun my-detect-architecture ()
  "Detect the architecture from `system-configuration'."
  (cond
   ((string-match-p "\\`\\(aarch64\\|arm\\)" system-configuration) 'arm)
   ((string-match-p "\\`\\(x86_64\\|amd64\\)" system-configuration) 'x86_64)
   (t 'unknown)))

(defvar my-effective-architecture
  (or my-cpu-architecture-type (my-detect-architecture))
  "Effective architecture used for native compilation.")

(defun my-detect-x86-microarchitecture ()
  "Return the GCC -march value for this x86 CPU, or nil if unknown."
  (when (file-readable-p "/proc/cpuinfo")
    (with-temp-buffer
      (insert-file-contents "/proc/cpuinfo")
      (when (re-search-forward "^model name[ \t]*: \\(.*\\)$" nil t)
        (let ((model (match-string 1)))
          (cond
           ;; E15 Gen 2
           ((string-match-p "11th Gen Intel.* i[357]-11[0-9]+G[47]" model)
            "tigerlake")
           ;; T495s (Zen+; GCC has no separate name for it)
           ((string-match-p "AMD Ryzen.* 3[57]00U" model)
            "znver1")))))))

(defvar my-cpu-microarchitecture
  (pcase my-effective-architecture
    ('arm    "cortex-a76+crc+crypto")
    ('x86_64 (my-detect-x86-microarchitecture)))
  "CPU microarchitecture for native compilation, or nil for generic code.")

(setq native-comp-compiler-options
      `("-O2"
        ,@(when my-cpu-microarchitecture
            (list (format (if (eq my-effective-architecture 'arm)
                              "-mcpu=%s"
                            "-march=%s")
                          my-cpu-microarchitecture)))
        "-g0"
        "-fno-omit-frame-pointer"
        "-fno-finite-math-only"))

(setq native-comp-driver-options
      '("-Wl,-z,pack-relative-relocs" "-Wl,-O2" "-Wl,--as-needed"))

(setq native-comp-async-report-warnings-errors 'silent ; logged, no popup
      native-comp-async-query-on-exit nil
      native-comp-async-on-battery-power nil)          ; Emacs 31

;;;; Loading and packages

(setq load-prefer-newer t
      ;; One precomputed autoloads file for all packages: faster startup.
      ;; Refreshed automatically after every install/upgrade.
      package-quickstart t)

;;;; User Lisp directory (Emacs 31)

;; Emacs byte-compiles user-lisp/, collects its autoloads and adds it to
;; `load-path' between this file and init.el.  Doing so loads the compiler
;; on every startup, so ask for it only when a file changed; otherwise
;; Emacs just loads the autoloads it already has.
;;
;; After upgrading Emacs, run C-u M-x prepare-user-lisp once.

(defun my-user-lisp-changed-p ()
  "Return non-nil if a file in `user-lisp-directory' needs compiling.
In that case also delete the autoloads file, so that it is rebuilt.
Emacs compares it with the date of each file without following symbolic
links, and setup.sh installs links: it would miss new autoloads."
  (when (and (file-directory-p user-lisp-directory)
             (seq-some (lambda (file)
                         (file-newer-than-file-p file (concat file "c")))
                       (directory-files-recursively
                        user-lisp-directory "\\`[^.].*\\.el\\'")))
    (delete-file (expand-file-name ".user-lisp-autoloads.el"
                                   user-lisp-directory))
    t))

(setq user-lisp-directory (locate-user-emacs-file "user-lisp/")
      user-lisp-auto-scrape (my-user-lisp-changed-p))

;;;; Warnings

;; Third-party packages without a lexical-binding cookie (e.g.
;; sublime-themes) are reinstalled by package.el as-is, so silence that
;; specific warning.  Your own files must still carry the cookie.
(with-eval-after-load 'warnings
  (add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))
  (add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie)))

;; In a terminal, the autoloads of sublime-themes set the background of the
;; `default' face to nil, which Emacs rejects with a warning each time the
;; face is computed; Customize may also have saved it in custom.el.  Drop
;; just that setting.  The background is set in config.el.
(defun my-drop-nil-background (faces)
  "Return FACES, arguments of `custom-set-faces', without a nil background."
  (remove '(default ((t (:background nil)))) faces))

(advice-add 'custom-set-faces :filter-args #'my-drop-nil-background)

;;;; Frame (before the first frame: no flicker, no resizes)

(push '(font . "Adwaita Mono-11") default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq tool-bar-mode nil
      scroll-bar-mode nil
      frame-inhibit-implied-resize t)

;;; early-init.el ends here
