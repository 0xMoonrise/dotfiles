;;; early-init.el --- Early init  -*- lexical-binding: t; -*-

;;; Commentary:
;; Runs before the package system, the first frame and user-lisp/.
;; Only things that must happen that early live here: GC, native-comp
;; flags, package.el startup options and frame parameters.
;;
;; To see which microarchitecture gcc resolves:
;;   gcc -march=native -Q --help=target | grep -- '-march='
;; E15 -> tigerlake | Raspberry Pi -> cortex-a76

;;; Code:

;;;; GC during startup

;; No GC while starting; init.el sets the interactive values.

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

(defvar my-cpu-microarchitecture
  (pcase my-effective-architecture
    ('arm    "cortex-a76+crc+crypto")
    ('x86_64 "tigerlake")
    (_       "native"))
  "CPU microarchitecture for compiler optimizations.")

(setq native-comp-compiler-options
      (list "-O2"
            (pcase my-effective-architecture
              ('arm    (format "-mcpu=%s" my-cpu-microarchitecture))
              ('x86_64 (format "-march=%s" my-cpu-microarchitecture))
              (_       (format "-mtune=%s" my-cpu-microarchitecture)))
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

;;;; Warnings

;; Third-party packages without a lexical-binding cookie (e.g.
;; sublime-themes) are reinstalled by package.el as-is, so silence that
;; specific warning.  Your own files must still carry the cookie.
(with-eval-after-load 'warnings
  (add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))
  (add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie)))

;;;; Frame (before the first frame: no flicker, no resizes)

(push '(font . "Adwaita Mono-11") default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq tool-bar-mode nil
      scroll-bar-mode nil
      frame-inhibit-implied-resize t)

;;; early-init.el ends here
