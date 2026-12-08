;;; my-org-noweb.el --- Show property values over <<name>> references -*- lexical-binding: t; -*-

;;; Commentary:
;; In Org buffers:
;; - `<<name>>' references are displayed as the value of the matching
;;   `#+PROPERTY: name value' or `:PROPERTY: name value' line; the raw
;;   reference shows again while the cursor is on it.
;; - Src blocks get a fixed-width frame; long lines are wrapped inside it
;;   with display-only breaks.
;; - TAB after `<<' completes property names, annotated with their values.
;; - `my/org-src-block-copy-osc52' copies a src block with every reference
;;   resolved.

;;; Code:

(require 'org)
(require 'org-element)
(require 'ob-core)
(require 'seq)
(require 'utils)                        ; my/clipboard-copy-smart

;;;; Options and faces

(defcustom my/org-block-width 80
  "Fixed interior width, in columns, for src block frames."
  :type 'integer
  :group 'org)

(defface my/org-noweb-value
  '((t :inherit font-lock-constant-face :underline nil))
  "Face for property values displayed over <<name>> references."
  :group 'org)

(defface my/org-block-frame
  '((t :inherit shadow))
  "Face for the frame drawn around src blocks."
  :group 'org)

;;;; State

(defvar-local my/org-noweb--revealed nil
  "Overlay currently showing its original text (cursor on it).")

(defvar-local my/org-noweb--timer nil
  "Idle timer for the pending refresh, or nil.")

(defconst my/org-noweb--property-re
  "^[ \t]*\\(?:#\\+\\|:\\)property:[ \t]+\\(\\S-+\\)[ \t]+\\(.*?\\)[ \t]*$"
  "Match `#+PROPERTY: NAME VALUE' or `:PROPERTY: NAME VALUE' lines.")

(defconst my/org-noweb--ref-re "<<\\([^<>\n]+\\)>>"
  "Match a `<<name>>' reference.")

;;;; Properties

(defun my/org-noweb--properties ()
  "Return a table NAME -> VALUE for every property line in the buffer.
Names are downcased; the first definition wins."
  (let ((table (make-hash-table :test #'equal))
        (case-fold-search t))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward my/org-noweb--property-re nil t)
          (let ((key (downcase (match-string-no-properties 1))))
            (unless (gethash key table)
              (puthash key (match-string-no-properties 2) table))))))
    table))

(defun my/org-noweb-substitute-properties (str &optional props)
  "Replace `<<name>>' in STR with the value of property NAME.
PROPS is a table from `my/org-noweb--properties'; when nil it is
built from the current buffer.  Unknown references are left as is."
  (let ((props (or props (my/org-noweb--properties))))
    (replace-regexp-in-string
     my/org-noweb--ref-re
     (lambda (m) (or (gethash (downcase (substring m 2 -2)) props) m))
     str t t)))

;;;; Overlay helpers

(defun my/org-noweb--shown (val)
  "Return VAL as it is displayed over a reference."
  (propertize val 'face 'my/org-noweb-value))

(defun my/org-noweb--bar (str)
  "Return STR with the frame face."
  (propertize str 'face 'my/org-block-frame))

(defun my/org-noweb--overlay (beg end &rest props)
  "Create an overlay from BEG to END tagged `my-noweb', with PROPS."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'my-noweb t)
    (while props
      (overlay-put ov (pop props) (pop props)))
    ov))

(defun my/org-noweb--replace (beg end str)
  "Display STR over BEG..END; the original text shows under the cursor."
  (my/org-noweb--overlay beg end 'evaporate t 'my-value str 'display str))

;;;; Src block frames

(defun my/org-noweb--line-width (props)
  "Return the display width of the current line with references resolved.
PROPS is the property table."
  (string-width
   (replace-regexp-in-string
    my/org-noweb--ref-re
    (lambda (m)
      (if-let* ((val (gethash (downcase (substring m 2 -2)) props)))
          (my/org-noweb--shown val)
        m))
    (buffer-substring-no-properties (line-beginning-position)
                                    (line-end-position))
    t t)))

(defun my/org-noweb--right-border (indent width)
  "Return the string that closes a line at the frame's right edge.
INDENT is the virtual indentation width, WIDTH the interior width."
  (concat (propertize " " 'display `(space :align-to ,(+ indent width 3))
                      'cursor t)
          (my/org-noweb--bar "│")))

(defun my/org-noweb--eol-border (indent width)
  "Put the right border at the end of the current line.
The overlay advances with text typed at end of line, so the border
stays after it instead of pushing new text to the right."
  (let* ((eol (line-end-position))
         (ov (make-overlay eol eol nil t t)))
    (overlay-put ov 'my-noweb t)
    (overlay-put ov 'after-string (my/org-noweb--right-border indent width))
    ov))

(defun my/org-noweb--wrap-line (indent width)
  "Wrap the current line at WIDTH columns with display-only breaks.
Each full segment is closed with the right border and a display-only
newline; the left border of the continuation comes from the block's
`line-prefix'/`wrap-prefix'.  The last segment is closed at the real
end of line.  INDENT is the virtual indentation width."
  (let* ((close (my/org-noweb--right-border indent width))
         (break (concat close "\n"))
         (col width))
    (save-excursion
      (beginning-of-line)
      (while (progn (move-to-column col) (not (eolp)))
        (my/org-noweb--overlay (point) (point) 'before-string break)
        (setq col (+ col width)))
      (my/org-noweb--eol-border indent width))))

(defun my/org-noweb--frame (beg end lang props)
  "Draw a frame around a src block.
BEG and END are the starts of the `#+begin_src' and `#+end_src' lines.
LANG is the block language or nil.  PROPS is the property table."
  (let* ((indent (let ((p (get-text-property beg 'line-prefix)))
                   (if (stringp p) (string-width p) 0)))
         (width my/org-block-width)
         (label (if lang (concat "─ " lang " ") ""))
         (body (save-excursion (goto-char beg) (line-beginning-position 2))))
    (when (> (string-width label) (+ width 2))
      (setq label ""))
    ;; Top and bottom borders keep the block's own line-prefix.
    (my/org-noweb--replace
     beg (save-excursion (goto-char beg) (line-end-position))
     (my/org-noweb--bar
      (concat "┌" label
              (make-string (- (+ width 2) (string-width label)) ?─)
              "┐")))
    (my/org-noweb--replace
     end (save-excursion (goto-char end) (line-end-position))
     (my/org-noweb--bar (concat "└" (make-string (+ width 2) ?─) "┘")))
    ;; Left border on every body line; right border if it fits, wrap if not.
    (when (< body end)
      (let ((side (my/org-noweb--bar (concat (make-string indent ?\s) "│ "))))
        (my/org-noweb--overlay body end 'line-prefix side 'wrap-prefix side))
      (save-excursion
        (goto-char body)
        (while (< (point) end)
          (if (<= (my/org-noweb--line-width props) width)
              (my/org-noweb--eol-border indent width)
            (my/org-noweb--wrap-line indent width))
          (forward-line 1))))))

;;;; Refresh and reveal

(defun my/org-noweb--sync ()
  "Show the original text only for the overlay under the cursor."
  (let ((ov (seq-find (lambda (o) (overlay-get o 'my-value))
                      (overlays-in (max (point-min) (1- (point)))
                                   (min (point-max) (1+ (point)))))))
    (unless (eq ov my/org-noweb--revealed)
      (when (and my/org-noweb--revealed
                 (overlay-buffer my/org-noweb--revealed))
        (overlay-put my/org-noweb--revealed 'display
                     (overlay-get my/org-noweb--revealed 'my-value)))
      (when ov (overlay-put ov 'display nil))
      (setq my/org-noweb--revealed ov))))

(defun my/org-noweb-refresh ()
  "Rebuild reference overlays and src block frames."
  (interactive)
  (remove-overlays (point-min) (point-max) 'my-noweb t)
  (setq my/org-noweb--revealed nil)
  (let ((props (my/org-noweb--properties))
        (case-fold-search t))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward my/org-noweb--ref-re nil t)
        (when-let* ((val (gethash (downcase (match-string-no-properties 1)) props)))
          (overlay-put (my/org-noweb--replace (match-beginning 0) (match-end 0)
                                              (my/org-noweb--shown val))
                       'help-echo (match-string-no-properties 0))))
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t]*#\\+begin_src\\(?:[ \t]+\\([^ \t\n]+\\)\\)?.*$" nil t)
        (let ((beg (line-beginning-position))
              (lang (match-string-no-properties 1)))
          (when (re-search-forward "^[ \t]*#\\+end_src[ \t]*$" nil t)
            (my/org-noweb--frame beg (line-beginning-position) lang props))))))
  (my/org-noweb--sync))

(defun my/org-noweb--schedule (&rest _)
  "Refresh once typing pauses, not on every keystroke."
  (when (timerp my/org-noweb--timer) (cancel-timer my/org-noweb--timer))
  (setq my/org-noweb--timer
        (run-with-idle-timer
         0.3 nil
         (lambda (buf)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (setq my/org-noweb--timer nil)
               (my/org-noweb-refresh))))
         (current-buffer))))

;;;; Completion

(defun my/org-noweb--capf ()
  "Complete property names after `<<', showing each value as annotation."
  (when (looking-back "<<\\([^<>\n \t]*\\)" (line-beginning-position))
    (let* ((beg (match-beginning 1))
           (end (save-excursion (skip-chars-forward "^<> \t\n") (point)))
           (props (my/org-noweb--properties))
           (names nil))
      (maphash (lambda (k _) (push k names)) props)
      (list beg end names
            :exclusive 'no
            :annotation-function
            (lambda (c) (concat "  " (gethash c props)))
            :exit-function
            (lambda (_ status)
              (when (memq status '(sole finished exact))
                (unless (looking-at ">>")
                  (insert ">>"))))))))

(defun my/org-noweb--tab-complete ()
  "Open completion on TAB when point is inside `<<...'."
  (when (and (bound-and-true-p my/org-noweb-mode)
             (looking-back "<<[^<>\n \t]*" (line-beginning-position)))
    (completion-at-point)
    t))

;;;; Copy

;;;###autoload
(defun my/org-src-block-copy-osc52 ()
  "Copy the src block at point to the clipboard, fully resolved.
Expands `:var' and noweb references with `org-babel-expand-src-block',
then `<<name>>' references defined as property lines."
  (interactive)
  (unless (eq (org-element-type (org-element-at-point)) 'src-block)
    (user-error "Point is not inside a src block"))
  (let ((text (string-trim-right
               (my/org-noweb-substitute-properties (org-babel-expand-src-block))
               "\n")))
    (my/clipboard-copy-smart text)
    (message "Copied resolved src block (%d chars)" (length text))))

;;;; Minor mode

;;;###autoload
(define-minor-mode my/org-noweb-mode
  "Display property values in place of <<name>> references."
  :lighter nil
  (if my/org-noweb-mode
      (progn
        (add-hook 'after-change-functions #'my/org-noweb--schedule nil t)
        (add-hook 'post-command-hook #'my/org-noweb--sync nil t)
        (add-hook 'completion-at-point-functions #'my/org-noweb--capf nil t)
        (add-hook 'org-cycle-tab-first-hook #'my/org-noweb--tab-complete nil t)
        ;; Deferred so `org-indent-mode' can set its prefixes first.
        (my/org-noweb--schedule))
    (remove-hook 'after-change-functions #'my/org-noweb--schedule t)
    (remove-hook 'post-command-hook #'my/org-noweb--sync t)
    (remove-hook 'completion-at-point-functions #'my/org-noweb--capf t)
    (remove-hook 'org-cycle-tab-first-hook #'my/org-noweb--tab-complete t)
    (when (timerp my/org-noweb--timer)
      (cancel-timer my/org-noweb--timer)
      (setq my/org-noweb--timer nil))
    (remove-overlays (point-min) (point-max) 'my-noweb t)
    (setq my/org-noweb--revealed nil)))

(defun my/org-noweb--after-indent (buf)
  "Redraw frames in BUF once `org-indent-mode' has set its prefixes."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when my/org-noweb-mode
        (my/org-noweb-refresh)))))

;;;###autoload
(defun my/org-noweb-copy-property ()
  "Choose a property with completion and copy its value to the clipboard."
  (interactive)
  (let ((props (my/org-noweb--properties))
        (names nil))
    (maphash (lambda (k _) (push k names)) props)
    (unless names (user-error "No properties in this buffer"))
    (setq names (nreverse names))
    (let* ((width (apply #'max (mapcar #'string-width names)))
           (completion-extra-properties
            (list :annotation-function
                  (lambda (c)
                    (concat (make-string (- (+ width 2) (string-width c)) ?\s)
                            (gethash c props)))))
           (table (lambda (str pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity))
                      (complete-with-action action names str pred))))
           (name (completing-read "Copy property: " table nil t))
           (value (gethash name props)))
      (my/clipboard-copy-smart value)
      (message "Copied %s: %s" name value))))


;;;; Activation
;; The mode is turned on from init.el (org-mode-hook); TAB completion is
;; hooked buffer-locally by the mode itself.

(with-eval-after-load 'org-indent
  (when (boundp 'org-indent-post-buffer-init-functions)
    (add-hook 'org-indent-post-buffer-init-functions
              #'my/org-noweb--after-indent)))

(provide 'my-org-noweb)
;;; my-org-noweb.el ends here
