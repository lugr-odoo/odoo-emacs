;;; odoo-mode.el --- Minor mode for files in Odoo modules -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 1 of odoo.el: `odoo-mode', a buffer-local minor mode layered on
;; top of whatever major mode visits a file of an Odoo module, a Python
;; file of the framework or of an upgrade path, or a Dired buffer of an
;; Odoo checkout (see `odoo-mode-maybe').
;;
;; Features do not hook into the mode directly.  They register a setup
;; function per kind of file with `odoo-mode-register'.  Each registered
;; function runs in isolation: if it signals an error, the error is
;; reported and the remaining functions still run, so one broken feature
;; never prevents `odoo-mode' from enabling.
;;
;; `odoo-edit-string-dwim' edits code embedded in a string (SQL in
;; Python, XML in Hoot tests) in a buffer of its language, through the
;; edit-indirect package.  Layers say which strings it is offered, per
;; kind of file, through `odoo-edit-string-functions'.

;;; Code:

(require 'odoo-core)

(defcustom odoo-mode-hook nil
  "Hook run after `odoo-mode' is enabled or disabled."
  :type 'hook :group 'odoo)

(defvar odoo-mode-setup-functions nil
  "Alist of (KIND . FUNCTIONS) run when `odoo-mode' toggles.
KIND is one of `odoo-file-kinds', or t for every kind.  Each function
is called with one argument: non-nil when enabling, nil when disabling.
Use `odoo-mode-register' rather than modifying this directly.

Functions must be idempotent.  When a file is visited, `odoo-global-mode'
enables the mode once in `fundamental-mode' and again after the real
major mode is set, so a function typically sees enable twice, with no
disable in between: the major mode resets buffer-local variables,
`odoo-mode' included, without calling the mode function.")

(defvar-local odoo-buffer-kind nil
  "Kind of Odoo file in this buffer, as computed when `odoo-mode' enabled.")

(defvar-local odoo-mode-setup-failures nil
  "List of (FUNCTION . ERROR) for setup functions that failed here.")

(defun odoo-mode-register (kind function)
  "Call FUNCTION when `odoo-mode' is turned on or off in buffers of KIND.
KIND is one of `odoo-file-kinds' or t for all kinds.  FUNCTION is
called with one argument, non-nil when enabling.  Registering the
same FUNCTION for the same KIND twice has no further effect."
  (let ((cell (assq kind odoo-mode-setup-functions)))
    (if cell
        (unless (memq function (cdr cell))
          (setcdr cell (append (cdr cell) (list function))))
      (push (list kind function) odoo-mode-setup-functions))))

(defun odoo-mode--setup-functions (kind)
  "Return the setup functions registered for KIND, generic ones first."
  (append (cdr (assq t odoo-mode-setup-functions))
          (and kind (cdr (assq kind odoo-mode-setup-functions)))))

(defun odoo-mode--run-setup (enable)
  "Call each setup function for this buffer's kind with ENABLE.
Errors are caught, recorded in `odoo-mode-setup-failures' and reported
as messages; they never stop the remaining functions."
  (setq odoo-mode-setup-failures nil)
  (dolist (fn (odoo-mode--setup-functions odoo-buffer-kind))
    (condition-case err
        (funcall fn enable)
      (error
       (push (cons fn err) odoo-mode-setup-failures)
       (message "odoo-mode: %s failed: %s" fn (error-message-string err)))))
  (setq odoo-mode-setup-failures (nreverse odoo-mode-setup-failures)))

(defvar-keymap odoo-mode-map
  :doc "Keymap for `odoo-mode'.
Empty by default: free prefix keys are scarce, so none is taken.  Bind
`odoo-command-map' or `odoo-dispatch' to a key of your choosing, e.g.

  (keymap-set odoo-mode-map \"C-c o\" odoo-command-map)")

(defvar-keymap odoo-command-map
  :doc "Odoo commands under single keys, meant to be bound to a prefix.
Each layer adds its own commands when it is loaded, so the keys of a
layer that is not loaded are simply absent.  Not bound anywhere by
default; see `odoo-mode-map'.")

(defun odoo-mode--buffer-kind ()
  "Return the kind of the current buffer's file, or nil.
Like `odoo-file-kind', but a `js' file that registers a tour counts as a
`tour': some tours live outside the tours directories."
  (let ((kind (odoo-file-kind)))
    (if (and (eq kind 'js)
             (save-excursion
               (save-restriction
                 (widen)
                 (goto-char (point-min))
                 (re-search-forward odoo-tour-registration-regexp nil t))))
        'tour
      kind)))

;;;###autoload
(define-minor-mode odoo-mode
  "Minor mode for the files of Odoo; see `odoo-mode-maybe' for which."
  :lighter " Odoo"
  :keymap odoo-mode-map
  :group 'odoo
  (when odoo-mode
    (setq odoo-buffer-kind (odoo-mode--buffer-kind)))
  (odoo-mode--run-setup odoo-mode)
  (unless odoo-mode
    (kill-local-variable 'odoo-buffer-kind)))

(defun odoo-mode-maybe ()
  "Enable `odoo-mode' if the current buffer visits a file in an Odoo module.
Also in the framework's Python files and in upgrade scripts (kinds
`framework' and `upgrade', see `odoo-file-kind'), and in a Dired
buffer of any directory of an Odoo checkout (see `odoo-root'), so the
commands creating modules and models are at hand.
Never signals: a detection error is reported as a message."
  (condition-case err
      (cond (buffer-file-name
             (when (or (odoo-module-root) (odoo-file-kind)) (odoo-mode 1)))
            ((derived-mode-p 'dired-mode)
             (when (odoo-root) (odoo-mode 1))))
    (error (message "odoo-mode: detection failed: %s"
                    (error-message-string err)))))

;;;###autoload
(define-globalized-minor-mode odoo-global-mode odoo-mode odoo-mode-maybe
  :group 'odoo)


;;;; Editing code embedded in strings

(defvar odoo-edit-string-functions nil
  "Functions finding the string of embedded code at point, for editing.
Layers add theirs buffer-locally, in the kinds of file they handle,
such as SQL in Python or XML in Hoot tests.  Each is called with no
argument and returns nil or a plist (:beg BEG :end END :mode MODE):
the bounds of the string's contents and a function that sets up the
major mode of the edit buffer.  The first non-nil value is used.")

(declare-function edit-indirect-region "edit-indirect" (beg end &optional display-buffer))
(defvar edit-indirect-guess-mode-function)
(defvar edit-indirect-before-commit-hook)
(defvar edit-indirect-after-commit-functions)

(defvar-local odoo-mode--edit-indent nil
  "Indentation removed from the lines of this string edit buffer, or nil.
A cons (COLUMNS . FIRST-LINE-TOO).")

(defvar-local odoo-mode--edit-source nil
  "The buffer this string edit buffer's string belongs to.")

(defun odoo-mode--edit-region (beg end)
  "Return (BEG END FIRST-LINE-TOO) to edit for the string from BEG to END.
The contents of the string, without the newline right after its opening
quotes or the blank line before its closing ones, which belong to the
layout of the code around it.  FIRST-LINE-TOO is non-nil when the region
starts a line, so its first line is indented like the others."
  (let ((start beg))
    (save-excursion
      (goto-char beg)
      (when (and (eq (char-after) ?\n) (< (1+ beg) end))
        (setq beg (1+ beg)))
      (goto-char end)
      (skip-chars-backward " \t" beg)
      (when (and (eq (char-before) ?\n) (> (point) beg))
        (setq end (point)))
      (list beg end (/= beg start)))))

(defun odoo-mode--common-indentation (beg end first-line-too)
  "Return the smallest indentation of the non-blank lines from BEG to END.
The first line counts only if FIRST-LINE-TOO."
  (save-excursion
    (goto-char beg)
    (unless first-line-too (forward-line 1))
    (let (min)
      (while (< (point) end)
        (unless (looking-at-p "[ \t]*$")
          (setq min (min (or min most-positive-fixnum) (current-indentation))))
        (forward-line 1))
      (or min 0))))

(defun odoo-mode--indent-lines (columns first-line-too)
  "Indent the lines of the buffer by COLUMNS, the first one only if FIRST-LINE-TOO."
  (save-excursion
    (let ((indent-tabs-mode nil))
      (goto-char (point-min))
      (unless first-line-too (forward-line 1))
      (when (< (point) (point-max))
        (indent-rigidly (point) (point-max) columns)))))

(defun odoo-mode--edit-reindent ()
  "Put back the indentation `odoo-edit-string-dwim' removed, for one commit.
For `edit-indirect-before-commit-hook', in the edit buffer.  The text
is indented while it is copied back, then dedented again right after
the commit, so that committing again (each save does) doesn't indent
it twice."
  (when-let* ((indent odoo-mode--edit-indent)
              (edit (current-buffer)))
    (odoo-mode--indent-lines (car indent) (cdr indent))
    (letrec ((dedent (lambda (_beg _end)
                       (remove-hook 'edit-indirect-after-commit-functions dedent t)
                       (when (buffer-live-p edit)
                         (with-current-buffer edit
                           (odoo-mode--indent-lines (- (car indent)) (cdr indent)))))))
      ;; The commit functions run in the source buffer.
      (with-current-buffer odoo-mode--edit-source
        (add-hook 'edit-indirect-after-commit-functions dedent nil t)))))

;;;###autoload
(defun odoo-edit-string-dwim ()
  "Edit the string of embedded code at point in a buffer of its language.
Such as SQL in Python, in a `sql-mode' buffer, or XML in Hoot tests, in
an `nxml-mode' buffer: see `odoo-edit-string-functions'.  The string is
edited without its common indentation, which is put back when the edit
is committed with `edit-indirect-commit'.  Needs the edit-indirect
package."
  (interactive)
  (unless (require 'edit-indirect nil t)
    (user-error "Editing strings needs the edit-indirect package"))
  (let ((string (or (run-hook-with-args-until-success 'odoo-edit-string-functions)
                    (user-error "Not in a string of SQL or XML that can be edited here"))))
    (pcase-let* ((source (current-buffer))
                 (`(,beg ,end ,first-line-too)
                  (odoo-mode--edit-region (plist-get string :beg) (plist-get string :end)))
                 (columns (odoo-mode--common-indentation beg end first-line-too))
                 (mode (plist-get string :mode))
                 (edit-indirect-guess-mode-function (lambda (&rest _) (funcall mode))))
      (with-current-buffer (edit-indirect-region beg end t)
        (setq odoo-mode--edit-indent (cons columns first-line-too)
              odoo-mode--edit-source source)
        (odoo-mode--indent-lines (- columns) first-line-too)
        (set-buffer-modified-p nil)
        (add-hook 'edit-indirect-before-commit-hook #'odoo-mode--edit-reindent nil t)
        (current-buffer)))))

(keymap-set odoo-command-map "'" #'odoo-edit-string-dwim)


;;;; Optional niceties from third-party packages

(defcustom odoo-csv-align nil
  "Non-nil means align access-rights CSV files with `csv-align-mode'.
Only has an effect in `csv-mode' buffers, so the csv-mode package must
be installed and visiting the file; the major mode is left alone."
  :type 'boolean :group 'odoo)

(declare-function csv-align-mode "csv-mode" (&optional arg))

(defvar-local odoo-mode--csv-aligned nil
  "Non-nil if `odoo-mode' turned `csv-align-mode' on in this buffer.")

(defun odoo-mode-setup-csv-align (enable)
  "Toggle `csv-align-mode' per ENABLE when `odoo-csv-align' is non-nil.
Only turns it off if `odoo-mode' turned it on."
  (cond ((and enable odoo-csv-align (derived-mode-p 'csv-mode)
              (fboundp 'csv-align-mode)
              (not (bound-and-true-p csv-align-mode)))
         (csv-align-mode 1)
         (setq odoo-mode--csv-aligned t))
        ((and (not enable) odoo-mode--csv-aligned)
         (when (bound-and-true-p csv-align-mode)
           (csv-align-mode -1))
         (setq odoo-mode--csv-aligned nil))))

(odoo-mode-register 'access-csv #'odoo-mode-setup-csv-align)

(provide 'odoo-mode)

;;; odoo-mode.el ends here
