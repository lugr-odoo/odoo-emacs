;;; odoo-lint.el --- Odoo's lint rules as flymake warnings -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el (optional, needs ruff): two flymake backends for
;; Python files of Odoo modules and of the framework.
;;
;; - `odoo-lint-ruff' runs ruff on the buffer with the `ruff.toml' the
;;   checkout ships (the rules runbot applies), so the rules follow the
;;   checked-out version.  The configuration is passed explicitly, so
;;   repositories without one of their own (enterprise) use it too.
;; - `odoo-lint-rules' applies `odoo-lint-rules', in-house conventions
;;   ruff does not know.  Each rule decides from the checkout itself
;;   whether it applies, not from a version number.
;;
;; Warnings of either can be silenced on their line with `# noqa' or
;; `# noqa: CODE'.  Neither reports anything while `smerge-mode' is on,
;; so a file with conflict markers shows smerge's highlighting rather
;; than syntax errors.  odoo-ls diagnostics, when odoo-ls runs, come through
;; eglot's own backend, next to these.

;;; Code:

(require 'flymake)
(require 'seq)
(require 'subr-x)
(require 'odoo-core)
(require 'odoo-mode)

(defcustom odoo-lint-ruff-executable "ruff"
  "Name or path of the ruff executable."
  :type 'string :group 'odoo)


;;;; Ruff

(defvar-local odoo-lint--ruff-process nil
  "The ruff process checking this buffer, if any.")

(defvar odoo-lint--ruff-version-cache nil
  "(EXECUTABLE . VERSION) of the last ruff asked for its version.")

(defun odoo-lint--ruff-version (exe)
  "Return the version EXE reports, or nil."
  (if (equal (car odoo-lint--ruff-version-cache) exe)
      (cdr odoo-lint--ruff-version-cache)
    (let ((version (with-temp-buffer
                     (and (eq 0 (ignore-errors (call-process exe nil '(t nil) nil "--version")))
                          (progn (goto-char (point-min))
                                 (re-search-forward "[0-9]+\\.[0-9]+\\.[0-9]+" nil t))
                          (match-string 0)))))
      (setq odoo-lint--ruff-version-cache (cons exe version))
      version)))

(defun odoo-lint--ruff-config (root)
  "Return the ruff configuration file of checkout ROOT, or nil."
  (let ((file (expand-file-name "ruff.toml" root)))
    (and (file-readable-p file) file)))

(defun odoo-lint--ruff-minimum (config)
  "Return the minimum ruff version CONFIG asks for in its header, or nil.
Odoo's ruff.toml says \"for ruff version X (or higher)\"."
  (with-temp-buffer
    (insert-file-contents config nil 0 2000)
    (and (re-search-forward "ruff version \\([0-9.]+\\)" nil t)
         (match-string 1))))

(defun odoo-lint-ruff-problem (&optional root)
  "Return why ruff cannot check files of checkout ROOT, or nil if it can.
ROOT defaults to the current checkout."
  (let* ((root (or root (odoo-root)))
         (config (and root (odoo-lint--ruff-config root)))
         (exe (executable-find odoo-lint-ruff-executable))
         (version (and exe (odoo-lint--ruff-version exe)))
         (minimum (and config (odoo-lint--ruff-minimum config))))
    (cond ((not root) "not in an Odoo checkout")
          ((not config) (format "%s has no ruff.toml" (abbreviate-file-name root)))
          ((not exe) (format "`%s' not found; see `odoo-lint-ruff-executable'"
                             odoo-lint-ruff-executable))
          ((not version) (format "cannot tell the version of %s" exe))
          ((and minimum (version< version minimum))
           (format "ruff %s is older than the %s this checkout's ruff.toml needs"
                   version minimum)))))

(defun odoo-lint--position (location)
  "Return the buffer position of ruff's LOCATION, a plist (:row :column).
Rows and columns count from 1; columns count characters."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- (plist-get location :row)))
    (min (+ (point) (1- (plist-get location :column))) (line-end-position))))

(defun odoo-lint--ruff-diagnostics (buffer json)
  "Return flymake diagnostics for BUFFER from ruff's JSON output."
  (with-current-buffer buffer
    (mapcar (lambda (d)
              (let* ((code (plist-get d :code))
                     (beg (odoo-lint--position (plist-get d :location)))
                     (end (odoo-lint--position (plist-get d :end_location))))
                (when (<= end beg)
                  (setq end (min (1+ beg) (point-max))))
                (flymake-make-diagnostic
                 buffer beg end
                 (if (stringp code) :warning :error) ; No code: a syntax error.
                 (if (stringp code)
                     (format "%s %s" code (plist-get d :message))
                   (plist-get d :message)))))
            (json-parse-string json :object-type 'plist :array-type 'list
                               :null-object nil :false-object nil))))

(defun odoo-lint-ruff (report-fn &rest _)
  "Flymake backend: run ruff on the buffer and call REPORT-FN with its warnings.
Uses the ruff.toml of the checkout; disables itself, saying why, when
ruff cannot run (see `odoo-lint-ruff-problem').  Reports nothing while
`smerge-mode' is on: conflict markers are not Python."
  (if (bound-and-true-p smerge-mode)
      (funcall report-fn nil)
    (let ((root (odoo-root)))
      (if-let* ((problem (odoo-lint-ruff-problem root)))
          (funcall report-fn :panic :explanation (concat "odoo-lint-ruff: " problem))
        (when (process-live-p odoo-lint--ruff-process)
          (kill-process odoo-lint--ruff-process))
        (let* ((buffer (current-buffer))
               (output (generate-new-buffer " *odoo-lint-ruff*"))
               (process
                (make-process
                 :name "odoo-lint-ruff" :buffer output :noquery t
                 :connection-type 'pipe
                 :stderr (get-buffer-create " *odoo-lint-ruff stderr*")
                 :command (list (executable-find odoo-lint-ruff-executable)
                                "check" "--no-cache" "--exit-zero"
                                "--output-format" "json"
                                "--config" (odoo-lint--ruff-config root)
                                "--stdin-filename" (or buffer-file-name (buffer-name))
                                "-")
                 :sentinel
                 (lambda (proc _event)
                   (when (memq (process-status proc) '(exit signal))
                     (unwind-protect
                         (when (and (buffer-live-p buffer)
                                    (eq proc (buffer-local-value 'odoo-lint--ruff-process buffer)))
                           (if (eq 0 (process-exit-status proc))
                               (funcall report-fn
                                        (odoo-lint--ruff-diagnostics
                                         buffer (with-current-buffer output (buffer-string))))
                             (funcall report-fn :panic
                                      :explanation (format "odoo-lint-ruff: ruff exited with %s"
                                                           (process-exit-status proc)))))
                       (kill-buffer output)))))))
          (setq odoo-lint--ruff-process process)
          (save-restriction
            (widen)
            (process-send-region process (point-min) (point-max)))
          (process-send-eof process))))))


;;;; Rules of our own

(defcustom odoo-lint-rules
  '((:code "ODOO001"
     :message "Use self.env._(...) rather than _(...) in methods"
     :regexp "\\(?:^\\|[^.]\\)\\(\\_<_\\)("
     :in-method t
     :when odoo-lint-env-gettext-p))
  "In-house rules checked by the `odoo-lint-rules' flymake backend.
Each rule is a plist or a function.

A plist warns at each match of a regexp outside strings and comments:

  :code       shown before the message, and accepted by `# noqa: CODE';
  :message    the warning;
  :regexp     what to search; its group 1, if any, is the part to mark;
  :in-method  if non-nil, only matches in methods taking `self' count;
  :when       if non-nil, a function called with no argument in the
              buffer; the rule only applies when it returns non-nil.

A function is called with no argument in the buffer and returns a list
of (BEG END CODE MESSAGE).

The default is one plist, ODOO001: `self.env._(...)' rather than
`_(...)' in methods, when the checkout has `env._' and the buffer
imports `_' from odoo.  Remove it, or add rules of your own, e.g.

  (add-to-list \='odoo-lint-rules
               \='(:code \"MY001\" :message \"No print in modules\"
                 :regexp \"^[ \\t]+\\\\(print\\\\)(\")
               t)"
  :type '(repeat (choice (plist :tag "Regexp rule") (function :tag "Function rule")))
  :group 'odoo)

(defvar odoo-lint--env-gettext-cache (make-hash-table :test #'equal)
  "Map an environments.py file name to (MODIFICATION-TIME . HAS-ENV-GETTEXT).")

(defun odoo-lint--checkout-has-env-gettext (root)
  "Return non-nil if the source of checkout ROOT has `env._'.
Looked up in its source rather than by version, and cached until the
file changes."
  (seq-some
   (lambda (rel)
     (let* ((file (expand-file-name rel root))
            (mtime (file-attribute-modification-time (file-attributes file)))
            (cached (gethash file odoo-lint--env-gettext-cache)))
       (and mtime
            (if (and cached (equal (car cached) mtime))
                (cdr cached)
              (let ((found (with-temp-buffer
                             (insert-file-contents file)
                             (and (re-search-forward "^    def _(self, " nil t) t))))
                (puthash file (cons mtime found) odoo-lint--env-gettext-cache)
                found)))))
   '("odoo/orm/environments.py" "odoo/api.py")))

(defun odoo-lint--imports-gettext-p ()
  "Return non-nil if the buffer imports `_' from odoo or odoo.tools.translate."
  (save-excursion
    (goto-char (point-min))
    (let (found)
      (while (and (not found)
                  (re-search-forward
                   "^from odoo\\(?:\\.tools\\.translate\\)? import \\(([^)]*)\\|.*\\)" nil t))
        (setq found (string-match-p "\\_<_\\_>" (match-string 1))))
      found)))

(defun odoo-lint--in-self-method-p ()
  "Return non-nil if point is inside a method whose first parameter is `self'.
That is, the nearest less indented `def' line above takes `self'."
  (save-excursion
    (let ((indent (current-indentation)) found done)
      (while (and (not done) (zerop (forward-line -1)) (not (bobp)))
        (when (and (not (looking-at-p "[ \t]*\\(?:#\\|$\\)"))
                   (< (current-indentation) indent))
          (setq indent (current-indentation))
          (cond ((looking-at "[ \t]*\\(?:async[ \t]+\\)?def[ \t]+[A-Za-z0-9_]+[ \t]*(\\([ \t\n]*self\\_>\\)?")
                 (setq found (match-beginning 1) done t))
                ((zerop indent) (setq done t)))))
      found)))

(defun odoo-lint-env-gettext-p ()
  "Return non-nil if `_(...)' should be `self.env._(...)' in this buffer.
That is when the buffer's file is in a module (the framework uses `_'
as it likes), the checkout's source has `env._', and the buffer imports
`_' from odoo.  The `:when' of the default rule in `odoo-lint-rules'."
  (when-let* (((odoo-module-root))
              (root (odoo-root)))
    (and (odoo-lint--checkout-has-env-gettext root)
         (odoo-lint--imports-gettext-p))))

(defun odoo-lint-rule-warnings (rule)
  "Return the warnings of RULE in the buffer, as a list of (BEG END CODE MESSAGE).
RULE is a plist or a function, as described in `odoo-lint-rules'."
  (if (functionp rule)
      (funcall rule)
    (when (or (null (plist-get rule :when)) (funcall (plist-get rule :when)))
      (let (found)
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward (plist-get rule :regexp) nil t)
            (let ((beg (or (match-beginning 1) (match-beginning 0)))
                  (end (or (match-end 1) (match-end 0))))
              (when (and (not (nth 8 (odoo-syntax-ppss beg)))
                         (or (not (plist-get rule :in-method))
                             (save-excursion (goto-char beg) (odoo-lint--in-self-method-p))))
                (push (list beg (max end (min (1+ beg) (point-max)))
                            (plist-get rule :code) (plist-get rule :message))
                      found))
              ;; An empty match would be found again at the same place.
              (when (and (= (match-beginning 0) (match-end 0)) (not (eobp)))
                (forward-char 1)))))
        (nreverse found)))))

(defun odoo-lint--noqa-p (pos code)
  "Return non-nil if the line of POS silences CODE with a noqa comment."
  (save-excursion
    (goto-char pos)
    (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
      (and (string-match "#[ \t]*noqa\\(?::[ \t]*\\([A-Z0-9, \t]+\\)\\)?" line)
           (or (null (match-string 1 line))
               (member code (split-string (match-string 1 line) "[, \t]+" t)))))))

(defun odoo-lint-rules (report-fn &rest _)
  "Flymake backend: call REPORT-FN with the warnings of `odoo-lint-rules'.
A rule that signals is reported and left out; the others still apply.
Reports nothing while `smerge-mode' is on, as `odoo-lint-ruff'."
  (let (diagnostics)
    (save-restriction
      (widen)
      (dolist (rule (unless (bound-and-true-p smerge-mode) odoo-lint-rules))
        (condition-case err
            (pcase-dolist (`(,beg ,end ,code ,message) (odoo-lint-rule-warnings rule))
              (unless (odoo-lint--noqa-p beg code)
                (push (flymake-make-diagnostic (current-buffer) beg end :warning
                                               (format "%s %s" code message))
                      diagnostics)))
          (error (message "odoo-lint: %s failed: %s" rule (error-message-string err))))))
    (funcall report-fn (nreverse diagnostics))))


;; Flymake 1.4.8 and later run a backend in a buffer that is not
;; `trusted-content' only if it is marked safe.  Both are: ruff parses the
;; code without running it, and the rules are regexps or the user's own.
(put 'odoo-lint-ruff 'flymake-always-safe t)
(put 'odoo-lint-rules 'flymake-always-safe t)


;;;; Setup

(defvar-local odoo-lint--flymake-enabled nil
  "Non-nil if `odoo-lint-setup' turned `flymake-mode' on in this buffer.")

(defun odoo-lint--add-backends ()
  "Add the odoo-lint flymake backends to this buffer.
Also run from `eglot-managed-mode-hook': eglot replaces the buffer's
backends with its own when it starts managing it."
  (add-hook 'flymake-diagnostic-functions #'odoo-lint-ruff nil t)
  (add-hook 'flymake-diagnostic-functions #'odoo-lint-rules nil t))

(defun odoo-lint-setup (enable)
  "Turn the odoo-lint flymake backends on in this buffer if ENABLE, else off.
Turns `flymake-mode' on as well, and off only if it did turn it on."
  (if enable
      (when (derived-mode-p 'python-base-mode)
        (odoo-lint--add-backends)
        (add-hook 'eglot-managed-mode-hook #'odoo-lint--add-backends nil t)
        (unless flymake-mode
          (flymake-mode 1)
          (setq odoo-lint--flymake-enabled t)))
    (remove-hook 'flymake-diagnostic-functions #'odoo-lint-ruff t)
    (remove-hook 'flymake-diagnostic-functions #'odoo-lint-rules t)
    (remove-hook 'eglot-managed-mode-hook #'odoo-lint--add-backends t)
    (when odoo-lint--flymake-enabled
      (flymake-mode -1)
      (setq odoo-lint--flymake-enabled nil))))

(dolist (kind '(python test migration manifest framework))
  (odoo-mode-register kind #'odoo-lint-setup))

(provide 'odoo-lint)

;;; odoo-lint.el ends here
