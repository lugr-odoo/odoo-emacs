;;; odoo-lint-test.el --- Tests for odoo-lint.el -*- lexical-binding: t -*-

;;; Commentary:

;; The 20.1 fixture checkout ships a ruff.toml (F401 only) and an
;; environments.py defining `env._'; the 19.0 one has neither.  The ruff
;; backend test needs ruff and is skipped without it.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'python)
(require 'odoo-lint)

(defconst odoo-lint-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory of the fake checkouts.")

(defmacro odoo-lint-test--in (version text &rest body)
  "Run BODY in a `python-mode' buffer holding TEXT, as a model of checkout VERSION."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (python-mode)
     (setq buffer-file-name
           (expand-file-name (concat "odoo-" ,version "/addons/fixture_mod/models/linted.py")
                             odoo-lint-test--fixtures))
     (unwind-protect (progn ,@body)
       (set-buffer-modified-p nil)
       (setq buffer-file-name nil))))

(defun odoo-lint-test--env-gettext ()
  "Return the warnings of the default rule, ODOO001."
  (odoo-lint-rule-warnings (car (default-value 'odoo-lint-rules))))

(defun odoo-lint-test--warned-lines ()
  "Return the line numbers the default rule, ODOO001, warns about."
  (mapcar (lambda (w) (line-number-at-pos (car w))) (odoo-lint-test--env-gettext)))


;;;; The env._ rule

(defconst odoo-lint-test--model "from odoo import _, api, models


class Thing(models.Model):
    _name = 'thing'

    def action(self):
        raise UserError(_(\"Nope\"))
        msg = self.env._(\"Fine\")
        other._(\"Not the gettext\")
        text = \"_( in a string\"  # _( in a comment
        return _(\"Silenced\")  # noqa: ODOO001

    @api.model
    def _default(self):
        def inner(x):
            return _(\"In a nested function\")
        return _(\"Again\")


def helper():
    return _(\"Module level\")
"
  "A model exercising the env._ rule.")

(ert-deftest odoo-lint-test-env-gettext-rule ()
  (odoo-lint-test--in "20.1" odoo-lint-test--model
    ;; Lines 8 and 12 (the noqa is applied by the backend, not the rule)
    ;; and 18; not self.env._, other._, strings, comments, the nested
    ;; function without self, or module level.
    (should (equal (odoo-lint-test--warned-lines) '(8 12 18)))
    (should (equal (nth 2 (car (odoo-lint-test--env-gettext))) "ODOO001"))))

(ert-deftest odoo-lint-test-env-gettext-rule-needs-env-gettext-and-import ()
  ;; The 19.0 fixture's source has no env._: the rule does not apply.
  (odoo-lint-test--in "19.0" odoo-lint-test--model
    (should-not (odoo-lint-test--env-gettext)))
  ;; No `_' imported from odoo: `_' is something else.
  (odoo-lint-test--in "20.1" "class A:\n    def f(self):\n        return _(1)\n"
    (should-not (odoo-lint-test--env-gettext)))
  ;; A parenthesised import over several lines counts.
  (odoo-lint-test--in "20.1" "from odoo import (\n    api,\n    _,\n)\n\nclass A:\n    def f(self):\n        return _('x')\n"
    (should (equal (odoo-lint-test--warned-lines) '(8))))
  ;; Not in the framework, which uses `_' as it likes.
  (odoo-lint-test--in "20.1" odoo-lint-test--model
    (setq buffer-file-name (expand-file-name "odoo-20.1/odoo/orm/linted.py"
                                             odoo-lint-test--fixtures))
    (should-not (odoo-lint-test--env-gettext))))

(ert-deftest odoo-lint-test-rules-backend ()
  (odoo-lint-test--in "20.1" odoo-lint-test--model
    (let ((reported :none)
          (odoo-lint-rules (list (car (default-value 'odoo-lint-rules))
                                 (lambda () (error "Broken rule"))))
          (inhibit-message t))
      (odoo-lint-rules (lambda (diags &rest _) (setq reported diags)))
      ;; The noqa line is left out; the broken rule is skipped.
      (should (equal (mapcar (lambda (d) (line-number-at-pos (flymake-diagnostic-beg d)))
                             reported)
                     '(8 18)))
      (should (string-prefix-p "ODOO001 " (flymake-diagnostic-text (car reported)))))))


;; User rules: a plist of their own, a function, a `:when' that says no.
(ert-deftest odoo-lint-test-user-rules ()
  (odoo-lint-test--in "20.1" "def f():\n    print('x')  # print( here is a comment\n    s = 'print('\n"
    (let ((reported nil)
          (odoo-lint-rules
           (list '(:code "MY001" :message "No print" :regexp "^[ \t]+\\(print\\)(")
                 '(:code "MY002" :message "Never" :regexp "f" :when ignore)
                 (lambda () (list (list 1 2 "MY003" "From a function"))))))
      (odoo-lint-rules (lambda (diags &rest _) (setq reported diags)))
      (should (equal (mapcar (lambda (d) (list (line-number-at-pos (flymake-diagnostic-beg d))
                                               (buffer-substring (flymake-diagnostic-beg d)
                                                                 (flymake-diagnostic-end d))
                                               (flymake-diagnostic-text d)))
                             reported)
                     '((2 "print" "MY001 No print")
                       (1 "d" "MY003 From a function")))))))


;;;; Ruff

(ert-deftest odoo-lint-test-ruff-problems ()
  (let ((root (expand-file-name "odoo-20.1/" odoo-lint-test--fixtures))
        (odoo-lint--ruff-version-cache nil))
    (should (equal (odoo-lint-ruff-problem (expand-file-name "odoo-19.0/" odoo-lint-test--fixtures))
                   (format "%s has no ruff.toml"
                           (abbreviate-file-name (expand-file-name "odoo-19.0/" odoo-lint-test--fixtures)))))
    (let ((odoo-lint-ruff-executable "no-such-ruff"))
      (should (string-match-p "not found" (odoo-lint-ruff-problem root))))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/ruff"))
              ((symbol-function 'odoo-lint--ruff-version) (lambda (_) "0.0.0")))
      (should (string-match-p "older than the 0.0.1" (odoo-lint-ruff-problem root))))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/ruff"))
              ((symbol-function 'odoo-lint--ruff-version) (lambda (_) "0.16.7")))
      (should-not (odoo-lint-ruff-problem root)))))

(ert-deftest odoo-lint-test-ruff-diagnostics ()
  (with-temp-buffer
    (insert "x = \"é\"; import os\ndef f(:\n")
    (let ((diags (odoo-lint--ruff-diagnostics
                  (current-buffer)
                  "[{\"code\": \"F401\", \"message\": \"`os` imported but unused\",
                     \"location\": {\"row\": 1, \"column\": 17}, \"end_location\": {\"row\": 1, \"column\": 19}},
                    {\"code\": null, \"message\": \"Expected a parameter\",
                     \"location\": {\"row\": 2, \"column\": 7}, \"end_location\": {\"row\": 2, \"column\": 7}}]")))
      ;; Columns count characters: é is one.
      (should (equal (buffer-substring (flymake-diagnostic-beg (car diags))
                                       (flymake-diagnostic-end (car diags)))
                     "os"))
      (should (eq (flymake-diagnostic-type (car diags)) :warning))
      (should (equal (flymake-diagnostic-text (car diags)) "F401 `os` imported but unused"))
      ;; No code: a syntax error; an empty range still covers a character.
      (should (eq (flymake-diagnostic-type (cadr diags)) :error))
      (should (= (- (flymake-diagnostic-end (cadr diags)) (flymake-diagnostic-beg (cadr diags))) 1)))))

(ert-deftest odoo-lint-test-ruff-backend ()
  (skip-unless (executable-find "ruff"))
  (odoo-lint-test--in "20.1" "import os\nimport sys  # noqa: F401\n"
    (let ((reported :none))
      (odoo-lint-ruff (lambda (diags &rest _) (setq reported diags)))
      (let ((deadline (+ (float-time) 10)))
        (while (and (eq reported :none) (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      ;; The fixture's ruff.toml selects F401 only; ruff honours noqa.
      (should (equal (mapcar #'flymake-diagnostic-text reported)
                     '("F401 `os` imported but unused")))))
  ;; No ruff.toml in the checkout: the backend disables itself, saying why.
  (odoo-lint-test--in "19.0" "import os\n"
    (let (panic)
      (odoo-lint-ruff (lambda (&rest args) (setq panic args)))
      (should (eq (car panic) :panic))
      (should (string-match-p "no ruff.toml" (plist-get (cdr panic) :explanation))))))

(ert-deftest odoo-lint-test-silent-while-merging ()
  ;; Conflict markers are left to smerge: both backends report nothing,
  ;; at once, although the rule matches and ruff could not parse this.
  (odoo-lint-test--in "20.1" "import os\n<<<<<<< HEAD\nx = 1\n=======\nx = 2\n>>>>>>> other\n"
    (smerge-mode 1)
    (let ((odoo-lint-rules '((:code "MY001" :message "No x" :regexp "^x")))
          (reported :none))
      (odoo-lint-rules (lambda (diags &rest _) (setq reported diags)))
      (should (null reported))
      (setq reported :none)
      (odoo-lint-ruff (lambda (diags &rest _) (setq reported diags)))
      (should (null reported)))))


;;;; Setup

(ert-deftest odoo-lint-test-backends-safe-for-untrusted-content ()
  ;; Flymake 1.4.8+ only runs these in untrusted buffers when marked so.
  (should (get 'odoo-lint-ruff 'flymake-always-safe))
  (should (get 'odoo-lint-rules 'flymake-always-safe)))

(ert-deftest odoo-lint-test-setup ()
  (odoo-lint-test--in "20.1" "x = 1\n"
    (let ((flymake-start-on-flymake-mode nil))
      (odoo-lint-setup t)
      (should flymake-mode)
      (should (memq #'odoo-lint-ruff flymake-diagnostic-functions))
      (should (memq #'odoo-lint-rules flymake-diagnostic-functions))
      ;; eglot replaces the buffer's backends with its own, then runs its hook.
      (setq-local flymake-diagnostic-functions '(eglot-flymake-backend))
      (run-hooks 'eglot-managed-mode-hook)
      (should (memq #'odoo-lint-ruff flymake-diagnostic-functions))
      (should (memq 'eglot-flymake-backend flymake-diagnostic-functions))
      (odoo-lint-setup nil)
      (should-not flymake-mode)
      (should-not (memq #'odoo-lint-ruff flymake-diagnostic-functions)))))

(ert-deftest odoo-lint-test-registered-kinds ()
  (dolist (kind '(python test migration manifest framework))
    (should (memq #'odoo-lint-setup (odoo-mode--setup-functions kind)))))

(provide 'odoo-lint-test)

;;; odoo-lint-test.el ends here
