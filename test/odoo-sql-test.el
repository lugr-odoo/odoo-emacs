;;; odoo-sql-test.el --- Tests for odoo-sql.el -*- lexical-binding: t -*-

;;; Commentary:

;; Finding SQL strings, highlighting them, and editing them.  The editing
;; tests need edit-indirect on the load path (`make test
;; EXTRA_LOAD_PATH=...'); without it they are skipped.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'python)
(require 'odoo-sql)

(defmacro odoo-sql-test--in (text &rest body)
  "Run BODY in a `python-mode' buffer holding TEXT, point at its start."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (python-mode)
     (goto-char (point-min))
     ,@body))

(defun odoo-sql-test--string-at (needle)
  "Return the contents of the SQL string around the first NEEDLE, or nil."
  (goto-char (point-min))
  (search-forward needle)
  (when-let* ((string (odoo-sql-string-at (match-beginning 0))))
    (buffer-substring-no-properties (plist-get string :beg) (plist-get string :end))))


;;;; Finding

(ert-deftest odoo-sql-test-strings ()
  (odoo-sql-test--in "\
self.env.cr.execute(\"\"\"
    SELECT id FROM t
\"\"\")
cr.execute('UPDATE t SET a = %s', (a,))
q = SQL(
    # a comment
    r\"\"\"DELETE FROM t\"\"\")
cr.execute(f\"SELECT {col} FROM t\")
print(\"SELECT not sql\")
cr.execute(query, \"SECOND argument\")
cr.executemany(\"SELECT other call\")
"
    (should (equal (odoo-sql-test--string-at "SELECT id") "\n    SELECT id FROM t\n"))
    (should (equal (odoo-sql-test--string-at "UPDATE") "UPDATE t SET a = %s"))
    (should (equal (odoo-sql-test--string-at "DELETE") "DELETE FROM t"))
    (should (equal (odoo-sql-test--string-at "SELECT {col}") "SELECT {col} FROM t"))
    (goto-char (point-min))
    (search-forward "SELECT {col}")
    (should (plist-get (odoo-sql-string-at (match-beginning 0)) :f-string))
    (should-not (odoo-sql-test--string-at "not sql"))
    (should-not (odoo-sql-test--string-at "SECOND"))
    (should-not (odoo-sql-test--string-at "other call"))))


;;;; Highlighting

(defun odoo-sql-test--face (needle)
  "Return the face at the start of the first NEEDLE."
  (goto-char (point-min))
  (search-forward needle)
  (get-text-property (match-beginning 0) 'face))

(ert-deftest odoo-sql-test-fontify ()
  (odoo-sql-test--in "\
cr.execute(\"\"\"
    INSERT INTO t (a) VALUES (%s) ON CONFLICT DO NOTHING RETURNING id  -- note
\"\"\", [a])
cr.execute(f\"SELECT {col}, '%%' FROM t WHERE id = ANY(%(ids)s)\")
x = \"SELECT plain string\"
"
    (odoo-sql-setup-fontify t)
    (font-lock-ensure)
    ;; Postgres dialect, from sql-mode.
    (should (eq (odoo-sql-test--face "ON CONFLICT") 'font-lock-keyword-face))
    (should (eq (odoo-sql-test--face "RETURNING") 'font-lock-keyword-face))
    (should (eq (odoo-sql-test--face "-- note") 'font-lock-comment-delimiter-face))
    ;; Plain SQL text no longer has the string face.
    (should-not (eq (odoo-sql-test--face "VALUES") 'font-lock-string-face))
    ;; Placeholders, f-string interpolation, escaped percent.
    (should (eq (odoo-sql-test--face "%s)") 'odoo-sql-placeholder))
    (should (eq (odoo-sql-test--face "%(ids)s") 'odoo-sql-placeholder))
    (should (eq (odoo-sql-test--face "{col}") 'odoo-sql-placeholder))
    (should (eq (odoo-sql-test--face "%%") 'font-lock-escape-face))
    ;; Other strings keep the string face.
    (should (eq (odoo-sql-test--face "SELECT plain") 'font-lock-string-face))
    ;; Turned off: back to strings.
    (odoo-sql-setup-fontify nil)
    (font-lock-ensure)
    (should (eq (odoo-sql-test--face "RETURNING") 'font-lock-string-face))
    ;; The global `sql-product' is left alone.
    (should (eq (default-value 'sql-product) 'ansi))))

(ert-deftest odoo-sql-test-fontify-from-inside-a-string ()
  ;; Font-lock may start fontifying in the middle of a long string.
  (odoo-sql-test--in "cr.execute(\"\"\"\n    SELECT 1\n    FROM t\n\"\"\")\n"
    (odoo-sql-setup-fontify t)
    (search-forward "FROM")
    (goto-char (line-beginning-position))
    (odoo-sql--fontify-matcher (point-max))
    (should (eq (odoo-sql-test--face "SELECT") 'font-lock-keyword-face))))

(ert-deftest odoo-sql-test-fontify-off-option ()
  (odoo-sql-test--in "cr.execute(\"SELECT 1\")\n"
    (let ((odoo-sql-fontify nil))
      (odoo-sql-setup-fontify t)
      (font-lock-ensure)
      (should (eq (odoo-sql-test--face "SELECT") 'font-lock-string-face)))))


;;;; Editing

(ert-deftest odoo-sql-test-edit-refuses ()
  (skip-unless (require 'edit-indirect nil t))
  (odoo-sql-test--in "print(\"SELECT 1\")\n"
    (search-forward "SELECT")
    (should-error (odoo-sql-edit-dwim) :type 'user-error)))

(ert-deftest odoo-sql-test-edit-round-trip ()
  (skip-unless (require 'edit-indirect nil t))
  (odoo-sql-test--in "\
def f(self):
    self.env.cr.execute(\"\"\"
        SELECT id
          FROM t
         WHERE a = %s
    \"\"\", [a])
"
    (search-forward "FROM")
    (let ((edit (save-window-excursion (odoo-sql-edit-dwim))))
      (with-current-buffer edit
        ;; Dedented, without the Python layout lines, in Postgres sql-mode.
        (should (equal (buffer-string) "SELECT id\n  FROM t\n WHERE a = %s\n"))
        (should (derived-mode-p 'sql-mode))
        (should (eq sql-product 'postgres))
        (goto-char (point-max))
        (insert "   AND b\n")
        ;; Committing without leaving (a save does) keeps the edit buffer
        ;; dedented, so committing again doesn't indent twice.
        (edit-indirect--commit)
        (should (equal (buffer-string) "SELECT id\n  FROM t\n WHERE a = %s\n   AND b\n"))
        (should-not (buffer-modified-p))
        (edit-indirect--commit)
        (edit-indirect-commit)))
    ;; Indentation put back, the closing quotes' line untouched.
    (should (equal (buffer-string) "\
def f(self):
    self.env.cr.execute(\"\"\"
        SELECT id
          FROM t
         WHERE a = %s
           AND b
    \"\"\", [a])
"))))

(ert-deftest odoo-sql-test-edit-buffer-runs-mode-hooks ()
  ;; The edit buffer runs the mode hooks: the user's `sql-mode-hook', and
  ;; `after-change-major-mode-hook', through which `global-font-lock-mode'
  ;; turns font-lock on.  The hidden highlighting buffer runs neither.
  (skip-unless (require 'edit-indirect nil t))
  (when (buffer-live-p odoo-sql--fontify-buffer)
    (kill-buffer odoo-sql--fontify-buffer))
  (odoo-sql-test--in "cr.execute('SELECT 1')\n"
    (let* ((ran nil)
           (record (lambda () (push (cons (buffer-name) major-mode) ran)))
           (sql-mode-hook (list record))
           (after-change-major-mode-hook (list record)))
      (odoo-sql--fontify-buffer)
      (should-not ran)
      (search-forward "SELECT")
      (let ((edit (save-window-excursion (odoo-sql-edit-dwim))))
        (should (equal (seq-uniq (mapcar #'car ran)) (list (buffer-name edit))))
        (should (= (length ran) 2))
        (with-current-buffer edit (edit-indirect-abort))))))

(ert-deftest odoo-sql-test-edit-single-line ()
  (skip-unless (require 'edit-indirect nil t))
  (odoo-sql-test--in "cr.execute('SELECT 1', p)\n"
    (search-forward "SELECT")
    (let ((edit (save-window-excursion (odoo-sql-edit-dwim))))
      (with-current-buffer edit
        (should (equal (buffer-string) "SELECT 1"))
        (erase-buffer)
        (insert "SELECT 2")
        (edit-indirect-commit)))
    (should (equal (buffer-string) "cr.execute('SELECT 2', p)\n"))))

(ert-deftest odoo-sql-test-registered-kinds ()
  (dolist (kind '(python test migration framework))
    (should (memq #'odoo-sql-setup-fontify (odoo-mode--setup-functions kind)))))

(provide 'odoo-sql-test)

;;; odoo-sql-test.el ends here
