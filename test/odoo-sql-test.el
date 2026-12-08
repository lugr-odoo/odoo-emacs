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

(ert-deftest odoo-sql-test-upgrade-util-strings ()
  ;; The second argument, after the cursor, of upgrade-util's helpers.
  (odoo-sql-test--in "\
util.explode_execute(
    cr,  # the cursor
    \"\"\"UPDATE t SET a = 1 WHERE {parallel_filter}\"\"\",
    table=\"t\",
)
q = util.format_query(self.env.cr, \"SELECT {} FROM {table}\", \"id\", table=\"t\")
util.parallel_execute(cr, util.explode_query_range(cr, \"DELETE FROM t WHERE {parallel_filter}\", table=\"t\"))
util.format_query(cr, query, \"NOT the query\")
util.rename_field(cr, \"m\", \"a\", \"OTHER helper\")
util.format_query(\"FIRST argument\")
"
    (should (equal (odoo-sql-test--string-at "UPDATE")
                   "UPDATE t SET a = 1 WHERE {parallel_filter}"))
    (should (equal (odoo-sql-test--string-at "SELECT {}") "SELECT {} FROM {table}"))
    (should (equal (odoo-sql-test--string-at "DELETE") "DELETE FROM t WHERE {parallel_filter}"))
    (goto-char (point-min))
    (search-forward "UPDATE")
    (should (plist-get (odoo-sql-string-at (match-beginning 0)) :format))
    (should-not (odoo-sql-test--string-at "NOT the query"))
    (should-not (odoo-sql-test--string-at "OTHER helper"))
    (should-not (odoo-sql-test--string-at "FIRST argument"))))

(ert-deftest odoo-sql-test-upgrade-util-calls ()
  ;; Positions and keywords of `odoo-sql-calls', lists of queries.
  (odoo-sql-test--in "\
x = util.SQLStr(\"NULLIF(a, '')\")
util.recompute_fields(cr, \"res.partner\", [\"name\"], query=\"SELECT id FROM res_partner\")
util.create_column(cr, \"t_table\", \"c_column\", \"varchar DEFAULT 'x'\", fk_table=\"f\", on_delete_action=\"CASCADE\")
util.alter_column_type(cr, \"t\", \"c\", \"int4\", using=\"{0}::int4\", where=\"{0} ~ '^[0-9]+$'\")
util.replace_in_all_jsonb_values(cr, \"t\", \"c\", \"a\", \"b\", extra_filter=\"t.active AND {parallel_filter}\")
util.dump_field_to_chatter(cr, \"m\", \"f\", where=\"{0}.state = 'done'\", label=\"NOT a fragment\")
util.parallel_execute(cr, [\"VACUUM t1\", \"VACUUM {}\".format(t)])
util.explode_execute(cr, \"UPDATE t SET a = 1\", table=\"KEYWORD not listed\")
f(query == \"COMPARED not passed\")
"
    (should (equal (odoo-sql-test--string-at "NULLIF") "NULLIF(a, '')"))
    (should (equal (odoo-sql-test--string-at "SELECT id") "SELECT id FROM res_partner"))
    (should (equal (odoo-sql-test--string-at "varchar") "varchar DEFAULT 'x'"))
    (should (equal (odoo-sql-test--string-at "CASCADE") "CASCADE"))
    (should (equal (odoo-sql-test--string-at "int4\", using") "int4"))
    (should (equal (odoo-sql-test--string-at "{0}::int4") "{0}::int4"))
    (should (equal (odoo-sql-test--string-at "{0} ~") "{0} ~ '^[0-9]+$'"))
    (should (equal (odoo-sql-test--string-at "t.active") "t.active AND {parallel_filter}"))
    (should (equal (odoo-sql-test--string-at "{0}.state") "{0}.state = 'done'"))
    (should (equal (odoo-sql-test--string-at "VACUUM t1") "VACUUM t1"))
    (should (equal (odoo-sql-test--string-at "VACUUM {}") "VACUUM {}"))
    ;; Formatted with `str.format' or not, per call.
    (dolist (case '(("{0}::int4" . t) ("NULLIF" . nil) ("VACUUM {}" . nil)))
      (goto-char (point-min))
      (search-forward (car case))
      (should (eq (plist-get (odoo-sql-string-at (match-beginning 0)) :format) (cdr case))))
    (should-not (odoo-sql-test--string-at "t_table"))
    (should-not (odoo-sql-test--string-at "c_column"))
    (should-not (odoo-sql-test--string-at "res.partner"))
    (should-not (odoo-sql-test--string-at "NOT a fragment"))
    (should-not (odoo-sql-test--string-at "KEYWORD"))
    (should-not (odoo-sql-test--string-at "COMPARED"))))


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

(ert-deftest odoo-sql-test-fontify-upgrade-util ()
  ;; `str.format' fields are placeholders, doubled braces escapes.
  (odoo-sql-test--in "\
util.explode_execute(cr, \"UPDATE t SET a = '{{x}}' WHERE {parallel_filter}\", table=\"t\")
util.format_query(cr, \"SELECT {} FROM {table}\", \"id\", table=\"t\")
"
    (odoo-sql-setup-fontify t)
    (font-lock-ensure)
    (should (eq (odoo-sql-test--face "WHERE") 'font-lock-keyword-face))
    (should (eq (odoo-sql-test--face "FROM") 'font-lock-keyword-face))
    (should (eq (odoo-sql-test--face "{{") 'font-lock-escape-face))
    (should (eq (odoo-sql-test--face "}}") 'font-lock-escape-face))
    (should (eq (odoo-sql-test--face "{parallel_filter}") 'odoo-sql-placeholder))
    (should (eq (odoo-sql-test--face "{}") 'odoo-sql-placeholder))
    (should (eq (odoo-sql-test--face "{table}") 'odoo-sql-placeholder))
    ;; The other arguments stay strings.
    (should (eq (odoo-sql-test--face "\"id\"") 'font-lock-string-face))))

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
    (odoo-sql-setup-edit t)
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
    (odoo-sql-setup-edit t)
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
    (odoo-sql-setup-edit t)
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
    (odoo-sql-setup-edit t)
    (search-forward "SELECT")
    (let ((edit (save-window-excursion (odoo-sql-edit-dwim))))
      (with-current-buffer edit
        (should (equal (buffer-string) "SELECT 1"))
        (erase-buffer)
        (insert "SELECT 2")
        (edit-indirect-commit)))
    (should (equal (buffer-string) "cr.execute('SELECT 2', p)\n"))))

(ert-deftest odoo-sql-test-registered-kinds ()
  (dolist (kind '(python test migration framework upgrade))
    (should (memq #'odoo-sql-setup-fontify (odoo-mode--setup-functions kind)))
    (should (memq #'odoo-sql-setup-edit (odoo-mode--setup-functions kind)))))

(provide 'odoo-sql-test)

;;; odoo-sql-test.el ends here
