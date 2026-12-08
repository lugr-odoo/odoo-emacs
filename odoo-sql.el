;;; odoo-sql.el --- SQL strings in Odoo Python code -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: SQL strings, in Python files of Odoo modules, of
;; the framework and of upgrade scripts.  They are string literals passed
;; directly as an argument taking SQL of a call of `odoo-sql-calls':
;; `execute(' and `SQL(', and upgrade-util's `SQLStr(', `format_query(',
;; `explode_execute(' and the other functions taking SQL text.
;;
;; - They are highlighted as SQL of `odoo-sql-product' (PostgreSQL), the
;;   way org highlights source blocks: the string is fontified in a
;;   hidden `sql-mode' buffer and its faces are copied back.  Their
;;   placeholders (`%s', `%(name)s', and `{...}' in f-strings and in the
;;   calls formatting the query with `str.format') get the face
;;   `odoo-sql-placeholder'.  Turn this off with `odoo-sql-fontify'.
;; - `odoo-edit-string-dwim' (alias `odoo-sql-edit-dwim') edits the
;;   string at point in a `sql-mode' buffer, through the edit-indirect
;;   package, without its common indentation, which is put back on
;;   commit.  edit-indirect is looked up when the command runs;
;;   highlighting needs only Emacs.
;;
;; SQL kept in a variable first (`cr.execute(query)') is not recognised:
;; detection is syntactic and local.

;;; Code:

(require 'sql)
(require 'odoo-core)
(require 'odoo-mode)

(defcustom odoo-sql-fontify t
  "Non-nil means highlight SQL strings as SQL in Odoo Python files."
  :type 'boolean :group 'odoo)

(defcustom odoo-sql-product 'postgres
  "The `sql-product' whose dialect SQL strings are highlighted and edited in."
  :type 'symbol :group 'odoo)

(defface odoo-sql-placeholder
  '((t :inherit font-lock-variable-use-face))
  "Face of the placeholders of SQL strings: `%s', `%(name)s', f-string `{...}'."
  :group 'odoo)


;;;; Finding SQL strings

(defconst odoo-sql-calls
  '(;; Odoo: `cr.execute', `odoo.tools.SQL', psycopg2's `sql.SQL'.
    ("execute" nil 0)
    ("SQL" nil 0)
    ;; upgrade-util (`odoo.upgrade.util'): the public functions taking SQL
    ;; text, whole queries or fragments (conditions, expressions, types).
    ("SQLStr" nil 0)
    ("format_query" t 1 "query")
    ("explode_execute" t 1 "query")
    ("explode_query" t 1 "query")
    ("explode_query_range" t 1 "query")
    ("parallel_execute" nil 1 "queries")
    ("query_ids" nil 1 "query")
    ("recompute_fields" nil 7 "query")
    ("register_unanonymization_query" nil 3 "query")
    ("dump_field_to_chatter" t 8 "where")
    ("alter_column_type" t 3 4 5 "type" "using" "where")
    ("replace_in_all_jsonb_values" t 5 "extra_filter")
    ("convert_html_columns" nil 4 5 "where_column" "extra_where")
    ("convert_html_content" nil 2 "where_column")
    ("uniq_tags" nil 2 3 "uniq_column" "order")
    ("create_column" nil 3 "definition" "on_delete_action")
    ("create_fk" nil 4 "on_delete_action")
    ("pg_replace" nil 0 "s")
    ("pg_html_escape" nil 0 "s")
    ("pg_text2html" nil 0 "s"))
  "Calls taking SQL strings, as (NAME FORMAT ARG...).
NAME is the function's name without its module (`util.' and the like).
Each ARG is the position, from 0, or the keyword of an argument that is
SQL; given as a list literal, as `parallel_execute' takes, each of its
strings is.  FORMAT non-nil means the call formats the SQL with
`str.format', so its `{...}' are placeholders.")

(defun odoo-sql--name-before (pos)
  "Return the name ending at POS, whitespace before POS skipped."
  (save-excursion
    (goto-char pos)
    (skip-chars-backward " \t")
    (let ((end (point)))
      (skip-syntax-backward "w_")
      (buffer-substring-no-properties (point) end))))

(defun odoo-sql--position (paren arg)
  "Return the position, from 0, of the argument at ARG in the call at PAREN."
  (let ((depth (1+ (nth 0 (odoo-syntax-ppss paren))))
        (n 0))
    (save-excursion
      (goto-char (1+ paren))
      (while (re-search-forward "," arg t)
        (let ((ppss (odoo-syntax-ppss (point))))
          (when (and (= (nth 0 ppss) depth) (not (nth 8 ppss)))
            (setq n (1+ n))))))
    n))

(defun odoo-sql--call (start)
  "Return the entry of `odoo-sql-calls' taking the string at START as SQL.
START is where the string begins, its prefix included.  Returns nil
when that string is not an argument, or one listed there, of a call
listed there."
  (let* ((arg start)
         (paren (nth 1 (odoo-syntax-ppss start))))
    ;; A string of a list literal: the list is the argument.
    (when (and paren (eq (char-after paren) ?\[))
      (setq arg paren
            paren (nth 1 (odoo-syntax-ppss paren))))
    (when-let* (((and paren (eq (char-after paren) ?\()))
                (entry (assoc (odoo-sql--name-before paren) odoo-sql-calls)))
      (save-excursion
        (goto-char arg)
        (forward-comment (- (buffer-size)))
        (and (member (if (and (eq (char-before) ?=)
                              (not (memq (char-before (1- (point))) '(?= ?< ?> ?!))))
                         (odoo-sql--name-before (1- (point)))
                       (odoo-sql--position paren arg))
                     (cddr entry))
             entry)))))

(defun odoo-sql--string (fence)
  "Return the SQL string whose opening string fence is at FENCE, or nil.
FENCE is the position `syntax-ppss' gives as the start of a string; in
`python-mode' that is the last quote of an opening triple quote.  The
result is a plist (:beg :end :f-string :format): the bounds of the
contents, whether it is an f-string, and whether it is formatted with
`str.format'.  Only strings passed as SQL count, see `odoo-sql-calls'."
  (save-excursion
    (let* ((quote (char-after fence))
           (open (if (and (eq (char-before fence) quote)
                          (eq (char-before (1- fence)) quote))
                     (- fence 2)
                   fence))
           (after (ignore-errors (scan-sexps fence 1)))
           prefix call)
      (goto-char open)
      (skip-chars-backward "fFrRbBuU")
      (setq prefix (buffer-substring-no-properties (point) open))
      (when (and after (setq call (odoo-sql--call (point))))
        (list :beg (1+ fence) :end (1- after)
              :f-string (and (string-match-p "[fF]" prefix) t)
              :format (and (cadr call) t))))))

(defun odoo-sql-string-at (&optional pos)
  "Return the SQL string around POS (default point), or nil.
The value is a plist (:beg :end :f-string), see `odoo-sql--string'."
  (let ((ppss (odoo-syntax-ppss pos)))
    (and (nth 3 ppss) (odoo-sql--string (nth 8 ppss)))))


;;;; Highlighting

(defvar odoo-sql--fontify-buffer nil
  "The hidden `sql-mode' buffer SQL strings are fontified in.")

(defun odoo-sql--setup-sql-mode (&optional hidden)
  "Turn the current buffer into a `sql-mode' buffer of `odoo-sql-product'.
`sql-product' is set buffer-locally: `sql-set-product' would change it
for the whole session.  With HIDDEN non-nil, for the hidden buffer
used to highlight, the mode hooks are not run: they are the user's,
for buffers they edit.  Otherwise they are, which also lets
`global-font-lock-mode' turn font-lock on."
  (if hidden
      (delay-mode-hooks (sql-mode))
    (sql-mode))
  (setq-local sql-product odoo-sql-product)
  (sql-highlight-product))

(defun odoo-sql--fontify-buffer ()
  "Return the hidden `sql-mode' buffer, creating it if needed."
  (unless (buffer-live-p odoo-sql--fontify-buffer)
    (setq odoo-sql--fontify-buffer
          (with-current-buffer (generate-new-buffer " *odoo-sql-fontify*")
            (odoo-sql--setup-sql-mode 'hidden)
            (current-buffer))))
  odoo-sql--fontify-buffer)

(defun odoo-sql--placeholder-regexp (braces)
  "Return the regexp of placeholders, with `{...}' too if BRACES.
Escapes match too: `%%', and `{{' and `}}' if BRACES."
  (concat "%%\\|%\\(?:([A-Za-z_][A-Za-z0-9_]*)\\)?s"
          (and braces "\\|{{\\|}}\\|{[^{}\n]*}")))

(defun odoo-sql--fontify-string (string)
  "Highlight STRING, a plist from `odoo-sql--string', as SQL."
  (let ((beg (plist-get string :beg))
        (end (plist-get string :end)))
    (odoo-fontify-as beg end (odoo-sql--fontify-buffer))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward (odoo-sql--placeholder-regexp
                                 (or (plist-get string :f-string)
                                     (plist-get string :format)))
                                end t)
        (put-text-property (match-beginning 0) (match-end 0) 'face
                           (if (member (match-string 0) '("%%" "{{" "}}"))
                               'font-lock-escape-face
                             'odoo-sql-placeholder))))))

(defun odoo-sql--fontify-matcher (limit)
  "Highlight the SQL strings from point to LIMIT; return nil.
A font-lock matcher that does the highlighting itself, appended to the
keywords so that it runs after the string face is applied.  A string
that starts before point is highlighted whole."
  (let ((ppss (odoo-syntax-ppss (point))))
    (when (nth 3 ppss)
      (when-let* ((string (odoo-sql--string (nth 8 ppss))))
        (odoo-sql--fontify-string string))
      (goto-char (min limit (or (ignore-errors (scan-sexps (nth 8 ppss) 1)) limit)))))
  ;; Each string starting here: its opening fence is where `syntax-ppss'
  ;; puts the start of the string just after it.
  (while (re-search-forward "[\"']" limit t)
    (let ((fence (1- (point)))
          (ppss (odoo-syntax-ppss (point))))
      (when (and (nth 3 ppss) (= (nth 8 ppss) fence))
        (when-let* ((string (odoo-sql--string fence)))
          (odoo-sql--fontify-string string))
        (goto-char (min limit (or (ignore-errors (scan-sexps fence 1)) limit))))))
  nil)

(defconst odoo-sql--font-lock-keywords '((odoo-sql--fontify-matcher))
  "Font-lock keywords highlighting SQL strings.")

(defun odoo-sql-setup-fontify (enable)
  "Highlight SQL strings in this buffer if ENABLE and `odoo-sql-fontify'.
For `odoo-mode-setup-functions'."
  (when (derived-mode-p 'python-base-mode)
    (if (and enable odoo-sql-fontify)
        (font-lock-add-keywords nil odoo-sql--font-lock-keywords 'append)
      (font-lock-remove-keywords nil odoo-sql--font-lock-keywords))
    (font-lock-flush)))

(dolist (kind '(python test migration framework upgrade))
  (odoo-mode-register kind #'odoo-sql-setup-fontify))


;;;; Editing

(defun odoo-sql--edit-string ()
  "Return the SQL string at point for `odoo-edit-string-dwim', or nil."
  (when-let* ((string (odoo-sql-string-at)))
    (list :beg (plist-get string :beg) :end (plist-get string :end)
          :mode #'odoo-sql--setup-sql-mode)))

(defun odoo-sql-setup-edit (enable)
  "Let `odoo-edit-string-dwim' edit SQL strings here if ENABLE, else not.
For `odoo-mode-setup-functions'."
  (if enable
      (add-hook 'odoo-edit-string-functions #'odoo-sql--edit-string nil t)
    (remove-hook 'odoo-edit-string-functions #'odoo-sql--edit-string t)))

(dolist (kind '(python test migration framework upgrade))
  (odoo-mode-register kind #'odoo-sql-setup-edit))

;;;###autoload
(defalias 'odoo-sql-edit-dwim #'odoo-edit-string-dwim
  "Edit the SQL string at point; see `odoo-edit-string-dwim'.")

(provide 'odoo-sql)

;;; odoo-sql.el ends here
