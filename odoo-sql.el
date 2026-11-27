;;; odoo-sql.el --- SQL strings in Odoo Python code -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: SQL strings, that is string literals
;; passed directly to `execute(' or `SQL(', in Python files of Odoo
;; modules and of the framework.
;;
;; - They are highlighted as SQL of `odoo-sql-product' (PostgreSQL), the
;;   way org highlights source blocks: the string is fontified in a
;;   hidden `sql-mode' buffer and its faces are copied back.  Their
;;   placeholders (`%s', `%(name)s', f-string `{...}') get the face
;;   `odoo-sql-placeholder'.  Turn this off with `odoo-sql-fontify'.
;; - `odoo-sql-edit-dwim' edits the string at point in a `sql-mode'
;;   buffer, through the edit-indirect package, without its common
;;   indentation, which is put back on commit.  edit-indirect is looked
;;   up when the command runs; highlighting needs only Emacs.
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

(defconst odoo-sql--call-regexp "\\_<\\(?:execute\\|SQL\\)[ \t]*\\'"
  "Regexp matching the name of a call taking SQL, at the end of a string.")

(defun odoo-sql--string (fence)
  "Return the SQL string whose opening string fence is at FENCE, or nil.
FENCE is the position `syntax-ppss' gives as the start of a string; in
`python-mode' that is the last quote of an opening triple quote.  The
result is a plist (:beg :end :f-string): the bounds of the contents and
whether it is an f-string.  Only strings that are the first argument of
an `execute(' or `SQL(' call count."
  (save-excursion
    (let* ((quote (char-after fence))
           (open (if (and (eq (char-before fence) quote)
                          (eq (char-before (1- fence)) quote))
                     (- fence 2)
                   fence))
           (after (ignore-errors (scan-sexps fence 1)))
           prefix)
      (goto-char open)
      (skip-chars-backward "fFrRbBuU")
      (setq prefix (buffer-substring-no-properties (point) open))
      (forward-comment (- (buffer-size)))
      (when (and after
                 (eq (char-before) ?\()
                 (string-match-p odoo-sql--call-regexp
                                 (buffer-substring-no-properties
                                  (line-beginning-position) (1- (point)))))
        (list :beg (1+ fence) :end (1- after)
              :f-string (and (string-match-p "[fF]" prefix) t))))))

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

(defun odoo-sql--placeholder-regexp (f-string)
  "Return the regexp of placeholders, with `{...}' too if F-STRING."
  (concat "%%\\|%\\(?:([A-Za-z_][A-Za-z0-9_]*)\\)?s"
          (and f-string "\\|{[^{}\n]*}")))

(defun odoo-sql--fontify-string (string)
  "Highlight STRING, a plist from `odoo-sql--string', as SQL."
  (let* ((beg (plist-get string :beg))
         (end (plist-get string :end))
         (text (buffer-substring-no-properties beg end))
         (runs nil))
    (with-current-buffer (odoo-sql--fontify-buffer)
      (erase-buffer)
      (insert text)
      (font-lock-ensure)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'face nil (point-max))))
            (push (list (1- pos) (1- next) (get-text-property pos 'face)) runs)
            (setq pos next)))))
    ;; Replace the string face over the whole contents, as org does.
    (pcase-dolist (`(,from ,to ,face) runs)
      (put-text-property (+ beg from) (+ beg to) 'face face))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward (odoo-sql--placeholder-regexp (plist-get string :f-string))
                                end t)
        (put-text-property (match-beginning 0) (match-end 0) 'face
                           (if (equal (match-string 0) "%%")
                               'font-lock-escape-face
                             'odoo-sql-placeholder))))))

(defun odoo-sql--fontify-matcher (limit)
  "Highlight the SQL strings from point to LIMIT; return nil.
A font-lock matcher that does the highlighting itself, appended to the
keywords so that it runs after the string face is applied.  A string
that starts before point is highlighted whole."
  (let ((ppss (odoo-syntax-ppss (point))))
    (when-let* (((nth 3 ppss))
                (string (odoo-sql--string (nth 8 ppss))))
      (odoo-sql--fontify-string string)))
  (while (re-search-forward "\\_<\\(?:execute\\|SQL\\)[ \t]*(" limit t)
    (let ((call (match-beginning 0)))
      (unless (nth 8 (odoo-syntax-ppss call))
        (save-excursion
          (forward-comment (buffer-size))
          (skip-chars-forward "fFrRbBuU")
          (when (memq (char-after) '(?\" ?\'))
            (let* ((quote (char-after))
                   (fence (if (looking-at (if (eq quote ?\") "\"\"\"" "'''"))
                              (+ (point) 2)
                            (point)))
                   (string (and (eq (nth 8 (odoo-syntax-ppss (1+ fence))) fence)
                                (odoo-sql--string fence))))
              (when string
                (odoo-sql--fontify-string string))))))))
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

(dolist (kind '(python test migration framework))
  (odoo-mode-register kind #'odoo-sql-setup-fontify))


;;;; Editing

(declare-function edit-indirect-region "edit-indirect" (beg end &optional display-buffer))
(defvar edit-indirect-guess-mode-function)
(defvar edit-indirect-before-commit-hook)
(defvar edit-indirect-after-commit-functions)

(defvar-local odoo-sql--indent nil
  "Indentation removed from the lines of this SQL edit buffer, or nil.
A cons (COLUMNS . FIRST-LINE-TOO).")

(defvar-local odoo-sql--source nil
  "The Python buffer this SQL edit buffer's string belongs to.")

(defun odoo-sql--edit-region (string)
  "Return (BEG END FIRST-LINE-TOO) to edit for STRING, a plist.
The contents of the string, without the newline right after its opening
quotes or the blank line before its closing ones, which belong to the
Python layout.  FIRST-LINE-TOO is non-nil when the region starts a line,
so its first line is indented like the others."
  (let ((beg (plist-get string :beg))
        (end (plist-get string :end)))
    (save-excursion
      (goto-char beg)
      (when (and (eq (char-after) ?\n) (< (1+ beg) end))
        (setq beg (1+ beg)))
      (goto-char end)
      (skip-chars-backward " \t" beg)
      (when (and (eq (char-before) ?\n) (> (point) beg))
        (setq end (point)))
      (list beg end (/= beg (plist-get string :beg))))))

(defun odoo-sql--common-indentation (beg end first-line-too)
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

(defun odoo-sql--indent-lines (columns first-line-too)
  "Indent the lines of the buffer by COLUMNS, the first one only if FIRST-LINE-TOO."
  (save-excursion
    (let ((indent-tabs-mode nil))
      (goto-char (point-min))
      (unless first-line-too (forward-line 1))
      (when (< (point) (point-max))
        (indent-rigidly (point) (point-max) columns)))))

(defun odoo-sql--reindent ()
  "Put back the indentation `odoo-sql-edit-dwim' removed, for one commit.
For `edit-indirect-before-commit-hook', in the edit buffer.  The text
is indented while it is copied back, then dedented again right after
the commit, so that committing again (each save does) doesn't indent
it twice."
  (when-let* ((indent odoo-sql--indent)
              (edit (current-buffer)))
    (odoo-sql--indent-lines (car indent) (cdr indent))
    (letrec ((dedent (lambda (_beg _end)
                       (remove-hook 'edit-indirect-after-commit-functions dedent t)
                       (when (buffer-live-p edit)
                         (with-current-buffer edit
                           (odoo-sql--indent-lines (- (car indent)) (cdr indent)))))))
      ;; The commit functions run in the source buffer.
      (with-current-buffer odoo-sql--source
        (add-hook 'edit-indirect-after-commit-functions dedent nil t)))))

;;;###autoload
(defun odoo-sql-edit-dwim ()
  "Edit the SQL string of the `execute()' or `SQL()' call at point.
The string is edited in a `sql-mode' buffer of `odoo-sql-product',
without its common indentation, which is put back when the edit is
committed with `edit-indirect-commit'.  Needs the edit-indirect
package."
  (interactive)
  (unless (require 'edit-indirect nil t)
    (user-error "Editing SQL strings needs the edit-indirect package"))
  (let ((string (or (odoo-sql-string-at)
                    (user-error "Not in a string passed to execute() or SQL()"))))
    (pcase-let* ((source (current-buffer))
                 (`(,beg ,end ,first-line-too) (odoo-sql--edit-region string))
                 (columns (odoo-sql--common-indentation beg end first-line-too))
                 (edit-indirect-guess-mode-function
                  (lambda (&rest _) (odoo-sql--setup-sql-mode))))
      (with-current-buffer (edit-indirect-region beg end t)
        (setq odoo-sql--indent (cons columns first-line-too)
              odoo-sql--source source)
        (odoo-sql--indent-lines (- columns) first-line-too)
        (set-buffer-modified-p nil)
        (add-hook 'edit-indirect-before-commit-hook #'odoo-sql--reindent nil t)
        (current-buffer)))))

(keymap-set odoo-command-map "'" #'odoo-sql-edit-dwim)

(provide 'odoo-sql)

;;; odoo-sql.el ends here
