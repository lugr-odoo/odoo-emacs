;;; odoo-xref.el --- Jump from fields in view expressions to their definitions -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: an xref backend for data XML buffers.  On a field
;; name in a view's modifier attribute (`invisible', `readonly',
;; `required', `column_invisible'), `xref-find-definitions' (\\[xref-find-definitions]) lists
;; the definitions of that field on the model the expression is about,
;; the original definition first, then its overrides.
;;
;; The model is the view's `<field name="model">'; inside an inline
;; sub-view (`<field name="line_ids"><list>...'), the comodel of that
;; field, read from its definition; `parent.X' goes one level up.  An
;; inherited view reaching into a sub-view (an xpath through a field, a
;; field spec with `position="inside"') is refused: the level cannot be
;; told syntactically.
;;
;; On the name in `<field name="X">', of a view's arch or of a
;; `<record model="M">', the backend answers the same way, but only when
;; eglot doesn't manage the buffer: odoo-ls resolves those itself.  So
;; it does, under the same condition, on a model name: the text of
;; `<field name="model">' or `<field name="res_model">', or the `model'
;; of a `record'; it goes to the class defining the model (`_name' not
;; among its `_inherit'), not those extending it.
;; Everywhere else the backend steps aside, so eglot (odoo-ls) or other
;; backends keep working.
;;
;; Definitions are found by searching `odoo-search-directories' for
;; `FIELD = fields.' and keeping those in classes of the model, or of
;; the models it inherits (`_inherit', `_inherits') when it defines none.

;;; Code:

(require 'cl-lib)
(require 'nxml-mode)
(require 'python)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'xref)
(require 'odoo-core)
(require 'odoo-mode)

(declare-function eglot-managed-p "eglot" ())

(defconst odoo-xref-modifier-attributes
  '("invisible" "readonly" "required" "column_invisible")
  "Attributes whose value is a Python expression over the view model's fields.")

(defconst odoo-xref--python-words
  '("and" "or" "not" "in" "is" "if" "else" "True" "False" "None" "parent")
  "Words of modifier expressions that are not field names.")


;;;; The context in the view

(defun odoo-xref--tag-at (pos)
  "Return the start tag around POS as a plist (:start :name :attributes), or nil.
:attributes is an alist of (NAME VALUE VALUE-START VALUE-END)."
  (save-excursion
    (goto-char pos)
    (nxml-token-after)
    (when (memq xmltok-type '(start-tag empty-element))
      (list :start xmltok-start
            :name (xmltok-start-tag-local-name)
            :attributes (mapcar (lambda (att)
                                  (list (xmltok-attribute-local-name att)
                                        (xmltok-attribute-value att)
                                        (xmltok-attribute-value-start att)
                                        (xmltok-attribute-value-end att)))
                                xmltok-attributes)))))

(defun odoo-xref--attribute (tag name)
  "Return the value of attribute NAME of TAG, a plist from `odoo-xref--tag-at'."
  (nth 1 (assoc name (plist-get tag :attributes))))

(defun odoo-xref--ancestors (start)
  "Return the start tags enclosing the element starting at START, innermost first."
  (save-excursion
    (goto-char start)
    (let (tags)
      (while (and (> (point) (point-min))
                  (condition-case nil (progn (nxml-backward-up-element) t)
                    (error nil)))
        (push (odoo-xref--tag-at (point)) tags))
      (nreverse tags))))

(defun odoo-xref--modifier-at (pos)
  "Return (TAG BEG END) if POS is in the value of a modifier attribute, else nil.
BEG and END are the bounds of the value."
  (when-let* ((tag (odoo-xref--tag-at pos)))
    (seq-some (pcase-lambda (`(,name ,_value ,beg ,end))
                (and (member name odoo-xref-modifier-attributes)
                     beg end (<= beg pos end)
                     (list tag beg end)))
              (plist-get tag :attributes))))

(defun odoo-xref--field-name-at (pos)
  "Return (TAG FIELD) if POS is in the `name' value of a `field' tag, else nil."
  (when-let* ((tag (odoo-xref--tag-at pos))
              ((equal (plist-get tag :name) "field"))
              (name (assoc "name" (plist-get tag :attributes))))
    (pcase-let ((`(,_ ,value ,beg ,end) name))
      (and beg end (<= beg pos end)
           (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" value)
           (list tag value)))))

(defconst odoo-xref--model-name-regexp
  "\\`[a-z][a-z0-9_]*\\(?:\\.[a-z0-9_]+\\)+\\'"
  "Regexp matching a whole model name, such as `stock.move'.")

(defun odoo-xref--model-at (pos)
  "Return the model name at POS if it names a model this backend resolves.
That is the `model' attribute of a `record' tag, or the text of a
`<field name=\"model\">' or `<field name=\"res_model\">'."
  (let ((case-fold-search nil))
    (or (when-let* ((tag (odoo-xref--tag-at pos))
                    ((equal (plist-get tag :name) "record"))
                    (attribute (assoc "model" (plist-get tag :attributes))))
          (pcase-let ((`(,_ ,value ,beg ,end) attribute))
            (and beg end (<= beg pos end)
                 (string-match-p odoo-xref--model-name-regexp value)
                 value)))
        (save-excursion
          (goto-char pos)
          (and (thing-at-point-looking-at
                "<field[ \t\n]+name=[\"']\\(?:res_\\)?model[\"'][ \t\n]*>[ \t\n]*\\([a-z0-9_.]+\\)[ \t\n]*</field>"
                200)
               (<= (match-beginning 1) pos (match-end 1))
               (string-match-p odoo-xref--model-name-regexp (match-string 1))
               (match-string-no-properties 1))))))

(defun odoo-xref--identifier (pos beg end)
  "Return (FIELD . PARENTS) for the name at POS in the expression from BEG to END.
PARENTS is the number of `parent.' before it.  Return nil when POS is not
on a field name: in a string literal, on a Python word, or after an
attribute access other than `parent.'.  Python strings in the
expression use the quote the attribute itself doesn't."
  (save-excursion
    (goto-char pos)
    (let* ((quote (if (eq (char-before beg) ?\') ?\" ?\'))
           (in-string (cl-oddp (cl-count quote (buffer-substring-no-properties beg pos)))))
      (skip-chars-backward "A-Za-z0-9_" beg)
      (let* ((start (point))
             (name (progn (skip-chars-forward "A-Za-z0-9_" end)
                          (buffer-substring-no-properties start (point))))
             (parents 0))
        (goto-char start)
        (while (and (>= (- (point) beg) 7)
                    (looking-back "\\_<parent\\." (- (point) 7)))
          (setq parents (1+ parents))
          (goto-char (- (point) 7)))
        (unless (or in-string
                    (string-empty-p name)
                    (string-match-p "\\`[0-9]" name)
                    (member name odoo-xref--python-words)
                    (eq (char-before) ?.))
          (cons name parents))))))

(defun odoo-xref--record-model (record)
  "Return the model of the view RECORD, a tag, from its `<field name=\"model\">'."
  (save-excursion
    (goto-char (plist-get record :start))
    (let ((end (save-excursion (nxml-forward-element) (point))))
      (when (re-search-forward
             "<field[ \t\n]+name=[\"']model[\"'][ \t\n]*>[ \t\n]*\\([A-Za-z0-9_.]+\\)[ \t\n]*</field>"
             end t)
        (match-string-no-properties 1)))))

(defun odoo-xref-context-at (&optional pos)
  "Return the field named at POS (default point), or nil.
POS is on a field in a view's modifier attribute, or in the `name' of a
`field' tag of a view's arch or of a `record'.  The value is a plist:

  :field    the field name;
  :model    the model of the view, or of the record;
  :path     the x2many fields of the enclosing inline sub-views, outermost
            first, each one a level whose model is the previous one's comodel;
  :parents  the number of `parent.' before the name.

Signal a `user-error' when POS is in a view but the level cannot be told."
  (let ((pos (or pos (point))))
    (pcase-let* ((`(,tag ,beg ,end) (odoo-xref--modifier-at pos))
                 (`(,field-tag ,field-name) (and (not tag) (odoo-xref--field-name-at pos))))
      (when-let* ((identifier (cond (tag (odoo-xref--identifier pos beg end))
                                    (field-tag (cons field-name 0))))
                  (tag (or tag field-tag))
                  (ancestors (odoo-xref--ancestors (plist-get tag :start))))
        (if (and field-tag (equal (plist-get (car ancestors) :name) "record"))
            ;; A field of a record: of its model.
            (when-let* ((model (odoo-xref--attribute (car ancestors) "model")))
              (list :field field-name :model model :path nil :parents 0))
          (when-let* ((arch-index (cl-position-if
                                   (lambda (a)
                                     (and (equal (plist-get a :name) "field")
                                          (equal (odoo-xref--attribute a "name") "arch")))
                                   ancestors)))
            (odoo-xref--view-context identifier ancestors arch-index)))))))

(defun odoo-xref--view-context (identifier ancestors arch-index)
  "Return the context of IDENTIFIER, (FIELD . PARENTS), in a view's arch.
ANCESTORS are the enclosing tags, innermost first; the arch's `field' is
the one at ARCH-INDEX.  See `odoo-xref-context-at'."
  (let ((record (nth (1+ arch-index) ancestors))
        (path nil))
    (dolist (a (reverse (seq-take ancestors arch-index))) ; Outermost first.
      (let ((name (plist-get a :name))
            (position (odoo-xref--attribute a "position")))
        (cond
         ;; Specs reaching into a field's sub-view: an xpath through
         ;; a field, or adding inside a field.
         ((or (and (equal name "xpath")
                   (let ((expr (or (odoo-xref--attribute a "expr") "")))
                     (or (string-match-p "field\\[@name=[\"'][^\"']+[\"']\\]/" expr)
                         (and (equal position "inside")
                              (string-match-p "field\\[@name=[\"'][^\"']+[\"']\\]\\'"
                                              expr)))))
              (and (equal name "field") (equal position "inside")))
          (user-error "Inside an inherited sub-view: its model cannot be told"))
         ((and (equal name "field") (not position) (odoo-xref--attribute a "name"))
          (push (odoo-xref--attribute a "name") path)))))
    (setq path (nreverse path))
    (let ((model (or (and record (odoo-xref--record-model record))
                     (user-error "No <field name=\"model\"> in this view"))))
      (when (> (cdr identifier) (length path))
        (user-error "Too many `parent.' for the sub-views here"))
      (list :field (car identifier) :model model
            :path (seq-take path (- (length path) (cdr identifier)))
            :parents (cdr identifier)))))


;;;; Models and their fields, from the Python sources

(defun odoo-xref--strings (text)
  "Return the string literals in TEXT."
  (let (strings (start 0))
    (while (string-match "[\"']\\([^\"']*\\)[\"']" text start)
      (push (match-string 1 text) strings)
      (setq start (match-end 0)))
    (nreverse strings)))

(defun odoo-xref--class-attribute (name end)
  "Return the source text of class attribute NAME before END, or nil.
Point is at the class line.  A list or dict value may span lines."
  (save-excursion
    (when (re-search-forward (format "^[ \t]+%s[ \t]*=[ \t]*" (regexp-quote name)) end t)
      (let ((start (point)))
        (if (memq (char-after) '(?\[ ?\( ?\{))
            (forward-sexp 1)
          (end-of-line))
        (buffer-substring-no-properties start (point))))))

(defvar odoo-xref--class-cache nil
  "Hash table from a file name to its classes, while a lookup runs, or nil.
Bound by `odoo-xref--with-class-cache': one lookup greps many files and
meets the same ones again (a mixin's classes for every model using it).")

(defmacro odoo-xref--with-class-cache (&rest body)
  "Run BODY with a class cache, unless an enclosing lookup already has one."
  (declare (indent 0) (debug t))
  `(let ((odoo-xref--class-cache (or odoo-xref--class-cache
                                     (make-hash-table :test #'equal))))
     ,@body))

(defun odoo-xref--classes (file)
  "Return the classes of the Python FILE, as `odoo-xref--parse-classes' does.
Parsed once per lookup when `odoo-xref--class-cache' is bound."
  (if odoo-xref--class-cache
      (with-memoization (gethash file odoo-xref--class-cache)
        (odoo-xref--parse-classes file))
    (odoo-xref--parse-classes file)))

(defun odoo-xref--parse-classes (file)
  "Return the classes of the Python FILE, as plists.
Each is (:start-line :end-line :model :parents :original): its lines, its
model, the models it inherits (`_inherit' others and `_inherits' keys),
and whether it defines the model (`_name' not among its `_inherit')."
  (with-temp-buffer
    (insert-file-contents file)
    (with-syntax-table python-mode-syntax-table
      (let (classes)
        (goto-char (point-min))
        (while (re-search-forward "^class[ \t]+[A-Za-z0-9_]+" nil t)
          (let* ((start (line-beginning-position))
                 (end (save-excursion
                        (forward-line 1)
                        (if (re-search-forward "^[^ \t\n#]" nil t)
                            (match-beginning 0)
                          (point-max))))
                 (name (car (odoo-xref--strings
                             (or (odoo-xref--class-attribute "_name" end) ""))))
                 (inherit (odoo-xref--strings
                           (or (odoo-xref--class-attribute "_inherit" end) "")))
                 (inherits-text (odoo-xref--class-attribute "_inherits" end))
                 (inherits (and inherits-text
                                (let (keys (s 0))
                                  (while (string-match "[\"']\\([^\"']+\\)[\"'][ \t\n]*:"
                                                       inherits-text s)
                                    (push (match-string 1 inherits-text) keys)
                                    (setq s (match-end 0)))
                                  keys)))
                 (model (or name (and (= (length inherit) 1) (car inherit)))))
            (when model
              (push (list :start-line (line-number-at-pos start)
                          :end-line (line-number-at-pos end)
                          :model model
                          :parents (delete model (append inherit inherits))
                          :original (and name (not (member name inherit)) t))
                    classes))
            (goto-char end)))
        (nreverse classes)))))

(defun odoo-xref--class-at-line (classes line)
  "Return the class of CLASSES spanning LINE, or nil."
  (seq-find (lambda (c) (and (<= (plist-get c :start-line) line)
                             (< line (plist-get c :end-line))))
            classes))

(defun odoo-xref--grep (regexp &optional dirs)
  "Return (FILE LINE TEXT) for lines matching REGEXP in Python files of DIRS.
DIRS defaults to the repositories of `odoo-search-directories'."
  (seq-mapcat (lambda (dir) (odoo-grep dir regexp "*.py"))
              (odoo-repository-roots (or dirs (odoo-search-directories)))))

(defun odoo-xref--field-hits (field)
  "Return the definitions of FIELD on any model, as plists (:file :line :class)."
  (let ((hits (odoo-xref--grep (format "^[[:space:]]+%s[[:space:]]*=[[:space:]]*fields\\."
                                       (regexp-quote field))))
        found)
    (pcase-dolist (`(,file ,line ,_text) hits)
      (let ((class (odoo-xref--class-at-line (odoo-xref--classes file) line)))
        (when class
          (push (list :file file :line line :class class) found))))
    (nreverse found)))

(defun odoo-xref--model-lines ()
  "Return the `_name' and `_inherit' lines of the repositories.
As `odoo-grep' hits.
Grepped once per lookup when `odoo-xref--class-cache' is bound: a
lookup walking up a model's parents filters them for each parent."
  (let ((grep (lambda () (odoo-xref--grep "^[[:space:]]+_(name|inherit)[[:space:]]*="))))
    (if odoo-xref--class-cache
        (with-memoization (gethash :model-lines odoo-xref--class-cache)
          (funcall grep))
      (funcall grep))))

(defun odoo-xref--model-parents (model)
  "Return the models MODEL inherits, from the classes of MODEL."
  (let ((quoted (format "[\"']%s[\"']" (regexp-quote model))))
    (seq-uniq
     (seq-mapcat
      (pcase-lambda (`(,file ,line ,text))
        (when-let* (((string-match-p quoted text))
                    (class (odoo-xref--class-at-line (odoo-xref--classes file) line))
                    ((equal (plist-get class :model) model)))
          (plist-get class :parents)))
      (odoo-xref--model-lines)))))

(defun odoo-xref-model-definitions (model)
  "Return the classes defining MODEL, as plists (:file :line :model).
A class defines MODEL when its `_name' is MODEL and its `_inherit' does
not contain it; the classes extending MODEL are left out."
  (odoo-xref--with-class-cache
    (let ((q "[\"']"))
      (seq-keep
       (pcase-lambda (`(,file ,line ,_text))
         (when-let* ((class (odoo-xref--class-at-line (odoo-xref--classes file) line))
                     ((equal (plist-get class :model) model))
                     ((plist-get class :original)))
           (list :file file :line (plist-get class :start-line) :model model)))
       (odoo-xref--grep (format "^[[:space:]]+_name[[:space:]]*=[[:space:]]*%s%s%s"
                                q (regexp-quote model) q))))))

(defun odoo-xref-field-definitions (model field)
  "Return the definitions of FIELD on MODEL, as plists (:file :line :class :model).
The original definition comes first, then overrides.  When MODEL's own
classes define none, the models it inherits are searched, nearest first,
each once."
  (odoo-xref--with-class-cache
    (let* ((hits (odoo-xref--field-hits field))
           (frontier (list model))
           (seen nil)
           (found nil))
      (while (and frontier (not found))
        (let ((next nil))
          (dolist (m frontier)
            (unless (member m seen)
              (push m seen)
              (let ((defs (seq-filter (lambda (h) (equal (plist-get (plist-get h :class) :model) m))
                                      hits)))
                (if defs
                    (setq found (append found (mapcar (lambda (d) (plist-put d :model m)) defs)))
                  (setq next (append next (odoo-xref--model-parents m)))))))
          (setq frontier next)))
      (sort found (lambda (a b)
                    (and (plist-get (plist-get a :class) :original)
                         (not (plist-get (plist-get b :class) :original))))))))

(defun odoo-xref--comodel (model field)
  "Return the comodel of the relational FIELD of MODEL, from its definitions."
  (seq-some
   (lambda (def)
     (with-temp-buffer
       (insert-file-contents (plist-get def :file))
       (with-syntax-table python-mode-syntax-table
         (goto-char (point-min))
         (forward-line (1- (plist-get def :line)))
         (when (re-search-forward "fields\\.\\(?:Many2one\\|One2many\\|Many2many\\)(" (line-end-position) t)
           (let* ((open (1- (point)))
                  (close (or (ignore-errors (scan-lists open 1 0)) (point-max)))
                  (call (buffer-substring-no-properties (1+ open) (1- close))))
             (cond ((string-match "comodel_name[ \t\n]*=[ \t\n]*[\"']\\([^\"']+\\)[\"']" call)
                    (match-string 1 call))
                   ((string-match "\\`[ \t\n]*[\"']\\([^\"']+\\)[\"']" call)
                    (match-string 1 call))))))))
   (odoo-xref-field-definitions model field)))

(defun odoo-xref-context-model (context)
  "Return the model the field of CONTEXT, from `odoo-xref-context-at', belongs to.
Follows the comodels of the sub-view path from the view's model."
  (odoo-xref--with-class-cache
    (let ((model (plist-get context :model)))
      (dolist (field (plist-get context :path) model)
        (setq model (or (odoo-xref--comodel model field)
                        (user-error "Cannot tell the comodel of %s on %s" field model)))))))


;;;; The xref backend

(defun odoo-xref-backend ()
  "Return `odoo-xml' when point is on a name this backend handles, else nil.
That is a field in a view's modifier attribute, or, unless eglot
manages the buffer (odoo-ls resolves those), the `name' of a `field'
tag or a model name (see `odoo-xref--model-at').  For
`xref-backend-functions': elsewhere, the next backends apply."
  (and (derived-mode-p 'nxml-mode)
       (or (odoo-xref--modifier-at (point))
           (and (not (and (fboundp 'eglot-managed-p) (eglot-managed-p)))
                (or (odoo-xref--field-name-at (point))
                    (odoo-xref--model-at (point)))))
       'odoo-xml))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql 'odoo-xml)))
  "Return the field or model at point.
A field has its context as the `odoo-xref' property; a model has the
`odoo-xref-model' property."
  (if-let* ((context (odoo-xref-context-at)))
      (propertize (plist-get context :field) 'odoo-xref context)
    (when-let* ((model (odoo-xref--model-at (point))))
      (propertize model 'odoo-xref-model t))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql 'odoo-xml)))
  "No completion: a field name means nothing without its place in the view."
  nil)

(cl-defmethod xref-backend-definitions ((_backend (eql 'odoo-xml)) identifier)
  "Return the definitions of the field or model IDENTIFIER.
A field's come from its place in the view; a model's are the classes
defining it, not those extending it."
  (if (get-text-property 0 'odoo-xref-model identifier)
      (or (mapcar (lambda (def)
                    (xref-make (format "%s  (%s)" identifier
                                       (file-relative-name (plist-get def :file)
                                                           (or (odoo-root) default-directory)))
                               (xref-make-file-location (plist-get def :file)
                                                        (plist-get def :line) 0)))
                  (odoo-xref-model-definitions identifier))
          (user-error "No class defining %s found" identifier))
    (odoo-xref--field-definitions identifier)))

(defun odoo-xref--field-definitions (identifier)
  "Return the xref definitions of the field IDENTIFIER, from its place in the view."
  (let* ((context (or (get-text-property 0 'odoo-xref identifier)
                      (user-error "Put point on a field name in the view")))
         (model (odoo-xref-context-model context))
         (field (plist-get context :field)))
    (or (mapcar (lambda (def)
                  (xref-make (format "%s.%s  (%s)"
                                     (plist-get def :model) field
                                     (file-relative-name (plist-get def :file)
                                                         (or (odoo-root) default-directory)))
                             (xref-make-file-location (plist-get def :file)
                                                      (plist-get def :line) 4)))
                (odoo-xref-field-definitions model field))
        (user-error "No definition of %s found on %s" field model))))

(defun odoo-xref-setup (enable)
  "Add `odoo-xref-backend' to this buffer's xref backends if ENABLE.
Remove it otherwise.
It goes before others, such as eglot's, which it only overrides in
modifier attributes."
  (if enable
      (when (derived-mode-p 'nxml-mode)
        (add-hook 'xref-backend-functions #'odoo-xref-backend -90 t))
    (remove-hook 'xref-backend-functions #'odoo-xref-backend t)))

(odoo-mode-register 'data-xml #'odoo-xref-setup)

(provide 'odoo-xref)

;;; odoo-xref.el ends here
