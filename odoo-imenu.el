;;; odoo-imenu.el --- Imenu indexes for Odoo JavaScript and data XML -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 2 of odoo.el: imenu (and so `which-function-mode') support for
;;
;; - tours and their steps, in tour files;
;; - Hoot `describe' / `test' blocks, nested, in Hoot test files;
;; - records (by model), templates and menu items, in data XML files;
;; - in all JavaScript files: top-level classes and `patch'es with their
;;   methods, exported arrow functions, and additions to registry
;;   categories.  js-mode's own index only has `function' declarations.
;;
;; The index comes first, then the matches of
;; `odoo-imenu-extra-expressions', then whatever index the major mode
;; already provides (e.g. js-mode's functions).  Each of the three parts
;; is computed separately, so one failing never empties the others.

;;; Code:

(require 'imenu)
(require 'odoo-mode)
(require 'odoo-js)

(defcustom odoo-imenu-extra-expressions nil
  "Extra imenu expressions for Odoo JavaScript and data XML files.
Same format as `imenu-generic-expression'; matches are added as extra
groups after the Odoo index.  For example, to list the services used:

  ((\"Services\" \"useService(\\\"\\\\([^\\\"]+\\\\)\\\"\" 1))"
  :type 'sexp :group 'odoo)

(defvar-local odoo-imenu--previous-function nil
  "The `imenu-create-index-function' in place before `odoo-mode'.")


;;;; JS indexes

(defun odoo-imenu--tour-index ()
  "Return the imenu entries for the tours of the buffer."
  (mapcar (lambda (tour)
            (let ((steps (mapcar (lambda (step)
                                   (cons (odoo-js-step-label step)
                                         (odoo-js-step-pos step)))
                                 (odoo-js-tour-steps tour))))
              (if steps
                  (cons (odoo-js-tour-name tour)
                        (cons (cons "*tour*" (odoo-js-tour-beg tour)) steps))
                (cons (odoo-js-tour-name tour) (odoo-js-tour-beg tour)))))
          (odoo-js-tours)))

(defun odoo-imenu--block-label (block)
  "Return the imenu label of Hoot BLOCK."
  (concat (if (odoo-js-block-literal block)
              (odoo-js-block-name block)
            (format "[%s]" (odoo-js-block-name block)))
          (if (odoo-js-block-modifier block)
              (format " (%s)" (odoo-js-block-modifier block))
            "")))

(defun odoo-imenu--hoot-entries (blocks)
  "Return the imenu entries for Hoot BLOCKS, recursively."
  (mapcar (lambda (block)
            (let ((children (odoo-js-block-children block))
                  (label (odoo-imenu--block-label block)))
              (if children
                  (cons label
                        (cons (cons "*describe*" (odoo-js-block-beg block))
                              (odoo-imenu--hoot-entries children)))
                (cons label (odoo-js-block-beg block)))))
          blocks))


;;;; Frontend JS index

(defconst odoo-imenu--js-name "[A-Za-z_$][A-Za-z0-9_$]*"
  "Regexp matching a JavaScript identifier.")

(defconst odoo-imenu--js-method-regexp
  (concat "^[ \t]+\\(?:static[ \t]+\\)?\\(?:async[ \t]+\\)?\\(?:\\*[ \t]*\\)?"
          "\\(?:\\(get\\|set\\)[ \t]+\\)?\\(#?" odoo-imenu--js-name "\\)[ \t]*(")
  "Regexp matching a method line of a class or object body.
Group 1 is `get' or `set', group 2 the name.")

(defconst odoo-imenu--js-class-regexp
  (concat "^\\(?:export[ \t]+\\(?:default[ \t]+\\)?\\)?class[ \t]+\\("
          odoo-imenu--js-name "\\)")
  "Regexp matching a top-level class; group 1 is its name.")

(defconst odoo-imenu--js-patch-regexp
  (concat "^patch([ \t\n]*\\(" odoo-imenu--js-name "\\(?:\\." odoo-imenu--js-name
          "\\)*\\)[ \t\n]*,[ \t\n]*{")
  "Regexp matching a top-level `patch' of an object literal, up to its brace.
Group 1 is the patched object.")

(defconst odoo-imenu--js-arrow-regexp
  (concat "^export[ \t]+\\(?:const\\|let\\)[ \t]+\\(" odoo-imenu--js-name
          "\\)[ \t]*=[ \t]*\\(?:async[ \t]+\\)?\\(?:([^)]*)\\|"
          odoo-imenu--js-name "\\)[ \t\n]*=>")
  "Regexp matching an exported arrow function; group 1 is its name.")

(defun odoo-imenu--js-code-p (pos)
  "Return non-nil if POS is in code, not in a string or comment."
  (save-excursion (not (nth 8 (syntax-ppss pos)))))

(defun odoo-imenu--js-members (open)
  "Return (LABEL . POS) for each method of the class or object body at OPEN.
OPEN is the position of the body's opening brace.  Only methods directly
in the body count, not ones in strings, comments or nested blocks.
Getters and setters are labelled `get NAME' and `set NAME'."
  (let ((depth (1+ (car (save-excursion (syntax-ppss open)))))
        (end (or (ignore-errors (scan-lists open 1 0)) (point-max)))
        members)
    (save-excursion
      (goto-char open)
      (while (re-search-forward odoo-imenu--js-method-regexp end t)
        (let* ((accessor (match-string-no-properties 1))
               (name (match-string-no-properties 2))
               (pos (match-beginning 2))
               (ppss (save-excursion (syntax-ppss pos))))
          (when (and (= (car ppss) depth) (not (nth 8 ppss)))
            (push (cons (if accessor (concat accessor " " name) name) pos)
                  members)))))
    (nreverse members)))

(defun odoo-imenu--js-entry (label pos open star)
  "Return the imenu entry LABEL for POS, with the methods of the body at OPEN.
With methods, the entry is a submenu whose first item, STAR, goes to POS."
  (let ((members (and open (odoo-imenu--js-members open))))
    (if members
        (cons label (cons (cons star pos) members))
      (cons label pos))))

(defun odoo-imenu--js-definitions ()
  "Return the imenu entries for top-level classes, patches and arrow functions.
Classes and patches are submenus of their methods.  Entries are in
buffer order."
  (let (entries)
    (goto-char (point-min))
    (while (re-search-forward odoo-imenu--js-class-regexp nil t)
      (let ((name (match-string-no-properties 1))
            (pos (match-beginning 0)))
        (when (odoo-imenu--js-code-p pos)
          (let ((open (save-excursion (and (search-forward "{" nil t) (1- (point))))))
            (push (odoo-imenu--js-entry name pos open "*class*") entries)))))
    (goto-char (point-min))
    (while (re-search-forward odoo-imenu--js-patch-regexp nil t)
      (let* ((target (match-string-no-properties 1))
             (pos (match-beginning 0))
             (open (1- (match-end 0)))
             (label (if (string-suffix-p ".prototype" target)
                        (concat "patch " (string-remove-suffix ".prototype" target))
                      (format "patch %s (static)" target))))
        (when (odoo-imenu--js-code-p pos)
          (push (odoo-imenu--js-entry label pos open "*patch*") entries))))
    (goto-char (point-min))
    (while (re-search-forward odoo-imenu--js-arrow-regexp nil t)
      (let ((name (match-string-no-properties 1))
            (pos (match-beginning 0)))
        (when (odoo-imenu--js-code-p pos)
          (push (cons name pos) entries))))
    (sort entries :key (lambda (entry)
                         (if (imenu--subalist-p entry) (cdr (cadr entry)) (cdr entry))))))

(defun odoo-imenu--js-registry ()
  "Return (\"CATEGORY: KEY\" . POS) for each addition to a registry category.
That is `.add(KEY' on `registry.category(CATEGORY)', or on a variable
set to it earlier in the file.  Tours are left out: the tours part of
the index has them, with their steps."
  (let (vars entries)
    (goto-char (point-min))
    (while (re-search-forward
            (concat "\\_<\\(?:const\\|let\\|var\\)[ \t]+\\(" odoo-imenu--js-name
                    "\\)[ \t\n]*=[ \t\n]*registry[ \t\n]*\\.category([ \t\n]*"
                    "[\"'`]\\([^\"'`]+\\)[\"'`][ \t\n]*)[ \t]*[;\n]")
            nil t)
      (push (cons (match-string-no-properties 1) (match-string-no-properties 2)) vars))
    (goto-char (point-min))
    (while (re-search-forward "\\.add([ \t\n]*[\"'`]\\([^\"'`]+\\)[\"'`]" nil t)
      (let* ((key (match-string-no-properties 1))
             (pos (match-beginning 0))
             (category
              (save-excursion
                (goto-char pos)
                (skip-chars-backward " \t\n")
                (cond ((looking-back "category([ \t\n]*[\"'`]\\([^\"'`]+\\)[\"'`][ \t\n]*)"
                                     (line-beginning-position 0))
                       (match-string-no-properties 1))
                      ((looking-back (concat "\\_<" odoo-imenu--js-name)
                                     (line-beginning-position))
                       (cdr (assoc (match-string-no-properties 0) vars)))))))
        (when (and category (not (equal category "web_tour.tours"))
                   (odoo-imenu--js-code-p pos))
          (push (cons (format "%s: %s" category key) pos) entries))))
    (nreverse entries)))

(defun odoo-imenu--js-index ()
  "Return the imenu entries for the JavaScript code of the buffer.
Classes, patches and exported arrow functions, then a \"Registry\" group."
  (save-excursion
    (save-restriction
      (widen)
      (let ((registry (odoo-imenu--js-registry)))
        (append (odoo-imenu--js-definitions)
                (and registry (list (cons "Registry" registry))))))))


;;;; Data XML index

(defun odoo-imenu--xml-attribute (name tag)
  "Return the value of attribute NAME in the start TAG string, or nil."
  (when (string-match (format "[ \t\n]%s[ \t\n]*=[ \t\n]*\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\)"
                              (regexp-quote name))
                      tag)
    (or (match-string 1 tag) (match-string 2 tag))))

(defun odoo-imenu--xml-elements ()
  "Return (TAG ID MODEL POS) for each record, template and menu item.
XML comments are skipped."
  (let (found)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward
                "<!--\\|<\\(record\\|template\\|menuitem\\)[ \t\n/>]" nil t)
          (if (not (match-beginning 1))
              (unless (search-forward "-->" nil t)
                (goto-char (point-max)))
            (let* ((pos (match-beginning 0))
                   (tag (match-string-no-properties 1))
                   (end (or (search-forward ">" nil t) (point-max)))
                   (text (buffer-substring-no-properties pos end)))
              (push (list tag
                          (odoo-imenu--xml-attribute "id" text)
                          (odoo-imenu--xml-attribute "model" text)
                          pos)
                    found))))))
    (nreverse found)))

(defun odoo-imenu--xml-index ()
  "Return the imenu entries for the data XML file of the buffer."
  (let (records templates menus)
    (pcase-dolist (`(,tag ,id ,model ,pos) (odoo-imenu--xml-elements))
      (let ((entry (cons (or id "(no id)") pos)))
        (pcase tag
          ("record"
           (let* ((model (or model "(no model)"))
                  (cell (assoc model records)))
             (if cell
                 (push entry (cdr cell))
               (push (list model entry) records))))
          ("template" (push entry templates))
          ("menuitem" (push entry menus)))))
    (delq nil
          (list (and records
                     (cons "Records"
                           (mapcar (lambda (cell)
                                     (cons (car cell) (nreverse (cdr cell))))
                                   (nreverse records))))
                (and templates (cons "Templates" (nreverse templates)))
                (and menus (cons "Menus" (nreverse menus)))))))


;;;; Index function

(defun odoo-imenu--odoo-index ()
  "Return the Odoo part of the imenu index for this buffer's kind."
  (pcase odoo-buffer-kind
    ('tour (let ((tours (odoo-imenu--tour-index)))
             (and tours (list (cons "Tours" tours)))))
    ('hoot (let ((tests (odoo-imenu--hoot-entries (odoo-js-hoot-blocks))))
             (and tests (list (cons "Tests" tests)))))
    ('data-xml (odoo-imenu--xml-index))))

(defmacro odoo-imenu--safely (what &rest body)
  "Run BODY; on error, report WHAT failed and return nil."
  (declare (indent 1) (debug t))
  `(condition-case err
       (progn ,@body)
     (error (message "odoo-imenu: %s failed: %s" ,what (error-message-string err))
            nil)))

(defun odoo-imenu-create-index ()
  "Return the imenu index: the Odoo index, extra expressions, then the mode's.
The Odoo index is the kind's own (tours, tests, data XML), then in
JavaScript files the classes, patches, arrow functions and registry
additions.  Each part is computed independently; a failing part is
reported and left out."
  (append
   (odoo-imenu--safely "Odoo index" (odoo-imenu--odoo-index))
   (when (memq odoo-buffer-kind '(js tour hoot))
     (odoo-imenu--safely "JavaScript index" (odoo-imenu--js-index)))
   (when odoo-imenu-extra-expressions
     (odoo-imenu--safely "extra expressions"
       (let ((imenu-generic-expression odoo-imenu-extra-expressions))
         (imenu-default-create-index-function))))
   (when odoo-imenu--previous-function
     ;; Modes without an index of their own (e.g. nxml-mode) signal here.
     (ignore-errors (funcall odoo-imenu--previous-function)))))

(defun odoo-imenu-setup (enable)
  "Install the Odoo imenu index in this buffer if ENABLE, else remove it.
Idempotent, as required by `odoo-mode-setup-functions'."
  (if enable
      (unless (eq imenu-create-index-function #'odoo-imenu-create-index)
        (setq-local odoo-imenu--previous-function imenu-create-index-function)
        (setq-local imenu-create-index-function #'odoo-imenu-create-index))
    (when (eq imenu-create-index-function #'odoo-imenu-create-index)
      (setq-local imenu-create-index-function odoo-imenu--previous-function))
    (kill-local-variable 'odoo-imenu--previous-function))
  (setq imenu--index-alist nil))

(odoo-mode-register 'js #'odoo-imenu-setup)
(odoo-mode-register 'tour #'odoo-imenu-setup)
(odoo-mode-register 'hoot #'odoo-imenu-setup)
(odoo-mode-register 'data-xml #'odoo-imenu-setup)

(provide 'odoo-imenu)

;;; odoo-imenu.el ends here
