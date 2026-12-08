;;; odoo-templates.el --- Snippets, file templates and module generator -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el (optional):
;;
;; - yasnippet snippets for Odoo code, keys starting with `o' (`omodel',
;;   `om2o', `oform', `otour', ...).  They live in the snippet tables
;;   `odoo-python', `odoo-xml', `odoo-js' and `odoo-csv', turned on as
;;   extra modes in `odoo-mode' buffers of the matching kind only.
;;   yasnippet is optional: it is looked up when an Odoo buffer is set
;;   up, never at load time.
;; - File templates: static text for a new manifest, model, test,
;;   migration or upgrade script, tour, Hoot test, access CSV or data
;;   XML file.  They
;;   fill a new empty file through Emacs's `auto-insert-mode', which
;;   you turn on yourself; `odoo-global-mode' adds the entry to
;;   `auto-insert-alist'.  No yasnippet needed.
;; - `odoo-insert-record' offers a menu of data XML records (views,
;;   actions, menuitem, cron, group) and inserts the chosen snippet.
;; - `odoo-new-module' creates a module's basic layout, `odoo-new-model' a
;;   model file and its imports.

;;; Code:

(require 'autoinsert)
(require 'transient)
(require 'odoo-core)
(require 'odoo-mode)

(defvar yas-snippet-dirs)
(declare-function yas-load-directory "yasnippet" (top-level-dir &optional use-jit interactive))
(declare-function yas-activate-extra-mode "yasnippet" (mode))
(declare-function yas-deactivate-extra-mode "yasnippet" (mode))
(declare-function yas-minor-mode "yasnippet" (&optional arg))
(declare-function yas-lookup-snippet "yasnippet" (name &optional mode noerror))
(declare-function yas-expand-snippet "yasnippet" (snippet &optional start end expand-env))

(defconst odoo-templates-snippets-directory
  (expand-file-name "snippets" (file-name-directory
                                (or load-file-name buffer-file-name)))
  "Directory holding this package's yasnippet snippets.")


;;;; File templates

(defun odoo-templates--words (file)
  "Return the words of FILE's base name, split at underscores."
  (split-string (file-name-base file) "_" t))

(defun odoo-templates--class-name (file)
  "Return a Python class name made of FILE's base name: a_b.py → AB."
  (mapconcat #'capitalize (odoo-templates--words file)))

(defun odoo-templates--py-string (string)
  "Return STRING as a single-quoted Python string literal."
  (concat "'" (replace-regexp-in-string "['\\]" "\\\\\\&" string) "'"))

(defun odoo-templates-license (directory)
  "Return the license of new modules in DIRECTORY.
`OEEL-1' if the `origin' remote of DIRECTORY's git repository is the
enterprise or industry one, `LGPL-3' otherwise."
  (let ((url (and (executable-find "git")
                  (car (process-lines-ignore-status
                        "git" "-C" (expand-file-name directory)
                        "config" "--get" "remote.origin.url")))))
    (if (and url (string-match-p "/\\(?:enterprise\\|industry\\)\\(?:\\.git\\)?/?\\'" url))
        "OEEL-1"
      "LGPL-3")))

(defun odoo-templates-manifest (module license)
  "Return the text of a `__manifest__.py' for MODULE under LICENSE."
  (concat "{\n"
          "    'name': " (odoo-templates--py-string
                            (mapconcat #'capitalize (split-string module "_" t) " "))
          ",\n"
          "    'version': '1.0',\n"
          "    'depends': ['base'],\n"
          "    'data': [],\n"
          "    'author': 'Odoo S.A.',\n"
          "    'license': " (odoo-templates--py-string license) ",\n"
          "}\n"))

(defun odoo-templates-model (model)
  "Return the text of a Python file defining MODEL, a name like `stock.move'."
  (let ((words (split-string model "[._]" t)))
    (concat "from odoo import fields, models\n\n\n"
            "class " (mapconcat #'capitalize words) "(models.Model):\n"
            "    _name = " (odoo-templates--py-string model) "\n"
            "    _description = " (odoo-templates--py-string
                                    (mapconcat #'capitalize words " "))
            "\n")))

(defun odoo-templates-access-csv-header (file)
  "Return the header line of the access CSV FILE, decided by its name."
  (if (equal (file-name-nondirectory file) "ir.access.csv")
      "id,name,model_id,group_id/id,operation,domain\n"
    "id,name,model_id:id,group_id:id,perm_read,perm_write,perm_create,perm_unlink\n"))

(defun odoo-templates--template-kind (file)
  "Return the kind of file template FILE takes, or nil.
One of `manifest', `model', `test', `migration', `tour', `hoot',
`access-csv' and `data-xml'.  A manifest needs no module around it,
since it is what makes one.  An upgrade script, named `pre-', `post-'
or `end-*.py' in an upgrade path, takes the `migration' template."
  (if (equal (file-name-nondirectory file) "__manifest__.py")
      'manifest
    (pcase (odoo-file-kind file)
      ('python (and (string-match-p "/models/[^_/][^/]*\\.py\\'" file) 'model))
      ('upgrade (and (string-match-p "/\\(?:pre\\|post\\|end\\)-[^/]*\\.py\\'" file)
                     'migration))
      ((and kind (or 'test 'migration 'tour 'hoot 'access-csv 'data-xml)) kind))))

(defun odoo-templates-file-content (file)
  "Return the template text for a new FILE, or nil if it takes none."
  (pcase (odoo-templates--template-kind file)
    ('manifest
     (let ((dir (file-name-directory file)))
       (odoo-templates-manifest (file-name-nondirectory (directory-file-name dir))
                                (odoo-templates-license dir))))
    ('model (odoo-templates-model (string-join (odoo-templates--words file) ".")))
    ('test
     (concat "from odoo.tests import TransactionCase\n\n\n"
             "class " (odoo-templates--class-name file) "(TransactionCase):\n\n"
             "    @classmethod\n"
             "    def setUpClass(cls):\n"
             "        super().setUpClass()\n"))
    ('migration "def migrate(cr, version):\n    pass\n")
    ('tour
     (concat "import { registry } from \"@web/core/registry\";\n\n"
             "registry.category(\"web_tour.tours\").add(\""
             (file-name-base file) "\", {\n"
             "    steps: () => [\n"
             "    ],\n"
             "});\n"))
    ('hoot "import { describe, expect, test } from \"@odoo/hoot\";\n\n")
    ('access-csv (odoo-templates-access-csv-header file))
    ('data-xml "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n<odoo>\n</odoo>\n")))


;;;; auto-insert

(defconst odoo-templates--auto-insert-regexp
  (rx "/" (or "__manifest__.py"
              (seq "models/" (not (any "_/")) (* (not "/")) ".py")
              (seq "tests/" (* (+ (not "/")) "/") "test_" (* (not "/")) ".py")
              (seq (or "migrations" "upgrades") "/" (+ (not "/")) "/" (+ (not "/")) ".py")
              (seq (or "pre" "post" "end") "-" (* (not "/")) ".py")
              (seq "static/" (* (+ (not "/")) "/") "tour" (? "s") "/" (+ (not "/")) ".js")
              (seq "static/" (* (+ (not "/")) "/") (+ (not "/")) ".test.js")
              (seq "security/ir" (? ".model") ".access.csv")
              (seq (or "data" "demo" "views" "security" "report" "wizard")
                   "/" (+ (not "/")) ".xml"))
      eos)
  "Regexp matching the names of files that may take a file template.
`odoo-templates-auto-insert' makes the final decision.")

(defconst odoo-templates--auto-insert-entry
  (cons (cons odoo-templates--auto-insert-regexp "Odoo file")
        #'odoo-templates-auto-insert)
  "The entry `odoo-global-mode' adds to `auto-insert-alist'.")

(defun odoo-templates-auto-insert ()
  "Insert the template of the current buffer's new file, if it takes one.
The action of the `auto-insert-alist' entry added by `odoo-global-mode'.
A file that takes none, such as one outside Odoo whose name looks like
an Odoo file's, gets what the other entries of `auto-insert-alist'
give it instead."
  (if-let* ((text (odoo-templates-file-content buffer-file-name)))
      (insert text)
    (let ((auto-insert-alist (remove odoo-templates--auto-insert-entry
                                     auto-insert-alist)))
      (auto-insert))))

(defun odoo-templates--global-setup ()
  "Add or remove our `auto-insert-alist' entry, following `odoo-global-mode'."
  (if (bound-and-true-p odoo-global-mode)
      (add-to-list 'auto-insert-alist odoo-templates--auto-insert-entry)
    (setq auto-insert-alist (delete odoo-templates--auto-insert-entry
                                    auto-insert-alist))))

(add-hook 'odoo-global-mode-hook #'odoo-templates--global-setup)
;; Loaded after the global mode was turned on: its entry applies now.
(when (bound-and-true-p odoo-global-mode)
  (odoo-templates--global-setup))


;;;; Snippets

(defconst odoo-templates--snippet-tables
  '((python . odoo-python) (test . odoo-python) (migration . odoo-python)
    (manifest . odoo-python)
    (data-xml . odoo-xml)
    (js . odoo-js) (tour . odoo-js) (hoot . odoo-js)
    (access-csv . odoo-csv))
  "Map a file kind to the snippet table turned on in its buffers.")

(defvar odoo-templates--warned nil
  "Non-nil once the missing yasnippet has been reported.")

(defun odoo-templates-yasnippet-p ()
  "Return non-nil if yasnippet is available."
  (require 'yasnippet nil t))

(defun odoo-templates--load-snippets ()
  "Load our snippets, unless `yas-snippet-dirs' already has them.
The directory is appended to `yas-snippet-dirs', so `yas-reload-all'
keeps them."
  (unless (member odoo-templates-snippets-directory yas-snippet-dirs)
    (add-to-list 'yas-snippet-dirs odoo-templates-snippets-directory t)
    (yas-load-directory odoo-templates-snippets-directory)))

(defun odoo-templates--setup (enable)
  "Turn this buffer's Odoo snippet table on, or off if ENABLE is nil.
Enabling also turns on `yas-minor-mode', without which no snippet
expands; disabling leaves it on."
  (when-let* ((table (alist-get odoo-buffer-kind odoo-templates--snippet-tables)))
    (cond
     ((odoo-templates-yasnippet-p)
      (if enable
          (progn
            (odoo-templates--load-snippets)
            (yas-activate-extra-mode table)
            (yas-minor-mode 1))
        (yas-deactivate-extra-mode table)))
     ((and enable (not odoo-templates--warned))
      (setq odoo-templates--warned t)
      (message "odoo-templates: yasnippet not found, so no snippets; \
file templates still work")))))

(odoo-mode-register t #'odoo-templates--setup)


;;;; New module and model

(defun odoo-templates--default-addons-directory ()
  "Return the addons directory holding the current module, or nil."
  (when-let* ((module (odoo-module-root)))
    (file-name-directory (directory-file-name module))))

;;;###autoload
(defun odoo-new-module (name directory)
  "Create a new Odoo module NAME inside addons DIRECTORY, then visit its manifest.
The module gets `__init__.py', `__manifest__.py' and
`models/__init__.py', plus empty `views/', `security/' and `static/'
directories to remove if unneeded.  The manifest's license follows
`odoo-templates-license'."
  (interactive
   (let ((dir (read-directory-name "Addons directory: "
                                   (odoo-templates--default-addons-directory)
                                   nil t)))
     (list (read-string "Module technical name: ") dir)))
  (unless (let ((case-fold-search nil)) (string-match-p "\\`[a-z_][a-z0-9_]*\\'" name))
    (user-error "Not a module name: %S (lowercase letters, digits and _)" name))
  (let ((module (file-name-as-directory (expand-file-name name directory))))
    (when (file-exists-p module)
      (user-error "%s already exists" module))
    (make-directory (expand-file-name "models" module) t)
    (dolist (file (list (cons "__init__.py" "from . import models\n")
                        (cons "models/__init__.py" "")
                        (cons "__manifest__.py"
                              (odoo-templates-manifest
                               name (odoo-templates-license directory)))))
      (write-region (cdr file) nil (expand-file-name (car file) module)
                    nil 'silent nil 'excl))
    (dolist (dir '("views" "security" "static"))
      (make-directory (expand-file-name dir module)))
    (find-file (expand-file-name "__manifest__.py" module))
    (message "Created module %s" module)))

(defun odoo-templates--add-import (init name)
  "Append `from . import NAME' to the `__init__.py' file INIT, unless there.
NAME counts as there in any `from . import' line naming it, such as
`from . import controllers, models'.  INIT is edited in its buffer, so
one already visiting it is used.  It is saved, unless it had unsaved
changes before: those are the user's to save."
  (with-current-buffer (find-file-noselect init)
    (let ((modified (buffer-modified-p)))
      (save-excursion
        (goto-char (point-min))
        (unless (re-search-forward
                 (concat "^from[ \t]+\\.[ \t]+import[ \t].*\\_<"
                         (regexp-quote name) "\\_>")
                 nil t)
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert "from . import " name "\n")
          (if modified
              (message "Added `from . import %s' to %s, not saved" name init)
            (save-buffer)))))))

;;;###autoload
(defun odoo-new-model (model)
  "Create a file defining MODEL in the current module, then visit it.
MODEL is a name like `stock.move'; the file is `models/stock_move.py'.
It is imported from `models/__init__.py', and `models' from the
module's `__init__.py', where those lines are missing."
  (interactive (progn (unless (odoo-module-root) (user-error "Not in an Odoo module"))
                      (list (read-string "Model name (e.g. stock.move): "))))
  (unless (let ((case-fold-search nil)) (string-match-p "\\`[a-z][a-z0-9_]*\\(?:\\.[a-z0-9_]+\\)*\\'" model))
    (user-error "Not a model name: %S (like stock.move)" model))
  (let* ((module (or (odoo-module-root) (user-error "Not in an Odoo module")))
         (name (string-replace "." "_" model))
         (file (expand-file-name (concat "models/" name ".py") module)))
    (when (file-exists-p file)
      (user-error "%s already exists" file))
    (make-directory (file-name-directory file) t)
    (write-region (odoo-templates-model model) nil file nil 'silent nil 'excl)
    (odoo-templates--add-import (expand-file-name "models/__init__.py" module) name)
    (odoo-templates--add-import (expand-file-name "__init__.py" module) "models")
    (find-file file)
    (goto-char (point-max))
    (message "Created %s" file)))

;;;; Record menu

(defun odoo-templates--insert-xml (name)
  "Expand the `odoo-xml' snippet named NAME at point.
On a blank line, the line is indented first, so the snippet lines up."
  (when (string-blank-p (buffer-substring (line-beginning-position)
                                          (line-end-position)))
    (indent-according-to-mode))
  (yas-expand-snippet (yas-lookup-snippet name 'odoo-xml)))

(transient-define-prefix odoo-templates--record-menu ()
  "Insert a data XML record from a snippet."
  ["Insert record"
   ["View (ir.ui.view)"
    ("f" "form" (lambda () (interactive) (odoo-templates--insert-xml "form view")))
    ("l" "list" (lambda () (interactive) (odoo-templates--insert-xml "list view")))
    ("s" "search" (lambda () (interactive) (odoo-templates--insert-xml "search view")))
    ("k" "kanban" (lambda () (interactive) (odoo-templates--insert-xml "kanban view")))
    ("g" "graph" (lambda () (interactive) (odoo-templates--insert-xml "graph view")))
    ("p" "pivot" (lambda () (interactive) (odoo-templates--insert-xml "pivot view")))
    ("c" "calendar" (lambda () (interactive) (odoo-templates--insert-xml "calendar view")))
    ("i" "inherited (xpath)" (lambda () (interactive) (odoo-templates--insert-xml "inherited view")))]
   ["Action"
    ("a" "window (act_window)" (lambda () (interactive) (odoo-templates--insert-xml "window action")))
    ("x" "server action" (lambda () (interactive) (odoo-templates--insert-xml "server action")))
    ("r" "report" (lambda () (interactive) (odoo-templates--insert-xml "report action")))]
   ["Other"
    ("m" "menuitem" (lambda () (interactive) (odoo-templates--insert-xml "menuitem")))
    ("C" "cron (ir.cron)" (lambda () (interactive) (odoo-templates--insert-xml "scheduled action")))
    ("G" "group (res.groups)" (lambda () (interactive) (odoo-templates--insert-xml "group")))
    ("R" "generic record" (lambda () (interactive) (odoo-templates--insert-xml "record")))]])

;;;###autoload
(defun odoo-insert-record ()
  "Choose a kind of data XML record from a menu and insert its snippet.
Only in data XML files of Odoo modules, and only with yasnippet."
  (interactive)
  (unless (eq (bound-and-true-p odoo-buffer-kind) 'data-xml)
    (user-error "Not in an Odoo data XML file"))
  (unless (odoo-templates-yasnippet-p)
    (user-error "Inserting records needs yasnippet"))
  (odoo-templates--load-snippets)
  (transient-setup 'odoo-templates--record-menu))

(keymap-set odoo-command-map "N" #'odoo-new-module)
(keymap-set odoo-command-map "M" #'odoo-new-model)
(keymap-set odoo-command-map "i" #'odoo-insert-record)

(provide 'odoo-templates)

;;; odoo-templates.el ends here
