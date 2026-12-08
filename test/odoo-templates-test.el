;;; odoo-templates-test.el --- Tests for odoo-templates.el -*- lexical-binding: t -*-

;;; Commentary:

;; File templates, the auto-insert entry, `odoo-new-module', and the
;; snippets.  The snippet tests need yasnippet on the load path (`make
;; test EXTRA_LOAD_PATH=...'); without it they are skipped.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-templates)

(defconst odoo-templates-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this test file.")

(defun odoo-templates-test--module (version &optional rel)
  "Return REL inside the fixture module of Odoo VERSION, a string like \"20.1\"."
  (expand-file-name (concat "fixtures/odoo-" version "/addons/fixture_mod/" rel)
                    odoo-templates-test--dir))

(defmacro odoo-templates-test--with-checkout (version &rest body)
  "Run BODY with `root' bound to a temporary Odoo checkout of VERSION.
VERSION is a string like \"19, 0\" for `version_info'."
  (declare (indent 1))
  `(let ((root (file-name-as-directory (make-temp-file "odoo-templates-" t))))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "odoo" root))
           (write-region "" nil (expand-file-name "odoo-bin" root))
           (write-region (format "version_info = (%s, 0, 'final', 0, '')\n" ,version)
                         nil (expand-file-name "odoo/release.py" root))
           (make-directory (expand-file-name "addons" root))
           ,@body)
       (dolist (buf (buffer-list))
         (when (and (buffer-file-name buf) (string-prefix-p root (buffer-file-name buf)))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory root t))))

;; `odoo-mode' starts only from `odoo-global-mode'.
(defmacro odoo-templates-test--with-global (&rest body)
  "Run BODY with `odoo-global-mode' on, restoring its state afterwards."
  `(let ((was-on (bound-and-true-p odoo-global-mode)))
     (unwind-protect
         (progn (odoo-global-mode 1) ,@body)
       (odoo-global-mode (if was-on 1 -1)))))

(ert-deftest odoo-templates-test-file-content ()
  (progn
    (let ((content (lambda (rel) (odoo-templates-file-content
                                  (odoo-templates-test--module "20.1" rel)))))
      (should (equal (funcall content "models/sale_order_line.py")
                     "from odoo import fields, models


class SaleOrderLine(models.Model):
    _name = 'sale.order.line'
    _description = 'Sale Order Line'
"))
      (should (string-prefix-p "from odoo.tests import TransactionCase\n\n\nclass TestFlow(TransactionCase):"
                               (funcall content "tests/test_flow.py")))
      (should (equal (funcall content "migrations/1.1/pre-x.py")
                     "def migrate(cr, version):\n    pass\n"))
      ;; Upgrade scripts too, but not the other files of an upgrade path.
      (let ((upgrade (expand-file-name "fixtures/upgrade/migrations/fixture_mod/1.1/"
                                       odoo-templates-test--dir)))
        (should (equal (odoo-templates-file-content (concat upgrade "post-new.py"))
                       "def migrate(cr, version):\n    pass\n"))
        (should (string-match-p odoo-templates--auto-insert-regexp
                                (concat upgrade "post-new.py")))
        (should-not (odoo-templates-file-content (concat upgrade "helper.py"))))
      (should (string-match-p "add(\"my_tour\", {"
                              (funcall content "static/tests/tours/my_tour.js")))
      (should (string-prefix-p "import { describe, expect, test }"
                               (funcall content "static/tests/a.test.js")))
      (should (equal (funcall content "security/ir.access.csv")
                     "id,name,model_id,group_id/id,operation,domain\n"))
      (should (string-match-p "\\`id,name,model_id:id,group_id:id,perm_read"
                              (funcall content "security/ir.model.access.csv")))
      (should (string-match-p "\\`<\\?xml.*\n<odoo>\n</odoo>\n\\'"
                              (funcall content "views/new_views.xml")))
      ;; Nothing for files that take no template.
      (should-not (funcall content "models/__init__.py"))
      (should-not (funcall content "static/src/thing.js"))
      (should-not (odoo-templates-file-content "/tmp/elsewhere/tests/test_x.py"))
      ;; A manifest needs no module around it.
      (cl-letf (((symbol-function 'odoo-templates-license) (lambda (_) "LGPL-3")))
        (should (equal (odoo-templates-file-content "/tmp/new/my_mod/__manifest__.py")
                       "{
    'name': 'My Mod',
    'version': '1.0',
    'depends': ['base'],
    'data': [],
    'author': 'Odoo S.A.',
    'license': 'LGPL-3',
}
"))))))

(ert-deftest odoo-templates-test-auto-insert ()
  (let ((auto-insert-alist (cons (cons "/test_[^/]*\\.py\\'" (lambda () (insert "OTHER")))
                                 auto-insert-alist))
        (auto-insert-query nil)
        (was-on (bound-and-true-p auto-insert-mode))
        (odoo-global-was-on (bound-and-true-p odoo-global-mode)))
    (unwind-protect
        (odoo-templates-test--with-checkout "20"
          (auto-insert-mode 1)
          (odoo-global-mode 1)
          (should (eq (car auto-insert-alist) odoo-templates--auto-insert-entry))
          (make-directory (expand-file-name "addons/m/tests" root) t)
          (write-region "{}\n" nil (expand-file-name "addons/m/__manifest__.py" root))
          (let ((visit (lambda (rel)
                         (with-current-buffer (find-file-noselect (expand-file-name rel root))
                           (buffer-string)))))
            (should (string-match-p "class TestA(TransactionCase)"
                                    (funcall visit "addons/m/tests/test_a.py")))
            (make-directory (expand-file-name "addons/new" root))
            (should (string-prefix-p "{\n    'name': 'New'"
                                     (funcall visit "addons/new/__manifest__.py")))
            ;; Not in a module: the other entries decide.
            (make-directory (expand-file-name "elsewhere/tests" root) t)
            (should (equal (funcall visit "elsewhere/tests/test_b.py") "OTHER")))
          (odoo-global-mode -1)
          (should-not (member odoo-templates--auto-insert-entry auto-insert-alist)))
      (auto-insert-mode (if was-on 1 -1))
      (odoo-global-mode (if odoo-global-was-on 1 -1)))))

(defun odoo-templates-test--read (file)
  "Return the contents of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest odoo-templates-test-license ()
  (skip-unless (executable-find "git"))
  (let ((dir (make-temp-file "odoo-templates-" t)))
    (unwind-protect
        (let ((default-directory dir))
          (should (equal (odoo-templates-license dir) "LGPL-3"))
          (call-process "git" nil nil nil "init" "-q")
          (should (equal (odoo-templates-license dir) "LGPL-3"))
          (dolist (case '(("git@github.com:odoo/enterprise.git" . "OEEL-1")
                          ("https://github.com/odoo/industry" . "OEEL-1")
                          ("git@github.com:odoo/odoo.git" . "LGPL-3")
                          ("git@github.com:me/not-enterprise.git" . "LGPL-3")))
            (call-process "git" nil nil nil "config" "remote.origin.url" (car case))
            (should (equal (odoo-templates-license dir) (cdr case)))))
      (delete-directory dir t))))

(ert-deftest odoo-templates-test-new-module ()
  (odoo-templates-test--with-checkout "20"
    (let ((addons (expand-file-name "addons" root)))
      (cl-letf (((symbol-function 'odoo-templates-license) (lambda (_) "OEEL-1")))
        (odoo-new-module "my_mod" addons))
      (let ((module (expand-file-name "my_mod/" addons)))
        (should (equal buffer-file-name (expand-file-name "__manifest__.py" module)))
        (should (equal (buffer-string) (odoo-templates-manifest "my_mod" "OEEL-1")))
        (dolist (dir '("views" "security" "static"))
          (should (file-directory-p (expand-file-name dir module)))
          (should-not (directory-files (expand-file-name dir module) nil "\\`[^.]")))
        (should (equal (odoo-templates-test--read (expand-file-name "__init__.py" module))
                       "from . import models\n"))
        (should (equal (odoo-templates-test--read (expand-file-name "models/__init__.py" module))
                       "")))
      (should-error (odoo-new-module "my_mod" addons) :type 'user-error)
      (should-error (odoo-new-module "My-Mod" addons) :type 'user-error))))

(ert-deftest odoo-templates-test-new-model ()
  (odoo-templates-test--with-checkout "20"
    (let ((module (expand-file-name "addons/m/" root)))
      (make-directory module t)
      (write-region "{}\n" nil (expand-file-name "__manifest__.py" module))
      ;; An __init__.py without a final newline nor `models' yet.
      (write-region "from . import controllers" nil (expand-file-name "__init__.py" module))
      (let ((default-directory module))
        (odoo-new-model "sale.order.line")
        (should (equal buffer-file-name (expand-file-name "models/sale_order_line.py" module)))
        (should (equal (buffer-string) (odoo-templates-model "sale.order.line")))
        (should (string-match-p "class SaleOrderLine(models.Model):\n    _name = 'sale.order.line'"
                                (buffer-string)))
        (odoo-new-model "res.partner")
        (should-error (odoo-new-model "res.partner") :type 'user-error)
        (should-error (odoo-new-model "Res.Partner") :type 'user-error))
      (should (equal (odoo-templates-test--read (expand-file-name "models/__init__.py" module))
                     "from . import sale_order_line\nfrom . import res_partner\n"))
      (should (equal (odoo-templates-test--read (expand-file-name "__init__.py" module))
                     "from . import controllers\nfrom . import models\n"))))
  (with-temp-buffer
    (let ((default-directory "/"))
      (should-error (odoo-new-model "a.b") :type 'user-error))))

(ert-deftest odoo-templates-test-new-model-imports ()
  (odoo-templates-test--with-checkout "20"
    (let ((module (expand-file-name "addons/m/" root)))
      (make-directory (expand-file-name "models" module) t)
      (write-region "{}\n" nil (expand-file-name "__manifest__.py" module))
      ;; `models' already imported along with another name: not again.
      (write-region "from . import controllers, models\n" nil
                    (expand-file-name "__init__.py" module))
      (write-region "from . import a\n" nil (expand-file-name "models/__init__.py" module))
      ;; models/__init__.py open with unsaved changes: edited, left unsaved.
      (let ((init (find-file-noselect (expand-file-name "models/__init__.py" module))))
        (with-current-buffer init
          (goto-char (point-max))
          (insert "# mine\n"))
        (let ((default-directory module)
              (inhibit-message t))
          (odoo-new-model "x.y"))
        (with-current-buffer init
          (should (buffer-modified-p))
          (should (equal (buffer-string) "from . import a\n# mine\nfrom . import x_y\n"))))
      (should (equal (odoo-templates-test--read (expand-file-name "models/__init__.py" module))
                     "from . import a\n"))
      (should (equal (odoo-templates-test--read (expand-file-name "__init__.py" module))
                     "from . import controllers, models\n")))))

(ert-deftest odoo-templates-test-no-yasnippet ()
  (cl-letf (((symbol-function 'odoo-templates-yasnippet-p) #'ignore))
    (let ((odoo-templates--warned nil))
      (with-temp-buffer
        (setq-local odoo-buffer-kind 'python)
        (odoo-templates--setup t)
        (should odoo-templates--warned)
        ;; A buffer of a kind without snippets says nothing.
        (setq odoo-templates--warned nil)
        (setq-local odoo-buffer-kind 'xml)
        (odoo-templates--setup t)
        (should-not odoo-templates--warned)))))

(defun odoo-templates-test--expand (key)
  "Insert KEY at the end of the buffer, expand it and return what was inserted."
  (goto-char (point-max))
  (insert "\n")
  (let ((start (point)))
    (insert key)
    (yas-expand)
    (yas-exit-all-snippets)
    (buffer-substring-no-properties start (point-max))))

(ert-deftest odoo-templates-test-snippets-load ()
  (skip-unless (require 'yasnippet nil t))
  (let ((yas-snippet-dirs nil))
    (odoo-templates--load-snippets)
    (let ((count 0))
      (dolist (table '(odoo-python odoo-xml odoo-js odoo-csv))
        (maphash (lambda (_k v) (setq count (+ count (hash-table-count v))))
                 (yas--table-hash (gethash table yas--tables))))
      (should (= count 53)))))

(ert-deftest odoo-templates-test-snippets-python ()
  (skip-unless (require 'yasnippet nil t))
  (odoo-templates-test--with-global
   (let ((yas-snippet-dirs nil)
         (buf (find-file-noselect (odoo-templates-test--module "20.1" "models/fixture_model.py"))))
     (unwind-protect
         (with-current-buffer buf
           (should (memq 'odoo-python yas--extra-modes))
           (should yas-minor-mode)
           (should (string-prefix-p "_name_unique = models.Constraint("
                                    (odoo-templates-test--expand "oconstraint")))
           (cl-letf (((symbol-function 'odoo-convention)
                      (lambda (&rest _) 'sql-constraints)))
             (should (string-prefix-p "_sql_constraints = ["
                                      (odoo-templates-test--expand "oconstraint"))))
           (should (equal (odoo-templates-test--expand "om2o")
                          "partner_id = fields.Many2one('res.partner')"))
           ;; Relative indentation is kept in python-mode.
           (should (string-match-p "\n    for record in self:\n        record.name = False"
                                   (odoo-templates-test--expand "ocompute")))
           ;; No XML snippets in Python.
           (should (equal (odoo-templates-test--expand "oform") "oform")))
       (with-current-buffer buf (set-buffer-modified-p nil))
       (kill-buffer buf))
     ;; Python outside Odoo gets none.
     (with-temp-buffer
       (python-mode)
       (yas-minor-mode 1)
       (should (equal (odoo-templates-test--expand "omodel") "omodel"))))))

(ert-deftest odoo-templates-test-snippets-csv ()
  (skip-unless (require 'yasnippet nil t))
  (odoo-templates-test--with-global
   (let ((yas-snippet-dirs nil))
     (dolist (case '(("ir.access.csv" . ",model.name,base.group_user,cru,")
                     ("ir.model.access.csv" . ",model_model_name,base.group_user,1,1,1,0")))
       (odoo-templates-test--with-checkout "20"
         (make-directory (expand-file-name "addons/m/security" root) t)
         (write-region "{}\n" nil (expand-file-name "addons/m/__manifest__.py" root))
         (with-current-buffer (find-file-noselect
                               (expand-file-name (concat "addons/m/security/" (car case)) root))
           (should (string-suffix-p (cdr case) (odoo-templates-test--expand "oaccess")))))))))

(ert-deftest odoo-templates-test-record-menu ()
  (skip-unless (require 'yasnippet nil t))
  (with-temp-buffer
    (should-error (odoo-insert-record) :type 'user-error))
  (odoo-templates-test--with-global
   (let ((yas-snippet-dirs nil)
         (buf (find-file-noselect (odoo-templates-test--module "20.1" "views/views.xml"))))
     (unwind-protect
         (with-current-buffer buf
           (odoo-templates--load-snippets)
           ;; Every entry of the menu names an existing snippet.
           (dolist (name '("form view" "list view" "search view" "kanban view"
                           "graph view" "pivot view" "calendar view" "inherited view"
                           "window action" "server action" "report action" "menuitem"
                           "scheduled action" "group" "record"))
             (should (yas-lookup-snippet name 'odoo-xml t)))
           ;; Inserted on a blank line inside <odoo>, indented like a record.
           (goto-char (point-min))
           (search-forward "<menuitem")
           (end-of-line)
           (insert "\n")
           (odoo-templates--insert-xml "group")
           (yas-exit-all-snippets)
           (should (string-match-p
                    "\n    <record id=\"group_name\" model=\"res.groups\">\n        <field name=\"name\">Name</field>\n    </record>\n</odoo>"
                    (buffer-string)))
           ;; The menu opens (see odoo-dispatch-test-menu-opens for the binding).
           (switch-to-buffer buf)
           (let ((overriding-terminal-local-map overriding-terminal-local-map))
             (unwind-protect
                 (progn
                   (odoo-insert-record)
                   (with-current-buffer " *transient*"
                     (goto-char (point-min))
                     (should (search-forward "View (ir.ui.view)" nil t))
                     (should (search-forward "G group (res.groups)" nil t))))
               (transient-quit-all))))
       (with-current-buffer buf (set-buffer-modified-p nil))
       (kill-buffer buf)))))

(provide 'odoo-templates-test)

;;; odoo-templates-test.el ends here
