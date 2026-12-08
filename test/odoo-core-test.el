;;; odoo-core-test.el --- Tests for odoo-core.el -*- lexical-binding: t -*-

;;; Commentary:

;; Detection against the fake checkouts in test/fixtures.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-core)

(defconst odoo-core-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory
                                 (or load-file-name buffer-file-name)))
  "Directory of the fake Odoo checkouts.")

(defun odoo-core-test--path (version &optional rel)
  "Return REL inside the fixture checkout of VERSION, e.g. \"20.1\"."
  (let ((root (concat odoo-core-test--fixtures "odoo-" version "/")))
    (if rel (expand-file-name rel root) root)))

(defun odoo-core-test--mod (version rel)
  "Return REL inside fixture_mod of the fixture checkout of VERSION."
  (odoo-core-test--path version (concat "addons/fixture_mod/" rel)))

(ert-deftest odoo-core-test-root ()
  (should (equal (odoo-root (odoo-core-test--mod "20.1" "models/fixture_model.py"))
                 (odoo-core-test--path "20.1")))
  (should (equal (odoo-root (odoo-core-test--path "19.0"))
                 (odoo-core-test--path "19.0")))
  (should-not (odoo-root odoo-core-test--fixtures)))

(ert-deftest odoo-core-test-repositories ()
  (let* ((ent-file (concat odoo-core-test--fixtures "enterprise-20.1/fixture_ent/tests/test_ent.py"))
         (odoo-repositories nil))
    ;; Alone, a sibling enterprise checkout has no root, and nothing to search.
    (should-not (odoo-root ent-file))
    (should-error (odoo-search-directories ent-file) :type 'user-error)
    (should (equal (odoo-search-directories (odoo-core-test--mod "20.1" "__manifest__.py"))
                   (list (odoo-core-test--path "20.1"))))
    (setq odoo-repositories (list (concat odoo-core-test--fixtures "enterprise-20.1")
                                  (concat odoo-core-test--fixtures "odoo-20.1")))
    ;; Listed with the community checkout, it belongs to it.
    (should (equal (odoo-root ent-file) (odoo-core-test--path "20.1")))
    (should (equal (odoo-version (odoo-root ent-file)) '(20 1)))
    (should (equal (odoo-search-directories ent-file)
                   (list (concat odoo-core-test--fixtures "enterprise-20.1/")
                         (odoo-core-test--path "20.1"))))
    ;; Files outside every listed repository still have no root.
    (should-not (odoo-root (concat odoo-core-test--fixtures "README")))
    ;; A file of another checkout searches its own, not the listed ones.
    (should (equal (odoo-search-directories (odoo-core-test--mod "19.0" "__manifest__.py"))
                   (list (odoo-core-test--path "19.0"))))))

(ert-deftest odoo-core-test-module ()
  (let ((file (odoo-core-test--mod "20.0" "static/tests/tours/fixture_tour.js")))
    (should (equal (odoo-module-root file)
                   (file-name-as-directory (odoo-core-test--mod "20.0" ""))))
    (should (equal (odoo-module-name file) "fixture_mod")))
  (should-not (odoo-module-root (odoo-core-test--path "20.0" "odoo/release.py")))
  (should-not (odoo-module-name (odoo-core-test--path "20.0"))))

(ert-deftest odoo-core-test-default-file ()
  (let ((default-directory (odoo-core-test--mod "19.0" "models/")))
    (with-temp-buffer
      (should (equal (odoo-module-name) "fixture_mod"))
      (should (equal (odoo-root) (odoo-core-test--path "19.0"))))))

(ert-deftest odoo-core-test-version ()
  (should (equal (odoo-version (odoo-core-test--path "19.0")) '(19 0)))
  (should (equal (odoo-version (odoo-core-test--path "20.0")) '(20 0)))
  (should (equal (odoo-version (odoo-core-test--path "20.1")) '(20 1)))
  (should-not (odoo-version odoo-core-test--fixtures)))

(ert-deftest odoo-core-test-parse-version ()
  (should (equal (odoo--parse-version "x\nversion_info = (18, 0, 0, FINAL, 0, '')\n")
                 '(18 0)))
  (should (equal (odoo--parse-version "version_info = ('saas~18', 4, 0, FINAL, 0, '')")
                 '(18 4)))
  (should-not (odoo--parse-version "# version_info = (1, 2)")))

(ert-deftest odoo-core-test-convention ()
  (should (eq (odoo-convention :constraint '(18 0)) 'sql-constraints))
  ;; saas versions: models.Constraint from saas-18.1.
  (should (eq (odoo-convention :constraint '(18 1)) 'models))
  (should (eq (odoo-convention :constraint '(18 4)) 'models))
  (should (eq (odoo-convention :constraint '(19 0)) 'models))
  (should (eq (odoo-convention :constraint '(20 1)) 'models))
  (let ((default-directory (odoo-core-test--path "20.0")))
    (with-temp-buffer
      (should (eq (odoo-convention :constraint) 'models))))
  (let ((default-directory odoo-core-test--fixtures))
    (with-temp-buffer
      (should-error (odoo-convention :constraint) :type 'user-error))))

(ert-deftest odoo-core-test-convention-old-version ()
  (let ((odoo--warned-versions nil)
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (should (eq (odoo-convention :constraint '(17 0)) 'sql-constraints))
      (should (eq (odoo-convention :constraint '(17 5)) 'sql-constraints))
      (should (eq (odoo-convention :constraint '(16 0)) 'sql-constraints)))
    (should (= (length warnings) 2))
    (should (string-match-p "Odoo 17 is older than 18.0" (cadr warnings)))))

(ert-deftest odoo-core-test-file-kind ()
  (dolist (case '(("__manifest__.py" . manifest)
                  ("__init__.py" . python)
                  ("models/fixture_model.py" . python)
                  ("tests/test_fixture.py" . test)
                  ("tests/__init__.py" . python)
                  ("migrations/1.1/pre-migrate.py" . migration)
                  ("migrations/1.1/tests/test_migration.py" . test)
                  ("upgrades/1.2/post-x.py" . migration)
                  ("static/tests/tours/fixture_tour.js" . tour)
                  ("static/src/js/tours/onboarding.js" . tour)
                  ("static/tests/tour/x.js" . tour)
                  ("static/tests/fixture.test.js" . hoot)
                  ("static/src/thing.js" . js)
                  ("static/src/thing.xml" . xml)
                  ("views/views.xml" . data-xml)
                  ("security/ir.access.csv" . access-csv)
                  ("security/ir.model.access.csv" . access-csv)
                  ("README.md" . nil)))
    (should (equal (cons (car case) (odoo-file-kind (odoo-core-test--mod "20.1" (car case))))
                   case)))
  ;; Outside modules: the framework's Python files only.
  (should (eq (odoo-file-kind (odoo-core-test--path "20.1" "odoo/release.py")) 'framework))
  (should (eq (odoo-file-kind (odoo-core-test--path "20.1" "odoo/orm/environments.py"))
              'framework))
  (should-not (odoo-file-kind (odoo-core-test--path "20.1" "odoo-bin")))
  (should-not (odoo-file-kind (odoo-core-test--path "20.1" "setup.py")))
  (should-not (odoo-file-kind (odoo-core-test--path "20.1" "odoo/thing.xml")))
  (should-not (odoo-file-kind (concat odoo-core-test--fixtures "odoo/x.py")))
  ;; Upgrade paths: every Python file under a directory holding base/0.0.0.
  (let ((path (concat odoo-core-test--fixtures "upgrade/migrations/")))
    (should (equal (odoo-upgrade-path (concat path "fixture_mod/1.1/pre-migrate.py")) path))
    (dolist (rel '("base/0.0.0/end-base.py" "fixture_mod/1.1/pre-migrate.py"
                   "fixture_mod/tests/test_upgrade.py"))
      (should (eq (odoo-file-kind (concat path rel)) 'upgrade)))
    (should-not (odoo-file-kind (concat path "fixture_mod/1.1/notes.txt")))
    (should-not (odoo-upgrade-path (odoo-core-test--mod "20.1" "migrations/1.1/pre-migrate.py")))))

;;;; Module graph

(defmacro odoo-core-test--with-checkout (version-info modules &rest body)
  "Run BODY in a temporary checkout of VERSION-INFO with MODULES.
VERSION-INFO is the text of `version_info'.  MODULES are (PATH . TEXT):
a manifest TEXT at PATH/__manifest__.py.  `default-directory' is the
checkout during BODY."
  (declare (indent 2))
  `(let* ((root (file-name-as-directory (make-temp-file "odoo-core-test" t)))
          (default-directory root)
          (odoo-repositories nil))
     (unwind-protect
         (progn
           (make-directory "odoo" t)
           (write-region "" nil "odoo-bin")
           (write-region (format "version_info = %s\n" ,version-info) nil "odoo/release.py")
           (pcase-dolist (`(,path . ,text) ,modules)
             (make-directory path t)
             (write-region text nil (expand-file-name "__manifest__.py" path)))
           ,@body)
       (delete-directory root t))))

(ert-deftest odoo-core-test-manifest-depends ()
  (should (equal (odoo--manifest-depends "{'name': 'x', 'depends': ['a', \"b\"]}")
                 '("a" "b")))
  ;; Over several lines, with comments (also commented-out entries), or a tuple.
  (should (equal (odoo--manifest-depends "{\n    'depends': [\n        'a',  # why\n        # 'off',\n        'b',\n    ],\n}")
                 '("a" "b")))
  (should (equal (odoo--manifest-depends "{\"depends\": ('a',)}") '("a")))
  ;; A commented-out key doesn't count.
  (should (equal (odoo--manifest-depends "{\n    # 'depends': ['old'],\n    'depends': ['new'],\n}")
                 '("new")))
  (should-not (odoo--manifest-depends "{'name': 'x'}"))
  (should-not (odoo--manifest-depends "{'depends': []}")))

(defconst odoo-core-test--graph-modules
  '(("odoo/addons/base" . "{'name': 'Base'}")
    ("odoo/addons/base/tests/nested" . "{'depends': ['base']}")
    ("addons/a_lone" . "{'depends': []}")
    ("addons/web" . "{'depends': ['base']}")
    ("addons/mail" . "{'depends': ['web']}")
    ("addons/sale" . "{'depends': ['mail', 'web']}")
    ("addons/test_sale" . "{'depends': ['sale']}")
    ("addons/zz" . "{'depends': ['web']}")
    ("addons/cycle_a" . "{'depends': ['cycle_b']}")
    ("addons/cycle_b" . "{'depends': ['cycle_a']}")
    ("addons/ghost" . "{'depends': ['missing', 'web']}")
    ("enterprise/sale" . "{'depends': ['base']}")
    ("enterprise/sale_ent" . "{'depends': ['sale']}"))
  "Modules of the temporary checkouts, as (PATH . MANIFEST).")

(defun odoo-core-test--graph-setup ()
  "Make the `enterprise' directory of the temporary checkout a git repository."
  (make-directory "enterprise/.git" t))

(ert-deftest odoo-core-test-module-graph ()
  (odoo-core-test--with-checkout "(20, 1, 0, FINAL, 0, '')" odoo-core-test--graph-modules
    (odoo-core-test--graph-setup)
    (let ((graph (odoo-module-graph)))
      ;; Only modules directly in addons directories; the first `sale' wins.
      (should (equal (sort (hash-table-keys (odoo-module-graph-directories graph)))
                     '("a_lone" "base" "cycle_a" "cycle_b" "ghost" "mail" "sale"
                       "sale_ent" "test_sale" "web" "zz")))
      (should (equal (odoo-module-directory graph "sale") (expand-file-name "addons/sale/")))
      (should (equal (odoo-module-directory graph "sale_ent")
                     (expand-file-name "enterprise/sale_ent/")))
      ;; Implicit base, but not for base itself.
      (should (equal (odoo-module-depends graph "a_lone") '("base")))
      (should-not (odoo-module-depends graph "base"))
      ;; Load order: base first, then depth and name; a test_ module right
      ;; after its last dependency; missing modules last.
      (should (equal (odoo-module-order graph '("nope" "zz" "test_sale" "sale" "mail"
                                                "web" "a_lone" "base"))
                     '("base" "a_lone" "web" "mail" "zz" "sale" "test_sale" "nope")))
      (should (equal (odoo-module-dependencies graph "sale_ent")
                     '("base" "web" "mail" "sale")))
      ;; Missing dependencies are left out; cycles end.
      (should (equal (odoo-module-dependencies graph "ghost") '("base" "web")))
      (should (equal (odoo-module-dependencies graph "cycle_a") '("cycle_b")))
      (should (equal (odoo-module-order graph '("cycle_b" "cycle_a")) '("cycle_a" "cycle_b")))
      ;; Reverse dependencies, direct or all.
      (should (equal (odoo-module-dependents graph "web") '("ghost" "mail" "zz" "sale")))
      (should (equal (odoo-module-dependents graph "mail") '("sale")))
      (should (equal (odoo-module-dependents graph "mail" t) '("sale" "test_sale" "sale_ent")))
      (should-not (odoo-module-dependents graph "sale_ent" t))
      (should (equal (odoo-module-dependents graph "cycle_a" t) '("cycle_b")))
      ;; Problems: missing dependencies, modules hidden by a same-named one.
      (should (equal (odoo-module-missing-depends graph "ghost") '("missing")))
      (should-not (odoo-module-missing-depends graph "sale"))
      (should (equal (odoo-module-shadowed graph "sale") (list (expand-file-name "enterprise/sale/"))))
      (should-not (odoo-module-shadowed graph "mail")))))

(ert-deftest odoo-core-test-module-graph-older-conventions ()
  ;; 18.0: no implicit base, so a module without dependencies sorts with
  ;; base by name; no rule for test_ modules.
  (odoo-core-test--with-checkout "(18, 0, 0, FINAL, 0, '')" odoo-core-test--graph-modules
    (let ((graph (odoo-module-graph)))
      (should-not (odoo-module-depends graph "a_lone"))
      (should (equal (odoo-module-order graph '("test_sale" "zz" "sale" "a_lone" "base"))
                     '("a_lone" "base" "zz" "sale" "test_sale")))))
  ;; saas-18.2: implicit base, still no rule for test_ modules.
  (odoo-core-test--with-checkout "('saas~18', 2, 0, FINAL, 0, '')" odoo-core-test--graph-modules
    (let ((graph (odoo-module-graph)))
      (should (equal (odoo-module-depends graph "a_lone") '("base")))
      (should (equal (odoo-module-order graph '("test_sale" "zz" "sale" "a_lone" "base"))
                     '("base" "a_lone" "zz" "sale" "test_sale"))))))

(ert-deftest odoo-core-test-module-graph-fixtures ()
  ;; The sibling enterprise checkout, listed with the community one.
  (let* ((odoo-repositories (list (concat odoo-core-test--fixtures "enterprise-20.1")
                                  (odoo-core-test--path "20.1")))
         (graph (odoo-module-graph (odoo-core-test--mod "20.1" "__manifest__.py"))))
    (should (equal (odoo-module-depends graph "fixture_ent") '("fixture_mod")))
    (should (equal (odoo-module-dependencies graph "fixture_ent") '("fixture_mod")))))

(provide 'odoo-core-test)

;;; odoo-core-test.el ends here
