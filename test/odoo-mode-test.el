;;; odoo-mode-test.el --- Tests for odoo-mode.el -*- lexical-binding: t -*-

;;; Commentary:

;; Registry and fault isolation of `odoo-mode'.  Detection is stubbed
;; with `cl-letf' so these tests do not depend on odoo-core.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-mode)

(defmacro odoo-mode-test--with-buffer (kind &rest body)
  "Run BODY in a temp buffer whose file kind is KIND, with an empty registry."
  (declare (indent 1))
  `(let ((odoo-mode-setup-functions nil))
     (cl-letf (((symbol-function 'odoo-file-kind) (lambda (&rest _) ,kind)))
       (with-temp-buffer
         ,@body))))

(ert-deftest odoo-mode-test-register-idempotent ()
  (let ((odoo-mode-setup-functions nil))
    (odoo-mode-register 'tour #'ignore)
    (odoo-mode-register 'tour #'ignore)
    (odoo-mode-register 'tour #'identity)
    (should (equal (odoo-mode--setup-functions 'tour) '(ignore identity)))))

(ert-deftest odoo-mode-test-generic-functions-run-first ()
  (let ((odoo-mode-setup-functions nil))
    (odoo-mode-register 'tour #'identity)
    (odoo-mode-register t #'ignore)
    (should (equal (odoo-mode--setup-functions 'tour) '(ignore identity)))
    (should (equal (odoo-mode--setup-functions 'hoot) '(ignore)))
    (should (equal (odoo-mode--setup-functions nil) '(ignore)))))

(ert-deftest odoo-mode-test-only-matching-kind-runs ()
  (odoo-mode-test--with-buffer 'tour
    (let (calls)
      (odoo-mode-register 'tour (lambda (on) (push (list 'tour on) calls)))
      (odoo-mode-register 'hoot (lambda (on) (push (list 'hoot on) calls)))
      (odoo-mode 1)
      (odoo-mode -1)
      (should (equal (nreverse calls) '((tour t) (tour nil)))))))

(ert-deftest odoo-mode-test-broken-feature-is-isolated ()
  (odoo-mode-test--with-buffer 'tour
    (let ((ran nil)
          (inhibit-message t))
      (odoo-mode-register 'tour (lambda (_) (error "Boom")))
      (odoo-mode-register 'tour (lambda (_) (setq ran t)))
      (odoo-mode 1)
      (should odoo-mode)
      (should ran)
      (should (= (length odoo-mode-setup-failures) 1))
      (should (equal (cdar odoo-mode-setup-failures) '(error "Boom"))))))

(ert-deftest odoo-mode-test-maybe-never-signals ()
  (cl-letf (((symbol-function 'odoo-module-root)
             (lambda (&rest _) (error "Detection broke"))))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/odoo-mode-test.py")
      (let ((inhibit-message t))
        (odoo-mode-maybe))
      (should-not odoo-mode)
      (setq buffer-file-name nil))))

(ert-deftest odoo-mode-test-maybe-ignores-non-file-buffers ()
  (cl-letf (((symbol-function 'odoo-module-root)
             (lambda (&rest _) (ert-fail "Should not be called"))))
    (with-temp-buffer
      (odoo-mode-maybe)
      (should-not odoo-mode))))


;;;; Against the fixtures

(defconst odoo-mode-test--mod
  (expand-file-name "fixtures/odoo-20.1/addons/fixture_mod/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The fixture module of the 20.1 fake checkout.")

(defmacro odoo-mode-test--visiting (rel &rest body)
  "Visit REL in the fixture module with `odoo-global-mode' on, run BODY."
  (declare (indent 1))
  `(let ((buf nil))
     (unwind-protect
         (progn
           (odoo-global-mode 1)
           (setq buf (find-file-noselect (expand-file-name ,rel odoo-mode-test--mod)))
           (with-current-buffer buf ,@body))
       (odoo-global-mode -1)
       (when buf (kill-buffer buf)))))

(ert-deftest odoo-mode-test-dired ()
  (let ((odoo-repositories nil))
    (unwind-protect
        (progn
          (odoo-global-mode 1)
          ;; Any directory of a checkout: a module, an addons directory.
          (dolist (dir (list odoo-mode-test--mod
                             (file-name-directory (directory-file-name odoo-mode-test--mod))))
            (let ((buf (dired-noselect dir)))
              (unwind-protect
                  (with-current-buffer buf
                    (should odoo-mode)
                    (should-not odoo-buffer-kind))
                (kill-buffer buf))))
          ;; Not outside one.
          (let ((buf (dired-noselect temporary-file-directory)))
            (unwind-protect
                (with-current-buffer buf (should-not odoo-mode))
              (kill-buffer buf))))
      (odoo-global-mode -1))))

(ert-deftest odoo-mode-test-buffer-kind-detects-tour-by-content ()
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "static/src/js/stray.js" odoo-mode-test--mod))
    (insert "import { registry } from \"@web/core/registry\";\n")
    (should (eq (odoo-mode--buffer-kind) 'js))
    (insert "registry.category(\"web_tour.tours\").add('stray_tour', {\n")
    (should (eq (odoo-mode--buffer-kind) 'tour))
    (setq buffer-file-name nil)))

(ert-deftest odoo-mode-test-buffer-kind-keeps-path-kind ()
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "static/tests/x.test.js" odoo-mode-test--mod))
    (insert "registry.category(\"web_tour.tours\").add('t', {\n")
    (should (eq (odoo-mode--buffer-kind) 'hoot))
    (setq buffer-file-name nil)))

(ert-deftest odoo-mode-test-global-mode-enables-in-modules ()
  (odoo-mode-test--visiting "tests/test_fixture.py"
    (should odoo-mode)
    (should (eq odoo-buffer-kind 'test)))
  (odoo-mode-test--visiting "../../odoo/release.py"
    (should odoo-mode)
    (should (eq odoo-buffer-kind 'framework)))
  (odoo-mode-test--visiting "../../../upgrade/migrations/fixture_mod/1.1/pre-migrate.py"
    (should odoo-mode)
    (should (eq odoo-buffer-kind 'upgrade)))
  (odoo-mode-test--visiting "../../ruff.toml"
    (should-not odoo-mode)))

(ert-deftest odoo-mode-test-global-mode-final-state-is-enabled ()
  (let ((calls nil)
        (odoo-mode-setup-functions nil))
    (odoo-mode-register t (lambda (on) (push on calls)))
    (odoo-mode-test--visiting "models/fixture_model.py"
      (should odoo-mode)
      ;; See `odoo-mode-setup-functions' for why there can be several calls.
      (should (eq (car calls) t)))))

(ert-deftest odoo-mode-test-csv-align-without-csv-mode ()
  (skip-when (featurep 'csv-mode))
  (let ((odoo-csv-align t))
    (odoo-mode-test--visiting "security/ir.access.csv"
      (should odoo-mode)
      (should (eq odoo-buffer-kind 'access-csv))
      (should-not odoo-mode-setup-failures))))

(ert-deftest odoo-mode-test-csv-align-with-csv-mode ()
  (skip-unless (require 'csv-mode nil t))
  (let ((odoo-csv-align t)
        (auto-mode-alist (cons '("\\.csv\\'" . csv-mode) auto-mode-alist)))
    (odoo-mode-test--visiting "security/ir.access.csv"
      (should (derived-mode-p 'csv-mode))
      (should csv-align-mode)
      (odoo-mode -1)
      (should-not csv-align-mode))))

(ert-deftest odoo-mode-test-csv-align-leaves-user-setting-alone ()
  (skip-unless (require 'csv-mode nil t))
  (let ((odoo-csv-align nil)
        (auto-mode-alist (cons '("\\.csv\\'" . csv-mode) auto-mode-alist)))
    (odoo-mode-test--visiting "security/ir.access.csv"
      (csv-align-mode 1)
      (odoo-mode -1)
      (should csv-align-mode))))

(provide 'odoo-mode-test)

;;; odoo-mode-test.el ends here
