;;; odoo-dispatch-test.el --- Tests for odoo-dispatch.el -*- lexical-binding: t -*-

;;; Commentary:

;; The menu header: what it shows for each kind of file, and that a
;; failing part never keeps the menu from opening.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-run)
(require 'odoo-test)
(require 'odoo-ls)
(require 'odoo-dispatch)

(defconst odoo-dispatch-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this test file.")

(defmacro odoo-dispatch-test--in (rel search &rest body)
  "Run BODY visiting REL of the 20.1 fixture module, after SEARCH."
  (declare (indent 2))
  `(let ((buf (find-file-noselect
               (expand-file-name (concat "fixtures/odoo-20.1/addons/fixture_mod/" ,rel)
                                 odoo-dispatch-test--dir)))
         (odoo-database-name "devdb")
         (odoo-test-database-name "testdb"))
     (unwind-protect
         (with-current-buffer buf
           (goto-char (point-min))
           (search-forward ,search)
           ,@body)
       (kill-buffer buf))))

(defun odoo-dispatch-test--lines ()
  "Return the header lines, without text properties."
  (split-string (substring-no-properties (odoo-dispatch--header)) "\n"))

(ert-deftest odoo-dispatch-test-header-python ()
  (odoo-dispatch-test--in "tests/test_fixture.py" "test_create"
    (let ((lines (odoo-dispatch-test--lines)))
      (should (string-match-p "\\`Checkout  20\\.1  .*fixtures/odoo-20\\.1/\\'" (nth 0 lines)))
      (should (equal (seq-take (cdr lines) 4)
                     '("Module    fixture_mod  (test)"
                       "Database  devdb  tests: testdb"
                       "At point  /fixture_mod:TestFixture.test_create"
                       "Running   none"))))))

(ert-deftest odoo-dispatch-test-header-language-server ()
  (odoo-dispatch-test--in "tests/test_fixture.py" "test_create"
    (let ((ready nil))
      (cl-letf (((symbol-function 'odoo-ls-current-server) (lambda () nil)))
        (should (member "Language  odoo-ls not running" (odoo-dispatch-test--lines))))
      (cl-letf (((symbol-function 'odoo-ls-current-server) (lambda () 'server))
                ((symbol-function 'slot-value) (lambda (_obj _slot) ready)))
        (should (member "Language  odoo-ls indexing…" (odoo-dispatch-test--lines)))
        (setq ready t)
        (should (member "Language  odoo-ls ready" (odoo-dispatch-test--lines)))))))

(ert-deftest odoo-dispatch-test-header-tour-does-not-search ()
  (odoo-dispatch-test--in "static/tests/tours/fixture_tour.js" ".o_form_view"
    (cl-letf (((symbol-function 'odoo-test-tour-callers)
               (lambda (&rest _) (error "Searched"))))
      (should (member "At point  tests starting fixture_tour" (odoo-dispatch-test--lines))))))

(ert-deftest odoo-dispatch-test-header-same-database ()
  (odoo-dispatch-test--in "tests/test_fixture.py" "test_create"
    (let ((odoo-test-database-name nil))
      (should (member "Database  devdb" (odoo-dispatch-test--lines))))))

(ert-deftest odoo-dispatch-test-header-isolates-errors ()
  (odoo-dispatch-test--in "tests/test_fixture.py" "test_create"
    (cl-letf (((symbol-function 'odoo-version) (lambda (&rest _) (error "Version broke"))))
      (let ((lines (odoo-dispatch-test--lines)))
        (should (equal (car lines) "Checkout  Version broke"))
        (should (equal (nth 1 lines) "Module    fixture_mod  (test)"))))))

(ert-deftest odoo-dispatch-test-header-outside-odoo ()
  (with-temp-buffer
    (let ((default-directory "/") (odoo-repositories nil) (odoo-database-name nil)
          (odoo-test-database-name nil) (odoo-test--session-database nil))
      (let ((lines (odoo-dispatch-test--lines)))
        (should (equal (nth 0 lines) "Checkout  none found; see `odoo-repositories'"))
        (should (equal (nth 1 lines) "Module    none"))
        (should (equal (nth 2 lines)
                       "Database  Odoo's configuration  tests: asked on the first run"))
        (setq odoo-test--session-database "asked")
        (should (equal (nth 2 (odoo-dispatch-test--lines))
                       "Database  Odoo's configuration  tests: asked"))
        (should (equal (nth 3 lines) "At point  Not in an Odoo module"))))))

(ert-deftest odoo-dispatch-test-header-running ()
  (let ((a (generate-new-buffer "*odoo: a*"))
        (b (generate-new-buffer "*odoo: b*")))
    (unwind-protect
        (cl-letf (((symbol-function 'odoo-run-live-buffers) (lambda () (list a b)))
                  ((symbol-function 'odoo-run-ports)
                   (lambda (buf) (and (eq buf b) '(8070 8071)))))
          (with-temp-buffer
            (should (member "Running   *odoo: a*, *odoo: b* (port 8070)"
                            (odoo-dispatch-test--lines)))))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest odoo-dispatch-test-menu-opens ()
  (odoo-dispatch-test--in "tests/test_fixture.py" "test_create"
    (switch-to-buffer (current-buffer))
    ;; Without a command loop, quitting leaves transient's keymap in
    ;; place; restore it so later tests don't type into the menu.
    (let ((overriding-terminal-local-map overriding-terminal-local-map))
      (unwind-protect
          (progn
            (odoo-dispatch)
            (with-current-buffer " *transient*"
              (goto-char (point-min))
              (should (search-forward "At point  /fixture_mod:TestFixture.test_create" nil t))
              (should (search-forward "t Test at point" nil t))
              ;; A layer has a group only when it is loaded.
              (goto-char (point-min))
              (should (eq (and (search-forward "Language server" nil t) t)
                          (featurep 'odoo-ls)))))
        (transient-quit-all)))))

(provide 'odoo-dispatch-test)

;;; odoo-dispatch-test.el ends here
