;;; odoo-imenu-test.el --- Tests for odoo-imenu.el -*- lexical-binding: t -*-

;;; Commentary:

;; The imenu index of tours, Hoot tests and data XML, how it combines
;; with the major mode's own index, and setup/teardown.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-imenu)

(defconst odoo-imenu-test--mod
  (expand-file-name "fixtures/odoo-20.1/addons/fixture_mod/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The fixture module of the 20.1 fake checkout.")

(defmacro odoo-imenu-test--visiting (rel &rest body)
  "Visit REL in the fixture module with `odoo-global-mode' on, run BODY."
  (declare (indent 1))
  `(let ((buf nil))
     (unwind-protect
         (progn
           (odoo-global-mode 1)
           (setq buf (find-file-noselect (expand-file-name ,rel odoo-imenu-test--mod)))
           (with-current-buffer buf ,@body))
       (odoo-global-mode -1)
       (when buf (kill-buffer buf)))))

(defun odoo-imenu-test--names (alist)
  "Return ALIST's entry names, recursively, without positions."
  (mapcar (lambda (e) (if (imenu--subalist-p e)
                          (cons (car e) (odoo-imenu-test--names (cdr e)))
                        (car e)))
          alist))

(ert-deftest odoo-imenu-test-tour ()
  (odoo-imenu-test--visiting "static/tests/tours/fixture_tour.js"
    (should (eq imenu-create-index-function #'odoo-imenu-create-index))
    (should (equal (car (odoo-imenu-test--names (funcall imenu-create-index-function)))
                   '("Tours" ("fixture_tour" "*tour*"
                              "1. .o_app[data-menu-xmlid='fixture_mod.fixture_menu_root']"
                              "2. .o_form_view"))))))

(ert-deftest odoo-imenu-test-hoot ()
  (odoo-imenu-test--visiting "static/tests/fixture.test.js"
    (should (equal (car (odoo-imenu-test--names (funcall imenu-create-index-function)))
                   '("Tests" ("fixture suite" "*describe*" "first test" "one-line test")
                     "top-level test")))))

(ert-deftest odoo-imenu-test-frontend-js ()
  ;; Methods count only directly in a body: not in strings, comments or
  ;; nested objects, and not calls in method bodies.
  (odoo-imenu-test--visiting "static/src/fixture_component.js"
    (should (eq odoo-buffer-kind 'js))
    (should (equal (odoo-imenu-test--names (funcall imenu-create-index-function))
                   '("double" "fetchAll"
                     ("FixtureComponent" "*class*" "setup" "get title" "load" "compare"
                      "#secret")
                     ("patch FormController" "*patch*" "setup" "onSave")
                     ("patch FormController (static)" "*patch*" "extra")
                     ("Registry" "actions: fixture_action" "services: fixture_service"
                      "fields: fixture_field")
                     ;; js-mode's own index.
                     "helper")))))

(ert-deftest odoo-imenu-test-data-xml ()
  (odoo-imenu-test--visiting "views/views.xml"
    (should (equal (odoo-imenu-test--names (funcall imenu-create-index-function))
                   '(("Records" ("ir.ui.view" "fixture_model_view_form"))
                     ("Menus" "fixture_menu_root"))))))

(ert-deftest odoo-imenu-test-xml-skips-comments-and-any-attribute-order ()
  (with-temp-buffer
    (insert "<odoo>
  <!-- <record id=\"commented\" model=\"x\"/> -->
  <record model='res.partner' id='p1'><field name=\"name\">A</field></record>
  <template id=\"tmpl\" inherit_id=\"web.layout\"/>
  <record id=\"p2\" model=\"res.partner\"/>
</odoo>")
    (should (equal (odoo-imenu-test--names (odoo-imenu--xml-index))
                   '(("Records" ("res.partner" "p1" "p2"))
                     ("Templates" "tmpl"))))))

(ert-deftest odoo-imenu-test-keeps-mode-index ()
  (odoo-imenu-test--visiting "static/tests/tours/fixture_tour.js"
    (let ((odoo-imenu--previous-function (lambda () '(("fn" . 1)))))
      (should (equal (odoo-imenu-test--names (funcall imenu-create-index-function))
                     '(("Tours" ("fixture_tour" "*tour*"
                                 "1. .o_app[data-menu-xmlid='fixture_mod.fixture_menu_root']"
                                 "2. .o_form_view"))
                       "fn"))))))

(ert-deftest odoo-imenu-test-failing-parts-are-isolated ()
  (odoo-imenu-test--visiting "static/tests/tours/fixture_tour.js"
    (let ((odoo-imenu--previous-function (lambda () (error "Mode index broke")))
          (inhibit-message t))
      (cl-letf (((symbol-function 'odoo-js-tours) (lambda () (error "Parser broke"))))
        (should-not (funcall imenu-create-index-function))))))

(ert-deftest odoo-imenu-test-extra-expressions ()
  (odoo-imenu-test--visiting "static/tests/tours/fixture_tour.js"
    (let ((odoo-imenu-extra-expressions '(("Imports" "^import .* from \"\\([^\"]+\\)\"" 1))))
      (should (member '("Imports" "@web/core/registry")
                      (odoo-imenu-test--names (funcall imenu-create-index-function)))))))

(ert-deftest odoo-imenu-test-teardown-restores-index-function ()
  (odoo-imenu-test--visiting "static/tests/tours/fixture_tour.js"
    (let ((previous odoo-imenu--previous-function))
      (should previous)
      (odoo-mode -1)
      (should (eq imenu-create-index-function previous))
      (should-not (local-variable-p 'odoo-imenu--previous-function)))))

(provide 'odoo-imenu-test)

;;; odoo-imenu-test.el ends here
