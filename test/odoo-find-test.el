;;; odoo-find-test.el --- Tests for odoo-find.el -*- lexical-binding: t -*-

;;; Commentary:

;; Names collected from the fixture checkout (plain grep: it is not a git
;; repository of its own) and from a temporary git repository, the
;; candidates and their annotations, and the actions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-find)

(defconst odoo-find-test--root
  (expand-file-name "fixtures/odoo-20.1/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The 20.1 fake checkout.")

(defun odoo-find-test--summary (locations)
  "Return (KIND NAME CONTEXT FILE-NAME LINE) for LOCATIONS, sorted."
  (sort (mapcar (lambda (l) (list (plist-get l :kind) (plist-get l :name)
                                  (plist-get l :context)
                                  (file-name-nondirectory (plist-get l :file))
                                  (plist-get l :line)))
                locations)
        (lambda (a b) (string< (format "%S" a) (format "%S" b)))))

(ert-deftest odoo-find-test-locations-from-grep ()
  (should (equal (odoo-find-test--summary (odoo-find-locations (list odoo-find-test--root)))
                 (odoo-find-test--summary
                  (list
                   '(:kind class :name "TestFixture" :context "fixture_mod" :file "test_fixture.py" :line 4)
                   '(:kind class :name "TestFixtureTour" :context "fixture_mod" :file "test_fixture.py" :line 14)
                   '(:kind class :name "TestFixtureTourMore" :context "fixture_mod" :file "test_fixture.py" :line 20)
                   '(:kind method :name "test_create" :context "TestFixture · fixture_mod" :file "test_fixture.py" :line 6)
                   '(:kind method :name "test_other" :context "TestFixture · fixture_mod" :file "test_fixture.py" :line 9)
                   '(:kind method :name "test_tour" :context "TestFixtureTour · fixture_mod" :file "test_fixture.py" :line 16)
                   '(:kind method :name "test_tour_multiline" :context "TestFixtureTourMore · fixture_mod" :file "test_fixture.py" :line 22)
                   '(:kind method :name "test_not_a_call" :context "TestFixtureTourMore · fixture_mod" :file "test_fixture.py" :line 28)
                   '(:kind tour :name "fixture_tour" :context "fixture_mod" :file "fixture_tour.js" :line 3)
                   '(:kind hoot :name "fixture suite" :context "describe · fixture.test.js" :file "fixture.test.js" :line 5)
                   '(:kind hoot :name "first test" :context "test · fixture.test.js" :file "fixture.test.js" :line 6)
                   '(:kind hoot :name "one-line test" :context "test · fixture.test.js" :file "fixture.test.js" :line 9)
                   '(:kind hoot :name "top-level test" :context "test · fixture.test.js" :file "fixture.test.js" :line 12))))))

(ert-deftest odoo-find-test-locations-from-git ()
  (skip-unless (executable-find "git"))
  (let ((repo (file-name-as-directory (make-temp-file "odoo-find-test" t))))
    (unwind-protect
        (let ((default-directory repo))
          (make-directory "mod_a/tests" t)
          (make-directory "mod_a/static/tests/tours" t)
          (write-region "class TestA(TransactionCase):\n    def test_a(self):\n        pass\n"
                        nil "mod_a/tests/test_a.py")
          ;; The tour name is not on the registration line: parsed instead.
          (write-region "registry\n    .category(\"web_tour.tours\")\n    .add(\"split_tour\", {\n        steps: () => [],\n    });\n"
                        nil "mod_a/static/tests/tours/split.js")
          (write-region "class TestUntracked:\n    def test_u(self): pass\n" nil "mod_a/tests/test_untracked.py")
          (call-process "git" nil nil nil "init" "-q")
          (call-process "git" nil nil nil "add" "mod_a/tests/test_a.py"
                        "mod_a/static/tests/tours/split.js")
          (should (equal (mapcar (lambda (l) (list (plist-get l :kind) (plist-get l :name)
                                                   (plist-get l :line)))
                                 (odoo-find-locations (list repo)))
                         '((class "TestA" 1) (method "test_a" 2) (tour "split_tour" 2)))))
      (delete-directory repo t))))

(ert-deftest odoo-find-test-candidates-are-unique ()
  (let* ((same (list :kind 'method :name "test_01" :context "TestX · m" :file "/a.py" :line 1))
         (table (odoo-find--candidates (list same (plist-put (copy-sequence same) :line 9)))))
    (should (equal (sort (mapcar #'substring-no-properties (hash-table-keys table)) #'string<)
                   '("test_01  TestX · m" "test_01  TestX · m <2>")))))

(defmacro odoo-find-test--with-candidates (&rest body)
  "Run BODY with the candidates of the fixture checkout."
  (declare (indent 0))
  `(let ((odoo-repositories nil)
         (default-directory odoo-find-test--root)
         (odoo-find--candidates nil))
     (setq odoo-find--candidates
           (odoo-find--candidates (odoo-find-locations (list odoo-find-test--root))))
     ,@body))

(ert-deftest odoo-find-test-completion ()
  (odoo-find-test--with-candidates
    (should (equal (odoo-find--table "" nil 'metadata)
                   '(metadata (category . odoo-test)
                              (annotation-function . odoo-find--annotate))))
    ;; Substring matching, as `odoo-find-read' sets up for the category.
    (let ((completion-category-defaults
           (cons '(odoo-test (styles substring basic)) completion-category-defaults)))
      (let ((all (completion-all-completions "tour_multi" #'odoo-find--table nil 10
                                             '(metadata (category . odoo-test)))))
        (setcdr (last all) nil)         ; Drop the base size.
        (should (equal (mapcar #'substring-no-properties all)
                       '("test_tour_multiline  TestFixtureTourMore · fixture_mod")))))
    (should (string-match-p "\\`method +.*test_fixture\\.py:22\\'"
                            (string-trim (substring-no-properties
                                          (odoo-find--annotate
                                           "test_tour_multiline  TestFixtureTourMore · fixture_mod")))))))

(ert-deftest odoo-find-test-visit-run-and-copy ()
  (odoo-find-test--with-candidates
    (let ((candidate "test_other  TestFixture · fixture_mod")
          (ran nil))
      (unwind-protect
          (progn
            (save-window-excursion
              (odoo-find-visit candidate)
              (should (equal (file-name-nondirectory buffer-file-name) "test_fixture.py"))
              (should (looking-at-p "def test_other")))
            ;; Run: what `odoo-test-dwim' resolves at that test.
            (cl-letf (((symbol-function 'odoo-test-dwim)
                       (lambda (&rest _) (setq ran (odoo-test-target 'point)))))
              (odoo-find-run candidate))
            (should (equal (plist-get ran :tags) '("/fixture_mod:TestFixture.test_other")))
            ;; A tour started by two tests: as with `odoo-test-dwim', choose one.
            (let ((kill-ring nil) (inhibit-message t))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt choices &rest _)
                           (car (seq-find (lambda (c) (string-match-p "multiline" (car c)))
                                          choices)))))
                (odoo-find-copy-tags "fixture_tour  fixture_mod"))
              (should (equal (car kill-ring)
                             "/fixture_mod:TestFixtureTourMore.test_tour_multiline")))
            ;; A one-line Hoot test: its line ends past the call, still the test.
            (let ((kill-ring nil) (inhibit-message t))
              (odoo-find-copy-tags "one-line test  test · fixture.test.js")
              (should (equal (car kill-ring)
                             ":WebSuite.test_unit_desktop[@fixture_mod/fixture/fixture suite/one-line test]")))
            (should-error (odoo-find-visit "no such test") :type 'user-error))
        (dolist (buf (buffer-list))
          (when (and (buffer-file-name buf)
                     (string-prefix-p odoo-find-test--root (buffer-file-name buf)))
            (kill-buffer buf)))))))

(defvar embark-keymap-alist)

(ert-deftest odoo-find-test-embark-follows-global-mode ()
  ;; `features' and `after-load-alist' aren't special: `let' won't do.
  (dlet ((features (cons 'embark features))
         (after-load-alist (copy-tree after-load-alist))
         (embark-keymap-alist (list '(file . embark-file-map)))
         (odoo-global-mode t))
    (odoo-find--global-setup)
    (odoo-find--global-setup)
    (should (equal embark-keymap-alist
                   '((odoo-test . odoo-find-embark-map) (file . embark-file-map))))
    (setq odoo-global-mode nil)
    (odoo-find--global-setup)
    (should (equal embark-keymap-alist '((file . embark-file-map))))))

(ert-deftest odoo-find-test-embark-map ()
  (should (eq (keymap-lookup odoo-find-embark-map "r") #'odoo-find-run))
  (should (eq (keymap-lookup odoo-command-map "/") #'odoo-find-test)))

(ert-deftest odoo-find-test-model-locations ()
  (should (equal (odoo-find-test--summary
                  (odoo-find-model-locations (list odoo-find-test--root)))
                 (odoo-find-test--summary
                  (mapcar (pcase-lambda (`(,kind ,name ,model ,file ,line))
                            (list :kind kind :name name :context model
                                  :file file :line line))
                          '((defines "fixture_mod:FixtureModel" "fixture.model" "fixture_model.py" 4)
                            (defines "fixture_mod:XrefMixin" "fixture.mixin" "xref_models.py" 4)
                            ;; _inherit's list starts on the next line: still defines.
                            (defines "fixture_mod:XrefOrder" "fixture.order" "xref_models.py" 11)
                            (defines "fixture_mod:XrefOrderLine" "fixture.order.line" "xref_models.py" 24)
                            (extends "fixture_mod:XrefOrderExtension" "fixture.order" "xref_models.py" 32)
                            (defines "fixture_mod:XrefOther" "fixture.other" "xref_models.py" 38)))))))

(ert-deftest odoo-find-test-models-rules ()
  (let ((hits '(("/x/m/models/a.py" 1 "class A(models.Model):")
                ("/x/m/models/a.py" 2 "    _name = 'res.partner'")
                ("/x/m/models/a.py" 3 "    _inherit = ['res.partner', 'mail.thread']")
                ("/x/m/models/a.py" 5 "class B(models.Model):")
                ("/x/m/models/a.py" 6 "    _inherit = [\"sale.order\", 'mail.thread']")
                ("/x/m/models/a.py" 8 "class Plain:")
                ;; A new file ends the class of the last one.
                ("/x/m/models/b.py" 2 "    _name = 'not.mine'")
                ("/x/m/models/b.py" 4 "class C(models.TransientModel):")
                ("/x/m/models/b.py" 5 "    _inherit = 'mail.thread'")
                ("/x/m/models/b.py" 6 "    _name = \"c.wizard\""))))
    (should (equal (mapcar (lambda (l) (list (plist-get l :kind) (plist-get l :name)
                                             (plist-get l :context) (plist-get l :line)))
                           (odoo-find--models hits))
                   '((extends "?:A" "res.partner" 1)
                     (extends "?:B" "sale.order" 5)
                     (defines "?:C" "c.wizard" 4))))))

(ert-deftest odoo-find-test-model-sort ()
  (let ((odoo-find--candidates
         (odoo-find--candidates
          (list (list :kind 'extends :name "b:StockMove" :context "stock.move")
                (list :kind 'defines :name "stock:StockMoveLine" :context "stock.move.line")
                (list :kind 'extends :name "a:StockMove" :context "stock.move")
                (list :kind 'defines :name "stock:StockMove" :context "stock.move")))))
    (should (equal (mapcar (lambda (c) (car (split-string (substring-no-properties c))))
                           (odoo-find--sort-models (hash-table-keys odoo-find--candidates)))
                   '("stock:StockMove" "a:StockMove" "b:StockMove" "stock:StockMoveLine")))))

(ert-deftest odoo-find-test-model-at-point ()
  (dolist (case '(("self.env['stock.move']" "move" "stock.move")
                  ("<record model=\"ir.ui.view\">" "ui" "ir.ui.view")
                  ("fields.Many2one(\"res.partner\")" "partner" "res.partner")
                  ("<field name=\"res_model\">stock.move</field>" "stock.mo" "stock.move")
                  ("x = 'stock.move'" "x =" nil)
                  ("'Stock.Move'" "Move" nil)
                  ("'no_dot'" "dot" nil)))
    (with-temp-buffer
      (insert (car case))
      (goto-char (point-min))
      (search-forward (nth 1 case))
      (should (equal (odoo-find--model-at-point) (nth 2 case))))))

(ert-deftest odoo-find-test-model-visit ()
  (let ((odoo-repositories nil)
        (default-directory odoo-find-test--root)
        initial visited)
    (with-temp-buffer
      (insert "self.env['fixture.order']")
      (backward-char 3)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table _pred _req init &rest _)
                   (setq initial init)
                   (seq-find (lambda (c) (string-prefix-p "fixture_mod:XrefOrderExtension" c))
                             (all-completions "" table)))))
        (call-interactively #'odoo-find-model)
        ;; `with-temp-buffer' restores the buffer current before it.
        (setq visited (current-buffer))))
    (unwind-protect
        (with-current-buffer visited
          (should (equal initial "fixture.order"))
          (should (equal (file-name-nondirectory buffer-file-name) "xref_models.py"))
          (should (= (line-number-at-pos) 32)))
      (kill-buffer visited))))

(ert-deftest odoo-find-test-model-key ()
  (should (eq (keymap-lookup odoo-command-map "f") #'odoo-find-model)))

(provide 'odoo-find-test)

;;; odoo-find-test.el ends here
