;;; odoo-test-test.el --- Tests for odoo-test.el -*- lexical-binding: t -*-

;;; Commentary:

;; Test targets from the fixtures, tour <-> test lookup, and a full run
;; through test/fake-odoo-bin.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-test)

(defconst odoo-test-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this test file.")

(defun odoo-test-test--file (version rel)
  "Return REL in the fixture module of the fake checkout VERSION."
  (expand-file-name (concat "fixtures/odoo-" version "/addons/fixture_mod/" rel)
                    odoo-test-test--dir))

(defmacro odoo-test-test--in (version rel &rest body)
  "Run BODY visiting REL of fixture VERSION with `odoo-global-mode' on."
  (declare (indent 2))
  `(let ((buf nil))
     (unwind-protect
         (progn
           (odoo-global-mode 1)
           (setq buf (find-file-noselect (odoo-test-test--file ,version ,rel)))
           (with-current-buffer buf
             (goto-char (point-min))
             ,@body))
       (odoo-global-mode -1)
       (when buf (kill-buffer buf)))))

(defun odoo-test-test--tags (scope)
  "Return the tags of the target for SCOPE in the current buffer."
  (plist-get (odoo-test-target scope) :tags))


;;;; Python

(ert-deftest odoo-test-test-python-scopes ()
  (odoo-test-test--in "20.1" "tests/test_fixture.py"
    (search-forward "self.env['fixture.model']")
    (should (equal (odoo-test-test--tags 'point) '("/fixture_mod:TestFixture.test_create")))
    (should (equal (plist-get (odoo-test-target 'point) :modules) '("fixture_mod")))
    (search-forward "def test_other")
    (forward-line -1)
    (should (equal (odoo-test-test--tags 'point) '("/fixture_mod:TestFixture")))
    (goto-char (point-min))
    (should (equal (odoo-test-test--tags 'point)
                   '("/fixture_mod:TestFixture" "/fixture_mod:TestFixtureTour"
                     "/fixture_mod:TestFixtureTourMore")))
    (search-forward "test_create")
    (should (equal (odoo-test-test--tags 'file) (progn (goto-char (point-min))
                                                       (odoo-test-test--tags 'point))))
    (should (equal (odoo-test-test--tags 'module) '("/fixture_mod")))))

(ert-deftest odoo-test-test-python-non-test-method-widens ()
  (with-temp-buffer
    (insert "class TestX(TransactionCase):\n    def setUp(self):\n        pass  # HERE\n\n    def test_a(self):\n        pass\n")
    (python-mode)
    (search-backward "HERE")
    (should (equal (plist-get (odoo-test--python-target "m" 'point) :tags) '("/m:TestX")))))

(ert-deftest odoo-test-test-command ()
  (let ((odoo-executable-path nil) (odoo-executable-args nil) (odoo-python-executable nil)
        (odoo-test-extra-args '("--log-level=test"))
        (root (expand-file-name "fixtures/odoo-20.1/" odoo-test-test--dir)))
    ;; One -i and one -u: Odoo keeps only the last of each.
    (should (equal (cdr (odoo-test-command '(:tags ("/a:B" "/a:C") :modules ("a" "b")) "db" root))
                   '("-d" "db" "-i" "a,b" "-u" "a,b"
                     "--test-tags" "/a:B,/a:C" "--stop-after-init" "--workers=0" "--log-level=test")))
    (should (equal (cdr (odoo-test-command '(:tags (":W.t[@a/b]") :modules nil) nil root))
                   '("--test-tags" ":W.t[@a/b]" "--stop-after-init" "--workers=0" "--log-level=test")))))

(ert-deftest odoo-test-test-file-classes-include-inherited ()
  (with-temp-buffer
    (insert "class Base(TransactionCase):\n    def test_a(self):\n        pass\n\n"
            "class Inherits(Base):\n    pass\n")
    (python-mode)
    (setq buffer-file-name "/x/tests/test_a.py")
    (should (equal (plist-get (odoo-test--python-target "m" 'file) :tags)
                   '("/m:Base" "/m:Inherits")))))


;;;; Hoot

(ert-deftest odoo-test-test-hoot-scopes ()
  (odoo-test-test--in "20.1" "static/tests/fixture.test.js"
    (search-forward "expect(1)")
    (should (equal (odoo-test-test--tags 'point)
                   '(":WebSuite.test_unit_desktop[@fixture_mod/fixture/fixture suite/first test]")))
    ;; No -i/-u, which would leave out the Hoot suites of `web'; the
    ;; module is installed only when Hoot did not load the test.
    (should-not (plist-get (odoo-test-target 'point) :modules))
    (should (equal (plist-get (odoo-test-target 'point) :install) '("fixture_mod")))
    (search-forward "expect(true)")
    (should (equal (odoo-test-test--tags 'point)
                   '(":WebSuite.test_unit_desktop[@fixture_mod/fixture/top-level test]")))
    (goto-char (point-min))
    (should (equal (odoo-test-test--tags 'point)
                   '(":WebSuite.test_unit_desktop[@fixture_mod/fixture]")))
    (should (equal (odoo-test-test--tags 'file)
                   '(":WebSuite.test_unit_desktop[@fixture_mod/fixture]")))))

(ert-deftest odoo-test-test-hoot-19 ()
  (odoo-test-test--in "19.0" "static/tests/fixture.test.js"
    (should (equal (odoo-test-test--tags 'file)
                   '(":WebSuite.test_unit_desktop[@fixture_mod/fixture]")))))

(ert-deftest odoo-test-test-hoot-suites ()
  (cl-flet ((suites (text &optional search)
              (with-temp-buffer
                (insert text)
                (js-mode)
                (let* ((blocks (odoo-js-hoot-blocks))
                       (selected (and search
                                      (progn (goto-char (point-min))
                                             (search-forward search)
                                             (odoo-js-hoot-path-at-point blocks)))))
                  (odoo-test--hoot-suites selected blocks)))))
    (let ((mixed "describe(\"d\", () => {\n  test(\"plain\", () => {});\n  test.tags(\"mobile\");\n  test(\"phone\", () => {});\n});\n"))
      (should (equal (suites mixed) '("WebSuite.test_unit_desktop" "MobileWebSuite.test_unit_mobile")))
      (should (equal (suites mixed "\"d\"") '("WebSuite.test_unit_desktop" "MobileWebSuite.test_unit_mobile")))
      (should (equal (suites mixed "plain") '("WebSuite.test_unit_desktop")))
      (should (equal (suites mixed "phone") '("MobileWebSuite.test_unit_mobile"))))
    (should (equal (suites "describe.current.tags(\"mobile\");\ntest(\"t\", () => {});\n" "\"t\"")
                   '("MobileWebSuite.test_unit_mobile")))
    (should (equal (suites "describe(\"d\", () => {\n  describe.current.tags(\"iframe\", \"mobile\");\n  test(\"t\", () => {});\n});\n" "\"t\"")
                   '("MobileWebSuite.test_unit_mobile")))
    (should (equal (suites "describe.current.tags(\"desktop\");\ntest(\"t\", () => {});\n")
                   '("WebSuite.test_unit_desktop")))))

(ert-deftest odoo-test-test-hoot-escape ()
  (should (equal (odoo-test--hoot-escape "a [b] c\\d") "a \\[b\\] c\\\\d")))

(ert-deftest odoo-test-test-hoot-file-name ()
  (let ((root (odoo-test-test--file "20.1" "")))
    (should (equal (odoo-test--hoot-file-name (concat root "static/tests/core/x.test.js"))
                   "@fixture_mod/core/x"))
    (should (equal (odoo-test--hoot-file-name (concat root "static/src/y.test.js"))
                   "@fixture_mod/y"))
    (should-error (odoo-test--hoot-file-name (concat root "static/lib/z.test.js"))
                  :type 'user-error)))


;;;; Tours

(ert-deftest odoo-test-test-tour-callers ()
  (let ((callers (odoo-test-tour-callers
                  "fixture_tour" (list (expand-file-name "fixtures/odoo-20.1/" odoo-test-test--dir)))))
    ;; start_tour, and start_pos_tour over several lines; not the plain strings.
    (should (equal (mapcar (lambda (c) (list (plist-get c :module) (plist-get c :class)
                                             (plist-get c :method)))
                           callers)
                   '(("fixture_mod" "TestFixtureTour" "test_tour")
                     ("fixture_mod" "TestFixtureTourMore" "test_tour_multiline")))))
  (should-not (odoo-test-tour-callers
               "no_such_tour" (list (expand-file-name "fixtures/odoo-20.1/" odoo-test-test--dir)))))

(ert-deftest odoo-test-test-repositories ()
  (let ((odoo-repositories
         (list (expand-file-name "fixtures/odoo-20.1" odoo-test-test--dir)
               (expand-file-name "fixtures/enterprise-20.1" odoo-test-test--dir))))
    ;; From the community tour: the enterprise test is found too.
    (odoo-test-test--in "20.1" "static/tests/tours/fixture_tour.js"
      (search-forward ".o_form_view")
      (let ((target (odoo-test-target 'file)))
        (should (member "/fixture_ent:TestFixtureEnt.test_ent_tour" (plist-get target :tags)))
        (should (equal (plist-get target :modules) '("fixture_mod" "fixture_ent")))))
    ;; From the enterprise test: the community tour, shown by repository.
    (let ((labels nil))
      (cl-letf (((symbol-function 'odoo-test--visit) #'ignore)
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq labels (mapcar #'car choices)) (car labels))))
        (let ((buf (find-file-noselect
                    (expand-file-name "fixtures/enterprise-20.1/fixture_ent/tests/test_ent.py"
                                      odoo-test-test--dir))))
          (unwind-protect
              (with-current-buffer buf
                (search-forward "fixture_tour")
                ;; A single registration: no choice offered, but no error.
                (odoo-tour-toggle))
            (kill-buffer buf))))
      (should-not labels))
    (should (equal (odoo-test--short-name
                    (expand-file-name "fixtures/enterprise-20.1/fixture_ent/tests/test_ent.py"
                                      odoo-test-test--dir)
                    (odoo--repositories))
                   "enterprise-20.1/fixture_ent/tests/test_ent.py"))))

(ert-deftest odoo-test-test-tour-target ()
  (odoo-test-test--in "20.1" "static/tests/tours/fixture_tour.js"
    (search-forward ".o_form_view")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (car (seq-find (lambda (c) (string-match-p "multiline" (car c))) choices)))))
      (should (equal (odoo-test-test--tags 'point)
                     '("/fixture_mod:TestFixtureTourMore.test_tour_multiline"))))
    (should (equal (odoo-test-test--tags 'file)
                   '("/fixture_mod:TestFixtureTour.test_tour"
                     "/fixture_mod:TestFixtureTourMore.test_tour_multiline")))))

(ert-deftest odoo-test-test-tour-target-skips-helpers ()
  (let ((callers (list (list :file "/x/test_a.py" :line 3 :module "a"
                             :class "T" :method "_helper")
                       (list :file "/x/test_a.py" :line 9 :module "a"
                             :class "T" :method "test_it"))))
    (odoo-test-test--in "20.1" "static/tests/tours/fixture_tour.js"
      (search-forward ".o_form_view")
      (cl-letf (((symbol-function 'odoo-test-tour-callers) (lambda (&rest _) callers)))
        (should (equal (odoo-test-test--tags 'point) '("/a:T.test_it"))))
      (cl-letf (((symbol-function 'odoo-test-tour-callers)
                 (lambda (&rest _) (list (car callers)))))
        (should-error (odoo-test-target 'point) :type 'user-error)))))

(ert-deftest odoo-test-test-tour-names-skip-comments ()
  (with-temp-buffer
    (insert "class T:\n    def test_x(self):\n        # self.start_tour(\"/odoo\", \"old_tour\")\n        self.start_tour(\"/odoo\", \"my_tour\")\n")
    (python-mode)
    (search-backward "test_x")
    (should (equal (odoo-test--tour-names-near-point) '("my_tour")))))

(ert-deftest odoo-test-test-tour-callers-nested-repositories ()
  ;; An enterprise repository inside the community one, both listed (as
  ;; `odoo-repositories' suggests): its callers are found once.
  (skip-unless (executable-find "git"))
  (let ((outer (file-name-as-directory (make-temp-file "odoo-test-test" t))))
    (unwind-protect
        (let ((inner (expand-file-name "ent/" outer)))
          (make-directory (expand-file-name "mod_e/tests" inner) t)
          (write-region "class TestE(HttpCase):\n    def test_e(self):\n        self.start_tour('/odoo', 'nested_tour')\n"
                        nil (expand-file-name "mod_e/tests/test_e.py" inner))
          (dolist (dir (list outer inner))
            (let ((default-directory dir))
              (call-process "git" nil nil nil "init" "-q")))
          (let ((default-directory inner))
            (call-process "git" nil nil nil "add" "."))
          (should (equal (mapcar (lambda (c) (plist-get c :method))
                                 (odoo-test-tour-callers "nested_tour" (list outer inner)))
                         '("test_e"))))
      (delete-directory outer t))))

(ert-deftest odoo-test-test-toggle-refuses-other-kinds ()
  (odoo-test-test--in "20.1" "static/tests/fixture.test.js"
    (should-error (odoo-tour-toggle) :type 'user-error)))

(ert-deftest odoo-test-test-tour-names-skip-keywords ()
  (with-temp-buffer
    (insert "class T:\n    def test_x(self):\n        self.start_tour(\"/odoo\", \"my_tour\", login=\"admin\")\n")
    (python-mode)
    (search-backward "my_tour")
    (should (equal (odoo-test--tour-names-near-point) '("my_tour")))))

(ert-deftest odoo-test-test-toggle ()
  (let ((visited nil))
    (cl-letf (((symbol-function 'odoo-test--visit)
               (lambda (file line) (setq visited (cons (file-name-nondirectory file) line))))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car (car choices)))))
      (odoo-test-test--in "20.1" "static/tests/tours/fixture_tour.js"
        (search-forward "steps")
        (odoo-tour-toggle))
      (should (equal visited '("test_fixture.py" . 17)))
      (odoo-test-test--in "20.1" "tests/test_fixture.py"
        (search-forward "\"fixture_tour\", login")
        (odoo-tour-toggle))
      (should (equal visited '("fixture_tour.js" . 3))))))


;;;; Running

(ert-deftest odoo-test-test-database ()
  (let ((odoo-test-database-name nil) (odoo-database-name nil)
        (odoo-test--session-database nil) (odoo-run-database-history nil)
        (inputs nil) (prompts nil))
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt &rest _) (push prompt prompts) (pop inputs))))
      ;; Nothing given: refuse empty input, and ask until a name is given.
      (setq inputs '(""))
      (should-error (odoo-test-database) :type 'user-error)
      (should-not odoo-test--session-database)
      (setq inputs '(" asked "))
      (should (equal (odoo-test-database) "asked"))
      ;; Kept for the session: not asked again.
      (setq prompts nil)
      (should (equal (odoo-test-database) "asked"))
      (should-not prompts)
      ;; Asking offers it; empty input keeps it.
      (setq inputs '(""))
      (should (equal (odoo-test-database t) "asked"))
      (setq inputs '("other"))
      (should (equal (odoo-test-database t) "other"))
      (should (equal odoo-test--session-database "asked"))
      ;; The options come first.
      (let ((odoo-database-name "devdb"))
        (should (equal (odoo-test-database) "devdb")))
      (let ((odoo-test-database-name "testdb") (odoo-database-name "devdb"))
        (should (equal (odoo-test-database) "testdb"))))))

(ert-deftest odoo-test-test-run-reports-and-lists-failures ()
  (let ((odoo-executable-path (expand-file-name "fake-odoo-bin" odoo-test-test--dir))
        (odoo-executable-args nil) (odoo-python-executable nil) (odoo-test-extra-args nil)
        (odoo-test-database-name "testdb") (odoo-database-name "devdb")
        (odoo-test--last nil)
        (display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t)))
        (messages nil))
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format-message fmt args) messages))))
          (odoo-test-test--in "20.1" "tests/test_fixture.py"
            (search-forward "test_create")
            (let ((buf (odoo-test-dwim)))
              (should (equal (buffer-name buf) "*odoo-test: testdb*"))
              (let ((deadline (+ (float-time) 5)))
                (while (and (process-live-p (get-buffer-process buf)) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (accept-process-output nil 0.1)
              (with-current-buffer buf
                (goto-char (point-min))
                (should (search-forward "ARGS: -d testdb -i fixture_mod -u fixture_mod --test-tags /fixture_mod:TestFixture.test_create" nil t)))
              (should (member "Testing TestFixture.test_create" messages))
              (should (seq-find (lambda (m) (string-match-p "\\`Odoo tests: 1 failed, 0 error(s) of 2 tests (M-x odoo-test-failures" m))
                                messages))
              (odoo-test-failures)
              (with-current-buffer "*Occur*"
                (goto-char (point-min))
                (should (search-forward "FAIL: TestFixture.test_other" nil t)))
              ;; Rerun from anywhere goes to the same buffer.
              (with-temp-buffer
                (should (eq (odoo-test-rerun) buf))))))
      (dolist (name '("*Occur*" "*odoo-test: testdb*"))
        (when-let* ((b (get-buffer name)))
          (when-let* ((p (get-buffer-process b)))
            (set-process-query-on-exit-flag p nil) (delete-process p))
          (kill-buffer b))))))

(ert-deftest odoo-test-test-hoot-installs-and-reruns ()
  ;; The fake odoo-bin plays Hoot not finding a test of a module that is
  ;; not installed, then running everything until stopped.
  (let* ((state (make-temp-file "fake-odoo-state" t))
         (process-environment (cons (concat "FAKE_ODOO_STATE=" state) process-environment))
         (odoo-executable-path (expand-file-name "fake-odoo-bin" odoo-test-test--dir))
         (odoo-executable-args nil) (odoo-python-executable nil) (odoo-test-extra-args nil)
         (odoo-test-database-name "testdb") (odoo-database-name "devdb")
         (odoo-run-stop-timeout 5)
         (odoo-test--last nil)
         (display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t)))
         (messages nil)
         (wait-for (lambda (buf text)
                     (let ((deadline (+ (float-time) 15)))
                       (while (and (not (with-current-buffer buf
                                          (save-excursion (goto-char (point-min))
                                                          (search-forward text nil t))))
                                   (< (float-time) deadline))
                         (accept-process-output nil 0.05)))
                     (with-current-buffer buf
                       (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format-message fmt args) messages))))
          (odoo-test-test--in "20.1" "static/tests/fixture.test.js"
            (search-forward "expect(1)")
            (let ((buf (odoo-test-dwim)))
              ;; Stopped, installed, run again: the buffer ends with the test run.
              (should (funcall wait-for buf "[HOOT] Test suite succeeded"))
              (should (member "Hoot did not load the test: installing fixture_mod, then running it again"
                              messages))
              (should (file-exists-p (expand-file-name "fixture_mod" state)))
              (with-current-buffer buf
                (goto-char (point-min))
                (should (looking-at-p (regexp-quote "$ ")))
                (should (search-forward "ARGS: -d testdb --test-tags :WebSuite.test_unit_desktop[" nil t))
                (should-not odoo-test--retry)
                (should-not (memq #'odoo-test--after-install odoo-run-exit-functions)))
              ;; Installed now: the next run goes straight through.
              (setq messages nil)
              (let ((deadline (+ (float-time) 5)))
                (while (and (process-live-p (get-buffer-process buf)) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (with-temp-buffer (odoo-test-rerun))
              (should (funcall wait-for buf "[HOOT] Test suite succeeded"))
              (should-not (seq-find (lambda (m) (string-prefix-p "Hoot did not load" m)) messages)))))
      (when-let* ((b (get-buffer "*odoo-test: testdb*")))
        (when-let* ((p (get-buffer-process b)))
          (set-process-query-on-exit-flag p nil) (delete-process p))
        (kill-buffer b))
      (delete-directory state t))))

(provide 'odoo-test-test)

;;; odoo-test-test.el ends here
