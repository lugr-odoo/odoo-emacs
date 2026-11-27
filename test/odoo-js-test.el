;;; odoo-js-test.el --- Tests for odoo-js.el -*- lexical-binding: t -*-

;;; Commentary:

;; Parsing of Hoot blocks and tours, including the forms found when
;; sweeping the real Odoo sources.

;;; Code:

(require 'ert)
(require 'js)
(require 'odoo-js)

(defmacro odoo-js-test--with-js (text &rest body)
  "Run BODY in a `js-mode' buffer containing TEXT."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (delay-mode-hooks (js-mode))
     (goto-char (point-min))
     ,@body))

(defun odoo-js-test--tree (blocks)
  "Return BLOCKS as nested (TYPE NAME CHILDREN...) lists."
  (mapcar (lambda (b)
            (append (list (odoo-js-block-type b) (odoo-js-block-name b))
                    (odoo-js-test--tree (odoo-js-block-children b))))
          blocks))

(defun odoo-js-test--labels (tour)
  "Return the step labels of TOUR."
  (mapcar #'odoo-js-step-label (odoo-js-tour-steps tour)))


;;;; Hoot

(ert-deftest odoo-js-test-hoot-nesting ()
  (odoo-js-test--with-js "
describe.current.tags(\"desktop\");
describe(\"outer\", () => {
    test.tags(\"mobile\");
    test(\"a\", async () => {});
    describe(`inner`, () => {
        test('b', () => {});
    });
    test(\"c\", () => {});
});
test(\"top\", () => {});
"
    (should (equal (odoo-js-test--tree (odoo-js-hoot-blocks))
                   '((describe "outer" (test "a") (describe "inner" (test "b")) (test "c"))
                     (test "top"))))))

(ert-deftest odoo-js-test-hoot-skips-non-calls ()
  (odoo-js-test--with-js "
// test(\"in a comment\", () => {});
const s = 'test(\"in a string\", () => {})';
foo.test(\"a property\", () => {});
const re = /test\\(\"in a regex\"/;
test(\"real\", () => {});
"
    (should (equal (odoo-js-test--tree (odoo-js-hoot-blocks)) '((test "real"))))))

(ert-deftest odoo-js-test-hoot-modifiers-and-dynamic-names ()
  (odoo-js-test--with-js "
test.skip(\"skipped\", () => {});
test.todo(\"later\", () => {});
test(testName + \" (legacy)\", gen());
"
    (let ((blocks (odoo-js-hoot-blocks)))
      (should (equal (mapcar #'odoo-js-block-modifier blocks) '("skip" "todo" nil)))
      (should (equal (mapcar #'odoo-js-block-literal blocks) '(t t nil)))
      (should (equal (odoo-js-block-name (nth 2 blocks)) "testName + \" (legacy)\"")))))

(ert-deftest odoo-js-test-hoot-path-at-point ()
  (odoo-js-test--with-js "
describe(\"outer\", () => {
    describe(\"inner\", () => {
        test(\"b\", () => {
            expect(1).toBe(1); // HERE
        });
    });
    test(\"c\", () => {});
});
"
    (search-forward "HERE")
    (should (equal (mapcar #'odoo-js-block-name (odoo-js-hoot-path-at-point))
                   '("outer" "inner" "b")))
    (search-forward "test(\"c\"")
    (should (equal (mapcar #'odoo-js-block-name (odoo-js-hoot-path-at-point))
                   '("outer" "c")))
    (goto-char (point-min))
    (should-not (odoo-js-hoot-path-at-point))
    ;; Point in the indentation of a call counts as on it.
    (search-forward "test(\"c\"")
    (beginning-of-line)
    (should (equal (mapcar #'odoo-js-block-name (odoo-js-hoot-path-at-point))
                   '("outer" "c")))))

(ert-deftest odoo-js-test-hoot-names-with-escapes-are-not-literal ()
  (odoo-js-test--with-js "
test(`with ${x} interp`, () => {});
test(\"esc \\\"q\\\"\", () => {});
test(`plain template`, () => {});
"
    (let ((blocks (odoo-js-hoot-blocks)))
      (should (equal (mapcar #'odoo-js-block-literal blocks) '(nil nil t)))
      (should (equal (odoo-js-block-name (car blocks)) "`with ${x} interp`")))))

(ert-deftest odoo-js-test-hoot-tags ()
  (odoo-js-test--with-js "
describe.current.tags(\"headless\");
describe.tags(\"desktop\");
describe(\"outer\", () => {
    describe.current.tags(\"iframe\", someVar, \"x\");
    test.tags(\"mobile\");
    test(\"a\", () => {});
    test(\"b\", () => {});
});
"
    (let* ((blocks (odoo-js-hoot-blocks))
           (outer (car blocks)))
      (should (equal (odoo-js-block-tags outer) '("desktop" "iframe" "x")))
      (should (equal (mapcar #'odoo-js-block-tags (odoo-js-block-children outer))
                     '(("mobile") nil)))
      (should (equal (odoo-js-hoot-file-tags blocks) '("headless"))))))


;;;; Tours

(ert-deftest odoo-js-test-tour-literal-steps ()
  (odoo-js-test--with-js "
registry.category(\"web_tour.tours\").add(\"t1\", {
    url: \"/odoo\",
    steps: () => [
        ...stepUtils.goToAppSteps(\"x\", \"Go\"),
        {
            content: \"trigger: not this one\",
            trigger: \".o_app\",
            run: \"click\",
        },
        // { trigger: \".commented\" },
        { content: \"no trigger\" },
        Dialog.confirm(\"Open\"),
    ],
});
"
    (let ((tours (odoo-js-tours)))
      (should (equal (mapcar #'odoo-js-tour-name tours) '("t1")))
      (should (equal (odoo-js-test--labels (car tours))
                     '("1. … stepUtils.goToAppSteps(\"x\", \"Go\")"
                       "2. .o_app"
                       "3. {…}"
                       "4. Dialog.confirm(\"Open\")")))
      (should (equal (mapcar #'odoo-js-step-kind (odoo-js-tour-steps (car tours)))
                     '(spread step step expression))))))

(ert-deftest odoo-js-test-tour-step-forms ()
  (odoo-js-test--with-js "
registry.category('web_tour.tours').add('block', {
    steps: () => {
        const x = 1;
        return projectSharingSteps;
    },
});
registry.category(\"web_tour.tours\").add(\"method\", {
    steps() {
        return [{ trigger: \".a\" }];
    },
});
registry.category(\"web_tour.tours\").add(\"concat\", {
    steps: () => [].concat(start, close),
});
registry.category(\"web_tour.tours\").add(\"flat\", {
    steps: () =>
        [
            Chrome.startPoS(),
            [{ trigger: \".b\" }],
        ].flat(),
});
"
    (should (equal (mapcar #'odoo-js-test--labels (odoo-js-tours))
                   '(("1. projectSharingSteps")
                     ("1. .a")
                     ("1. .concat(start, close)")
                     ("1. Chrome.startPoS()" "2. [{ trigger: \".b\" }]" "3. .flat()"))))))

(ert-deftest odoo-js-test-tour-at-point ()
  (odoo-js-test--with-js "
registry.category(\"web_tour.tours\").add(\"one\", { steps: () => [{ trigger: \".a\" }] });
const x = 1; // BETWEEN
registry.category(\"web_tour.tours\").add(\"two\", { steps: () => [{ trigger: \".b\" }] });
"
    (search-forward ".b")
    (should (equal (odoo-js-tour-name (odoo-js-tour-at-point)) "two"))
    (search-backward "BETWEEN")
    (should-not (odoo-js-tour-at-point))))

(ert-deftest odoo-js-test-preserves-point-and-match-data ()
  (odoo-js-test--with-js "registry.category(\"web_tour.tours\").add(\"t\", { steps: () => [] });\ntest(\"x\", () => {});\n"
    (goto-char 5)
    (string-match "b" "abc")
    (odoo-js-tours)
    (odoo-js-hoot-blocks)
    (should (= (point) 5))
    (should (= (match-beginning 0) 1))))

(provide 'odoo-js-test)

;;; odoo-js-test.el ends here
