;;; odoo-js-xml-test.el --- Tests for odoo-js-xml.el -*- lexical-binding: t -*-

;;; Commentary:

;; Finding XML strings in Hoot tests and highlighting them.

;;; Code:

(require 'ert)
(require 'js)
(require 'odoo-js-xml)

(defmacro odoo-js-xml-test--in (text &rest body)
  "Run BODY in a `js-mode' buffer holding TEXT, point at its start."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (js-mode)
     (goto-char (point-min))
     ,@body))

(defun odoo-js-xml-test--string-at (needle)
  "Return the contents of the XML string around the first NEEDLE, or nil."
  (goto-char (point-min))
  (search-forward needle)
  (when-let* ((bounds (odoo-js-xml-string-at (match-beginning 0))))
    (buffer-substring-no-properties (car bounds) (cdr bounds))))

(defun odoo-js-xml-test--face (needle)
  "Return the face at the start of the first NEEDLE."
  (goto-char (point-min))
  (search-forward needle)
  (get-text-property (match-beginning 0) 'face))

(ert-deftest odoo-js-xml-test-strings ()
  (odoo-js-xml-test--in "\
await mountView({
    type: \"form\",
    arch: `
        <form><field name=\"a\"/></form>`,
    other: `<list>NOT arch</list>`,
});
const arch = '<list><field name=\"b\"/></list>';
const view = /* xml */ `<kanban/>`;
class C extends Component {
    static template = xml`<div t-esc=\"x\"/>`;
}
archive: `<p>NOT arch either</p>`;
if (arch == \"<p>COMPARED</p>\") {}
"
    (should (equal (odoo-js-xml-test--string-at "<form>")
                   "\n        <form><field name=\"a\"/></form>"))
    (should (equal (odoo-js-xml-test--string-at "<list><field")
                   "<list><field name=\"b\"/></list>"))
    (should (equal (odoo-js-xml-test--string-at "<kanban") "<kanban/>"))
    (should (equal (odoo-js-xml-test--string-at "<div") "<div t-esc=\"x\"/>"))
    (should-not (odoo-js-xml-test--string-at "NOT arch<"))
    (should-not (odoo-js-xml-test--string-at "NOT arch either"))
    (should-not (odoo-js-xml-test--string-at "COMPARED"))
    (should-not (odoo-js-xml-test--string-at "form\""))))

(ert-deftest odoo-js-xml-test-fontify ()
  (odoo-js-xml-test--in "\
mountView({ arch: `<form string=\"x\"><field name=\"${fieldName}\"/><!-- c --></form>` });
const s = \"<p>plain string</p>\";
"
    (odoo-js-xml-setup-fontify t)
    (font-lock-ensure)
    (should (equal (odoo-js-xml-test--face "form string") '(nxml-element-local-name)))
    (should (equal (odoo-js-xml-test--face "string=") '(nxml-attribute-local-name)))
    (should (equal (odoo-js-xml-test--face "field name") '(nxml-element-local-name)))
    (should (eq (odoo-js-xml-test--face "${fieldName}") 'odoo-js-xml-substitution))
    (should (eq (odoo-js-xml-test--face "<!--") 'font-lock-comment-delimiter-face))
    ;; Other strings keep the string face.
    (should (eq (odoo-js-xml-test--face "<p>plain") 'font-lock-string-face))
    ;; Turned off: back to strings.
    (odoo-js-xml-setup-fontify nil)
    (font-lock-ensure)
    (should (eq (odoo-js-xml-test--face "form string") 'font-lock-string-face))))

(ert-deftest odoo-js-xml-test-fontify-off-option ()
  (odoo-js-xml-test--in "mountView({ arch: `<form/>` });\n"
    (let ((odoo-js-xml-fontify nil))
      (odoo-js-xml-setup-fontify t)
      (font-lock-ensure)
      (should (eq (odoo-js-xml-test--face "<form") 'font-lock-string-face)))))

(ert-deftest odoo-js-xml-test-edit-round-trip ()
  (skip-unless (require 'edit-indirect nil t))
  (odoo-js-xml-test--in "\
test(\"x\", async () => {
    await mountView({
        arch: `
            <form>
                <field name=\"a\"/>
            </form>
        `,
    });
});
"
    (odoo-js-xml-setup-edit t)
    (search-forward "<field")
    (let ((edit (save-window-excursion (odoo-edit-string-dwim))))
      (with-current-buffer edit
        ;; Dedented, without the JS layout lines, in nxml-mode.
        (should (equal (buffer-string) "<form>\n    <field name=\"a\"/>\n</form>\n"))
        (should (derived-mode-p 'nxml-mode))
        (goto-char (point-min))
        (search-forward "<field name=\"a\"/>\n")
        (insert "    <field name=\"b\"/>\n")
        (edit-indirect-commit)))
    ;; Indentation put back, the closing backquote's line untouched.
    (should (equal (buffer-string) "\
test(\"x\", async () => {
    await mountView({
        arch: `
            <form>
                <field name=\"a\"/>
                <field name=\"b\"/>
            </form>
        `,
    });
});
"))))

(ert-deftest odoo-js-xml-test-edit-refuses ()
  (skip-unless (require 'edit-indirect nil t))
  (odoo-js-xml-test--in "const s = `<p>not an arch</p>`;\n"
    (odoo-js-xml-setup-edit t)
    (search-forward "<p>")
    (should-error (odoo-edit-string-dwim) :type 'user-error)))

(ert-deftest odoo-js-xml-test-registered-kinds ()
  (dolist (setup '(odoo-js-xml-setup-fontify odoo-js-xml-setup-edit))
    (should (memq setup (odoo-mode--setup-functions 'hoot)))
    (dolist (kind '(js tour python))
      (should-not (memq setup (odoo-mode--setup-functions kind))))))

(provide 'odoo-js-xml-test)

;;; odoo-js-xml-test.el ends here
