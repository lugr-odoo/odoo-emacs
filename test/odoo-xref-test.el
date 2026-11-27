;;; odoo-xref-test.el --- Tests for odoo-xref.el -*- lexical-binding: t -*-

;;; Commentary:

;; Views of `fixture.order' (models in the 20.1 fixture's
;; models/xref_models.py): a mixin field, an override, a field of the same
;; name on another model, an inline sub-view, `parent.', inherited specs,
;; and a record of `fixture.order'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-xref)

(defconst odoo-xref-test--module
  (expand-file-name "fixtures/odoo-20.1/addons/fixture_mod/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The fixture module.")

(defconst odoo-xref-test--views "\
<odoo>
    <record id=\"view_order_form\" model=\"ir.ui.view\">
        <field name=\"name\">fixture.order.form</field>
        <field name=\"model\">fixture.order</field>
        <field name=\"arch\" type=\"xml\">
            <form>
                <button name=\"b\" invisible=\"count == 0\"/>
                <field name=\"state\" readonly=\"mixin_flag and state != 'done'\"/>
                <field name=\"line_ids\">
                    <list>
                        <field name=\"qty\" column_invisible=\"parent.state == 'done'\" invisible=\"qty &gt; 1\"/>
                    </list>
                </field>
            </form>
        </field>
    </record>
    <record id=\"view_order_form_inherit\" model=\"ir.ui.view\">
        <field name=\"model\">fixture.order</field>
        <field name=\"inherit_id\" ref=\"view_order_form\"/>
        <field name=\"arch\" type=\"xml\">
            <field name=\"state\" position=\"after\">
                <field name=\"count\" invisible=\"count &lt; 0\"/>
            </field>
            <xpath expr=\"//field[@name='line_ids']/list/field[@name='qty']\" position=\"after\">
                <field name=\"qty\" invisible=\"qty == 2\"/>
            </xpath>
            <div name=\"button_box\" position=\"inside\">
                <button name=\"c\" invisible=\"count &gt; 9\"/>
            </div>
            <field name=\"line_ids\" position=\"inside\">
                <field name=\"qty\" invisible=\"qty == 3\"/>
            </field>
        </field>
    </record>
    <record id=\"order_1\" model=\"fixture.order\">
        <field name=\"count\">5</field>
    </record>
    <record id=\"action_order\" model=\"ir.actions.act_window\">
        <field name=\"res_model\">fixture.order</field>
    </record>
</odoo>
"
  "Views exercising the modifier expressions.")

(defmacro odoo-xref-test--in-views (&rest body)
  "Run BODY in an `nxml-mode' buffer of the fixture module holding the views."
  (declare (indent 0))
  `(with-temp-buffer
     (insert odoo-xref-test--views)
     (setq buffer-file-name (expand-file-name "views/xref_views.xml" odoo-xref-test--module))
     (let ((odoo-repositories nil))
       (unwind-protect
           (progn (nxml-mode) ,@body)
         (set-buffer-modified-p nil)
         (setq buffer-file-name nil)))))

(defun odoo-xref-test--at (needle &optional offset)
  "Move to the first NEEDLE, OFFSET characters into it; return point."
  (goto-char (point-min))
  (search-forward needle)
  (goto-char (+ (match-beginning 0) (or offset 0))))

(defun odoo-xref-test--context (needle &optional offset)
  "Return the context at NEEDLE (plus OFFSET), without the :parents count."
  (let ((context (odoo-xref-context-at (odoo-xref-test--at needle offset))))
    (and context (list (plist-get context :field) (plist-get context :model)
                       (plist-get context :path)))))

(defun odoo-xref-test--definitions (needle &optional offset)
  "Return (SUMMARY FILE-NAME LINE) of the definitions found at NEEDLE (plus OFFSET)."
  (odoo-xref-test--at needle offset)
  (mapcar (lambda (item)
            (let ((loc (xref-item-location item)))
              (list (xref-item-summary item)
                    (file-name-nondirectory (xref-location-group loc))
                    (xref-location-line loc))))
          (xref-backend-definitions 'odoo-xml (xref-backend-identifier-at-point 'odoo-xml))))


(ert-deftest odoo-xref-test-single-quoted-attribute ()
  ;; Strings in a single-quoted attribute use double quotes.
  (with-temp-buffer
    (insert "<field name=\"x\" invisible='state == \"draft\"'/>")
    (nxml-mode)
    (dolist (case '(("draft" . nil) ("state" . ("state" . 0))))
      (goto-char (point-min))
      (search-forward (car case))
      (pcase-let ((`(,_tag ,beg ,end) (odoo-xref--modifier-at (1- (point)))))
        (should (equal (odoo-xref--identifier (1- (point)) beg end) (cdr case)))))))

(ert-deftest odoo-xref-test-contexts ()
  (odoo-xref-test--in-views
    (should (equal (odoo-xref-test--context "count == 0") '("count" "fixture.order" nil)))
    (should (equal (odoo-xref-test--context "mixin_flag and") '("mixin_flag" "fixture.order" nil)))
    ;; Inside a string literal, or on a Python word: no field.
    (should-not (odoo-xref-test--context "'done'\"/>" 2))
    (should-not (odoo-xref-test--context "and state" 1))
    ;; Sub-view: the path through line_ids; parent. goes back up.
    (should (equal (odoo-xref-test--context "qty &gt;") '("qty" "fixture.order" ("line_ids"))))
    (should (equal (odoo-xref-test--context "parent.state" 7) '("state" "fixture.order" nil)))
    ;; Inherited view: a spec with position="after" is not a level.
    (should (equal (odoo-xref-test--context "count &lt;") '("count" "fixture.order" nil)))
    ;; Adding inside a div is not a sub-view (as in purchase's
    ;; analytic_account_views.xml); inside a field, or an xpath into a
    ;; field's sub-view, is: refused.
    (should (equal (odoo-xref-test--context "count &gt; 9") '("count" "fixture.order" nil)))
    (odoo-xref-test--at "qty == 2")
    (should-error (odoo-xref-context-at) :type 'user-error)
    (odoo-xref-test--at "qty == 3")
    (should-error (odoo-xref-context-at) :type 'user-error)
    ;; Neither a modifier nor a field name: other backends apply.
    (odoo-xref-test--at "name=\"b\"" 7)
    (should-not (odoo-xref-backend))
    (odoo-xref-test--at "count == 0")
    (should (eq (odoo-xref-backend) 'odoo-xml))))

(ert-deftest odoo-xref-test-field-names ()
  (odoo-xref-test--in-views
    ;; In the arch, at the level of the sub-view it is in.
    (should (equal (odoo-xref-test--context "name=\"state\" readonly" 7)
                   '("state" "fixture.order" nil)))
    (should (equal (odoo-xref-test--context "name=\"qty\" column" 7)
                   '("qty" "fixture.order" ("line_ids"))))
    (odoo-xref-test--at "name=\"qty\" invisible=\"qty == 3" 7)
    (should-error (odoo-xref-context-at) :type 'user-error)
    ;; A record's field: of its model; the view record's own fields too.
    (should (equal (odoo-xref-test--context "name=\"count\">5" 7)
                   '("count" "fixture.order" nil)))
    (should (equal (odoo-xref-test--context "name=\"model\">fixture.order" 7)
                   '("model" "ir.ui.view" nil)))
    (should (equal (mapcar #'cdr (odoo-xref-test--definitions "name=\"count\">5" 7))
                   '(("xref_models.py" 19) ("xref_models.py" 35))))
    ;; Left to eglot (odoo-ls) when it manages the buffer; modifiers aren't.
    (odoo-xref-test--at "name=\"state\" readonly" 7)
    (should (eq (odoo-xref-backend) 'odoo-xml))
    (cl-letf (((symbol-function 'eglot-managed-p) (lambda () t)))
      (should-not (odoo-xref-backend))
      (odoo-xref-test--at "count == 0")
      (should (eq (odoo-xref-backend) 'odoo-xml)))))

(ert-deftest odoo-xref-test-models ()
  (odoo-xref-test--in-views
    ;; The text of model and res_model fields, a record's model attribute.
    (should (equal (odoo-xref--model-at (odoo-xref-test--at ">fixture.order</field>" 3))
                   "fixture.order"))
    (should (equal (odoo-xref--model-at (odoo-xref-test--at "res_model\">fixture" 13))
                   "fixture.order"))
    (should (equal (odoo-xref--model-at (odoo-xref-test--at "model=\"fixture.order\"" 9))
                   "fixture.order"))
    ;; Not the text of other fields, nor the attribute's name.
    (should-not (odoo-xref--model-at (odoo-xref-test--at ">fixture.order.form<" 3)))
    (should-not (odoo-xref--model-at (odoo-xref-test--at "model=\"fixture.order\"" 2)))
    ;; The defining class only, not the extension.
    (should (equal (odoo-xref-test--definitions "res_model\">fixture" 13)
                   '(("fixture.order  (addons/fixture_mod/models/xref_models.py)"
                      "xref_models.py" 11))))
    (odoo-xref-test--at "model=\"ir.ui.view\"" 9)
    (should (eq (odoo-xref-backend) 'odoo-xml))
    (should-error (xref-backend-definitions
                   'odoo-xml (xref-backend-identifier-at-point 'odoo-xml))
                  :type 'user-error)
    ;; Left to eglot (odoo-ls) when it manages the buffer.
    (cl-letf (((symbol-function 'eglot-managed-p) (lambda () t)))
      (should-not (odoo-xref-backend)))))

(ert-deftest odoo-xref-test-definitions ()
  (odoo-xref-test--in-views
    ;; Original first, then the override; not fixture.other's count.
    (should (equal (odoo-xref-test--definitions "count == 0")
                   '(("fixture.order.count  (addons/fixture_mod/models/xref_models.py)"
                      "xref_models.py" 19)
                     ("fixture.order.count  (addons/fixture_mod/models/xref_models.py)"
                      "xref_models.py" 35))))
    ;; From the mixin fixture.order inherits (a multi-line _inherit list).
    (should (equal (mapcar #'cdr (odoo-xref-test--definitions "mixin_flag"))
                   '(("xref_models.py" 8))))
    ;; In the sub-view: on the comodel of line_ids, fixture.order.line.
    (should (equal (car (car (odoo-xref-test--definitions "qty &gt;")))
                   "fixture.order.line.qty  (addons/fixture_mod/models/xref_models.py)"))
    (should (equal (mapcar #'cdr (odoo-xref-test--definitions "qty &gt;"))
                   '(("xref_models.py" 29))))
    ;; parent.state: back on fixture.order.
    (should (equal (mapcar #'cdr (odoo-xref-test--definitions "parent.state" 7))
                   '(("xref_models.py" 18))))))

(ert-deftest odoo-xref-test-unknown-field ()
  (with-temp-buffer
    (insert (string-replace "count == 0" "nonexistent == 0" odoo-xref-test--views))
    (setq buffer-file-name (expand-file-name "views/xref_views.xml" odoo-xref-test--module))
    (unwind-protect
        (let ((odoo-repositories nil))
          (nxml-mode)
          (odoo-xref-test--at "nonexistent")
          (should-error (xref-backend-definitions
                         'odoo-xml (xref-backend-identifier-at-point 'odoo-xml))
                        :type 'user-error))
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))))

(ert-deftest odoo-xref-test-setup-goes-first ()
  (with-temp-buffer
    (nxml-mode)
    (add-hook 'xref-backend-functions #'ignore nil t) ; e.g. eglot's
    (odoo-xref-setup t)
    (should (eq (car xref-backend-functions) #'odoo-xref-backend))
    (odoo-xref-setup nil)
    (should-not (memq #'odoo-xref-backend xref-backend-functions))))

(provide 'odoo-xref-test)

;;; odoo-xref-test.el ends here
