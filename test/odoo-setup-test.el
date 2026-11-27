;;; odoo-setup-test.el --- Tests for odoo.el -*- lexical-binding: t -*-

;;; Commentary:

;; `odoo-setup' must load every layer it can and report the rest.

;;; Code:

(require 'ert)
(require 'odoo)

(ert-deftest odoo-setup-test-broken-layer-is-isolated ()
  (let ((odoo-features '(odoo-mode odoo-setup-test-missing-layer odoo-run))
        (warning-minimum-log-level :emergency)
        (warning-minimum-level :emergency))
    (unwind-protect
        (let ((failures (odoo-setup)))
          (should (equal (mapcar #'car failures)
                         '(odoo-setup-test-missing-layer)))
          (should (featurep 'odoo-run))
          (should odoo-global-mode))
      (when (fboundp 'odoo-global-mode)
        (odoo-global-mode -1)))))

(provide 'odoo-setup-test)

;;; odoo-setup-test.el ends here
