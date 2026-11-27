;;; odoo-keys-test.el --- Tests for odoo-command-map -*- lexical-binding: t -*-

;;; Commentary:

;; Every layer adds its own keys to `odoo-command-map'; check they all
;; lead to commands and that no layer takes a default prefix.

;;; Code:

(require 'ert)
(require 'odoo-run)
(require 'odoo-test)
(require 'odoo-templates)
(require 'odoo-sql)
(require 'odoo-ls)
(require 'odoo-find)
(require 'odoo-dispatch)

(ert-deftest odoo-keys-test-command-map-binds-commands ()
  (let ((n 0))
    (map-keymap (lambda (key def)
                  (setq n (1+ n))
                  (should (equal (cons (key-description (vector key)) (commandp def))
                                 (cons (key-description (vector key)) t))))
                odoo-command-map)
    (should (= n 20))))

(ert-deftest odoo-keys-test-no-default-prefix ()
  (should-not (cdr odoo-mode-map)))

(provide 'odoo-keys-test)

;;; odoo-keys-test.el ends here
