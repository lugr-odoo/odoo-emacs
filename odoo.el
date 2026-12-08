;;; odoo.el --- Support for developing Odoo in Emacs -*- lexical-binding: t -*-
;;; Time-stamp: <2026-06-30 14:34:29 odoo>

;; Package-Version: 0.1
;; Package-Requires: ((emacs "30.1"))

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD
;;
;; Keywords: odoo, python, javascript, xml, tools

;;; Commentary:

;; Umbrella for the odoo-* layers.  `odoo-setup' loads each layer listed
;; in `odoo-features' independently, so a layer that fails to load is
;; reported and skipped while the others keep working, then turns on
;; `odoo-global-mode'.
;;
;;   (add-to-list 'load-path "/path/to/odoo-emacs")
;;   (require 'odoo)
;;   (odoo-setup)
;;
;; Layers (see development_log.org for the design):
;;   odoo-core       checkout, module, version, file-kind and upgrade-path
;;                   detection, the module dependency graph
;;   odoo-mode       the `odoo-mode' minor mode, its feature registry, and
;;                   editing code embedded in strings (needs edit-indirect)
;;   odoo-js         syntactic parsing of tours and Hoot tests
;;   odoo-imenu      imenu for tours, Hoot tests and data XML
;;   odoo-run        run Odoo in a comint buffer
;;   odoo-test       run the test at point
;;   odoo-find       find tests, tours and models by name
;;   odoo-xref       xref on fields and models in data XML
;;   odoo-dispatch   transient menu of all commands
;;   odoo-ls         odoo-ls through eglot          (optional)
;;   odoo-lint       ruff and in-house rules        (optional, ruff)
;;   odoo-templates  snippets, file templates, new module and model
;;                   (snippets need yasnippet)
;;   odoo-sql        highlight SQL strings in Python, find them for editing
;;   odoo-js-xml     highlight XML strings in Hoot tests, find them for editing

;;; Code:

(require 'odoo-core)

(declare-function odoo-global-mode "odoo-mode" (&optional arg))

(defcustom odoo-features
  '(odoo-mode odoo-imenu odoo-run odoo-test odoo-find odoo-xref odoo-sql
              odoo-js-xml odoo-templates odoo-dispatch)
  "Layers loaded by `odoo-setup'.
The optional layers `odoo-ls' and `odoo-lint' can be added here."
  :type '(repeat (choice (const odoo-mode) (const odoo-imenu)
                         (const odoo-run) (const odoo-test) (const odoo-find) (const odoo-xref)
                         (const odoo-dispatch) (const odoo-ls) (const odoo-lint)
                         (const odoo-templates) (const odoo-sql) (const odoo-js-xml)
                         symbol))
  :group 'odoo)

;;;###autoload
(defun odoo-setup ()
  "Load the layers in `odoo-features' and turn on `odoo-global-mode'.
Each layer is loaded independently: one that fails is reported with
`display-warning' and skipped.  Return a list of (FEATURE . ERROR) for
the layers that failed."
  (interactive)
  (let (failures)
    (dolist (feature odoo-features)
      (condition-case err
          (require feature)
        (error
         (push (cons feature err) failures)
         (display-warning 'odoo (format "Could not load `%s': %s"
                                        feature (error-message-string err))))))
    (when (fboundp 'odoo-global-mode)
      (odoo-global-mode 1))
    (nreverse failures)))

(provide 'odoo)

;;; odoo.el ends here
