;;; odoo-js-xml.el --- XML strings in Hoot tests -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: XML strings in Hoot tests are highlighted as XML,
;; the way org highlights source blocks: the string is fontified in a
;; hidden `nxml-mode' buffer and its faces are copied back.  XML strings
;; are string literals, template or quoted:
;;
;; - given to `arch', as `arch: `...`' or `arch = `...`';
;; - right after a `/* xml */' comment;
;; - tagged as Owl templates, `xml`...`'.
;;
;; Their substitutions, `${...}', get the face `odoo-js-xml-substitution'.
;; Turn this off with `odoo-js-xml-fontify'.  `odoo-edit-string-dwim'
;; edits the XML string at point in an `nxml-mode' buffer.  Detection is
;; syntactic and local: an arch kept in a variable first is not
;; recognised.

;;; Code:

(require 'nxml-mode)
(require 'odoo-core)
(require 'odoo-mode)

(defcustom odoo-js-xml-fontify t
  "Non-nil means highlight XML strings as XML in Hoot tests."
  :type 'boolean :group 'odoo)

(defface odoo-js-xml-substitution
  '((t :inherit font-lock-variable-use-face))
  "Face of the substitutions `${...}' of XML template literals."
  :group 'odoo)


;;;; Finding XML strings

(defun odoo-js-xml--xml-p (open)
  "Return non-nil if the string opening at OPEN is XML.
That is, if it is tagged `xml', follows a `/* xml */' comment, or is
the value of `arch' in an object or an assignment."
  (save-excursion
    (goto-char open)
    (or (and (eq (char-after open) ?`)
             (looking-back "\\_<xml[ \t]*" (line-beginning-position)))
        (progn
          (skip-chars-backward " \t\n")
          (looking-back "/\\*[ \t]*xml[ \t]*\\*/" (line-beginning-position)))
        (progn
          (forward-comment (- (buffer-size)))
          (and (memq (char-before) '(?: ?=))
               (not (memq (char-before (1- (point))) '(?= ?! ?< ?>)))
               (progn
                 (backward-char)
                 (skip-chars-backward " \t")
                 (looking-back "\\_<arch" (line-beginning-position))))))))

(defun odoo-js-xml-string-at (&optional pos)
  "Return the XML string around POS (default point), or nil.
The value is a cons (BEG . END), the bounds of its contents."
  (let ((ppss (odoo-syntax-ppss pos)))
    (and (nth 3 ppss) (odoo-js-xml--string (nth 8 ppss)))))

(defun odoo-js-xml--string (open)
  "Return (BEG . END) of the XML string opening at OPEN, or nil."
  (let ((after (ignore-errors (scan-sexps open 1))))
    (and after (odoo-js-xml--xml-p open)
         (cons (1+ open) (1- after)))))


;;;; Highlighting

(defvar odoo-js-xml--fontify-buffer nil
  "The hidden `nxml-mode' buffer XML strings are fontified in.")

(defvar rng-nxml-auto-validate-flag)

(defun odoo-js-xml--fontify-buffer ()
  "Return the hidden `nxml-mode' buffer, creating it if needed.
The user's mode hooks are not run, nor validation, which would only
report that a fragment has no schema."
  (unless (buffer-live-p odoo-js-xml--fontify-buffer)
    (setq odoo-js-xml--fontify-buffer
          (with-current-buffer (generate-new-buffer " *odoo-js-xml-fontify*")
            (let ((rng-nxml-auto-validate-flag nil))
              (delay-mode-hooks (nxml-mode)))
            (current-buffer))))
  odoo-js-xml--fontify-buffer)

(defun odoo-js-xml--fontify-string (bounds)
  "Highlight the XML string of BOUNDS, a cons (BEG . END)."
  (odoo-fontify-as (car bounds) (cdr bounds) (odoo-js-xml--fontify-buffer))
  (save-excursion
    (goto-char (car bounds))
    (while (re-search-forward "\\${[^{}]*}" (cdr bounds) t)
      (put-text-property (match-beginning 0) (match-end 0)
                         'face 'odoo-js-xml-substitution))))

(defun odoo-js-xml--fontify-matcher (limit)
  "Highlight the XML strings from point to LIMIT; return nil.
A font-lock matcher that does the highlighting itself, appended to the
keywords so that it runs after the string face is applied.  A string
that starts before point is highlighted whole."
  (let ((ppss (odoo-syntax-ppss (point))))
    (when (nth 3 ppss)
      (when-let* ((bounds (odoo-js-xml--string (nth 8 ppss))))
        (odoo-js-xml--fontify-string bounds))
      (goto-char (min limit (or (ignore-errors (scan-sexps (nth 8 ppss) 1)) limit)))))
  (while (re-search-forward "[`\"']" limit t)
    (let ((open (1- (point)))
          (ppss (odoo-syntax-ppss (point))))
      (when (and (nth 3 ppss) (= (nth 8 ppss) open))
        (when-let* ((bounds (odoo-js-xml--string open)))
          (odoo-js-xml--fontify-string bounds))
        (goto-char (min limit (or (ignore-errors (scan-sexps open 1)) limit))))))
  nil)

(defconst odoo-js-xml--font-lock-keywords '((odoo-js-xml--fontify-matcher))
  "Font-lock keywords highlighting XML strings.")

(defun odoo-js-xml-setup-fontify (enable)
  "Highlight XML strings in this buffer if ENABLE and `odoo-js-xml-fontify'.
For `odoo-mode-setup-functions'."
  (when (derived-mode-p 'js-base-mode)
    (if (and enable odoo-js-xml-fontify)
        (font-lock-add-keywords nil odoo-js-xml--font-lock-keywords 'append)
      (font-lock-remove-keywords nil odoo-js-xml--font-lock-keywords))
    (font-lock-flush)))

(odoo-mode-register 'hoot #'odoo-js-xml-setup-fontify)


;;;; Editing

(defun odoo-js-xml--edit-string ()
  "Return the XML string at point for `odoo-edit-string-dwim', or nil."
  (when-let* ((bounds (odoo-js-xml-string-at)))
    (list :beg (car bounds) :end (cdr bounds) :mode #'nxml-mode)))

(defun odoo-js-xml-setup-edit (enable)
  "Let `odoo-edit-string-dwim' edit XML strings here if ENABLE, else not.
For `odoo-mode-setup-functions'."
  (if enable
      (add-hook 'odoo-edit-string-functions #'odoo-js-xml--edit-string nil t)
    (remove-hook 'odoo-edit-string-functions #'odoo-js-xml--edit-string t)))

(odoo-mode-register 'hoot #'odoo-js-xml-setup-edit)

(provide 'odoo-js-xml)

;;; odoo-js-xml.el ends here
