;;; odoo-ls-integration.el --- odoo-ls.el against the real server -*- lexical-binding: t -*-

;;; Commentary:

;; Run with `make test-ls', after `make odoo-ls'.  Not part of `make
;; check': indexing a checkout takes about 25 s and 3.4 GiB.  Skipped
;; when the server or the checkout is missing.  The checkout is
;; $ODOO_LS_TEST_ROOT, by default ../odoo next to this repository.
;;
;; Besides the features, this checks at run time what reading the
;; sources says: eglot sends odoo-ls nothing outside the requests it
;; handles (any other request makes odoo-ls 1.6.2 panic), so the server
;; is alive after each step.

;;; Code:

(require 'ert)
(require 'xref)
(require 'odoo-ls)

(defconst odoo-ls-integration--repo
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "This repository.")

(defconst odoo-ls-integration--root
  (file-name-as-directory
   (expand-file-name (or (getenv "ODOO_LS_TEST_ROOT") "../odoo") odoo-ls-integration--repo))
  "The Odoo checkout to index.")

(defconst odoo-ls-integration--exe
  (expand-file-name ".cache/odoo-ls/bin/odoo_ls_server" odoo-ls-integration--repo)
  "The server downloaded by `make odoo-ls'.")

(defun odoo-ls-integration--wait (predicate seconds)
  "Wait up to SECONDS for PREDICATE to return non-nil; return its value."
  (let ((deadline (+ (float-time) seconds)) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    value))

(defun odoo-ls-integration--visit (rel regexp &optional group)
  "Visit REL in the checkout, at the first match of REGEXP; return the buffer.
Point goes to the start of GROUP of the match, by default the whole of it.
Places are found by text, not line numbers, so any branch works."
  (with-current-buffer (find-file-noselect (expand-file-name rel odoo-ls-integration--root))
    (goto-char (point-min))
    (re-search-forward regexp)
    (goto-char (match-beginning (or group 0)))
    (current-buffer)))

(defun odoo-ls-integration--line (rel regexp)
  "Return the line of the first match of REGEXP in REL in the checkout."
  (with-current-buffer (odoo-ls-integration--visit rel regexp)
    (line-number-at-pos)))

(defun odoo-ls-integration--definitions ()
  "Return (FILE . LINE) of the definitions eglot finds at point."
  (mapcar (lambda (item)
            (let ((loc (xref-item-location item)))
              (cons (file-relative-name (xref-location-group loc) odoo-ls-integration--root)
                    (xref-location-line loc))))
          (xref-backend-definitions 'eglot (xref-backend-identifier-at-point 'eglot))))

(ert-deftest odoo-ls-integration ()
  (skip-unless (file-executable-p odoo-ls-integration--exe))
  (skip-unless (file-directory-p (expand-file-name "addons/mrp" odoo-ls-integration--root)))
  (let* ((logs (make-temp-file "odoo-ls-logs" t))
         (odoo-ls-executable odoo-ls-integration--exe)
         (odoo-ls-logs-directory logs)
         (odoo-ls-config-file (expand-file-name "odools.toml" logs))
         (odoo-repositories nil)
         (odoo-ls--servers nil)
         (inhibit-message nil)
         (py (odoo-ls-integration--visit "addons/mrp/report/mrp_report_bom_structure.py"
                                         "\\_<bom\\.\\(product_tmpl_id\\)" 1))
         (field-line (odoo-ls-integration--line "addons/mrp/models/mrp_bom.py"
                                                "^    product_tmpl_id = fields\\.Many2one("))
         (start (float-time))
         server)
    (unwind-protect
        (progn
          (with-current-buffer py (odoo-ls-start))
          (setq server (with-current-buffer py (odoo-ls-current-server)))
          (should server)
          (should (odoo-ls-integration--wait (lambda () (oref server ready)) 180))
          (message "odoo-ls indexed %s in %.1fs" odoo-ls-integration--root
                   (- (float-time) start))
          ;; Our config file disables tsserver: no "tsserver unable to
          ;; start" problem, and nothing else rejected.
          (should-not (oref server problems))
          (with-current-buffer py
            (should (eglot-managed-p))
            ;; Definition: `bom.product_tmpl_id' → the field of mrp.bom.
            (should (member (cons "addons/mrp/models/mrp_bom.py" field-line)
                            (odoo-ls-integration--definitions)))
            (should (jsonrpc-running-p server))
            ;; References.
            (xref-backend-references 'eglot (xref-backend-identifier-at-point 'eglot))
            (should (jsonrpc-running-p server))
            ;; Everything eldoc would ask at point (hover; signature help and
            ;; highlights are not advertised by odoo-ls, so eglot must not ask).
            (let ((answers 0))
              (run-hook-with-args 'eldoc-documentation-functions
                                  (lambda (&rest _) (setq answers (1+ answers))))
              (odoo-ls-integration--wait (lambda () (> answers 0)) 10)
              (should (> answers 0)))
            (should (jsonrpc-running-p server))
            ;; Completion after `bom.'.
            (save-excursion
              (let ((capf (eglot-completion-at-point)))
                (should capf)
                (should (all-completions "" (nth 2 capf)))))
            (should (jsonrpc-running-p server))
            ;; Symbols, for imenu.
            (should (funcall imenu-create-index-function))
            (should (jsonrpc-running-p server)))
          ;; Hover over a field class: its docstring has indented lines,
          ;; which odoo-ls sends as `&nbsp;' entities; they arrive as spaces.
          (with-current-buffer (odoo-ls-integration--visit
                                "addons/mrp/models/mrp_bom.py" "fields\\.\\(Many2one\\)(" 1)
            (should (odoo-ls-integration--wait #'eglot-managed-p 5))
            (let ((docs nil))
              (run-hook-with-args 'eldoc-documentation-functions
                                  (lambda (doc &rest _) (when (stringp doc) (push doc docs))))
              (odoo-ls-integration--wait (lambda () docs) 10)
              (message "Hover on Many2one: %S" (truncate-string-to-width (or (car docs) "") 200))
              (should (seq-some (lambda (d) (string-match-p "\n +[^ \n]" d)) docs))
              (should-not (seq-some (lambda (d) (string-search "&nbsp;" d)) docs)))
            (should (jsonrpc-running-p server)))
          ;; A data XML file is managed by the same server.
          (with-current-buffer (odoo-ls-integration--visit
                                "addons/mrp/views/mrp_bom_views.xml"
                                "<field name=\"model\">\\(mrp\\.bom\\)<" 1)
            (should (odoo-ls-integration--wait #'eglot-managed-p 5))
            (odoo-ls-integration--definitions)
            (should (jsonrpc-running-p server)))
          ;; A restart asked by the server: a new server for the same checkout.
          (setq start (float-time))
          (eglot-handle-notification server '$Odoo/restartNeeded)
          (let ((new (odoo-ls-integration--wait
                      (lambda () (let ((s (with-current-buffer py (odoo-ls-current-server))))
                                   (and s (not (eq s server)) s)))
                      60)))
            (should new)
            (should-not (jsonrpc-running-p server))
            (should (odoo-ls-integration--wait (lambda () (oref new ready)) 180))
            (message "odoo-ls restarted and indexed again in %.1fs" (- (float-time) start))
            (setq server new)))
      (when (and server (jsonrpc-running-p server))
        (with-current-buffer (odoo-ls--managed-buffer server)
          (eglot-shutdown server)))
      (should-not (and server (jsonrpc-running-p server)))
      (delete-directory logs t))))

(provide 'odoo-ls-integration)

;;; odoo-ls-integration.el ends here
