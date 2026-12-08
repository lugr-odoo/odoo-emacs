;;; odoo-dispatch.el --- Transient menu for Odoo commands -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: `odoo-dispatch', a transient menu over the
;; commands of the other layers.  Its header shows what the DWIM
;; commands resolved (module, version, database, test at point) before
;; anything runs.  A command is only listed when its layer is loaded, so
;; a layer that failed to load just disappears from the menu; editing a
;; string is listed when a loaded layer offers strings in this buffer.

;;; Code:

(require 'transient)
(require 'odoo-core)
(require 'odoo-mode)
(require 'odoo-js)

;; Other layers are optional: their functions are only called when
;; their feature is loaded.
(declare-function odoo-run-database "odoo-run" (&optional prompt setting))
(declare-function odoo-run-live-buffers "odoo-run" ())
(declare-function odoo-run-ports "odoo-run" (buffer))
(declare-function odoo-test-target "odoo-test" (scope))
(declare-function odoo-test-known-database "odoo-test" ())
(declare-function odoo-ls-current-server "odoo-ls" (&optional dir))

(defun odoo-dispatch--none (text)
  "Return TEXT as shown for an absent or unknown value."
  (propertize text 'face 'shadow))

(defun odoo-dispatch--line (label function)
  "Return a header line showing LABEL and the value of calling FUNCTION.
An error in FUNCTION shows as its message: the menu must open even
when the context cannot be worked out."
  (concat (propertize (format "%-9s " label) 'face 'transient-heading)
          (condition-case err
              (or (funcall function) (odoo-dispatch--none "none"))
            (error (odoo-dispatch--none (error-message-string err))))))

(defun odoo-dispatch--checkout ()
  "Return the version and root of the current checkout."
  (if-let* ((root (odoo-root)))
      (let ((version (odoo-version root)))
        (format "%s  %s"
                (if version (format "%d.%d" (car version) (cadr version)) "?")
                (abbreviate-file-name root)))
    (odoo-dispatch--none "none found; see `odoo-repositories'")))

(defun odoo-dispatch--module ()
  "Return the current module and kind of file, or nil."
  (when-let* ((module (odoo-module-name)))
    (let ((kind (or odoo-buffer-kind (odoo-file-kind))))
      (if kind (format "%s  (%s)" module kind) module))))

(defun odoo-dispatch--database ()
  "Return the databases the run and test commands would use."
  (let* ((name (lambda (db) (or db (odoo-dispatch--none "Odoo's configuration"))))
         (run (odoo-run-database))
         (test (and (featurep 'odoo-test)
                    (or (odoo-test-known-database)
                        (odoo-dispatch--none "asked on the first run")))))
    (if (and (featurep 'odoo-test) (not (equal run test)))
        (format "%s  tests: %s" (funcall name run) (funcall name test))
      (funcall name run))))

(defun odoo-dispatch--target ()
  "Return what `odoo-test-dwim' would run from point.
In tour files, only the tour is shown: finding the tests starting it
searches the repositories and may ask to choose, which a menu header
must not do."
  (if (eq (or odoo-buffer-kind (odoo-file-kind)) 'tour)
      (let ((tour (odoo-js-tour-at-point)))
        (format "tests starting %s"
                (if tour (odoo-js-tour-name tour) "a tour of this file (asked)")))
    (string-join (plist-get (odoo-test-target 'point) :tags) ",")))

(defun odoo-dispatch--running ()
  "Return the Odoo buffers running, with their ports, or nil."
  (when-let* ((live (odoo-run-live-buffers)))
    (mapconcat (lambda (buf)
                 (let ((ports (odoo-run-ports buf)))
                   (if ports
                       (format "%s (port %d)" (buffer-name buf) (car ports))
                     (buffer-name buf))))
               live ", ")))

(defun odoo-dispatch--language-server ()
  "Return the state of odoo-ls for the current checkout."
  (if-let* ((server (odoo-ls-current-server)))
      (if (slot-value server 'ready) "odoo-ls ready" "odoo-ls indexing…")
    (odoo-dispatch--none "odoo-ls not running")))

(defun odoo-dispatch--header ()
  "Return the menu header describing the current Odoo context.
Each line is computed on its own; lines about a layer that is not
loaded are left out."
  (string-join
   (delq nil
         (list (odoo-dispatch--line "Checkout" #'odoo-dispatch--checkout)
               (odoo-dispatch--line "Module" #'odoo-dispatch--module)
               (and (featurep 'odoo-run)
                    (odoo-dispatch--line "Database" #'odoo-dispatch--database))
               (and (featurep 'odoo-test)
                    (odoo-dispatch--line "At point" #'odoo-dispatch--target))
               (and (featurep 'odoo-run)
                    (odoo-dispatch--line "Running" #'odoo-dispatch--running))
               (and (featurep 'odoo-ls)
                    (odoo-dispatch--line "Language" #'odoo-dispatch--language-server))))
   "\n"))

;;;###autoload (autoload 'odoo-dispatch "odoo-dispatch" nil t)
(transient-define-prefix odoo-dispatch ()
  "Show a menu of Odoo commands."
  [:description odoo-dispatch--header
   ["Run"
    :if (lambda () (featurep 'odoo-run))
    ("x" "Run with arguments" odoo-run)
    ("s" "Start server" odoo-start)
    ("k" "Stop server" odoo-stop)
    ("g" "Rerun" odoo-run-rerun)]
   ["Test"
    :if (lambda () (featurep 'odoo-test))
    ("t" "Test at point" odoo-test-dwim)
    ("T" "Test file" odoo-test-file)
    ("m" "Test module" odoo-test-module)
    ("r" "Rerun tests" odoo-test-rerun)
    ("e" "List failures" odoo-test-failures)]
   ["Navigate"
    :if (lambda () (featurep 'odoo-test))
    ("j" "Tour <-> test" odoo-tour-toggle)
    ("/" "Find test or tour" odoo-find-test :if (lambda () (featurep 'odoo-find)))
    ("f" "Find model" odoo-find-model :if (lambda () (featurep 'odoo-find)))]
   ["Create & edit"
    ("N" "New module" odoo-new-module
     :if (lambda () (featurep 'odoo-templates)))
    ("M" "New model" odoo-new-model
     :if (lambda () (featurep 'odoo-templates)))
    ("i" "Insert record" odoo-insert-record
     :if (lambda () (featurep 'odoo-templates)))
    ("'" "Edit SQL/XML string" odoo-edit-string-dwim
     :if (lambda () odoo-edit-string-functions))]
   ["Language server"
    :if (lambda () (featurep 'odoo-ls))
    ("l" "Start odoo-ls" odoo-ls-start)
    ("d" "Doctor" odoo-ls-doctor)
    ("c" "Show config" odoo-ls-show-config)]])

(keymap-set odoo-command-map "." #'odoo-dispatch)

(provide 'odoo-dispatch)

;;; odoo-dispatch.el ends here
