;;; odoo-ls.el --- Odoo Language Server through eglot -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el (optional): glue between eglot and the Odoo
;; Language Server (odoo-ls), written and tested against version 1.6.2.
;; Definitions, references, hover, completion and symbols then come
;; from eglot's usual commands (`M-.', `M-?', eldoc, `completion-at-point').
;;
;; odoo-ls degrades silently or crashes on several misconfigurations
;; (missing typeshed, unwritable log directory, ambiguous workspace), so
;; `odoo-ls-doctor' checks them, and `odoo-ls-start' refuses to start a
;; server when a check fails.
;;
;; Workspace: eglot's project for files of an Odoo checkout is the
;; checkout itself (`odoo-root'), whatever repository a file is in, and
;; its workspace folders are `odoo-search-directories'.  odoo-ls then
;; finds Odoo and the addons directories in those folders by itself, so
;; no odools.toml is needed.  This only affects odoo-ls: the project is
;; given when eglot asks for it, from Python and XML buffers of a
;; checkout odoo-ls runs for; `project.el' commands and other eglot
;; servers are unchanged.
;;
;; Indexing a full checkout takes about 25 s and 3.4 GiB, and odoo-ls
;; keeps no index on disk, so servers are only started on request, or
;; with `odoo-ls-auto-start' when no other odoo-ls runs.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'project)
(require 'seq)
(require 'odoo-core)
(require 'odoo-mode)

(defcustom odoo-ls-executable "odoo_ls_server"
  "Name or path of the odoo-ls server executable.
The typeshed stubs must be in a `typeshed' directory next to it."
  :type 'string :group 'odoo)

(defconst odoo-ls-version "1.6.2"
  "Version of odoo-ls this package is written and tested against.")

(defcustom odoo-ls-log-level "info"
  "Log level passed to odoo-ls with `--log-level'.
odoo-ls itself defaults to \"trace\", which logs a lot."
  :type '(choice (const "error") (const "warn") (const "info")
                 (const "debug") (const "trace"))
  :group 'odoo)

(defcustom odoo-ls-logs-directory
  (locate-user-emacs-file "odoo-ls/logs/")
  "Directory where odoo-ls writes its logs; created when needed.
odoo-ls ignores a logs directory that does not exist, and crashes if it
cannot create its default one next to its executable."
  :type 'directory :group 'odoo)

(defcustom odoo-ls-config-file (locate-user-emacs-file "odoo-ls/odools.toml")
  "Configuration file written for odoo-ls and passed with `--config-path'.
odoo-ls takes no settings from the client, only from such files, which
it merges with the odools.toml files of the workspace.  This one holds
`odoo-ls--config'.  A workspace odools.toml setting the same keys to
other values makes odoo-ls reject the configuration."
  :type 'file :group 'odoo)

(defconst odoo-ls--config
  "# Written by odoo-ls.el: see `odoo-ls-config-file'.
[[config]]
name = \"default\"
# No TypeScript server: no JS/TS language features from odoo-ls.
tsserver_command = \"\"
"
  "Contents of `odoo-ls-config-file'.")

(defcustom odoo-ls-profile nil
  "Name of the odools.toml profile to select, or nil for the default."
  :type '(choice (const :tag "Default" nil) string) :group 'odoo)

(defcustom odoo-ls-auto-start nil
  "Non-nil means start odoo-ls on visiting a file of an Odoo module.
Only when no odoo-ls server runs yet, for this checkout or any other:
each one takes about 3.4 GiB.  The doctor's checks still apply; when
they fail, nothing starts and a message says so."
  :type 'boolean :group 'odoo)

(defconst odoo-ls-major-modes '(python-mode python-ts-mode nxml-mode)
  "Major modes whose buffers odoo-ls manages.")

(defconst odoo-ls--language-ids '("python" "python" "xml")
  "LSP language identifiers of `odoo-ls-major-modes', in the same order.")

(defclass odoo-ls-server (eglot-lsp-server)
  ((checkout :initform nil
             :documentation "Root of the Odoo checkout the server is for.")
   (ready :initform nil
          :documentation "Non-nil once the server finished indexing.")
   (profile :initform nil
            :documentation "The odools.toml profile to select, or nil.")
   (configuration :initform nil
                  :documentation "Last `$Odoo/setConfiguration' parameters.")
   (problems :initform nil
             :documentation "Messages of the last `$Odoo/diagnostic_config'.")
   (restart-timer :initform nil
                  :documentation "Pending restart asked by the server, if any."))
  :documentation "An eglot connection to odoo-ls.")

(defvar odoo-ls--servers nil
  "The odoo-ls servers created, live or not.")

(cl-defmethod initialize-instance :after ((server odoo-ls-server) &rest _)
  "Record SERVER, its checkout and the profile to select.
eglot creates servers with `default-directory' bound to the project
root, which is the checkout (see `odoo-ls--checkout-project'), on reconnection
too."
  (oset server checkout default-directory)
  (oset server profile odoo-ls-profile)
  (push server odoo-ls--servers))

(defun odoo-ls-servers ()
  "Return the running odoo-ls servers."
  (setq odoo-ls--servers (seq-filter #'jsonrpc-running-p odoo-ls--servers)))


;;;; Project, as seen by eglot

(defun odoo-ls--checkout-project (dir)
  "Return the odoo-ls project of DIR: its Odoo checkout, or nil."
  (when-let* ((root (odoo-root dir)))
    (list 'odoo-ls root (odoo-search-directories dir))))

(defun odoo-ls--project (dir)
  "Return the odoo-ls project of DIR for eglot, or nil.
For `project-find-functions'.  Only answers when eglot asks (that is,
`eglot-lsp-context' is non-nil) from a buffer of `odoo-ls-major-modes'
in a checkout an odoo-ls server runs for, so that eglot attaches such
buffers to that server.  `project.el' commands, and other eglot
servers, such as one for JavaScript, keep their usual project."
  (when-let* ((eglot-lsp-context)
              ((apply #'derived-mode-p odoo-ls-major-modes))
              ((odoo-ls-current-server dir)))
    (odoo-ls--checkout-project dir)))

(cl-defmethod project-root ((project (head odoo-ls)))
  "Return the root of the Odoo checkout PROJECT."
  (nth 1 project))

(cl-defmethod project-external-roots ((project (head odoo-ls)))
  "Return the repositories of PROJECT other than its checkout.
eglot sends them as more workspace folders."
  (remove (nth 1 project) (nth 2 project)))

(defun odoo-ls--git-files (repo)
  "Return the absolute names of the files git tracks in REPO, or nil."
  (with-temp-buffer
    (when (eq 0 (call-process "git" nil '(t nil) nil "-C" repo "ls-files" "-z"))
      (mapcar (lambda (file) (expand-file-name file repo))
              (split-string (buffer-string) "\0" t)))))

(cl-defmethod project-files ((project (head odoo-ls)) &optional dirs)
  "Return the files git tracks in the repositories of PROJECT, or of DIRS.
eglot uses them to watch directories for the server.  Repositories that
are not git checkouts contribute nothing."
  (seq-mapcat #'odoo-ls--git-files (odoo-repository-roots (or dirs (nth 2 project)))))


;;;; Doctor

(defun odoo-ls--executable ()
  "Return the absolute file name of `odoo-ls-executable', or nil."
  (let ((exe (if (file-name-absolute-p odoo-ls-executable)
                 odoo-ls-executable
               (executable-find odoo-ls-executable))))
    (and exe (file-executable-p exe) (file-truename exe))))

(defun odoo-ls--executable-version (exe)
  "Return the version EXE reports with `--version', or nil."
  (with-temp-buffer
    (and (eq 0 (ignore-errors (call-process exe nil '(t nil) nil "--version")))
         (progn (goto-char (point-min))
                (re-search-forward "\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" nil t))
         (match-string 1))))

(defun odoo-ls--inotify-limit ()
  "Return the inotify watch limit of this system, or nil if unknown."
  (let ((file "/proc/sys/fs/inotify/max_user_watches"))
    (and (file-readable-p file)
         (with-temp-buffer
           (insert-file-contents file)
           (string-to-number (buffer-string))))))

(defun odoo-ls-doctor-checks (&optional file)
  "Return the results of the doctor for starting odoo-ls on FILE's checkout.
Each check is (STATUS LABEL DETAIL), STATUS being `ok', `warn' or
`fail'.  A `fail' prevents `odoo-ls-start'.  FILE defaults as in
`odoo-root'."
  (let* ((exe (odoo-ls--executable))
         (version (and exe (odoo-ls--executable-version exe)))
         (stdlib (and exe (expand-file-name "typeshed/stdlib/builtins.pyi"
                                            (file-name-directory exe))))
         (logs (file-name-as-directory (expand-file-name odoo-ls-logs-directory)))
         (root (odoo-root file))
         (folders (and root (odoo-search-directories file)))
         (checkouts (seq-filter #'odoo--root-p folders))
         (python (or (executable-find "python3") (executable-find "python")))
         (limit (odoo-ls--inotify-limit)))
    (list
     (if exe
         (list 'ok "Executable" exe)
       (list 'fail "Executable" (format "`%s' not found; set `odoo-ls-executable'"
                                        odoo-ls-executable)))
     (cond ((not exe) (list 'fail "Version" "no executable"))
           ((equal version odoo-ls-version) (list 'ok "Version" version))
           (t (list 'warn "Version"
                    (format "%s, but this package is tested with %s"
                            (or version "unknown") odoo-ls-version))))
     (cond ((not exe) (list 'fail "Typeshed" "no executable"))
           ((file-exists-p stdlib) (list 'ok "Typeshed" (file-name-directory stdlib)))
           (t (list 'fail "Typeshed"
                    (format "%s missing: without it odoo-ls indexes no Python"
                            stdlib))))
     ;; Created by `odoo-ls-start', so it may not exist yet.
     (let ((existing (locate-dominating-file logs #'file-directory-p)))
       (if (and existing (file-writable-p existing))
           (list 'ok "Logs" logs)
         (list 'fail "Logs" (format "%s cannot be created or written" logs))))
     (cond ((not root)
            (list 'fail "Workspace" "not in an Odoo checkout; see `odoo-repositories'"))
           ((= (length checkouts) 1)
            (list 'ok "Workspace" (mapconcat #'abbreviate-file-name folders ", ")))
           (t (list 'fail "Workspace"
                    (format "%d Odoo checkouts among %s: odoo-ls needs exactly one"
                            (length checkouts)
                            (mapconcat #'abbreviate-file-name folders ", ")))))
     (if python
         (list 'ok "Python" python)
       (list 'fail "Python" "neither python3 nor python found in PATH"))
     (if (not (and limit root))
         (list 'ok "File watches" "limit unknown")
       (let ((dirs (length (seq-uniq (mapcar #'file-name-directory
                                             (project-files (list 'odoo-ls root folders)))))))
         (if (< dirs limit)
             (list 'ok "File watches" (format "%d directories, limit %d" dirs limit))
           (list 'warn "File watches"
                 (format "%d directories but a limit of %d: changes made outside \
Emacs may be missed; raise fs.inotify.max_user_watches" dirs limit))))))))

(defun odoo-ls--failures (results)
  "Return the elements of RESULTS, from the doctor, whose status is `fail'."
  (seq-filter (lambda (result) (eq (car result) 'fail)) results))

;;;###autoload
(defun odoo-ls-doctor ()
  "Check that odoo-ls can run for the current checkout, and show the result."
  (interactive)
  (let ((checks (odoo-ls-doctor-checks)))
    (with-current-buffer (get-buffer-create "*odoo-ls doctor*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,status ,label ,detail) checks)
          (insert (propertize (format "%-5s" status)
                              'face (pcase status ('ok 'success) ('warn 'warning) (_ 'error)))
                  (format "%-13s %s\n" label detail))))
      (special-mode)
      (display-buffer (current-buffer)))
    checks))


;;;; Starting

(defun odoo-ls--write-config ()
  "Write `odoo-ls--config' to `odoo-ls-config-file', unless already there.
Return its absolute name."
  (let ((file (expand-file-name odoo-ls-config-file)))
    (unless (and (file-readable-p file)
                 (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                        odoo-ls--config))
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert odoo-ls--config)))
    file))

(defun odoo-ls--contact ()
  "Return the command line starting odoo-ls, writing its config file first."
  (list (odoo-ls--executable)
        "--log-level" odoo-ls-log-level
        "--logs-directory" (expand-file-name odoo-ls-logs-directory)
        "--config-path" (odoo-ls--write-config)
        "--client-process-id" (number-to-string (emacs-pid))))

(defun odoo-ls-current-server (&optional dir)
  "Return the running odoo-ls server for the checkout of DIR, or nil.
DIR defaults to the current buffer's file or directory."
  (when-let* ((root (odoo-root dir)))
    (seq-find (lambda (server) (equal (oref server checkout) root))
              (odoo-ls-servers))))

;;;###autoload
(defun odoo-ls-start ()
  "Start odoo-ls for the current checkout, unless `odoo-ls-doctor' fails.
Return the server, or nil if one already runs for this checkout."
  (interactive)
  (if (odoo-ls-current-server)
      (progn (message "odoo-ls already runs for %s" (abbreviate-file-name (odoo-root)))
             nil)
    (when-let* ((failures (odoo-ls--failures (odoo-ls-doctor-checks))))
      (user-error "Not starting odoo-ls: %s: %s (see M-x odoo-ls-doctor)"
                  (nth 1 (car failures)) (nth 2 (car failures))))
    (odoo-ls--start)))

(defun odoo-ls--start ()
  "Start odoo-ls for the current checkout, the doctor having passed.
Return the server."
  ;; odoo-ls ignores a logs directory that doesn't exist.
  (make-directory odoo-ls-logs-directory t)
  ;; Stays after the server ends, but then answers nothing.
  (add-hook 'project-find-functions #'odoo-ls--project)
  (let ((project (odoo-ls--checkout-project default-directory)))
    (eglot odoo-ls-major-modes project 'odoo-ls-server (odoo-ls--contact)
           odoo-ls--language-ids)))

(defvar odoo-ls--auto-start-failed nil
  "Checkout roots where the doctor failed for `odoo-ls-auto-start'.
They are not checked again this session; \[odoo-ls-start] still is.")

(defun odoo-ls-setup-auto-start (enable)
  "Start odoo-ls per `odoo-ls-auto-start' when ENABLE, if no server is running.
For `odoo-mode-setup-functions'.  Waits for the buffer's real major
mode, and never asks anything."
  (when-let* (((and enable odoo-ls-auto-start
                    (apply #'derived-mode-p odoo-ls-major-modes)
                    (null (odoo-ls-servers))))
              (root (odoo-root))
              ((not (member root odoo-ls--auto-start-failed))))
    (if-let* ((failures (odoo-ls--failures (odoo-ls-doctor-checks))))
        (progn
          (push root odoo-ls--auto-start-failed)
          (message "odoo-ls not started: %s: %s (see M-x odoo-ls-doctor; not retried automatically this session)"
                   (nth 1 (car failures)) (nth 2 (car failures))))
      (odoo-ls--start))))

(odoo-mode-register t #'odoo-ls-setup-auto-start)


;;;; What the server asks for and tells

(cl-defmethod eglot-handle-request
  ((server odoo-ls-server) (_method (eql workspace/configuration)) &key items)
  "Answer SERVER's request for the profile to select, for each of ITEMS.
odoo-ls only asks for the \"Odoo\" section; null selects the default
profile.  Other servers keep eglot's handling."
  (vconcat (mapcar (lambda (item)
                     (let ((profile (oref server profile)))
                       (and profile (equal (plist-get item :section) "Odoo")
                            (list :selectedProfile profile))))
                   items)))

(defun odoo-ls--managed-buffer (server)
  "Return a buffer SERVER manages, or else the current buffer.
eglot 1.17.30's `eglot-shutdown' (also called by `eglot-reconnect')
first sends the current buffer's pending changes; in a buffer the server
does not manage that signals, and the server is killed instead of being
asked to exit."
  (or (seq-find (lambda (buf)
                  (with-current-buffer buf
                    (and (eglot-managed-p) (eq (eglot-current-server) server))))
                (buffer-list))
      (current-buffer)))

(cl-defmethod eglot-handle-notification
  ((server odoo-ls-server) (_method (eql $Odoo/restartNeeded)) &rest _)
  "Restart SERVER, which asked for it after a branch or configuration change.
Requests coming in a burst restart it once."
  (unless (oref server restart-timer)
    (message "odoo-ls asked to be restarted (branch or configuration change); restarting")
    (oset server restart-timer
          (run-with-timer 1 nil (lambda ()
                                  (oset server restart-timer nil)
                                  (when (jsonrpc-running-p server)
                                    ;; The new server takes its profile from
                                    ;; this binding (see `initialize-instance').
                                    (let ((odoo-ls-profile (oref server profile)))
                                      (with-current-buffer (odoo-ls--managed-buffer server)
                                        (eglot-reconnect server)))))))))

(cl-defmethod eglot-handle-notification
  ((_server odoo-ls-server) (_method (eql Odoo/displayCrashNotification))
   &key crashInfo &allow-other-keys)
  "Show the crash report odoo-ls sends just before dying, with CRASHINFO."
  (with-current-buffer (get-buffer-create "*odoo-ls crash*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert crashInfo "\n\nLogs: " (expand-file-name odoo-ls-logs-directory) "\n"))
    (special-mode))
  (display-warning 'odoo "odoo-ls crashed; see the *odoo-ls crash* buffer" :error))

(cl-defmethod eglot-handle-notification
  ((_server odoo-ls-server) (_method (eql $Odoo/invalid_python_path)) &rest _)
  "Warn that odoo-ls could not use its Python interpreter."
  (display-warning 'odoo "odoo-ls could not use its Python interpreter; set \
`python_path' in odools.toml, or put python3 in PATH" :warning))

(cl-defmethod eglot-handle-notification
  ((server odoo-ls-server) (_method (eql $Odoo/diagnostic_config))
   &key action messages &allow-other-keys)
  "Record in SERVER the configuration problems it reports in MESSAGES.
ACTION \"extend\" adds them to the previous ones."
  (let ((new (mapcar (lambda (m) (plist-get m :message)) messages)))
    (oset server problems (if (equal action "extend")
                              (append (oref server problems) new)
                            new))
    (when new
      (message "odoo-ls reports %d configuration problem(s); see M-x odoo-ls-show-config"
               (length (oref server problems))))))

(cl-defmethod eglot-handle-notification
  ((server odoo-ls-server) (_method (eql $Odoo/setConfiguration)) &rest params)
  "Record in SERVER the configuration it resolved, PARAMS.
For `odoo-ls-show-config'."
  (oset server configuration params))

(cl-defmethod eglot-handle-notification
  ((server odoo-ls-server) (_method (eql $Odoo/loadingStatusUpdate)) status)
  "Record in SERVER, and say, that it started or finished indexing.
STATUS is \"start\" or \"stop\"."
  (pcase status
    ("start" (oset server ready nil) (message "odoo-ls: indexing…"))
    ("stop" (oset server ready t) (message "odoo-ls: ready"))))

(defun odoo-ls--decode-nbsp (value)
  "Return VALUE, a JSON value, with leading `&nbsp;'s of its lines made spaces.
odoo-ls replaces each leading space of docstring lines with an `&nbsp;'
entity, so that markdown does not take indented lines for code; Emacs's
markdown rendering shows them verbatim.  Only runs at the start of a
line are undone, as odoo-ls makes them: an `&nbsp;' elsewhere in the
text is left alone."
  (cond ((stringp value)
         (if (string-search "&nbsp;" value)
             (replace-regexp-in-string
              "^\\(?:&nbsp;\\)+"
              (lambda (run) (make-string (/ (length run) (length "&nbsp;")) ?\s))
              value t t)
           value))
        ((vectorp value) (cl-map 'vector #'odoo-ls--decode-nbsp value))
        ((proper-list-p value) (mapcar #'odoo-ls--decode-nbsp value))
        (t value)))

(cl-defmethod jsonrpc-convert-from-endpoint ((_server odoo-ls-server) _remote-message)
  "Adapt messages from odoo-ls to what eglot expects.
Bare-value parameters are wrapped into a vector: odoo-ls sends some
notifications with a string or a boolean as their parameters, where
JSON-RPC wants an object or an array, and eglot spreads parameters with
`append', which turns a string into characters and signals on a boolean
\(`$Odoo/jsLsStatus' sends false at each start).  In results, `&nbsp;'
entities become spaces (see `odoo-ls--decode-nbsp')."
  (let* ((message (cl-call-next-method))
         (params (plist-get message :params)))
    (when (plist-member message :result)
      (setq message (plist-put message :result
                               (odoo-ls--decode-nbsp (plist-get message :result)))))
    (if (or (null params) (consp params) (vectorp params))
        message
      (plist-put message :params (vector params)))))

(defun odoo-ls-show-config ()
  "Show the configuration and problems the current odoo-ls server reported."
  (interactive)
  (let ((server (or (odoo-ls-current-server)
                    (user-error "No odoo-ls server runs for this checkout"))))
    (with-current-buffer (get-buffer-create "*odoo-ls config*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Problems:\n")
        (dolist (problem (or (oref server problems) '("none")))
          (insert "- " problem "\n"))
        (insert "\nConfiguration file (as odoo-ls resolved it):\n"
                (pp-to-string (plist-get (oref server configuration) :configFile))))
      (special-mode)
      (display-buffer (current-buffer)))))

(keymap-set odoo-command-map "l" #'odoo-ls-start)
(keymap-set odoo-command-map "d" #'odoo-ls-doctor)
(keymap-set odoo-command-map "c" #'odoo-ls-show-config)

(provide 'odoo-ls)

;;; odoo-ls.el ends here
