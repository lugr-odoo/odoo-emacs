;;; odoo-run.el --- Run Odoo servers from Emacs -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 2 of odoo.el: start, stop and re-run `odoo-bin' in a comint
;; buffer (so pdb stays interactive) with `compilation-shell-minor-mode'
;; for clickable errors.  One buffer per database.
;;
;; Every run, tests included, starts Odoo's HTTP server.  So that runs
;; on several databases can coexist, a run started while another Odoo
;; buffer is live gets free ports with `--http-port' and `--gevent-port',
;; appended to its command line and shown in its buffer.
;;
;; The command line is built by a pure function, `odoo-run-command', so
;; what will run can always be shown and edited before it runs.

;;; Code:

(require 'comint)
(require 'compile)
(require 'seq)
(require 'odoo-core)
(require 'odoo-mode)

(defcustom odoo-executable-path nil
  "Path to the Odoo executable.
When nil, the `odoo-bin' at the root of the current checkout is used."
  :type '(choice (const :tag "Detect" nil) file) :group 'odoo)

(defcustom odoo-executable-args nil
  "List of arguments to pass to the Odoo executable."
  :type '(repeat string) :group 'odoo)

(defcustom odoo-process-start-hook nil
  "Hook run after an Odoo process starts, in its buffer."
  :type 'hook :group 'odoo)

(defcustom odoo-python-executable nil
  "Python interpreter running the Odoo executable, or nil.
When nil, the executable is run directly and its shebang picks the
interpreter.  Set this to a virtualenv's python otherwise."
  :type '(choice (const :tag "Executable's shebang" nil) file) :group 'odoo)

(defcustom odoo-database-name nil
  "Database to run Odoo on.
nil means passing no `-d', so Odoo's own configuration (e.g. `db_name'
in ~/.odoorc) decides.  A string names the database.  A function is
called with no argument in the buffer a command is run from, and
returns a database name or nil.  A prefix argument to the run commands
prompts for the database instead: empty input lets Odoo's
configuration decide, and \\<minibuffer-local-map>\\[next-history-element] offers the one given here."
  :type '(choice (const :tag "Odoo's configuration" nil)
                 (string :tag "Database")
                 (function :tag "Function returning a name"))
  :group 'odoo)

(defcustom odoo-run-stop-timeout 5
  "Seconds to wait for Odoo to stop after an interrupt before killing it."
  :type 'number :group 'odoo)

(defvar odoo-run-database-history nil
  "Minibuffer history of database names.")

(defvar odoo-run-arguments-history nil
  "Minibuffer history of extra Odoo arguments.")

(defvar-local odoo-run--command nil
  "Command line, a list of strings, last run in this Odoo buffer.
Without the port arguments, which are chosen anew on each run.")

(defvar-local odoo-run--ports nil
  "List (HTTP GEVENT) of the ports given to this buffer's Odoo, or nil.
nil means none were given, so Odoo uses its configured ports.")

(defvar odoo-run--last nil
  "Plist (:buffer-name :directory :command) of the last `odoo-run' or `odoo-start'.")

(defvar odoo-run-exit-functions nil
  "Abnormal hook run in an Odoo buffer when its process exits by itself.
Each function is called with the process.  Not run when the process
was stopped from Emacs, to be restarted or by `odoo-stop'.  Meant to be
set buffer-locally, e.g. by `odoo-test' to report test results.")

(defvar-keymap odoo-run-command-mode-map
  :doc "Keys of `odoo-run-command-mode'."
  :suppress t
  "k" #'odoo-stop
  "r" #'odoo-run-rerun
  "g" #'odoo-run-rerun
  "q" #'quit-window
  "n" #'compilation-next-error
  "p" #'compilation-previous-error
  "i" #'odoo-run-input)

(define-minor-mode odoo-run-command-mode
  "Read-only Odoo buffer where letters are commands, not input.
On in each run until \\<odoo-run-command-mode-map>\\[odoo-run-input] \
turns it off to type to the process, e.g. at a pdb
prompt; \\<odoo-run-mode-map>\\[odoo-run-command-mode] or the end of \
the process turns it back on.

\\{odoo-run-command-mode-map}"
  :lighter nil
  (setq buffer-read-only odoo-run-command-mode)
  (force-mode-line-update))

(defun odoo-run-input ()
  "Turn off `odoo-run-command-mode', to type input to the process."
  (interactive)
  (odoo-run-command-mode -1)
  (goto-char (point-max))
  (message "%s" (substitute-command-keys
                 "Typing goes to Odoo; \\<odoo-run-mode-map>\\[odoo-run-command-mode] \
for commands again")))

(define-derived-mode odoo-run-mode comint-mode
  '(odoo-run-command-mode "Odoo" "Odoo:input")
  "Major mode for buffers running an Odoo server.
Output is coloured by comint; Python tracebacks are clickable thanks to
`compilation-shell-minor-mode'.  The buffer starts in
`odoo-run-command-mode', read-only with single-letter commands; turn it
off to give the process input, e.g. for pdb.  Keys bound in
`odoo-mode-map', such as a prefix for `odoo-command-map', work here too.

\\{odoo-run-mode-map}"
  :group 'odoo
  (compilation-shell-minor-mode 1)
  (odoo-run-command-mode 1))

(keymap-set odoo-run-mode-map "C-c C-i" #'odoo-run-command-mode)
(set-keymap-parent odoo-run-mode-map
                   (make-composed-keymap odoo-mode-map comint-mode-map))


;;;; Building the command

(defun odoo-run-database (&optional prompt setting)
  "Return the database to run Odoo on, or nil to let Odoo decide.
SETTING, nil, a string or a function as described for
`odoo-database-name', defaults to the value of that option.  With
PROMPT non-nil, ask instead, offering the database SETTING gives with
\\<minibuffer-local-map>\\[next-history-element].  Empty input means no database, letting Odoo's
configuration decide; with PROMPT `default', it means the database
SETTING gives, which the prompt shows."
  (let* ((setting (or setting odoo-database-name))
         (given (cond ((stringp setting) setting)
                      ((functionp setting) (funcall setting)))))
    (if (not prompt)
        given
      (let ((db (read-from-minibuffer
                 (if (eq prompt 'default) (format-prompt "Database" given) "Database: ")
                 nil nil nil 'odoo-run-database-history given)))
        (cond ((not (string-empty-p db)) db)
              ((eq prompt 'default) given))))))

(defun odoo-run-command (args &optional database root)
  "Return the command line, a list of strings, running Odoo with ARGS.
DATABASE, if non-nil, is passed with `-d'.  The executable is
`odoo-executable-path', or else the `odoo-bin' of checkout ROOT, which
defaults to the current one; `odoo-executable-args' come before ARGS."
  (let* ((root (or root (odoo-root)))
         (exe (cond (odoo-executable-path (expand-file-name odoo-executable-path))
                    (root (expand-file-name "odoo-bin" root))
                    (t (user-error "Not in an Odoo checkout; see `odoo-repositories' \
or `odoo-executable-path'")))))
    (append (and odoo-python-executable (list odoo-python-executable))
            (list exe)
            (and database (list "-d" database))
            odoo-executable-args
            args)))

(defun odoo-run-buffer-name (database &optional prefix)
  "Return the name of the buffer running Odoo on DATABASE (nil if unknown).
PREFIX, default \"odoo\", starts the name."
  (let ((prefix (or prefix "odoo")))
    (if database (format "*%s: %s*" prefix database) (format "*%s*" prefix))))

(defun odoo-run--command-string (command)
  "Return COMMAND, a list of strings, as a shell-quoted string."
  (mapconcat #'shell-quote-argument command " "))


;;;; Ports

(defconst odoo-run--default-ports '(8069 8072)
  "Odoo's default HTTP and gevent ports.")

(defun odoo-run--port-free-p (port)
  "Return non-nil if nothing listens on TCP PORT."
  (condition-case nil
      (progn (delete-process
              (make-network-process :name "odoo-port-probe" :server t
                                    :service port :reuseaddr nil :noquery t))
             t)
    (error nil)))

(defun odoo-run--free-port (from reserved)
  "Return the first free TCP port from FROM on, not in RESERVED.
Try 100 ports."
  (or (seq-find (lambda (port) (and (not (memq port reserved))
                                    (odoo-run--port-free-p port)))
                (number-sequence from (+ from 99)))
      (user-error "No free port between %d and %d" from (+ from 99))))

(defun odoo-run--new-ports ()
  "Return (HTTP GEVENT) for a new run, or nil if no other Odoo buffer is live.
Ports given to live Odoo buffers are skipped even before they are bound,
and so are Odoo's defaults when a live buffer was given none."
  (when-let* ((live (odoo-run-live-buffers)))
    (let* ((reserved (seq-mapcat (lambda (buf)
                                   (or (buffer-local-value 'odoo-run--ports buf)
                                       odoo-run--default-ports))
                                 live))
           (http (odoo-run--free-port 8070 reserved)))
      (list http (odoo-run--free-port (1+ http) reserved)))))

(defun odoo-run--port-args (ports)
  "Return the arguments giving Odoo PORTS, a list (HTTP GEVENT) or nil.
Appended last, they override ports given earlier on the command line."
  (and ports (list (format "--http-port=%d" (car ports))
                   (format "--gevent-port=%d" (cadr ports)))))


;;;; Processes

(defun odoo-run-live-buffers ()
  "Return the Odoo buffers with a live process."
  (seq-filter (lambda (buf)
                (and (with-current-buffer buf (derived-mode-p 'odoo-run-mode))
                     (process-live-p (get-buffer-process buf))))
              (buffer-list)))

(defun odoo-run-ports (buffer)
  "Return (HTTP GEVENT), the ports given to the Odoo of BUFFER, or nil.
nil means none were given, so Odoo uses its configured ports."
  (buffer-local-value 'odoo-run--ports buffer))

(defun odoo-run--interrupt (process)
  "Interrupt PROCESS, marking it as stopped from Emacs."
  (process-put process 'odoo-stopped t)
  (interrupt-process process))

(defun odoo-run--stop-process (process)
  "Interrupt PROCESS; kill it if still alive after `odoo-run-stop-timeout'."
  (odoo-run--interrupt process)
  (let ((deadline (+ (float-time) odoo-run-stop-timeout)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.1)))
  (when (process-live-p process)
    (kill-process process)
    (let ((deadline (+ (float-time) 2)))
      (while (and (process-live-p process) (< (float-time) deadline))
        (accept-process-output process 0.1)))))

(defun odoo-run--sentinel (process _event)
  "Turn command mode back on once PROCESS has ended.
Then run `odoo-run-exit-functions' if PROCESS exited by itself."
  (when (and (not (process-live-p process))
             (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (odoo-run-command-mode 1)))
  (when (and (eq (process-status process) 'exit)
             (not (process-get process 'odoo-stopped))
             (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (run-hook-with-args 'odoo-run-exit-functions process))))

(defun odoo-run--start (buffer command directory)
  "Run COMMAND in BUFFER from DIRECTORY, show BUFFER and return it.
BUFFER is cleared first and starts with the command line run, which
has free ports appended if another Odoo buffer is live."
  (let* ((ports (odoo-run--new-ports))
         (full (append command (odoo-run--port-args ports))))
    (with-current-buffer buffer
      (if (derived-mode-p 'odoo-run-mode)
          (odoo-run-command-mode 1)
        (odoo-run-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "$ " (odoo-run--command-string full) "\n\n"))
      (setq default-directory (file-name-as-directory directory))
      (setq odoo-run--command command
            odoo-run--ports ports)
      (comint-exec buffer "odoo" (car full) nil (cdr full))
      (add-function :after (process-sentinel (get-buffer-process buffer))
                    #'odoo-run--sentinel)
      (run-hooks 'odoo-process-start-hook)))
  (display-buffer buffer)
  buffer)

(defun odoo-run-in-buffer (name command directory &optional view)
  "Run COMMAND from DIRECTORY in the buffer called NAME.
If Odoo already runs there, ask whether to restart it with COMMAND or
cancel; with VIEW non-nil, also offer to just show the buffer.  Return
the buffer used, or nil if nothing was started."
  (let ((buffer (get-buffer name)))
    (if (not (and buffer (process-live-p (get-buffer-process buffer))))
        (odoo-run--start (get-buffer-create name) command directory)
      (pcase (car (read-multiple-choice
                   (format "Odoo is running in %s" name)
                   (append (and view '((?v "view" "Show the running Odoo")))
                           '((?r "restart" "Stop it and run the command instead")
                             (?q "cancel" "Do nothing")))))
        (?v (display-buffer buffer) nil)
        (?r (odoo-run--stop-process (get-buffer-process buffer))
            (odoo-run--start buffer command directory))
        (_ nil)))))

(defun odoo-run--remember (buffer directory command)
  "Record COMMAND run from DIRECTORY in BUFFER, if non-nil, for `odoo-run-rerun'.
Return BUFFER."
  (when buffer
    (setq odoo-run--last (list :buffer-name (buffer-name buffer)
                               :directory directory :command command)))
  buffer)


;;;; Commands

;;;###autoload
(defun odoo-run (args &optional database edit)
  "Run Odoo with extra ARGS, a list of strings, on DATABASE.
DATABASE nil lets Odoo's configuration decide.  With EDIT non-nil, edit
the full command line first.  Interactively, read ARGS; with a prefix
argument, also ask for the database and edit the command line.
Return the Odoo buffer, or nil if nothing was started."
  (interactive
   (list (split-string-shell-command
          (read-string "Odoo arguments: " nil 'odoo-run-arguments-history))
         (odoo-run-database current-prefix-arg)
         current-prefix-arg))
  (let* ((root (odoo-root))
         (directory (or root default-directory))
         (command (odoo-run-command args database root)))
    (when edit
      (setq command (split-string-shell-command
                     (read-shell-command "Run Odoo: "
                                         (odoo-run--command-string command)))))
    (odoo-run--remember
     (odoo-run-in-buffer (odoo-run-buffer-name database) command directory)
     directory command)))

;;;###autoload
(defun odoo-start (&optional ask)
  "Start Odoo with `odoo-executable-args'; if already running, offer choices.
With prefix argument ASK, ask for the database."
  (interactive "P")
  (let* ((database (odoo-run-database ask))
         (root (odoo-root))
         (directory (or root default-directory))
         (command (odoo-run-command nil database root)))
    (odoo-run--remember
     (odoo-run-in-buffer (odoo-run-buffer-name database) command directory 'view)
     directory command)))

;;;###autoload
(defun odoo-stop ()
  "Interrupt Odoo in the current Odoo buffer, or in the one chosen.
Odoo shuts down gracefully on a first interrupt and immediately on a
second one."
  (interactive)
  (let* ((live (odoo-run-live-buffers))
         (buffer (cond ((memq (current-buffer) live) (current-buffer))
                       ((null live) nil)
                       ((null (cdr live)) (car live))
                       (t (get-buffer
                           (completing-read "Stop Odoo in: "
                                            (mapcar #'buffer-name live) nil t))))))
    (if (not buffer)
        (message "No Odoo is running")
      (odoo-run--interrupt (get-buffer-process buffer))
      (message "Interrupted Odoo in %s" (buffer-name buffer)))))

;;;###autoload
(defun odoo-run-rerun ()
  "Run again the command of this Odoo buffer, or else the last one run.
Elsewhere than in an Odoo buffer, that is the last `odoo-run' or
`odoo-start'; see `odoo-test-rerun' for tests."
  (interactive)
  (let ((spec (if (and (derived-mode-p 'odoo-run-mode) odoo-run--command)
                  (list :buffer-name (buffer-name) :directory default-directory
                        :command odoo-run--command)
                odoo-run--last)))
    (unless spec
      (user-error "No Odoo command has been run yet"))
    (odoo-run-in-buffer (plist-get spec :buffer-name) (plist-get spec :command)
                       (plist-get spec :directory))))

(keymap-set odoo-command-map "x" #'odoo-run)
(keymap-set odoo-command-map "s" #'odoo-start)
(keymap-set odoo-command-map "k" #'odoo-stop)
(keymap-set odoo-command-map "g" #'odoo-run-rerun)

(provide 'odoo-run)

;;; odoo-run.el ends here
