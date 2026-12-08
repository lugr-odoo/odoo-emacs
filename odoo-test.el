;;; odoo-test.el --- Run Odoo tests at point -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 2 of odoo.el: work out which Odoo tests to run from point, show
;; it, and run it with `odoo-run' in a buffer of its own.
;;
;; This file requires `odoo-run', a layer-2 sibling, to run what it
;; resolves: the one exception to "layers only depend downward".  It
;; still loads alone, as `odoo-run' only needs lower layers.
;;
;; A test target is a plist (:tags TAGS :modules MODULES :label LABEL):
;; TAGS are `--test-tags' specs, MODULES are passed both with `-i' and
;; `-u', which installs a module that is not installed yet and upgrades
;; one that is (Odoo 18.0 to master only act on modules in the matching
;; state), so its tests run either way.
;;
;; Targets by kind of file, from the narrowest scope to the widest:
;;
;; - Python tests: the test method at point, else its class, else every
;;   top-level class of the file, as `/module:Class[.method]';
;; - Hoot tests: the test or `describe' at point, else the whole file, as
;;   a `WebSuite.test_unit_desktop[@module/path/...]' parameter, plus
;;   the same for `MobileWebSuite.test_unit_mobile' when a `mobile' tag
;;   is in play.  Hoot tests run from the `web' module for all installed
;;   modules, so no `-i'/`-u' is given: Odoo would then only collect the
;;   tests of the modules given.  Hoot ignores a selected test it has
;;   not loaded, as when its module is not installed, and runs them all:
;;   when it says so, the run is stopped, the module installed, and the
;;   test run again;
;; - tours: the Python tests starting the tour at point (or every tour
;;   of the file), found by searching `odoo-search-directories' (the
;;   checkout, or `odoo-repositories') for `start_*tour(' calls naming it.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'python)
(require 'odoo-core)
(require 'odoo-mode)
(require 'odoo-js)
(require 'odoo-run)

(defcustom odoo-test-database-name nil
  "Database to run tests on, as described for `odoo-database-name'.
When nil, `odoo-database-name' is used.  When neither gives a database,
the first test run asks for one and keeps it for the session: tests are
never run on the database Odoo's configuration names, which is usually
the development one."
  :type '(choice (const :tag "Same as `odoo-database-name'" nil)
                 (string :tag "Database")
                 (function :tag "Function returning a name"))
  :group 'odoo)

(defcustom odoo-test-extra-args nil
  "Extra arguments passed to Odoo when running tests."
  :type '(repeat string) :group 'odoo)

(defconst odoo-test-failure-regexp
  (concat ": \\(?:FAIL\\|ERROR\\): "
          "\\|FAILED: \\[[0-9]+/[0-9]+\\] Tour "
          "\\|\\[HOOT\\] Test \".*\" failed")
  "Regexp matching the line reporting a failed Python test, tour or Hoot test.")

(defconst odoo-test--summary-regexp
  "\\([0-9]+\\) failed, \\([0-9]+\\) error(s) of \\([0-9]+\\) tests"
  "Regexp matching Odoo's test summary.")

(defvar odoo-test--last nil
  "Plist of the last test command run, as `odoo-test--start' takes it.")


;;;; Python tests

(defun odoo-test--class-p (name)
  "Return non-nil if NAME is a top-level class of the buffer."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (format "^class[ \t]+%s\\_>" (regexp-quote name)) nil t)))

(defun odoo-test--file-classes ()
  "Return the names of the buffer's top-level classes.
All of them: a class may inherit all its tests, and a tag naming a
class without tests selects nothing."
  (let (classes)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^class[ \t]+\\([A-Za-z_][A-Za-z0-9_]*\\)" nil t)
        (push (match-string-no-properties 1) classes)))
    (nreverse classes)))

(defun odoo-test--enclosing-class ()
  "Return the name of the top-level class around point, or nil.
The body ends at the next line starting with code in column 0."
  (let ((pos (point)))
    (save-excursion
      (end-of-line)
      (when (re-search-backward "^class[ \t]+\\([A-Za-z_][A-Za-z0-9_]*\\)" nil t)
        (let ((name (match-string-no-properties 1)))
          (forward-line 1)
          (when (< pos (if (re-search-forward "^[^ \t\n#]" nil t)
                           (match-beginning 0)
                         (point-max)))
            name))))))

(defun odoo-test--python-target (module scope)
  "Return the target for the Python test cases of MODULE at point.
SCOPE is `point' (method, else class, else file) or `file'."
  (let* ((defun-name (and (eq scope 'point) (python-info-current-defun)))
         (parts (and defun-name (split-string defun-name "\\.")))
         (class (if (and parts (odoo-test--class-p (car parts)))
                    (car parts)
                  (and (eq scope 'point) (odoo-test--enclosing-class))))
         (method (and class (cadr parts) (string-prefix-p "test" (cadr parts))
                      (cadr parts))))
    (cond
     (method (list :tags (list (format "/%s:%s.%s" module class method))
                   :modules (list module) :label (format "%s.%s" class method)))
     (class (list :tags (list (format "/%s:%s" module class))
                  :modules (list module) :label class))
     (t (let ((classes (odoo-test--file-classes)))
          (unless classes
            (user-error "No class in this file"))
          (list :tags (mapcar (lambda (c) (format "/%s:%s" module c)) classes)
                :modules (list module)
                :label (file-name-nondirectory (buffer-file-name))))))))


;;;; Hoot tests

(defun odoo-test--hoot-file-name (&optional file)
  "Return the Hoot suite name of test FILE, e.g. \"@web/core/utils\".
FILE defaults to the current buffer's file."
  (let* ((file (or file (buffer-file-name)))
         (root (odoo-module-root file))
         (module (odoo-module-name file))
         (rel (and root (file-relative-name file root))))
    (unless (and rel (string-suffix-p ".test.js" rel))
      (user-error "Not a Hoot test file"))
    (let ((base (string-remove-suffix ".test.js" rel)))
      (cond ((string-prefix-p "static/tests/" base)
             (format "@%s/%s" module (string-remove-prefix "static/tests/" base)))
            ((string-prefix-p "static/src/" base)
             (format "@%s/%s" module (string-remove-prefix "static/src/" base)))
            (t (user-error "Hoot test file outside static/tests and static/src"))))))

(defun odoo-test--hoot-escape (name)
  "Escape NAME for use inside the brackets of a `--test-tags' spec."
  (replace-regexp-in-string "[][\\]" "\\\\\\&" name))

(defun odoo-test--hoot-subtree-tags (blocks)
  "Return the tags of BLOCKS and of all the blocks they contain."
  (seq-mapcat (lambda (b) (append (odoo-js-block-tags b)
                                  (odoo-test--hoot-subtree-tags (odoo-js-block-children b))))
              blocks))

(defconst odoo-test-hoot-desktop-suite "WebSuite.test_unit_desktop"
  "Class.method running Hoot unit tests on desktop (Odoo 18.0 to master).")

(defconst odoo-test-hoot-mobile-suite "MobileWebSuite.test_unit_mobile"
  "Class.method running Hoot unit tests on mobile (Odoo 18.0 to master).")

(defun odoo-test--hoot-suites (selected blocks)
  "Return the Class.method of the Hoot suites to run SELECTED in.
SELECTED is the list of blocks naming the target, outermost first, nil
for the whole file of BLOCKS.  The desktop suite skips tests tagged
`mobile' and the mobile one those tagged `desktop'; untagged tests run
in both, but only the desktop suite is used for them."
  (let* ((inherited (append (odoo-js-hoot-file-tags blocks)
                            (seq-mapcat #'odoo-js-block-tags selected)))
         (inside (odoo-test--hoot-subtree-tags
                  (if selected (odoo-js-block-children (car (last selected))) blocks))))
    (cond ((member "desktop" inherited) (list odoo-test-hoot-desktop-suite))
          ((member "mobile" inherited) (list odoo-test-hoot-mobile-suite))
          ((member "mobile" inside)
           (list odoo-test-hoot-desktop-suite odoo-test-hoot-mobile-suite))
          (t (list odoo-test-hoot-desktop-suite)))))

(defun odoo-test--hoot-target (scope)
  "Return the target for the Hoot test cases at point.
SCOPE is `point' (test or `describe' at point, else the file) or `file'.
A block whose name is not a string literal cannot be selected, so the
nearest enclosing literal one is used instead."
  (let* ((blocks (odoo-js-hoot-blocks))
         (path (and (eq scope 'point) (odoo-js-hoot-path-at-point blocks)))
         (selected (seq-take-while #'odoo-js-block-literal path))
         (full (string-join (cons (odoo-test--hoot-file-name)
                                  (mapcar #'odoo-js-block-name selected))
                            "/")))
    (list :tags (mapcar (lambda (suite)
                          (format ":%s[%s]" suite (odoo-test--hoot-escape full)))
                        (odoo-test--hoot-suites selected blocks))
          ;; Not given to `-i'/`-u': Odoo then only collects the
          ;; post-install tests of the modules it installed or updated,
          ;; and the Hoot suites are tests of `web'.  Installed only if
          ;; Hoot finds no such test, see `odoo-test--watch-missing'.
          :modules nil
          :install (list (odoo-module-name))
          :label full)))


;;;; Tours

(defun odoo-test--grep (regexp include dirs)
  "Return (FILE . LINE) for each line matching extended REGEXP under DIRS.
Only files matching the glob INCLUDE are searched, in each git
repository of DIRS once (see `odoo-repository-roots' and `odoo-grep')."
  (seq-mapcat (lambda (dir)
                (mapcar (pcase-lambda (`(,file ,line ,_text)) (cons file line))
                        (odoo-grep dir regexp include)))
              (odoo-repository-roots (mapcar #'file-name-as-directory
                                             (mapcar #'expand-file-name dirs)))))

(defun odoo-test--ere-quote (string)
  "Return STRING quoted for a POSIX extended regexp."
  (replace-regexp-in-string "[][.*+?(){}|^$\\]" "\\\\\\&" string))

(defconst odoo-test--start-tour-regexp
  "\\_<_?start_[A-Za-z_]*tour[ \t]*\\="
  "Regexp matching the name of a call starting a tour, ending at point.")

(defun odoo-test--caller-at (name)
  "Return the caller at point if it is in a call starting tour NAME, else nil.
Point is at the beginning of a line; the caller is a plist (:file :line
:module :class :method)."
  (let ((line-end (line-end-position)) found)
    (while (and (not found)
                (re-search-forward (format "[\"']%s[\"']" (regexp-quote name))
                                   line-end t))
      (let* ((ppss (odoo-syntax-ppss (match-beginning 0)))
             (open (nth 1 ppss)))
        (when (and open (not (nth 8 ppss))
                   (save-excursion
                     (goto-char open)
                     (re-search-backward odoo-test--start-tour-regexp
                                         (line-beginning-position) t)))
          (let* ((defun-name (python-info-current-defun))
                 (parts (and defun-name (split-string defun-name "\\."))))
            (when (and parts (cadr parts))
              (setq found (list :file buffer-file-name
                                :line (line-number-at-pos)
                                :module (odoo-module-name buffer-file-name)
                                :class (car parts) :method (cadr parts))))))))
    found))

(defun odoo-test-tour-callers (name &optional dirs)
  "Return the Python methods starting tour NAME under the directories DIRS.
Each is a plist (:file :line :module :class :method).  DIRS defaults
to `odoo-search-directories'.  Only calls to `start_tour',
`start_pos_tour' and other `start_*tour' functions with NAME as a
literal count."
  (let* ((dirs (or dirs (odoo-search-directories)))
         (hits (odoo-test--grep (format "[\"']%s[\"']" (odoo-test--ere-quote name))
                                "*.py" dirs))
         callers)
    (dolist (group (seq-group-by #'car hits))
      (with-temp-buffer
        (insert-file-contents (car group))
        (setq buffer-file-name (car group))
        (delay-mode-hooks (python-mode))
        (dolist (hit (cdr group))
          (goto-char (point-min))
          (forward-line (1- (cdr hit)))
          (let ((caller (odoo-test--caller-at name)))
            (when caller (push caller callers))))
        (setq buffer-file-name nil)))
    (nreverse callers)))

(defun odoo-test--caller-label (caller)
  "Return a label describing CALLER for completion."
  (format "%s.%s  (%s, %s:%d)" (plist-get caller :class) (plist-get caller :method)
          (plist-get caller :module) (file-name-nondirectory (plist-get caller :file))
          (plist-get caller :line)))

(defun odoo-test--choose (prompt items label-function)
  "Return one of ITEMS: the only one, or the one chosen with PROMPT.
LABEL-FUNCTION returns the label of an item."
  (if (null (cdr items))
      (car items)
    (let* ((labels (mapcar (lambda (item) (cons (funcall label-function item) item)) items))
           (choice (completing-read prompt labels nil t)))
      (cdr (assoc choice labels)))))

(defun odoo-test--tours-at-point (scope)
  "Return the names of the tours for SCOPE in a tour buffer.
SCOPE `point' gives the tour at point, or the only one of the buffer,
or one chosen among them; `file' gives every tour of the buffer."
  (let ((tours (odoo-js-tours)))
    (unless tours (user-error "No tour registered in this file"))
    (if (eq scope 'file)
        (mapcar #'odoo-js-tour-name tours)
      (list (odoo-js-tour-name
             (or (odoo-js-tour-at-point tours)
                 (odoo-test--choose "Tour: " tours #'odoo-js-tour-name)))))))

(defun odoo-test--tour-target (scope)
  "Return the target for the test methods starting the tours of SCOPE.
With SCOPE `point', choose among several tests starting the same tour.
Callers that are not test methods, such as helpers shared by several
tests, cannot be selected by a tag and are left out."
  (let* ((dirs (odoo-search-directories))
         (callers
          (seq-mapcat
           (lambda (name)
             (let* ((all (odoo-test-tour-callers name dirs))
                    (found (seq-filter (lambda (c) (string-prefix-p "test" (plist-get c :method)))
                                       all)))
               (unless found
                 (if all
                     (user-error "Tour %s is only started by helpers: %s" name
                                 (mapconcat #'odoo-test--caller-label all "; "))
                   (user-error "No Python test starts tour %s" name)))
               (if (eq scope 'point)
                   (list (odoo-test--choose (format "Test starting %s: " name)
                                            found #'odoo-test--caller-label))
                 found)))
           (odoo-test--tours-at-point scope))))
    (list :tags (seq-uniq
                 (mapcar (lambda (c) (format "/%s:%s.%s" (plist-get c :module)
                                             (plist-get c :class) (plist-get c :method)))
                         callers))
          :modules (seq-uniq (mapcar (lambda (c) (plist-get c :module)) callers))
          :label (mapconcat (lambda (c) (format "%s.%s" (plist-get c :class)
                                                (plist-get c :method)))
                            callers ", "))))


;;;; Targets and commands

(defun odoo-test-target (scope)
  "Return the test target of the current buffer for SCOPE.
SCOPE is `point', `file' or `module'.  See the Commentary for what
each kind of file gives."
  (let ((module (or (odoo-module-name) (user-error "Not in an Odoo module")))
        (kind (or odoo-buffer-kind (odoo-file-kind))))
    (cond
     ((eq scope 'module)
      (list :tags (list (format "/%s" module)) :modules (list module)
            :label (format "module %s" module)))
     ((eq kind 'test) (odoo-test--python-target module scope))
     ((eq kind 'hoot) (odoo-test--hoot-target scope))
     ((eq kind 'tour) (odoo-test--tour-target scope))
     (t (odoo-test-target 'module)))))

(defun odoo-test-command (target &optional database root)
  "Return the command line running TARGET on DATABASE in checkout ROOT.
Modules are joined in one `-i' and one `-u': Odoo keeps only the last
occurrence of each option.  `--stop-after-init' makes Odoo 18.0 exit
after the tests too, as later versions do by themselves.  `--workers=0'
overrides a configured worker count: in prefork mode, nothing serves
HTTP while the tests run, so tours and Hoot tests time out.
`odoo-test-extra-args' come last and can override both."
  (let ((modules (string-join (plist-get target :modules) ",")))
    (odoo-run-command
     (append (and (not (string-empty-p modules)) (list "-i" modules "-u" modules))
             (list "--test-tags" (string-join (plist-get target :tags) ",")
                   "--stop-after-init" "--workers=0")
             odoo-test-extra-args)
     database root)))

(defun odoo-test--report (_process)
  "Echo Odoo's test summary from the current Odoo buffer.
For `odoo-run-exit-functions', which only runs when the process exited
by itself."
  (save-excursion
    (goto-char (point-max))
    (if (re-search-backward odoo-test--summary-regexp nil t)
        (let ((bad (+ (string-to-number (match-string 1))
                      (string-to-number (match-string 2)))))
          (message "Odoo tests: %s%s" (match-string 0)
                   (if (> bad 0) " (M-x odoo-test-failures to list them)" "")))
      (message "Odoo test run ended without a summary; see %s" (buffer-name)))))

(defun odoo-test--watch (buffer)
  "Report the summary of every test run in BUFFER when it ends; return BUFFER."
  (when buffer
    (with-current-buffer buffer
      (add-hook 'odoo-run-exit-functions #'odoo-test--report nil t)))
  buffer)

(defvar odoo-test--session-database nil
  "Test database asked for when no option gives one.
See `odoo-test-database-name'.")

(defun odoo-test-known-database ()
  "Return the test database the options give, else this session's, or nil."
  (or (odoo-run-database nil odoo-test-database-name)
      odoo-test--session-database))

(defun odoo-test-database (&optional ask)
  "Return the test database.
That is `odoo-test-known-database', else one asked for now and kept for
the session.  With ASK non-nil, also ask, offering that one; empty
input keeps it."
  (let ((database
         (or (odoo-test-known-database)
             (let ((name (string-trim
                          (read-from-minibuffer
                           "Test database (kept for this session): "
                           nil nil nil 'odoo-run-database-history))))
               (when (string-empty-p name)
                 (user-error "No test database; see `odoo-test-database-name'"))
               (setq odoo-test--session-database name)))))
    ;; With a database given, empty input keeps it instead of letting
    ;; Odoo's configuration decide.
    (if ask (odoo-run-database 'default database) database)))

(defconst odoo-test--hoot-missing "Test runner did not find job with ID"
  "What Hoot logs when a selected test is not loaded, before running them all.")

(defvar-local odoo-test--retry nil
  "The run of this buffer (see `odoo-test--start') to retry after installing.
Non-nil while its output is watched, then while its modules install.")

(defun odoo-test--run (scope &optional edit)
  "Run the test cases of SCOPE, editing the database and command if EDIT."
  (let* ((target (odoo-test-target scope))
         (root (odoo-root))
         (directory (or root default-directory))
         (database (odoo-test-database edit))
         (command (odoo-test-command target database root))
         (name (odoo-run-buffer-name database "odoo-test")))
    (when edit
      (setq command (split-string-shell-command
                     (read-shell-command "Run Odoo tests: "
                                         (odoo-run--command-string command)))))
    (message "Testing %s" (plist-get target :label))
    (odoo-test--start (list :buffer-name name :directory directory :command command
                            :install (plist-get target :install)
                            :database database :root root))))

(defun odoo-test--start (run)
  "Start RUN, a plist (:buffer-name :directory :command :install :database :root).
:INSTALL lists the modules to install, then run the command again, if
Hoot says it has not loaded the selected test.  Return the buffer, or nil."
  (let ((buffer (odoo-run-in-buffer (plist-get run :buffer-name)
                                    (plist-get run :command)
                                    (plist-get run :directory))))
    (when buffer
      (setq odoo-test--last (plist-put (copy-sequence run) :buffer-name (buffer-name buffer)))
      (with-current-buffer buffer
        (remove-hook 'odoo-run-exit-functions #'odoo-test--after-install t)
        (setq odoo-test--retry (and (plist-get run :install) run))
        (if odoo-test--retry
            (add-hook 'comint-output-filter-functions #'odoo-test--watch-missing nil t)
          (remove-hook 'comint-output-filter-functions #'odoo-test--watch-missing t))))
    (odoo-test--watch buffer)))

(defun odoo-test--watch-missing (_string)
  "Stop the run, then install, when Hoot reports the test was not loaded.
For `comint-output-filter-functions'.  Stopping waits for the process,
which a process filter must not do, so it happens right after."
  (when (and odoo-test--retry
             (save-excursion
               (goto-char (point-max))
               (search-backward odoo-test--hoot-missing
                                (max (point-min) (- comint-last-output-start
                                                    (length odoo-test--hoot-missing)))
                                t)))
    (remove-hook 'comint-output-filter-functions #'odoo-test--watch-missing t)
    (run-at-time 0 nil #'odoo-test--install (current-buffer))))

(defun odoo-test--install (buffer)
  "Stop the test run of BUFFER and install the modules of its retried run."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((run odoo-test--retry)
                  (modules (string-join (plist-get run :install) ",")))
        (when-let* ((process (get-buffer-process buffer)))
          (odoo-run--stop-process process))
        (message "Hoot did not load the test: installing %s, then running it again"
                 modules)
        (remove-hook 'odoo-run-exit-functions #'odoo-test--report t)
        (add-hook 'odoo-run-exit-functions #'odoo-test--after-install nil t)
        (odoo-run--start buffer
                         (odoo-run-command (list "-i" modules "--stop-after-init" "--workers=0")
                                           (plist-get run :database) (plist-get run :root))
                         (plist-get run :directory))))))

(defun odoo-test--after-install (process)
  "Run the test again once PROCESS has installed its modules.
For `odoo-run-exit-functions'.  The run is not watched again, so a test
still not found runs them all instead of looping."
  (remove-hook 'odoo-run-exit-functions #'odoo-test--after-install t)
  (let ((run odoo-test--retry))
    (setq odoo-test--retry nil)
    (if (not (eq (process-exit-status process) 0))
        (message "Installing %s failed; see %s"
                 (string-join (plist-get run :install) ",") (buffer-name))
      (odoo-test--watch (odoo-run--start (current-buffer) (plist-get run :command)
                                         (plist-get run :directory))))))

;;;###autoload
(defun odoo-test-dwim (&optional edit)
  "Run the test cases at point: test method, else class, else file.
In Hoot test files, the test or `describe' at point, else the file; in
tour files, the Python test starting the tour at point.  With prefix
argument EDIT, ask for the database and edit the command first."
  (interactive "P")
  (odoo-test--run 'point edit))

;;;###autoload
(defun odoo-test-file (&optional edit)
  "Run every test of the current file.  EDIT is as for `odoo-test-dwim'."
  (interactive "P")
  (odoo-test--run 'file edit))

;;;###autoload
(defun odoo-test-module (&optional edit)
  "Run every test of the current module.  EDIT is as for `odoo-test-dwim'."
  (interactive "P")
  (odoo-test--run 'module edit))

;;;###autoload
(defun odoo-test-rerun ()
  "Run the last test command again."
  (interactive)
  (unless odoo-test--last
    (user-error "No test has been run yet"))
  (odoo-test--start odoo-test--last))

;;;###autoload
(defun odoo-test-failures ()
  "List the failures of the current Odoo buffer, or of the last test run."
  (interactive)
  (let ((buffer (if (derived-mode-p 'odoo-run-mode)
                    (current-buffer)
                  (and odoo-test--last (get-buffer (plist-get odoo-test--last :buffer-name))))))
    (unless buffer (user-error "No Odoo test buffer"))
    (with-current-buffer buffer
      (occur odoo-test-failure-regexp))))


;;;; Tour <-> test

(defun odoo-test--registrations (name dirs)
  "Return (FILE . LINE) of each JS registration of tour NAME under DIRS."
  (odoo-test--grep (format "add\\([[:space:]]*[\"'`]%s[\"'`]" (odoo-test--ere-quote name))
                   "*.js" dirs))

(defun odoo-test--short-name (file dirs)
  "Return FILE relative to the one of DIRS containing it, prefixed by its name."
  (let ((dir (seq-find (lambda (d) (file-in-directory-p file d)) dirs)))
    (if dir
        (concat (file-name-nondirectory (directory-file-name dir)) "/"
                (file-relative-name file dir))
      (abbreviate-file-name file))))

(defun odoo-test--tour-names-near-point ()
  "Return the tour names of the `start_*tour' invocations around point.
That is the call point is in, else every such call of the current
function, else of the buffer.  Names are the call's string literals
that look like tour names, not URLs."
  (let (names)
    (save-excursion
      (let* ((in-call (seq-find (lambda (open)
                                  (save-excursion
                                    (goto-char open)
                                    (re-search-backward odoo-test--start-tour-regexp
                                                        (line-beginning-position) t)))
                                (reverse (nth 9 (odoo-syntax-ppss)))))
             (bounds (cond (in-call (cons (save-excursion
                                            (goto-char in-call)
                                            (line-beginning-position))
                                          (or (ignore-errors (scan-lists in-call 1 0))
                                              (point-max))))
                           ((python-info-current-defun)
                            (cons (progn (beginning-of-defun) (point))
                                  (progn (end-of-defun) (point))))
                           (t (cons (point-min) (point-max))))))
        (goto-char (car bounds))
        (while (re-search-forward "\\_<_?start_[A-Za-z_]*tour[ \t]*(" (cdr bounds) t)
          (let* ((open (1- (point)))
                 (end (if (nth 8 (odoo-syntax-ppss open))
                          (point)       ; In a comment or string: skip.
                        (or (ignore-errors (scan-lists open 1 0)) (cdr bounds)))))
            (while (re-search-forward "[\"']\\([A-Za-z0-9_.-]+\\)[\"']" end t)
              (when (and (eq (nth 1 (odoo-syntax-ppss (match-beginning 0))) open)
                         ;; Skip keyword arguments such as login="admin".
                         (not (save-excursion
                                (goto-char (match-beginning 0))
                                (skip-chars-backward " \t\n")
                                (eq (char-before) ?=))))
                (push (match-string-no-properties 1) names)))
            (goto-char end)))))
    (seq-uniq (nreverse names))))

(defun odoo-test--visit (file line)
  "Visit FILE at LINE."
  (find-file file)
  (goto-char (point-min))
  (forward-line (1- line)))

(defun odoo-tour-toggle ()
  "Jump between a tour and the Python test starting it.
In a tour file, go to the test starting the tour at point; in Python,
go to the registration of the tour started around point.  When several
places match, choose among them."
  (interactive)
  (let ((kind (or odoo-buffer-kind (odoo-file-kind)))
        (dirs (odoo-search-directories)))
    (unless (memq kind '(tour js test python migration))
      (user-error "Not in a tour or a Python file"))
    (if (memq kind '(tour js))
        (let* ((name (car (odoo-test--tours-at-point 'point)))
               (callers (or (odoo-test-tour-callers name dirs)
                            (user-error "No Python test starts tour %s" name)))
               (caller (odoo-test--choose (format "Test starting %s: " name)
                                          callers #'odoo-test--caller-label)))
          (odoo-test--visit (plist-get caller :file) (plist-get caller :line)))
      (let* ((places (or (seq-mapcat (lambda (name)
                                       (mapcar (lambda (hit) (cons name hit))
                                               (odoo-test--registrations name dirs)))
                                     (odoo-test--tour-names-near-point))
                         (user-error "No tour registration found for the tours started here")))
             (place (odoo-test--choose
                     "Tour: " places
                     (lambda (p) (format "%s  (%s:%d)" (car p)
                                         (odoo-test--short-name (cadr p) dirs) (cddr p))))))
        (odoo-test--visit (cadr place) (cddr place))))))

(keymap-set odoo-command-map "t" #'odoo-test-dwim)
(keymap-set odoo-command-map "T" #'odoo-test-file)
(keymap-set odoo-command-map "m" #'odoo-test-module)
(keymap-set odoo-command-map "r" #'odoo-test-rerun)
(keymap-set odoo-command-map "e" #'odoo-test-failures)
(keymap-set odoo-command-map "j" #'odoo-tour-toggle)

(provide 'odoo-test)

;;; odoo-test.el ends here
