;;; odoo-ls-test.el --- Tests for odoo-ls.el, without a real server -*- lexical-binding: t -*-

;;; Commentary:

;; The project eglot sees, the doctor (with test/fake-odoo-ls), and the
;; handlers of what odoo-ls asks and tells, called on a server object
;; whose process is a harmless `cat'.  The real server is exercised by
;; test/odoo-ls-integration.el (`make test-ls').

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-ls)

(defconst odoo-ls-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this test file.")

(defun odoo-ls-test--fixture (rel)
  "Return REL in the fixtures directory, as a directory name if it ends in /."
  (expand-file-name rel (expand-file-name "fixtures/" odoo-ls-test--dir)))

(defmacro odoo-ls-test--with-fake-exe (typeshed &rest body)
  "Run BODY with `odoo-ls-executable' a copy of test/fake-odoo-ls.
The copy is in a temporary directory, with a typeshed next to it if
TYPESHED is non-nil; logs go to that directory too."
  (declare (indent 1))
  `(let* ((tmp (make-temp-file "odoo-ls-test" t))
          (odoo-ls-executable (expand-file-name "odoo_ls_server" tmp))
          (odoo-ls-logs-directory (expand-file-name "logs/" tmp)))
     (unwind-protect
         (progn
           (copy-file (expand-file-name "fake-odoo-ls" odoo-ls-test--dir) odoo-ls-executable)
           (set-file-modes odoo-ls-executable #o755)
           (when ,typeshed
             (make-directory (expand-file-name "typeshed/stdlib" tmp) t)
             (write-region "" nil (expand-file-name "typeshed/stdlib/builtins.pyi" tmp)))
           ,@body)
       (delete-directory tmp t))))

(defun odoo-ls-test--status (label checks)
  "Return the status of the check LABEL among CHECKS."
  (car (seq-find (lambda (check) (equal (nth 1 check) label)) checks)))

(defmacro odoo-ls-test--with-server (var &rest body)
  "Run BODY with VAR an `odoo-ls-server' talking to a `cat' process."
  (declare (indent 1))
  `(let* ((odoo-ls--servers nil)
          (default-directory (odoo-ls-test--fixture "odoo-20.1/"))
          (process (make-process :name "odoo-ls-test" :command '("cat")
                                 :connection-type 'pipe :noquery t))
          (,var (make-instance 'odoo-ls-server :name "odoo-ls-test" :process process)))
     (unwind-protect (progn ,@body)
       ;; Ending the process lets jsonrpc's sentinel clean up.
       (delete-process process)
       (accept-process-output nil 0.05))))


;;;; Project

(ert-deftest odoo-ls-test-project-only-for-odoo-ls ()
  (let ((dir (odoo-ls-test--fixture "odoo-20.1/addons/fixture_mod/"))
        (root (odoo-ls-test--fixture "odoo-20.1/"))
        (odoo-repositories nil))
    (with-temp-buffer
      (setq major-mode 'python-mode)
      ;; No odoo-ls server runs.
      (let ((eglot-lsp-context t))
        (should-not (odoo-ls--project dir)))
      (odoo-ls-test--with-server _server
        ;; Not asked by eglot.
        (should-not (odoo-ls--project dir))
        (let ((eglot-lsp-context t))
          (should (equal (odoo-ls--project dir) (list 'odoo-ls root (list root))))
          (should-not (odoo-ls--project "/"))
          (should-not (odoo-ls--project (odoo-ls-test--fixture "odoo-19.0/")))
          (let ((project (odoo-ls--project dir)))
            (should (equal (project-root project) root))
            (should-not (project-external-roots project)))
          ;; Another server, for JavaScript, keeps its own project.
          (setq major-mode 'js-mode)
          (should-not (odoo-ls--project dir)))))))

(ert-deftest odoo-ls-test-project-sibling-repositories ()
  (let* ((root (odoo-ls-test--fixture "odoo-20.1/"))
         (ent (odoo-ls-test--fixture "enterprise-20.1/"))
         (odoo-repositories (list root ent))
         (project (odoo-ls--checkout-project (expand-file-name "fixture_ent/tests/" ent))))
    ;; A file of the sibling enterprise belongs to the community checkout.
    (should (equal (project-root project) root))
    (should (equal (project-external-roots project) (list ent)))))

(ert-deftest odoo-ls-test-project-files-from-git ()
  (skip-unless (executable-find "git"))
  (let ((repo (file-name-as-directory (make-temp-file "odoo-ls-test-git" t))))
    (unwind-protect
        (let ((default-directory repo))
          (make-directory "sub/nested" t)
          (write-region "" nil "sub/nested/a.py")
          (write-region "" nil "untracked.py")
          (call-process "git" nil nil nil "init" "-q")
          (call-process "git" nil nil nil "add" "sub/nested/a.py")
          (should (equal (project-files (list 'odoo-ls repo (list repo)))
                         (list (expand-file-name "sub/nested/a.py" repo))))
          ;; Not a git repository: nothing, and no error.
          (should-not (odoo-ls--git-files (file-name-as-directory temporary-file-directory))))
      (delete-directory repo t))))


;;;; Doctor

(ert-deftest odoo-ls-test-doctor-passes ()
  (odoo-ls-test--with-fake-exe t
    (let* ((odoo-repositories nil)
           (checks (odoo-ls-doctor-checks
                    (odoo-ls-test--fixture "odoo-20.1/addons/fixture_mod/__manifest__.py"))))
      (should (equal (mapcar #'cadr checks)
                     '("Executable" "Version" "Typeshed" "Logs" "Workspace" "Python"
                       "File watches")))
      (should-not (odoo-ls--failures checks))
      (should (eq (odoo-ls-test--status "Version" checks) 'ok))
      ;; A check creates nothing; `odoo-ls-start' creates the logs directory.
      (should-not (file-exists-p odoo-ls-logs-directory)))))

(ert-deftest odoo-ls-test-doctor-failures ()
  (let ((file (odoo-ls-test--fixture "odoo-20.1/addons/fixture_mod/__manifest__.py"))
        (odoo-repositories nil))
    ;; No typeshed next to the executable.
    (odoo-ls-test--with-fake-exe nil
      (should (eq (odoo-ls-test--status "Typeshed" (odoo-ls-doctor-checks file)) 'fail)))
    (odoo-ls-test--with-fake-exe t
      ;; Another version: a warning, not a failure.
      (with-environment-variables (("FAKE_ODOO_LS_VERSION" "1.7.0"))
        (let ((checks (odoo-ls-doctor-checks file)))
          (should (eq (odoo-ls-test--status "Version" checks) 'warn))
          (should-not (odoo-ls--failures checks))))
      ;; Two checkouts among the workspace folders.
      (let ((odoo-repositories (list (odoo-ls-test--fixture "odoo-20.1")
                                     (odoo-ls-test--fixture "odoo-19.0"))))
        (should (eq (odoo-ls-test--status "Workspace" (odoo-ls-doctor-checks file)) 'fail)))
      ;; Not in a checkout.
      (should (eq (odoo-ls-test--status "Workspace" (odoo-ls-doctor-checks "/tmp/x.py"))
                  'fail)))
    ;; No executable at all.
    (let ((odoo-ls-executable "no-such-odoo-ls-server"))
      (let ((checks (odoo-ls-doctor-checks file)))
        (should (eq (odoo-ls-test--status "Executable" checks) 'fail))
        (should (eq (odoo-ls-test--status "Typeshed" checks) 'fail))))))

(ert-deftest odoo-ls-test-config-file ()
  (let* ((dir (make-temp-file "odoo-ls-test-config" t))
         (odoo-ls-config-file (expand-file-name "sub/odools.toml" dir))
         (odoo-ls-executable "/bin/true"))
    (unwind-protect
        (let ((contact (odoo-ls--contact)))
          ;; Written, directory included, and passed with --config-path.
          (should (equal (cadr (member "--config-path" contact)) odoo-ls-config-file))
          (should (equal (with-temp-buffer (insert-file-contents odoo-ls-config-file)
                                           (buffer-string))
                         odoo-ls--config))
          (should (string-match-p "^tsserver_command = \"\"$" odoo-ls--config))
          ;; Rewritten when it differs.
          (with-temp-file odoo-ls-config-file (insert "stale"))
          (odoo-ls--contact)
          (should (equal (with-temp-buffer (insert-file-contents odoo-ls-config-file)
                                           (buffer-string))
                         odoo-ls--config)))
      (delete-directory dir t))))

(ert-deftest odoo-ls-test-start-refuses-on-failure ()
  (let ((odoo-ls-executable "no-such-odoo-ls-server")
        (odoo-ls--servers nil)
        (default-directory (odoo-ls-test--fixture "odoo-20.1/addons/fixture_mod/")))
    (cl-letf (((symbol-function 'eglot) (lambda (&rest _) (error "Should not start"))))
      (should-error (odoo-ls-start) :type 'user-error))))


;;;; Server requests and notifications

(ert-deftest odoo-ls-test-server-records-checkout-and-profile ()
  (let ((odoo-ls-profile "dev"))
    (odoo-ls-test--with-server server
      (should (equal (oref server checkout) (odoo-ls-test--fixture "odoo-20.1/")))
      (should (equal (oref server profile) "dev"))
      (should (equal (odoo-ls-servers) (list server)))
      (let ((default-directory (odoo-ls-test--fixture "odoo-20.1/addons/fixture_mod/")))
        (should (eq (odoo-ls-current-server) server)))
      (let ((default-directory (odoo-ls-test--fixture "odoo-19.0/")))
        (should-not (odoo-ls-current-server))))))

(ert-deftest odoo-ls-test-configuration-request ()
  (odoo-ls-test--with-server server
    (let ((items (vector '(:section "Odoo") '(:section "python"))))
      (should (equal (eglot-handle-request server 'workspace/configuration :items items)
                     [nil nil]))
      (oset server profile "dev")
      (should (equal (eglot-handle-request server 'workspace/configuration :items items)
                     [(:selectedProfile "dev") nil])))))

(ert-deftest odoo-ls-test-loading-status ()
  (odoo-ls-test--with-server server
    (let ((inhibit-message t))
      (eglot-handle-notification server '$Odoo/loadingStatusUpdate "start")
      (should-not (oref server ready))
      (eglot-handle-notification server '$Odoo/loadingStatusUpdate "stop")
      (should (oref server ready)))))

(ert-deftest odoo-ls-test-bare-params-are-wrapped ()
  (odoo-ls-test--with-server server
    (cl-flet ((params (p) (plist-get (jsonrpc-convert-from-endpoint
                                      server (list :jsonrpc "2.0" :method "m" :params p))
                                     :params)))
      ;; What eglot then spreads with `append' into handler arguments.
      (should (equal (append (params :json-false) nil) '(:json-false)))
      (should (equal (append (params "stop") nil) '("stop")))
      (should (equal (params '(:action "set")) '(:action "set")))
      (should (equal (params [1 2]) [1 2]))
      (should-not (params nil)))))

(ert-deftest odoo-ls-test-nbsp-decoded-in-results ()
  (odoo-ls-test--with-server server
    (let ((hover "```python\n(variable) message_ids: One2many\n```\n***\nOne2many field; the value\n&nbsp;&nbsp;&nbsp;&nbsp;records in ``comodel_name``"))
      ;; As odoo-ls sends a hover result (captured from 1.6.2).
      (should (equal (jsonrpc-convert-from-endpoint
                      server (list :jsonrpc "2.0" :id 7
                                   :result (list :contents (list :kind "markdown" :value hover))))
                     (list :jsonrpc "2.0" :id 7
                           :result (list :contents
                                         (list :kind "markdown"
                                               :value (string-replace "&nbsp;" " " hover))))))
      ;; Only leading runs, as odoo-ls makes them: not one inside a line.
      (should (equal (odoo-ls--decode-nbsp "&nbsp;&nbsp;a &nbsp; b\nc `&nbsp;`\n&nbsp;d")
                     "  a &nbsp; b\nc `&nbsp;`\n d"))
      ;; Nested in arrays, e.g. completion items; other values untouched.
      (should (equal (plist-get (jsonrpc-convert-from-endpoint
                                 server (list :id 8 :result
                                              (vector (list :label "a" :documentation "&nbsp;&nbsp;x")
                                                      (list :label "b" :sortText 3 :deprecated :json-false))))
                                :result)
                     (vector (list :label "a" :documentation "  x")
                             (list :label "b" :sortText 3 :deprecated :json-false))))
      ;; Notifications keep their parameters as sent.
      (should (equal (plist-get (jsonrpc-convert-from-endpoint
                                 server (list :method "m" :params (list :x "&nbsp;")))
                                :params)
                     (list :x "&nbsp;"))))))

(ert-deftest odoo-ls-test-restart-is-debounced ()
  (odoo-ls-test--with-server server
    (let ((calls nil) (inhibit-message t))
      (oset server profile "dev")
      (cl-letf (((symbol-function 'eglot-reconnect)
                 (lambda (s) (push (list s odoo-ls-profile) calls))))
        (eglot-handle-notification server '$Odoo/restartNeeded)
        (eglot-handle-notification server '$Odoo/restartNeeded)
        (let ((deadline (+ (float-time) 3)))
          (while (and (null calls) (< (float-time) deadline))
            (accept-process-output nil 0.1)))
        (accept-process-output nil 0.2)
        (should (equal calls (list (list server "dev"))))
        (should-not (oref server restart-timer))))))

(ert-deftest odoo-ls-test-problems-and-configuration ()
  (odoo-ls-test--with-server server
    (let ((inhibit-message t))
      (eglot-handle-notification server '$Odoo/diagnostic_config
                                 :action "set" :messages [(:level 1 :message "a")])
      (eglot-handle-notification server '$Odoo/diagnostic_config
                                 :action "extend" :messages [(:level 1 :message "b")])
      (should (equal (oref server problems) '("a" "b")))
      (eglot-handle-notification server '$Odoo/setConfiguration
                                 :html nil :configFile '(:x 1) :diagnostics nil)
      (should (equal (plist-get (oref server configuration) :configFile) '(:x 1))))))


;;;; Auto-start

(ert-deftest odoo-ls-test-auto-start ()
  (let ((started 0) (checked 0) (fail nil)
        (odoo-ls--auto-start-failed nil))
    (cl-letf (((symbol-function 'odoo-ls--start) (lambda () (setq started (1+ started))))
              ((symbol-function 'odoo-ls-doctor-checks)
               (lambda (&rest _) (setq checked (1+ checked))
                 (and fail '((fail "Executable" "missing")))))
              ((symbol-function 'odoo-root) (lambda (&rest _) "/co/")))
      (with-temp-buffer
        (python-mode)
        (let ((odoo-ls--servers nil) (inhibit-message t))
          (let ((odoo-ls-auto-start nil)) (odoo-ls-setup-auto-start t))
          (should (= started 0))
          ;; The doctor runs once, then the server starts.
          (let ((odoo-ls-auto-start t)) (odoo-ls-setup-auto-start t))
          (should (= started 1))
          (should (= checked 1))
          ;; Another server runs (for any checkout): nothing more.
          (cl-letf (((symbol-function 'odoo-ls-servers) (lambda () '(other))))
            (let ((odoo-ls-auto-start t)) (odoo-ls-setup-auto-start t)))
          (should (= started 1))
          ;; A failing doctor: not run again for that checkout this session.
          (setq fail t)
          (let ((odoo-ls-auto-start t))
            (odoo-ls-setup-auto-start t)
            (odoo-ls-setup-auto-start t))
          (should (= checked 2))
          (should (equal odoo-ls--auto-start-failed '("/co/")))
          (should (= started 1))))
      ;; Not in its real major mode yet.
      (with-temp-buffer
        (let ((odoo-ls--servers nil) (odoo-ls-auto-start t))
          (odoo-ls-setup-auto-start t)
          (should (= started 1)))))))

(provide 'odoo-ls-test)

;;; odoo-ls-test.el ends here
