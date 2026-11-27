;;; odoo-run-test.el --- Tests for odoo-run.el -*- lexical-binding: t -*-

;;; Commentary:

;; The command line and database resolution are pure and tested
;; directly.  Running is tested against test/fake-odoo-bin, which prints
;; its arguments, a coloured log line and a traceback, and with --wait
;; reads one line of input then idles until interrupted.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'odoo-run)

(defconst odoo-run-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this test file.")

(defconst odoo-run-test--root
  (expand-file-name "fixtures/odoo-20.1/" odoo-run-test--dir)
  "The 20.1 fake checkout.")

(defconst odoo-run-test--fake (expand-file-name "fake-odoo-bin" odoo-run-test--dir)
  "The fake Odoo executable.")

(defmacro odoo-run-test--with-fake (&rest body)
  "Run BODY with the fake executable, killing Odoo buffers afterwards."
  (declare (indent 0))
  `(let ((odoo-executable-path odoo-run-test--fake)
         (odoo-executable-args nil)
         (odoo-python-executable nil)
         (odoo-run--last nil)
         (default-directory odoo-run-test--root)
         (display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t))))
     (unwind-protect (progn ,@body)
       (dolist (buf (buffer-list))
         (when (string-prefix-p "*odoo" (buffer-name buf))
           (let ((proc (get-buffer-process buf)))
             (when proc (set-process-query-on-exit-flag proc nil) (delete-process proc)))
           (kill-buffer buf))))))

(defun odoo-run-test--wait-for (buffer regexp)
  "Wait up to 5 seconds until BUFFER contains REGEXP; return non-nil if so."
  (let ((deadline (+ (float-time) 5)) found)
    (while (and (not (setq found (with-current-buffer buffer
                                   (save-excursion (goto-char (point-min))
                                                   (re-search-forward regexp nil t)))))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    found))

(defun odoo-run-test--wait-dead (buffer)
  "Wait up to 5 seconds for the process of BUFFER to end."
  (let ((deadline (+ (float-time) 5)))
    (while (and (process-live-p (get-buffer-process buffer)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (not (process-live-p (get-buffer-process buffer)))))


;;;; Pure parts

(ert-deftest odoo-run-test-command ()
  (let ((odoo-executable-path nil) (odoo-executable-args '("--dev=xml"))
        (odoo-python-executable nil))
    (should (equal (odoo-run-command '("-i" "sale") "db1" odoo-run-test--root)
                   (list (expand-file-name "odoo-bin" odoo-run-test--root)
                         "-d" "db1" "--dev=xml" "-i" "sale")))
    (should (equal (odoo-run-command nil nil odoo-run-test--root)
                   (list (expand-file-name "odoo-bin" odoo-run-test--root) "--dev=xml")))
    (let ((odoo-python-executable "/venv/bin/python"))
      (should (equal (car (odoo-run-command nil nil odoo-run-test--root)) "/venv/bin/python")))
    (let ((odoo-executable-path "/opt/odoo/odoo-bin"))
      (should (equal (car (odoo-run-command nil nil odoo-run-test--root)) "/opt/odoo/odoo-bin")))
    (let ((default-directory "/"))
      (should-error (odoo-run-command nil nil) :type 'user-error))))

(ert-deftest odoo-run-test-database ()
  (let ((odoo-database-name nil)) (should-not (odoo-run-database)))
  (let ((odoo-database-name "rd")) (should (equal (odoo-run-database) "rd")))
  (let ((odoo-database-name (lambda () "from-fn"))
        (asked nil))
    (should (equal (odoo-run-database) "from-fn"))
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (prompt _init _map _read _hist default)
                 (setq asked (list prompt default))
                 "")))
      ;; Empty input: no database, so Odoo's configuration decides; the
      ;; configured one is offered with M-n.
      (should-not (odoo-run-database t))
      (should (equal asked '("Database: " "from-fn")))
      ;; For tests: empty input keeps the configured database, shown.
      (should (equal (odoo-run-database 'default) "from-fn"))
      (should (equal asked '("Database (default from-fn): " "from-fn"))))
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "typed")))
      (should (equal (odoo-run-database t) "typed"))
      (should (equal (odoo-run-database 'default) "typed")))))

(ert-deftest odoo-run-test-buffer-name ()
  (should (equal (odoo-run-buffer-name "rd") "*odoo: rd*"))
  (should (equal (odoo-run-buffer-name nil) "*odoo*"))
  (should (equal (odoo-run-buffer-name "rd" "odoo-test") "*odoo-test: rd*")))

(ert-deftest odoo-run-test-mode-map-inherits-odoo-mode-map ()
  (unwind-protect
      (progn
        (keymap-set odoo-mode-map "C-c o" odoo-command-map)
        (with-temp-buffer
          (odoo-run-mode)
          (should (eq (keymap-lookup nil "C-c o") odoo-command-map))
          (should (eq (keymap-lookup nil "RET") #'comint-send-input))))
    (keymap-unset odoo-mode-map "C-c o" t)))

(ert-deftest odoo-run-test-port-probe ()
  (let* ((server (make-network-process :name "odoo-run-test" :server t :service t
                                       :noquery t))
         (port (process-contact server :service)))
    (unwind-protect
        (progn
          (should-not (odoo-run--port-free-p port))
          (should (/= (odoo-run--free-port port nil) port))
          (should (/= (odoo-run--free-port (1- port) (list (1- port))) (1- port))))
      (delete-process server))))

(ert-deftest odoo-run-test-ports-per-database ()
  (odoo-run-test--with-fake
    (let* ((first (odoo-run '("--wait") "db1")))
      (should (odoo-run-test--wait-for first "(Pdb)"))
      ;; Alone: no ports given, Odoo's configuration decides.
      (should-not (buffer-local-value 'odoo-run--ports first))
      (should (odoo-run-test--wait-for first "^ARGS: -d db1 --wait$"))
      ;; Another database while it runs: free ports, never Odoo's defaults.
      (let* ((second (odoo-run '("--wait") "db2"))
             (ports (buffer-local-value 'odoo-run--ports second)))
        (should ports)
        (should-not (seq-intersection ports odoo-run--default-ports))
        (should (odoo-run-test--wait-for
                 second (format "^ARGS: -d db2 --wait --http-port=%d --gevent-port=%d$"
                                (car ports) (cadr ports))))
        ;; A third one skips the ports reserved by the second.
        (let ((third (odoo-run '("--wait") "db3")))
          (should-not (seq-intersection (buffer-local-value 'odoo-run--ports third)
                                        (append ports odoo-run--default-ports))))
        ;; The ports are not part of the command kept for reruns.
        (should (equal (buffer-local-value 'odoo-run--command second)
                       (list odoo-run-test--fake "-d" "db2" "--wait")))))))


;;;; Running

(ert-deftest odoo-run-test-run-output ()
  (odoo-run-test--with-fake
    (let ((buf (odoo-run '("-i" "sale") "db1")))
      (should (equal (buffer-name buf) "*odoo: db1*"))
      (should (odoo-run-test--wait-dead buf))
      (with-current-buffer buf
        (should (eq major-mode 'odoo-run-mode))
        (should compilation-shell-minor-mode)
        (goto-char (point-min))
        (should (looking-at-p (regexp-quote (concat "$ " odoo-run-test--fake " -d db1 -i sale"))))
        (should (odoo-run-test--wait-for buf "^ARGS: -d db1 -i sale$"))
        ;; Colours are applied by comint as overlays; escapes are gone.
        (should-not (save-excursion (search-forward "\e[" nil t)))
        (search-forward "INFO")
        (should (seq-some (lambda (o) (overlay-get o 'face)) (overlays-at (1- (point)))))
        ;; The traceback line is an error location.
        (goto-char (point-min))
        (compilation-next-error 1)
        (should (looking-at-p ".*models\\.py\", line 3"))))))

(ert-deftest odoo-run-test-input-and-stop ()
  (odoo-run-test--with-fake
    (let ((buf (odoo-run '("--wait") nil)))
      (should (equal (buffer-name buf) "*odoo*"))
      (should (odoo-run-test--wait-for buf "(Pdb)"))
      (with-current-buffer buf
        (comint-send-string (get-buffer-process buf) "p self\n"))
      (should (odoo-run-test--wait-for buf "^GOT: p self$"))
      (with-current-buffer buf (odoo-stop))
      (should (odoo-run-test--wait-dead buf))
      (should (odoo-run-test--wait-for buf "Stopping gracefully")))))

(ert-deftest odoo-run-test-busy-choices ()
  (odoo-run-test--with-fake
    (let* ((buf (odoo-run '("--wait") "db1"))
           (first (get-buffer-process buf)))
      (should (odoo-run-test--wait-for buf "(Pdb)"))
      ;; Cancel: nothing changes.
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?q "cancel"))))
        (should-not (odoo-run '("--wait") "db1")))
      (should (eq (get-buffer-process buf) first))
      ;; Restart: the first process stops gracefully, a new one runs in its buffer.
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?r "restart"))))
        (should (eq (odoo-run '("--wait") "db1") buf)))
      (should-not (process-live-p first))
      (should (process-live-p (get-buffer-process buf))))))

(ert-deftest odoo-run-test-start-offers-view ()
  (odoo-run-test--with-fake
    (let ((odoo-executable-args '("--wait"))
          (offered nil))
      (let ((buf (odoo-start)))
        (should (odoo-run-test--wait-for buf "(Pdb)"))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (_prompt choices &rest _)
                     (setq offered (mapcar #'car choices))
                     '(?v "view"))))
          (should-not (odoo-start)))
        (should (equal offered '(?v ?r ?q)))
        (should (process-live-p (get-buffer-process buf)))))))

(defun odoo-run-test--hooked-buffer (name calls)
  "Return buffer NAME in `odoo-run-mode' recording exit statuses in CALLS.
CALLS is a symbol whose value is a list."
  (with-current-buffer (get-buffer-create name)
    (odoo-run-mode)
    (add-hook 'odoo-run-exit-functions
              (lambda (proc) (set calls (cons (process-exit-status proc) (symbol-value calls))))
              nil t)
    (current-buffer)))

(defvar odoo-run-test--calls nil)

(ert-deftest odoo-run-test-exit-functions ()
  (odoo-run-test--with-fake
    (setq odoo-run-test--calls nil)
    ;; Exiting by itself runs the hook.
    (let ((buf (odoo-run-test--hooked-buffer "*odoo: exit*" 'odoo-run-test--calls)))
      (odoo-run-in-buffer "*odoo: exit*" (list odoo-run-test--fake) odoo-run-test--root)
      (should (odoo-run-test--wait-dead buf))
      (accept-process-output nil 0.1)
      (should (equal odoo-run-test--calls '(0))))
    ;; Stopped to be restarted, or by `odoo-stop': not run, though the
    ;; fake, like Odoo, exits with status 0 on an interrupt.
    (setq odoo-run-test--calls nil)
    (let ((buf (odoo-run-test--hooked-buffer "*odoo: stop*" 'odoo-run-test--calls))
          (command (list odoo-run-test--fake "--wait")))
      (odoo-run-in-buffer "*odoo: stop*" command odoo-run-test--root)
      (should (odoo-run-test--wait-for buf "(Pdb)"))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?r "restart"))))
        (odoo-run-in-buffer "*odoo: stop*" command odoo-run-test--root))
      (should (odoo-run-test--wait-for buf "(Pdb)"))
      (with-current-buffer buf (let ((inhibit-message t)) (odoo-stop)))
      (should (odoo-run-test--wait-dead buf))
      (accept-process-output nil 0.1)
      (should-not odoo-run-test--calls))))

(ert-deftest odoo-run-test-rerun-ignores-other-runs ()
  (odoo-run-test--with-fake
    (let ((buf (odoo-run '("-u" "base") "db2")))
      (should (odoo-run-test--wait-dead buf))
      ;; Runs started with `odoo-run-in-buffer' alone, as tests are, are
      ;; not what `odoo-run-rerun' repeats from other buffers.
      (should (odoo-run-test--wait-dead
               (odoo-run-in-buffer "*odoo-test: x*" (list odoo-run-test--fake)
                                   odoo-run-test--root)))
      (with-temp-buffer
        (should (eq (odoo-run-rerun) buf))))))

(ert-deftest odoo-run-test-rerun ()
  (odoo-run-test--with-fake
    (should-error (odoo-run-rerun) :type 'user-error)
    (let ((buf (odoo-run '("-u" "base") "db2")))
      (should (odoo-run-test--wait-dead buf))
      (with-temp-buffer
        (should (eq (odoo-run-rerun) buf)))
      (should (odoo-run-test--wait-for buf "^ARGS: -d db2 -u base$")))))

(ert-deftest odoo-run-test-command-and-input ()
  (odoo-run-test--with-fake
    (let ((buf (odoo-run '("--wait") "db1")))
      ;; Read-only, letters are commands; output still comes in.
      (should (odoo-run-test--wait-for buf "(Pdb)"))
      (with-current-buffer buf
        (should odoo-run-command-mode)
        (should buffer-read-only)
        (should (eq (keymap-lookup nil "k") #'odoo-stop))
        (should (eq (keymap-lookup nil "x") #'undefined))
        ;; Input: typing goes to the process.
        (let ((inhibit-message t)) (odoo-run-input))
        (should-not buffer-read-only)
        (should (eq (keymap-lookup nil "x") #'self-insert-command))
        (insert "c")
        (comint-send-input)
        (should (odoo-run-test--wait-for buf "^GOT: c$"))
        ;; Back by hand, and by the end of the process.
        (call-interactively (keymap-lookup nil "C-c C-i"))
        (should odoo-run-command-mode)
        (odoo-run-command-mode -1)
        (let ((inhibit-message t)) (odoo-stop))
        (should (odoo-run-test--wait-dead buf))
        (accept-process-output nil 0.1)
        (should odoo-run-command-mode)))))

(ert-deftest odoo-run-test-stop-without-odoo ()
  (odoo-run-test--with-fake
    (let ((inhibit-message t))
      (should (equal (odoo-stop) "No Odoo is running")))))

(provide 'odoo-run-test)

;;; odoo-run-test.el ends here
