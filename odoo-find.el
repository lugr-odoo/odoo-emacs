;;; odoo-find.el --- Find Odoo tests and tours by name -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 3 of odoo.el: `odoo-find-test' reads the name of a Python test
;; method or class, a tour or a Hoot test or `describe', with completion
;; over all of those in `odoo-search-directories', and jumps to it.
;;
;; Names are collected on each call with `git grep' (plain `grep' outside
;; git repositories), which takes well under a second on a checkout with
;; enterprise.  Candidates are plain `completing-read' candidates of the
;; category `odoo-test' with an annotation function, so vertico,
;; orderless, marginalia, consult and embark work with them as they are:
;;
;; - a candidate is the name, then its context (class and module, or
;;   file) dimmed, which also tells apart tests of the same name;
;; - the annotation gives the kind (method, class, tour, hoot) and the
;;   file and line; orderless matches it with its `&' dispatcher, e.g.
;;   `&tour' keeps the tours;
;; - without other settings, candidates match by substring;
;; - with embark, `odoo-find-embark-map' acts on a candidate: jump, run
;;   it as `odoo-test-dwim' would there, copy its test tags.

;;; Code:

(require 'cl-lib)
(require 'js)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'xref)
(require 'odoo-core)
(require 'odoo-mode)
(require 'odoo-js)
(require 'odoo-test)

(defvar odoo-find-history nil
  "Minibuffer history of `odoo-find-test'.")

(defvar odoo-find--candidates nil
  "Hash table from candidate string to its location, from the last search.
A location is a plist (:kind :name :context :file :line).")

(defconst odoo-find--searches
  '((python
     "^(class[[:space:]]+[A-Za-z_][A-Za-z0-9_]*|[[:space:]]+(async[[:space:]]+)?def[[:space:]]+test[A-Za-z0-9_]*[[:space:]]*\\()"
     "*test_*.py")
    (tour "category\\(.web_tour\\.tours.\\)" "*.js")
    (hoot "^[[:space:]]*(test|describe)(\\.[a-z]+)?\\(" "*.test.js"))
  "What to search: (SOURCE EXTENDED-REGEXP GLOB).")


;;;; Collecting names

(defvar odoo-find--module-cache nil
  "Hash table from a directory to its module name, while a search runs, or nil.")

(defun odoo-find--module (file)
  "Return the name of the module of FILE, as `odoo-module-name' does, or nil.
Looked up once per directory while `odoo-find--module-cache' is bound."
  (if odoo-find--module-cache
      (with-memoization (gethash (file-name-directory file) odoo-find--module-cache)
        (odoo-module-name file))
    (odoo-module-name file)))

(defun odoo-find--python (hits)
  "Return the locations of the test classes and methods among HITS.
HITS are in file and line order, so a method belongs to the last class
seen in its file."
  (let (locations file class)
    (pcase-dolist (`(,f ,line ,text) hits)
      (unless (equal f file) (setq file f class nil))
      (cond ((string-match "\\`class[ \t]+\\([A-Za-z0-9_]+\\)" text)
             (setq class (match-string 1 text))
             (push (list :kind 'class :name class :context (odoo-find--module f)
                         :file f :line line)
                   locations))
            ((string-match "def[ \t]+\\(test[A-Za-z0-9_]*\\)" text)
             (push (list :kind 'method :name (match-string 1 text)
                         :context (string-join (delq nil (list class (odoo-find--module f)))
                                               " · ")
                         :file f :line line)
                   locations))))
    (nreverse locations)))

(defun odoo-find--file-tours (file)
  "Return the locations of the tours registered in FILE, parsed as JS."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (js-mode))
    (mapcar (lambda (tour)
              (list :kind 'tour :name (odoo-js-tour-name tour)
                    :context (odoo-find--module file)
                    :file file :line (line-number-at-pos (odoo-js-tour-beg tour))))
            (odoo-js-tours))))

(defun odoo-find--tours (hits)
  "Return the locations of the tours registered in HITS.
The name is read from the registration line when it is a literal there.
A file with a registration spanning lines (`.add(' without the name, or
nothing after `category(...)') is parsed instead (`odoo-js-tours'), for
all its tours.  Other uses of the registry, such as `.get(', are not
registrations."
  (let (locations to-parse)
    (pcase-dolist (`(,file ,line ,text) hits)
      (cond ((string-match "\\.add([ \t]*[\"'`]\\([^\"'`]+\\)[\"'`]" text)
             (push (list :kind 'tour :name (match-string 1 text)
                         :context (odoo-find--module file) :file file :line line)
                   locations))
            ((string-match-p "\\.add([ \t]*\\'\\|category([^)]*)[ \t]*\\'" text)
             (cl-pushnew file to-parse :test #'equal))))
    (append (seq-remove (lambda (l) (member (plist-get l :file) to-parse))
                        (nreverse locations))
            (seq-mapcat #'odoo-find--file-tours (nreverse to-parse)))))

(defun odoo-find--hoot (hits)
  "Return the locations of each Hoot `test' and `describe' in HITS.
Only those whose name is a string literal on the line count."
  (let (locations)
    (pcase-dolist (`(,file ,line ,text) hits)
      (when (string-match "\\(test\\|describe\\)\\(?:\\.[a-z]+\\)?([ \t]*\\([\"'`]\\)\\(.*?\\)\\2" text)
        (push (list :kind 'hoot :name (match-string 3 text)
                    :context (format "%s · %s" (match-string 1 text)
                                     (file-name-nondirectory file))
                    :file file :line line)
              locations)))
    (nreverse locations)))

(defun odoo-find-locations (&optional dirs)
  "Return the locations of every test and tour under DIRS.
DIRS defaults to `odoo-search-directories', with git repositories
directly inside them (see `odoo-repository-roots')."
  (let ((dirs (odoo-repository-roots (or dirs (odoo-search-directories))))
        (odoo-find--module-cache (make-hash-table :test #'equal)))
    (seq-mapcat
     (lambda (dir)
       (seq-mapcat (pcase-lambda (`(,source ,regexp ,glob))
                     (let ((hits (odoo-grep dir regexp glob)))
                       (pcase source
                         ('python (odoo-find--python hits))
                         ('tour (odoo-find--tours hits))
                         ('hoot (odoo-find--hoot hits)))))
                   odoo-find--searches))
     dirs)))


;;;; Completion

(defun odoo-find--candidates (locations)
  "Return a hash table from candidate strings to LOCATIONS.
A candidate is the name, then its context dimmed; a name and context
seen before get a number."
  (let ((table (make-hash-table :test #'equal :size (length locations))))
    (dolist (location locations)
      (let* ((base (concat (plist-get location :name) "  "
                           (propertize (or (plist-get location :context) "")
                                       'face 'completions-annotations)))
             (candidate base) (n 1))
        (while (gethash candidate table)
          (setq n (1+ n) candidate (format "%s <%d>" base n)))
        (puthash candidate location table)))
    table))

(defun odoo-find--location (candidate)
  "Return the location of CANDIDATE from the last search."
  (or (and odoo-find--candidates (gethash candidate odoo-find--candidates))
      (user-error "Unknown candidate: %s" candidate)))

(defun odoo-find--annotate (candidate)
  "Return the annotation of CANDIDATE: its kind, file and line."
  (when-let* ((location (and odoo-find--candidates
                             (gethash candidate odoo-find--candidates))))
    (concat (propertize " " 'display '(space :align-to 60))
            (propertize (format "%-7s" (plist-get location :kind))
                        'face 'font-lock-type-face)
            (propertize (format "%s:%d" (abbreviate-file-name (plist-get location :file))
                                (plist-get location :line))
                        'face 'completions-annotations))))

(defun odoo-find--table (string predicate action)
  "Complete STRING among the candidates per PREDICATE and ACTION.
Gives the completion category `odoo-test' and the annotations."
  (if (eq action 'metadata)
      '(metadata (category . odoo-test)
                 (annotation-function . odoo-find--annotate))
    (complete-with-action action odoo-find--candidates string predicate)))

(defun odoo-find-read (prompt)
  "Read a test or tour with PROMPT; return its candidate string."
  (setq odoo-find--candidates (odoo-find--candidates (odoo-find-locations)))
  ;; Substring matching unless the user configured otherwise for the
  ;; category (`completion-category-overrides' take precedence).
  (let ((completion-category-defaults
         (cons '(odoo-test (styles substring basic)) completion-category-defaults)))
    (completing-read prompt #'odoo-find--table nil t nil 'odoo-find-history)))


;;;; Actions

(defun odoo-find-visit (candidate)
  "Visit the test, tour or model class of CANDIDATE."
  (interactive (list (odoo-find-read "Visit test or tour: ")))
  (let ((location (odoo-find--location candidate)))
    (xref-push-marker-stack)
    (find-file (plist-get location :file))
    (goto-char (point-min))
    (forward-line (1- (plist-get location :line)))
    (back-to-indentation)))

(defmacro odoo-find--at (candidate &rest body)
  "Run BODY in the buffer of CANDIDATE's file, at the indentation of its line.
There, point is on the test, class, tour or Hoot call, as `odoo-test-dwim'
needs; the end of the line can be past a one-line Hoot test's `);'."
  (declare (indent 1))
  `(let ((location (odoo-find--location ,candidate)))
     (with-current-buffer (find-file-noselect (plist-get location :file))
       (save-excursion
         (goto-char (point-min))
         (forward-line (1- (plist-get location :line)))
         (back-to-indentation)
         ,@body))))

;;;###autoload
(defun odoo-find-test (candidate)
  "Jump to the test or tour CANDIDATE, read with completion.
The candidates are the Python test methods and classes, tours, and Hoot
tests and describes of `odoo-search-directories'."
  (interactive (list (odoo-find-read "Test or tour: ")))
  (odoo-find-visit candidate))

(defun odoo-find-run (candidate)
  "Run the test or tour of CANDIDATE, as `odoo-test-dwim' would there."
  (interactive (list (odoo-find-read "Run test or tour: ")))
  (odoo-find--at candidate (odoo-test-dwim)))

(defun odoo-find-copy-tags (candidate)
  "Copy the `--test-tags' value that would run CANDIDATE."
  (interactive (list (odoo-find-read "Copy the test tags of: ")))
  (let ((tags (odoo-find--at candidate
                (string-join (plist-get (odoo-test-target 'point) :tags) ","))))
    (kill-new tags)
    (message "Copied %s" tags)))

;;;; Models

(defvar odoo-find-model-history nil
  "Minibuffer history of `odoo-find-model'.")

(defconst odoo-find--model-regexp
  "^(class[[:space:]]+[A-Za-z_][A-Za-z0-9_]*[[:space:]]*\\(|[[:space:]]+_(name|inherit)[[:space:]]*=)"
  "Extended regexp of the lines `odoo-find-model-locations' reads.")

(defun odoo-find--model-names (text)
  "Return the model names quoted in TEXT, the value of `_name' or `_inherit'."
  (let (names (start 0))
    (while (string-match "[\"']\\([a-z0-9_]+\\(?:\\.[a-z0-9_]+\\)*\\)[\"']" text start)
      (push (match-string 1 text) names)
      (setq start (match-end 0)))
    (nreverse names)))

(defun odoo-find--models (hits)
  "Return the locations of the model classes among HITS.
HITS are in file and line order, so `_name' and `_inherit' belong to
the last class seen in their file.  A class defines its model when it
has a `_name' that is not among its `_inherit's, and extends it
otherwise (the model is then its first `_inherit').  A class with
neither on a line of their own, as a value spread over lines, is left
out.  The module is the directory of the nearest `__manifest__.py'."
  (let (locations file class)
    (cl-flet ((finish ()
                (when-let* ((model (or (plist-get class :model)
                                       (car (plist-get class :inherits)))))
                  (let ((module (odoo-find--module (plist-get class :file))))
                    (push (list :kind (if (and (plist-get class :model)
                                               (not (member model (plist-get class :inherits))))
                                          'defines
                                        'extends)
                                :name (format "%s:%s" (or module "?") (plist-get class :class))
                                :context model
                                :file (plist-get class :file) :line (plist-get class :line))
                          locations)))
                (setq class nil)))
      (pcase-dolist (`(,f ,line ,text) hits)
        (unless (equal f file) (finish) (setq file f))
        (cond ((string-match "\\`class[ \t]+\\([A-Za-z0-9_]+\\)" text)
               (finish)
               (setq class (list :class (match-string 1 text) :file f :line line)))
              ((not class))
              ((string-match "_name[ \t]*=" text)
               (setq class (plist-put class :model (car (odoo-find--model-names text)))))
              (t
               (setq class (plist-put class :inherits (odoo-find--model-names text))))))
      (finish))
    (nreverse locations)))

(defun odoo-find-model-locations (&optional dirs)
  "Return the locations of every model class under DIRS.
DIRS defaults as in `odoo-find-locations'."
  (let ((odoo-find--module-cache (make-hash-table :test #'equal)))
    (seq-mapcat (lambda (dir)
                  (odoo-find--models (odoo-grep dir odoo-find--model-regexp "*.py")))
                (odoo-repository-roots (or dirs (odoo-search-directories))))))

(defun odoo-find--sort-models (candidates)
  "Sort CANDIDATES by model, the class defining it first, then by module."
  (let ((key (lambda (candidate)
               (let ((location (gethash candidate odoo-find--candidates)))
                 (list (plist-get location :context)
                       (if (eq (plist-get location :kind) 'defines) 0 1)
                       (plist-get location :name))))))
    (sort candidates
          :key key
          :lessp (pcase-lambda (`(,m1 ,k1 ,n1) `(,m2 ,k2 ,n2))
                   (cond ((not (equal m1 m2)) (string< m1 m2))
                         ((/= k1 k2) (< k1 k2))
                         (t (string< n1 n2)))))))

(defun odoo-find--model-table (string predicate action)
  "Complete STRING among the model candidates per PREDICATE and ACTION.
Gives the completion category `odoo-model', the annotations and the
sort order."
  (if (eq action 'metadata)
      '(metadata (category . odoo-model)
                 (annotation-function . odoo-find--annotate)
                 (display-sort-function . odoo-find--sort-models))
    (complete-with-action action odoo-find--candidates string predicate)))

(defun odoo-find--model-at-point ()
  "Return the model name around point, or nil.
That is a name like `stock.move' between quotes, as in Python or an XML
attribute, or between `>' and `<', as in XML text."
  (let ((case-fold-search nil))
    (and (thing-at-point-looking-at
          "[\"'>][ \t]*\\([a-z][a-z0-9_]*\\(?:\\.[a-z0-9_]+\\)+\\)[ \t]*[\"'<]" 200)
         (match-string-no-properties 1))))

(defun odoo-find-read-model (prompt)
  "Read a model class with PROMPT; return its candidate string.
The initial input is the model name at point, if any."
  (let ((initial (odoo-find--model-at-point)))
    (setq odoo-find--candidates
          (odoo-find--candidates (odoo-find-model-locations)))
    (let ((completion-category-defaults
           (cons '(odoo-model (styles substring basic)) completion-category-defaults)))
      (completing-read prompt #'odoo-find--model-table nil t initial
                       'odoo-find-model-history))))

;;;###autoload
(defun odoo-find-model (candidate)
  "Jump to the model class CANDIDATE, read with completion.
The candidates are the classes defining or extending a model in
`odoo-search-directories', as MODULE:CLASS followed by the model.  The
model name at point, such as in `self.env[\\='stock.move\\=']', is the
initial input."
  (interactive (list (odoo-find-read-model "Model: ")))
  (odoo-find-visit candidate))

(defvar-keymap odoo-find-embark-map
  :doc "Embark actions on tests and tours from `odoo-find-test'."
  "RET" #'odoo-find-visit
  "o" #'odoo-find-visit
  "r" #'odoo-find-run
  "w" #'odoo-find-copy-tags)

(defvar embark-keymap-alist)

(defconst odoo-find--embark-entry '(odoo-test . odoo-find-embark-map)
  "Our entry in `embark-keymap-alist'.")

(defun odoo-find--embark-setup ()
  "Add or remove our `embark-keymap-alist' entry, following `odoo-global-mode'."
  (if (bound-and-true-p odoo-global-mode)
      (add-to-list 'embark-keymap-alist odoo-find--embark-entry)
    (setq embark-keymap-alist (delete odoo-find--embark-entry embark-keymap-alist))))

(defun odoo-find--global-setup ()
  "Make embark's keymaps follow `odoo-global-mode', now or once loaded."
  (eval-after-load 'embark #'odoo-find--embark-setup))

(add-hook 'odoo-global-mode-hook #'odoo-find--global-setup)
;; Loaded after the global mode was turned on: its entry applies now.
(when (bound-and-true-p odoo-global-mode)
  (odoo-find--global-setup))

(keymap-set odoo-command-map "/" #'odoo-find-test)
(keymap-set odoo-command-map "f" #'odoo-find-model)

(provide 'odoo-find)

;;; odoo-find.el ends here
