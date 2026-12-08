;;; odoo-core.el --- Odoo checkout detection and conventions -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 0 of odoo.el: pure functions answering "where am I?" questions
;; about the Odoo checkout a file belongs to (root, module, version, kind
;; of file, the module dependency graph) plus the table of
;; version-specific conventions.  Nothing here has side effects, but for
;; `odoo-fontify-as', the highlighting of code embedded in strings that
;; layers share, and nothing here depends on another odoo-* file.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup odoo nil
  "Support for the Odoo codebase."
  :group 'tools
  :prefix "odoo-")

(defun odoo-syntax-ppss (&optional pos)
  "Return `syntax-ppss' at POS, preserving point and match data.
`syntax-ppss' moves point to POS and may run `syntax-propertize',
which clobbers the match data; inside a search loop either one makes
the loop restart from the same place forever."
  (save-excursion (save-match-data (syntax-ppss pos))))

(defun odoo-fontify-as (beg end buffer)
  "Give the text from BEG to END the faces it gets in BUFFER.
BUFFER is a hidden buffer in the major mode of the language the text is
written in, such as SQL in a Python string; its contents are replaced.
The faces replace the current ones over the whole text, as org does
for source blocks."
  (let ((text (buffer-substring-no-properties beg end))
        (runs nil))
    (with-current-buffer buffer
      (erase-buffer)
      (insert text)
      (font-lock-ensure)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'face nil (point-max))))
            (push (list (1- pos) (1- next) (get-text-property pos 'face)) runs)
            (setq pos next)))))
    (pcase-dolist (`(,from ,to ,face) runs)
      (put-text-property (+ beg from) (+ beg to) 'face face))))


;;;; Conventions

(defconst odoo-conventions
  '(((18 0) :constraint sql-constraints :implicit-base nil :test-module-order nil)
    ((18 1) :constraint models :implicit-base nil :test-module-order nil)
    ((18 2) :constraint models :implicit-base t :test-module-order nil)
    ((18 3) :constraint models :implicit-base t :test-module-order t))
  "Version-specific Odoo conventions.
Each entry is (VERSION . PLIST), VERSION a list (MAJOR MINOR), so that
saas versions such as 18.1 (`saas~18.1') get their own entries.  A
checkout uses the entry with the highest VERSION not greater than its
own; versions older than the first entry are unsupported and use it
anyway, with a warning.  Only facts that differ between supported
versions belong here, since looking one up requires knowing the
checkout's version.  Each entry lists every key, since only the chosen
entry is read.  Keys:

  :constraint  how a model declares SQL constraints: `sql-constraints'
               for the `_sql_constraints' list, `models' for
               `models.Constraint' attributes (saas-18.1 on).
  :implicit-base
               non-nil when a module with an empty or no `depends'
               depends on `base', and `base' loads before every other
               module (saas-18.2 on).
  :test-module-order
               non-nil when a `test_' module loads right after the last
               loaded of its dependencies (saas-18.3 on).")

(defvar odoo--warned-versions nil
  "Unsupported major versions already warned about.")

(defun odoo-convention (key &optional version)
  "Return the value of convention KEY for Odoo VERSION.
VERSION is a list (MAJOR MINOR) and defaults to that of the current
checkout.  Signal a `user-error' when the version cannot be determined.
A version older than every entry of `odoo-conventions' uses the oldest
entry, with a warning shown once per major version."
  (let* ((version (or version
                      (let ((root (odoo-root)))
                        (and root (odoo-version root)))
                      (user-error "Cannot determine the Odoo version here")))
         (sorted (sort odoo-conventions :key #'car :lessp #'version-list-< :reverse t))
         (entry (or (seq-find (lambda (e) (version-list-<= (car e) version)) sorted)
                    (car (last sorted))))
         (oldest (mapconcat #'number-to-string (car entry) ".")))
    (when (and (version-list-< version (car entry))
               (not (memq (car version) odoo--warned-versions)))
      (push (car version) odoo--warned-versions)
      (display-warning
       'odoo (format "Odoo %s is older than %s and is not supported; \
using %s conventions, which may not work" (car version) oldest oldest)))
    (plist-get (cdr entry) key)))


;;;; Detection

(defconst odoo-tour-registration-regexp
  (concat "\\_<category[ \t\n]*([ \t\n]*[\"'`]web_tour\\.tours[\"'`][ \t\n]*)"
          "[ \t\n]*\\.[ \t\n]*add[ \t\n]*(")
  "Regexp matching a JS tour registration up to the paren of `add('.")

(defconst odoo-file-kinds
  '(test migration tour hoot access-csv data-xml manifest python js xml framework
    upgrade)
  "Kinds of file `odoo-file-kind' can return.")

(defun odoo--file (file)
  "Return FILE, or the current buffer's file or directory, made absolute."
  (expand-file-name (or file buffer-file-name default-directory)))

(defun odoo--root-p (dir)
  "Return non-nil if DIR is the root of an Odoo checkout."
  (and (file-exists-p (expand-file-name "odoo-bin" dir))
       (file-exists-p (expand-file-name "odoo/release.py" dir))))

(defcustom odoo-repositories nil
  "Directories of the Odoo repositories worked on together, or nil.
For instance (\"~/src/odoo\" \"~/src/enterprise\"): list them all, the
one holding `odoo-bin' included.  When set:

- searches across files, such as for the tests starting a tour, cover
  all of them;
- a file in one of them that is not inside an Odoo checkout itself,
  such as an enterprise module, belongs to the checkout among them.

When nil, only the checkout of the current file is searched, which
includes repositories checked out inside it.  When working on several
versions side by side, set this per checkout in .dir-locals.el.  It is
not marked as a safe file-local variable, since it decides which
`odoo-bin' runs."
  :type '(repeat directory) :group 'odoo)

(defun odoo--repositories ()
  "Return `odoo-repositories' as absolute directory names."
  (mapcar (lambda (dir) (file-name-as-directory (expand-file-name dir)))
          odoo-repositories))

(defun odoo-root (&optional file)
  "Return the root of the Odoo checkout containing FILE, or nil.
The root is the nearest directory holding both `odoo-bin' and
`odoo/release.py'; failing that, if FILE is in one of
`odoo-repositories', the one of them that is such a root.  FILE
defaults to the current buffer's file, or to `default-directory' in
buffers without one."
  (let* ((file (odoo--file file))
         (dir (locate-dominating-file file #'odoo--root-p)))
    (if dir
        (file-name-as-directory (expand-file-name dir))
      (let ((repos (odoo--repositories)))
        (and (seq-some (lambda (repo) (file-in-directory-p file repo)) repos)
             (seq-find #'odoo--root-p repos))))))

(defun odoo-search-directories (&optional file)
  "Return the directories to search for files related to FILE.
That is `odoo-repositories' if set and FILE's checkout is one of them,
or FILE is in no checkout; else the root of FILE's checkout, so that a
file of another checkout, such as another version, searches its own.  Signal a
`user-error' if there is neither.  FILE defaults as in `odoo-root'."
  (let ((repos (odoo--repositories))
        (root (odoo-root file)))
    (cond ((and repos (or (not root) (member root repos))) repos)
          (root (list root))
          (t (user-error "Not in an Odoo checkout; see `odoo-repositories'")))))

(defun odoo-grep (dir regexp glob)
  "Return (FILE LINE TEXT) for each line matching extended REGEXP under DIR.
Only in files matching GLOB.  Uses `git grep' in a git repository, which
skips untracked and ignored files, else `grep -r'."
  (with-temp-buffer
    (if (file-exists-p (expand-file-name ".git" dir))
        (call-process "git" nil '(t nil) nil "-C" dir "grep" "-nIE" "--no-color"
                      "-e" regexp "--" glob)
      (call-process "grep" nil '(t nil) nil "-rnIE"
                    (concat "--include=" glob)
                    "--exclude-dir=node_modules" "--exclude-dir=.git"
                    "-e" regexp (expand-file-name dir)))
    (let (hits)
      (goto-char (point-min))
      (while (re-search-forward "^\\(.+?\\):\\([0-9]+\\):\\(.*\\)$" nil t)
        (push (list (expand-file-name (match-string 1) dir)
                    (string-to-number (match-string 2))
                    (match-string 3))
              hits))
      (nreverse hits))))

(defun odoo-repository-roots (dirs)
  "Return DIRS and their immediate subdirectories that are git repositories.
An enterprise checkout inside the community one is such a subdirectory.
The subdirectories are returned as directory names."
  (seq-uniq
   (append dirs
           (seq-filter (lambda (dir) (file-exists-p (expand-file-name ".git" dir)))
                       (seq-mapcat (lambda (dir)
                                     (mapcar #'file-name-as-directory
                                             (seq-filter #'file-directory-p
                                                         (directory-files dir t "\\`[^.]"))))
                                   dirs)))))

(defun odoo-module-root (&optional file)
  "Return the root directory of the Odoo module containing FILE, or nil.
That is the nearest directory holding a `__manifest__.py'.  FILE
defaults as in `odoo-root'."
  (let ((dir (locate-dominating-file (odoo--file file) "__manifest__.py")))
    (and dir (file-name-as-directory (expand-file-name dir)))))

(defun odoo-module-name (&optional file)
  "Return the technical name of the Odoo module containing FILE, or nil.
FILE defaults as in `odoo-root'."
  (let ((root (odoo-module-root file)))
    (and root (file-name-nondirectory (directory-file-name root)))))

(defvar odoo--version-cache (make-hash-table :test #'equal)
  "Map a release.py file name to (MODIFICATION-TIME . VERSION).")

(defun odoo--parse-version (text)
  "Return (MAJOR MINOR) parsed from the `version_info' line in TEXT, or nil.
Handles both `(19, 0, ...)' and saas-style `(\\='saas~18\\=', 4, ...)'."
  (when (string-match
         "^version_info *= *( *\\(?:'saas~\\)?\\([0-9]+\\)'? *, *\\([0-9]+\\)"
         text)
    (list (string-to-number (match-string 1 text))
          (string-to-number (match-string 2 text)))))

(defun odoo-version (&optional root)
  "Return the Odoo version of checkout ROOT as a list (MAJOR MINOR), or nil.
ROOT defaults to the current checkout.  Read from ROOT's
`odoo/release.py' and cached until that file changes, so switching
branches is noticed."
  (when-let* ((root (or root (odoo-root)))
              (release (expand-file-name "odoo/release.py" root))
              (mtime (file-attribute-modification-time
                      (file-attributes release))))
    (let ((cached (gethash release odoo--version-cache)))
      (if (and cached (equal (car cached) mtime))
          (cdr cached)
        (let ((version (odoo--parse-version
                        (with-temp-buffer
                          (insert-file-contents release)
                          (buffer-string)))))
          (puthash release (cons mtime version) odoo--version-cache)
          version)))))

(defconst odoo--access-csv-names '("ir.access.csv" "ir.model.access.csv")
  "File names of access-rights CSV files across supported versions.")

(defun odoo-upgrade-path (&optional file)
  "Return the upgrade path FILE is in, or nil.
An upgrade path is a directory of upgrade scripts per module and
version, as Odoo's --upgrade-path option takes, such as the
`migrations' directory of the upgrade repository and the `src'
directory of upgrade-util.  It is recognised by its `base/0.0.0'
directory.  FILE defaults as in `odoo-root'."
  (let ((dir (locate-dominating-file
              (odoo--file file)
              (lambda (dir) (file-directory-p (expand-file-name "base/0.0.0" dir))))))
    (and dir (file-name-as-directory (expand-file-name dir)))))

(defun odoo-file-kind (&optional file)
  "Return the kind of Odoo file FILE is, one of `odoo-file-kinds', or nil.
Decided from FILE's path inside its module alone.  Outside modules,
`framework' for the Python files of the `odoo' directory of a checkout
\(the ORM, tools, test framework), `upgrade' for the Python files of
an upgrade path (see `odoo-upgrade-path'), nil for others.  FILE
defaults as in `odoo-root'."
  (let* ((file (odoo--file file))
         (module (odoo-module-root file)))
    (if (not module)
        (or (when-let* (((equal (file-name-extension file) "py"))
                        (root (odoo-root file))
                        ((string-prefix-p (expand-file-name "odoo/" root) file)))
              'framework)
            (and (equal (file-name-extension file) "py")
                 (odoo-upgrade-path file)
                 'upgrade))
      (let* ((rel (concat "/" (file-relative-name file module)))
             (name (file-name-nondirectory file))
             (ext (file-name-extension file)))
        (cond
         ((equal rel "/__manifest__.py") 'manifest)
         ((member name odoo--access-csv-names) 'access-csv)
         ((equal ext "py")
          (cond ((and (string-match-p "/tests/" rel)
                      (string-prefix-p "test_" name))
                 'test)
                ((string-match-p "\\`/\\(?:migrations\\|upgrades\\)/[^/]+/" rel)
                 'migration)
                (t 'python)))
         ((equal ext "js")
          (cond ((string-suffix-p ".test.js" name) 'hoot)
                ((string-match-p "\\`/static/.*/tours?/" rel) 'tour)
                (t 'js)))
         ((equal ext "xml")
          (if (string-prefix-p "/static/" rel) 'xml 'data-xml)))))))


;;;; Module graph

(cl-defstruct (odoo-module-graph (:constructor odoo--make-module-graph)
                                 (:copier nil))
  "The modules of a checkout's repositories, and their dependencies."
  (directories nil :documentation "Hash table: module name to directory.")
  (depends nil :documentation "Hash table: module name to direct dependencies.")
  (shadowed nil :documentation "Hash table: module name to the directories
of other modules of that name, found after the one in `directories'.")
  (implicit-base nil :documentation "The convention `:implicit-base'.")
  (test-module-order nil :documentation "The convention `:test-module-order'."))

(defun odoo-addons-directories (&optional file)
  "Return the addons directories of the repositories searched from FILE.
For each of `odoo-search-directories' and the git repositories directly
in them (`odoo-repository-roots'): its `odoo/addons' and `addons'
directories, and itself, as in a flat repository such as enterprise;
those that exist.  FILE defaults as in `odoo-root'."
  (seq-filter #'file-directory-p
              (seq-mapcat (lambda (repo)
                            (list (expand-file-name "odoo/addons/" repo)
                                  (expand-file-name "addons/" repo)
                                  (file-name-as-directory repo)))
                          (odoo-repository-roots (odoo-search-directories file)))))

(defun odoo--manifest-depends (text)
  "Return the `depends' list of manifest TEXT, as written; nil without one.
Lines that are comments are ignored, also inside the list."
  (let ((text (replace-regexp-in-string "^[ \t]*#.*$" "" text)))
    (when (string-match "[\"']depends[\"'][ \t\n]*:[ \t\n]*[[(]\\([^])]*\\)[])]"
                        text)
      (let ((list (match-string 1 text))
            (start 0)
            names)
        (while (string-match "[\"']\\([^\"'\n]+\\)[\"']" list start)
          (push (match-string 1 list) names)
          (setq start (match-end 0)))
        (nreverse names)))))

(defun odoo-module-graph (&optional file)
  "Return the module graph of the repositories searched from FILE.
The modules are the directories holding a `__manifest__.py' in
`odoo-addons-directories'; of two with the same name, the first found
wins, as in an addons path (see `odoo-module-shadowed').  Every
manifest is read on each call.  Dependencies are as Odoo sees them: see
the `:implicit-base' convention.  FILE defaults as in `odoo-root'."
  (let* ((root (odoo-root file))
         (version (and root (odoo-version root)))
         (directories (make-hash-table :test #'equal))
         (depends (make-hash-table :test #'equal))
         (shadowed (make-hash-table :test #'equal))
         (implicit-base (odoo-convention :implicit-base version)))
    (with-temp-buffer
      (dolist (addons (odoo-addons-directories file))
        (dolist (dir (directory-files addons t "\\`[^.]"))
          (let* ((manifest (expand-file-name "__manifest__.py" dir))
                 (name (file-name-nondirectory dir))
                 (dir (file-name-as-directory dir))
                 (first (gethash name directories)))
            (cond
             ((not (file-regular-p manifest)))
             ((equal first dir))
             (first (push dir (gethash name shadowed)))
             (t
              (erase-buffer)
              (insert-file-contents manifest)
              (let ((deps (odoo--manifest-depends (buffer-string))))
                (puthash name dir directories)
                (puthash name (if (and implicit-base (null deps) (not (equal name "base")))
                                  (list "base")
                                deps)
                         depends))))))))
    (maphash (lambda (name dirs) (puthash name (nreverse dirs) shadowed)) shadowed)
    (odoo--make-module-graph
     :directories directories :depends depends :shadowed shadowed
     :implicit-base implicit-base
     :test-module-order (odoo-convention :test-module-order version))))

(defun odoo-module-directory (graph name)
  "Return the directory of module NAME in GRAPH, or nil."
  (gethash name (odoo-module-graph-directories graph)))

(defun odoo-module-depends (graph name)
  "Return the direct dependencies of module NAME in GRAPH."
  (gethash name (odoo-module-graph-depends graph)))

(defun odoo-module-missing-depends (graph name)
  "Return the direct dependencies of module NAME missing from GRAPH.
Odoo cannot install NAME while there are any."
  (seq-remove (lambda (dep) (odoo-module-directory graph dep))
              (odoo-module-depends graph name)))

(defun odoo-module-shadowed (graph name)
  "Return the directories of the other modules named NAME, ignored by GRAPH.
They come after `odoo-module-directory' in `odoo-addons-directories',
in that order."
  (gethash name (odoo-module-graph-shadowed graph)))

(defun odoo--module-key (graph name memo)
  "Return (DEPTH ORDER-NAME), the place of module NAME in GRAPH's load order.
As in Odoo's module graph: DEPTH is the length of the longest path to a
module without dependencies, and ORDER-NAME is NAME; but with the
convention `:test-module-order', a `test_' module takes the DEPTH of
its last dependency, and its ORDER-NAME followed by a space and NAME.
Dependencies missing from GRAPH, and the edge closing a cycle, are
ignored.  Keys are memoized in the hash table MEMO."
  (or (gethash name memo)
      (progn
        ;; Seen again before being done: a cycle.
        (puthash name (list 0 name) memo)
        (let* ((keys (mapcar (lambda (dep) (odoo--module-key graph dep memo))
                             (seq-filter (lambda (dep) (odoo-module-directory graph dep))
                                         (odoo-module-depends graph name))))
               (last (car (sort keys :reverse t))))
          (puthash name
                   (cond ((null last) (list 0 name))
                         ((and (odoo-module-graph-test-module-order graph)
                               (string-prefix-p "test_" name))
                          (list (car last) (concat (cadr last) " " name)))
                         (t (list (1+ (car last)) name)))
                   memo)))))

(defun odoo-module-order (graph names)
  "Return the module NAMES in Odoo's load order, as in GRAPH.
That is `base' first with the convention `:implicit-base', then by
depth and name (see `odoo--module-key').  Names missing from GRAPH come
last, by name."
  (let ((memo (make-hash-table :test #'equal)))
    (sort names
          :key (lambda (name)
                 (cond ((not (odoo-module-directory graph name)) (list 2 0 name))
                       ((and (odoo-module-graph-implicit-base graph)
                             (not (equal name "base")))
                        (cons 1 (odoo--module-key graph name memo)))
                       (t (cons 0 (odoo--module-key graph name memo))))))))

(defun odoo-module-dependencies (graph name)
  "Return the modules NAME depends on in GRAPH, directly or not, in load order.
Dependencies missing from GRAPH are left out."
  (let ((seen (make-hash-table :test #'equal))
        (todo (list name)))
    (while todo
      (dolist (dep (odoo-module-depends graph (pop todo)))
        (when (and (odoo-module-directory graph dep) (not (gethash dep seen)))
          (puthash dep t seen)
          (push dep todo))))
    (remhash name seen)
    (odoo-module-order graph (hash-table-keys seen))))

(defun odoo-module-dependents (graph name &optional all)
  "Return the modules of GRAPH depending on module NAME, in load order.
Only those depending on it directly, unless ALL is non-nil."
  (let ((dependents (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (todo (list name)))
    (maphash (lambda (module deps)
               (dolist (dep deps)
                 (push module (gethash dep dependents))))
             (odoo-module-graph-depends graph))
    (while todo
      (dolist (module (gethash (pop todo) dependents))
        (unless (gethash module seen)
          (puthash module t seen)
          (when all (push module todo)))))
    (remhash name seen)
    (odoo-module-order graph (hash-table-keys seen))))

(provide 'odoo-core)

;;; odoo-core.el ends here
