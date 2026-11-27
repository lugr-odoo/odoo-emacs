;;; odoo-core.el --- Odoo checkout detection and conventions -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 0 of odoo.el: pure functions answering "where am I?" questions
;; about the Odoo checkout a file belongs to (root, module, version, kind
;; of file) plus the table of version-specific conventions.  Nothing here
;; has side effects, and nothing here depends on another odoo-* file.

;;; Code:

(require 'seq)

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


;;;; Conventions

(defconst odoo-conventions
  '(((18 0) :constraint sql-constraints)
    ((18 1) :constraint models))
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
               `models.Constraint' attributes (saas-18.1 on).")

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
  '(test migration tour hoot access-csv data-xml manifest python js xml framework)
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

(defun odoo-file-kind (&optional file)
  "Return the kind of Odoo file FILE is, one of `odoo-file-kinds', or nil.
Decided from FILE's path inside its module alone.  Outside modules,
`framework' for the Python files of the `odoo' directory of a checkout
\(the ORM, tools, test framework), nil for others.  FILE defaults as
in `odoo-root'."
  (let* ((file (odoo--file file))
         (module (odoo-module-root file)))
    (if (not module)
        (when-let* (((equal (file-name-extension file) "py"))
                    (root (odoo-root file))
                    ((string-prefix-p (expand-file-name "odoo/" root) file)))
          'framework)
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

(provide 'odoo-core)

;;; odoo-core.el ends here
