;;; odoo-js.el --- Syntactic parsing of Odoo JS test files -*- lexical-binding: t -*-

;; This file is NOT part of GNU Emacs.
;;
;; SPDX-License-Identifier: 0BSD

;;; Commentary:

;; Layer 1 of odoo.el: read-only, syntactic parsing of the JS structures
;; other layers need, shared so it is written and tested once:
;;
;; - Hoot `describe' / `test' blocks and their nesting
;;   (`odoo-js-hoot-blocks', `odoo-js-hoot-path-at-point');
;; - tours registered in the `web_tour.tours' registry and their steps
;;   (`odoo-js-tours', `odoo-js-tour-at-point').
;;
;; Parsing relies on the buffer's own syntax table and `syntax-ppss', so
;; the buffer must be in a JS major mode (`js-mode', `js-ts-mode', ...)
;; for strings, comments, template and regex literals to be skipped
;; correctly.  Only literal structure is understood: names built from
;; variables are shown as their source text, and steps produced by
;; helper calls are shown as such, not expanded.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'odoo-core)

(defconst odoo-js-label-width 60
  "Maximum width of labels made from source text.")

(cl-defstruct (odoo-js-block (:constructor odoo-js-block--make))
  "A Hoot `describe' or `test' call."
  type       ; `describe' or `test'
  name       ; string
  literal    ; non-nil if NAME is a string literal, else NAME is source text
  modifier   ; nil or "skip", "todo", "only", "debug"
  beg        ; position of the call
  end        ; position after the closing paren, or nil if unbalanced
  tags       ; list of strings, from `test.tags(...)' / `describe.tags(...)'
             ; just before, and `describe.current.tags(...)' inside
  children)  ; list of `odoo-js-block', for describes

(cl-defstruct (odoo-js-step (:constructor odoo-js-step--make))
  "An item of a tour's steps array."
  label      ; string
  pos        ; position of the item
  kind)      ; `step' (object literal), `spread' or `expression'

(cl-defstruct (odoo-js-tour (:constructor odoo-js-tour--make))
  "A tour registered in the `web_tour.tours' registry."
  name literal beg end steps)


;;;; Low-level helpers

(defun odoo-js--code-p (&optional pos)
  "Return non-nil if POS (default point) is outside strings and comments."
  (not (nth 8 (odoo-syntax-ppss pos))))

(defun odoo-js--label (text)
  "Return TEXT with whitespace collapsed, truncated for display."
  (truncate-string-to-width
   (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " text))
   odoo-js-label-width nil nil "…"))

(defun odoo-js--skip-blanks ()
  "Move forward over whitespace and comments."
  (forward-comment (buffer-size)))

(defun odoo-js--string-start-p ()
  "Return non-nil if point is at the start of a string literal."
  (and (char-after)
       (memq (syntax-class (syntax-after (point))) '(7 15))))

(defun odoo-js--forward-item (limit)
  "Move to the end of the expression at point, not past LIMIT.
Stop before a `,', a `;' or a closing bracket at the starting depth; balanced
brackets, strings and comments inside the expression are skipped."
  (let ((done nil))
    (while (and (not done) (< (point) limit))
      (odoo-js--skip-blanks)
      (let ((c (char-after)))
        (cond ((or (null c) (>= (point) limit)) (setq done t))
              ((memq c '(?, ?\; ?\) ?\] ?\})) (setq done t))
              ((or (eq (syntax-class (syntax-after (point))) 4)
                   (odoo-js--string-start-p))
               (goto-char (or (ignore-errors (scan-sexps (point) 1)) limit)))
              (t (forward-char 1)))))
    (goto-char (min (point) limit))))

(defun odoo-js--value (limit)
  "Read the expression at point, not past LIMIT, and move after it.
Return (TEXT . LITERAL): the contents of a string literal with LITERAL
non-nil, or the source text of any other expression.  A string with an
escape or a `${...}' substitution is not literal: its value differs
from its contents."
  (odoo-js--skip-blanks)
  (let ((beg (point)))
    (if (odoo-js--string-start-p)
        (let ((end (condition-case nil (scan-sexps beg 1) (error nil))))
          (if (and end (<= end limit))
              (let ((contents (buffer-substring-no-properties (1+ beg) (1- end))))
                (goto-char end)
                (if (or (string-search "\\" contents)
                        (and (eq (char-after beg) ?`) (string-search "${" contents)))
                    (cons (buffer-substring-no-properties beg end) nil)
                  (cons contents t)))
            (goto-char limit)
            (cons (buffer-substring-no-properties beg limit) nil)))
      (odoo-js--forward-item limit)
      (cons (buffer-substring-no-properties beg (point)) nil))))

(defun odoo-js--call-end (open)
  "Return the position after the paren matching the one at OPEN, or nil."
  (condition-case nil (scan-lists open 1 0) (error nil)))

(defun odoo-js--matches (regexp &optional no-property)
  "Return the match data of each code match of REGEXP in the buffer.
Matches inside strings or comments are skipped, and so are property
accesses such as `foo.test(' when NO-PROPERTY is non-nil."
  (let (found)
    (goto-char (point-min))
    (while (re-search-forward regexp nil t)
      (let ((md (match-data))
            (beg (match-beginning 0)))
        (when (and (odoo-js--code-p beg)
                   (not (and no-property (eq (char-before beg) ?.))))
          (push md found))))
    (nreverse found)))

(defun odoo-js--point ()
  "Return point, or the first non-blank of its line if only blanks precede it.
So that point in the indentation before a call counts as on that call."
  (if (save-excursion (skip-chars-backward " \t") (bolp))
      (save-excursion (back-to-indentation) (point))
    (point)))

(defun odoo-js--string-args (open)
  "Return the string literal arguments of the call whose paren is at OPEN."
  (let ((limit (1- (or (odoo-js--call-end open) (1+ (point-max)))))
        (args nil) (done nil))
    (goto-char (1+ open))
    (while (not done)
      (odoo-js--skip-blanks)
      (let ((beg (point)))
        (if (>= beg limit)
            (setq done t)
          (let ((value (odoo-js--value limit)))
            (when (cdr value) (push (car value) args)))
          (odoo-js--skip-blanks)
          (if (and (eq (char-after) ?,) (> (point) beg))
              (forward-char 1)
            (setq done t)))))
    (nreverse args)))

(defmacro odoo-js--with-buffer (&rest body)
  "Run BODY widened, with point and match data preserved."
  (declare (indent 0) (debug t))
  `(save-excursion
     (save-restriction
       (widen)
       (save-match-data
         ,@body))))


;;;; Hoot

(defconst odoo-js--hoot-regexp
  "\\_<\\(describe\\|test\\)\\(?:\\.\\(skip\\|todo\\|only\\|debug\\)\\)?[ \t\n]*("
  "Regexp matching a Hoot `describe' or `test' call up to its paren.
`.tags' and `.timeout' are not calls taking a name, so they do not match.")

(defun odoo-js--preceding-tags (beg type)
  "Return the tags given to the TYPE call at BEG by the statement before it.
That statement is `test.tags(...)' before a test, `describe.tags(...)'
before a describe."
  (save-excursion
    (goto-char beg)
    (forward-comment (- (buffer-size)))
    (when (eq (char-before) ?\;)
      (backward-char)
      (forward-comment (- (buffer-size))))
    (when-let* (((eq (char-before) ?\)))
                (open (ignore-errors (scan-lists (point) -1 0))))
      (goto-char open)
      (when (looking-back (format "\\_<%s\\.tags[ \t\n]*" type)
                          (line-beginning-position 0))
        (odoo-js--string-args open)))))

(defun odoo-js--hoot-flat ()
  "Return the Hoot blocks of the buffer in source order, without nesting."
  (let (blocks)
    (dolist (md (odoo-js--matches odoo-js--hoot-regexp t))
      (set-match-data md)
      (let* ((type (intern (match-string-no-properties 1)))
             (modifier (match-string-no-properties 2))
             (beg (match-beginning 0))
             (open (1- (match-end 0)))
             (end (odoo-js--call-end open))
             (tags (odoo-js--preceding-tags beg type)))
        (goto-char (1+ open))
        (let ((value (odoo-js--value (or end (point-max)))))
          (push (odoo-js-block--make
                 :type type
                 :name (if (cdr value) (car value) (odoo-js--label (car value)))
                 :literal (cdr value) :modifier modifier :beg beg :end end
                 :tags tags)
                blocks))))
    (nreverse blocks)))

(defun odoo-js--current-tags ()
  "Return (POS . TAGS) for each `describe.current.tags(...)' call."
  (mapcar (lambda (md)
            (set-match-data md)
            (cons (match-beginning 0) (odoo-js--string-args (1- (match-end 0)))))
          (odoo-js--matches "\\_<describe\\.current\\.tags[ \t\n]*(")))

(defun odoo-js--innermost-describe (pos blocks)
  "Return the innermost describe of BLOCKS enclosing POS, or nil."
  (car (last (seq-filter (lambda (b) (eq (odoo-js-block-type b) 'describe))
                         (odoo-js--path-at pos blocks)))))

(defun odoo-js-hoot-blocks ()
  "Return the Hoot `describe'/`test' blocks of the buffer as a tree.
The result is a list of top-level `odoo-js-block's; blocks inside a
`describe' are in its `children', in source order."
  (odoo-js--with-buffer
    (let ((roots nil) (stack nil))
      (dolist (block (odoo-js--hoot-flat))
        (while (and stack
                    (<= (odoo-js-block-end (car stack)) (odoo-js-block-beg block)))
          (pop stack))
        (if stack
            (push block (odoo-js-block-children (car stack)))
          (push block roots))
        (when (and (eq (odoo-js-block-type block) 'describe)
                   (odoo-js-block-end block))
          (push block stack)))
      (cl-labels ((fix (blocks)
                    (dolist (b blocks)
                      (setf (odoo-js-block-children b)
                            (fix (odoo-js-block-children b))))
                    (nreverse blocks)))
        (setq roots (fix roots))
        (pcase-dolist (`(,pos . ,tags) (odoo-js--current-tags))
          (when-let* ((describe (odoo-js--innermost-describe pos roots)))
            (setf (odoo-js-block-tags describe)
                  (append (odoo-js-block-tags describe) tags))))
        roots))))

(defun odoo-js-hoot-file-tags (&optional blocks)
  "Return the tags `describe.current.tags(...)' gives the whole file.
That is, the calls outside every `describe' of BLOCKS, which defaults
to `odoo-js-hoot-blocks'."
  (odoo-js--with-buffer
    (let ((blocks (or blocks (odoo-js-hoot-blocks))))
      (seq-mapcat #'cdr (seq-remove (lambda (call)
                                      (odoo-js--innermost-describe (car call) blocks))
                                    (odoo-js--current-tags))))))

(defun odoo-js-hoot-path-at-point (&optional blocks)
  "Return the Hoot blocks enclosing point, outermost first.
Point in the indentation of a line counts as on its first non-blank.
BLOCKS defaults to `odoo-js-hoot-blocks'."
  (odoo-js--path-at (odoo-js--point) (or blocks (odoo-js-hoot-blocks))))

(defun odoo-js--path-at (pos blocks)
  "Return the blocks of the tree BLOCKS enclosing POS, outermost first."
  (let ((path nil) (level blocks))
    (while level
      (let ((hit (seq-find (lambda (b)
                             (and (<= (odoo-js-block-beg b) pos)
                                  (odoo-js-block-end b)
                                  (< pos (odoo-js-block-end b))))
                           level)))
        (if hit
            (progn (push hit path)
                   (setq level (odoo-js-block-children hit)))
          (setq level nil))))
    (nreverse path)))


;;;; Tours

(defun odoo-js--depth (pos)
  "Return the paren depth at POS."
  (car (odoo-syntax-ppss pos)))

(defun odoo-js--search-at-depth (regexp limit depth)
  "Search forward for code REGEXP before LIMIT at paren DEPTH.
Return non-nil and leave point after the match if found."
  (let (found)
    (while (and (not found) (re-search-forward regexp limit t))
      (let ((beg (match-beginning 0)))
        (when (and (odoo-js--code-p beg) (= (odoo-js--depth beg) depth))
          (setq found t))))
    found))

(defun odoo-js--step (pos limit index)
  "Return the step item starting at POS, before LIMIT, numbered INDEX."
  (goto-char pos)
  (let ((label
         (cond
          ((looking-at "\\.\\.\\.")
           (goto-char (match-end 0))
           (cons 'spread (concat "… " (odoo-js--label (car (odoo-js--value limit))))))
          ((eq (char-after) ?\{)
           (let ((obj-end (or (odoo-js--call-end pos) limit)))
             (forward-char 1)
             (cons 'step
                   (if (odoo-js--search-at-depth "\\_<trigger[ \t\n]*:" obj-end
                                                 (1+ (odoo-js--depth pos)))
                       (let ((value (odoo-js--value obj-end)))
                         (odoo-js--label (car value)))
                     "{…}"))))
          (t (cons 'expression (odoo-js--label (car (odoo-js--value limit))))))))
    (odoo-js-step--make :label (format "%d. %s" index (cdr label))
                        :pos pos :kind (car label))))

(defun odoo-js--steps-array (open)
  "Return a list of `odoo-js-step' for the array literal at OPEN."
  (let ((limit (or (odoo-js--call-end open) (point-max)))
        (steps nil) (index 0))
    (goto-char (1+ open))
    (catch 'done
      (while t
        (odoo-js--skip-blanks)
        (when (or (>= (point) (1- limit)) (eq (char-after) ?\]))
          (throw 'done nil))
        (let ((beg (point)))
          (setq index (1+ index))
          (push (odoo-js--step beg (1- limit) index) steps)
          (goto-char beg)
          (odoo-js--forward-item (1- limit))
          (when (<= (point) beg) (throw 'done nil))
          (when (eq (char-after) ?,) (forward-char 1)))))
    (nreverse steps)))

(defun odoo-js--steps-or-expression (pos limit)
  "Return a list of `odoo-js-step' for the expression at POS, up to LIMIT.
An array literal lists its items.  When it is followed by more, as in
`[...].flat()' or `[].concat(a, b)', the rest is one last item.  Any
other expression is a single item."
  (let ((array-end (and (eq (char-after pos) ?\[) (odoo-js--call-end pos))))
    (if (not array-end)
        (list (odoo-js--step pos limit 1))
      (let ((steps (odoo-js--steps-array pos)))
        (goto-char array-end)
        (odoo-js--skip-blanks)
        (if (or (>= (point) limit) (memq (char-after) '(?, ?\; ?\) ?\] ?\})))
            steps
          (append steps
                  (list (odoo-js--step (point) limit (1+ (length steps))))))))))

(defun odoo-js--tour-steps (object-beg object-end)
  "Return a list of `odoo-js-step' for the tour object at OBJECT-BEG.
OBJECT-END is the position after its closing brace."
  (goto-char object-beg)
  (when (odoo-js--search-at-depth "\\_<steps\\_>" object-end
                                  (1+ (odoo-js--depth object-beg)))
    ;; Skip `: () =>', `() {', `: async () =>' and the like.
    (when (looking-at "[ \t\n]*:?[ \t\n]*\\(?:async[ \t\n]+\\)?\\(?:([^)]*)\\)?[ \t\n]*\\(?:=>\\)?")
      (goto-char (match-end 0)))
    (odoo-js--skip-blanks)
    (cond
     ((eq (char-after) ?\{)
      (let ((body-end (or (odoo-js--call-end (point)) object-end)))
        (when (odoo-js--search-at-depth "\\_<return\\_>[ \t\n]*" body-end
                                        (1+ (odoo-js--depth (point))))
          (odoo-js--steps-or-expression (point) (1- body-end)))))
     ((< (point) object-end)
      (odoo-js--steps-or-expression (point) (1- object-end))))))

(defun odoo-js-tours ()
  "Return the tours registered in the buffer, as `odoo-js-tour's."
  (odoo-js--with-buffer
    (let (tours)
      (dolist (md (odoo-js--matches odoo-tour-registration-regexp))
        (set-match-data md)
        (let* ((beg (match-beginning 0))
               (open (1- (match-end 0)))
               (end (odoo-js--call-end open))
               (limit (or end (point-max))))
          (goto-char (1+ open))
          (let* ((value (odoo-js--value limit))
                 (steps (progn
                          (odoo-js--skip-blanks)
                          (when (eq (char-after) ?,) (forward-char 1))
                          (odoo-js--skip-blanks)
                          (when (eq (char-after) ?\{)
                            (let ((object-beg (point)))
                              (odoo-js--tour-steps
                               object-beg (or (odoo-js--call-end object-beg) limit)))))))
            (push (odoo-js-tour--make
                   :name (if (cdr value) (car value) (odoo-js--label (car value)))
                   :literal (cdr value) :beg beg :end end :steps steps)
                  tours))))
      (nreverse tours))))

(defun odoo-js-tour-at-point (&optional tours)
  "Return the tour registered around point, or nil.
Point in the indentation of a line counts as on its first non-blank.
TOURS defaults to `odoo-js-tours'."
  (let ((pos (odoo-js--point)))
    (seq-find (lambda (tour)
                (and (<= (odoo-js-tour-beg tour) pos)
                     (or (null (odoo-js-tour-end tour))
                         (< pos (odoo-js-tour-end tour)))))
              (or tours (odoo-js-tours)))))

(provide 'odoo-js)

;;; odoo-js.el ends here
