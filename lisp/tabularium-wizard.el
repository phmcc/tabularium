;;; tabularium-wizard.el --- Creating and copying Tabularium databases  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; Author: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Maintainer: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; URL: https://codefloe.com/phmcc/tabularium
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Creating a database by wizard, shorthand, header row, or schema
;; file, and copying one as a database of its own.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'pp)
(require 'seq)
(require 'subr-x)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-schema)
(require 'tabularium-complete)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--record-database-label "tabularium-registry")
(declare-function tabularium--table-order-for "tabularium-registry")
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium--unique-database-label "tabularium-registry")
(declare-function tabularium-derived-p "tabularium-pivot")
(declare-function tabularium--import-insert-rows "tabularium-import")
(declare-function tabularium--join-view-name "tabularium-join")
(declare-function tabularium-join-p "tabularium-join")
(declare-function tabularium-database-open "tabularium-registry")
(declare-function tabularium--pivot-view-name "tabularium-pivot")
(declare-function tabularium--registry-add "tabularium-registry")
(declare-function tabularium--registry-load-schema-file "tabularium-registry")
(declare-function tabularium--registry-refresh-if-visible "tabularium-registry")
(declare-function tabularium--registry-schema-file-for-db "tabularium-registry")
(declare-function tabularium--registry-schemata-for-file "tabularium-registry")

;;; * 1 Database Creation Wizard

;;; ** 1.1 Names and Breadcrumbs

(defun tabularium--wizard-slugify (s)
  "Convert string S into a lowercase Lisp-symbol-safe slug.
Replaces non-alphanumeric characters with underscores, collapses
runs, and strips leading/trailing underscores.  A slug that would begin
with a digit begins with \"c\", as an imported column's name does, since
an identifier may not.  Returns a string."
  (let* ((trimmed (string-trim s))
         (lowered (downcase trimmed))
         (replaced (replace-regexp-in-string "[^a-z0-9]+" "_" lowered))
         (stripped (replace-regexp-in-string "\\`_\\|_\\'" "" replaced)))
    (if (string-match-p "\\`[0-9]" stripped)
        (concat "c" stripped)
      stripped)))

(defun tabularium--wizard-filename-slug (s)
  "Convert string S into a filename-safe slug.
Like `tabularium--wizard-slugify' but uses hyphens instead of
underscores, matching common filename conventions."
  (let* ((trimmed (string-trim s))
         (lowered (downcase trimmed))
         (replaced (replace-regexp-in-string "[^a-z0-9]+" "-" lowered))
         (stripped (replace-regexp-in-string "\\`-\\|-\\'" "" replaced)))
    stripped))

(defun tabularium--wizard-titlecase (s)
  "Convert underscored slug S to a Title Case prompt string.
e.g., \"first_name\" → \"First Name\"."
  (let ((words (split-string (replace-regexp-in-string "_" " " s) " +" t)))
    (mapconcat #'capitalize words " ")))

(defvar tabularium--wizard-table-label nil
  "The table the wizard is currently asking about, as the user named it.

The schema *name* carries whatever suffix uniqueness required---a
third import of the same files gives `patients_3'---and a breadcrumb
reading `patients_3 > COLUMN #1' says more about the package's
bookkeeping than about what is being defined.")

(defun tabularium-wizard--breadcrumb-head (column-index)
  "Return how each wizard prompt for column COLUMN-INDEX begins.
It names the table being defined, by `tabularium--wizard-table-label',
or else the open table, to which the column is being added, by its
label."
  (format "%s > COLUMN #%d"
          (or tabularium--wizard-table-label
              (when-let* ((open (ignore-errors (tabularium--current-table))))
                (tabularium-table-label open))
              "NEW TABLE")
          column-index))

(defun tabularium-wizard--breadcrumb (column-index segments active-attr
                                                   &optional hint)
  "Return the wizard prompt for ACTIVE-ATTR of column COLUMN-INDEX.
SEGMENTS are the values known so far, in display order: strings in
double quotes, symbols as printed, empty ones left out.  ACTIVE-ATTR
ends the prompt in uppercase, followed by HINT in square brackets when
given:

  Cases > COLUMN #1 > \"Patient Name\" > ID [patient_name]:

A yes-or-no question uses `tabularium-wizard--breadcrumb-ask'."
  (let* ((head (tabularium-wizard--breadcrumb-head column-index))
         (rendered-segments
          (mapcar (lambda (s)
                    (cond
                     ((null s) nil)
                     ((and (stringp s) (string-empty-p s)) nil)
                     ((stringp s) (format "\"%s\"" s))
                     (t (prin1-to-string s))))
                  segments))
         (parts (cons head (delq nil rendered-segments)))
         (path (mapconcat #'identity parts " > "))
         (attr-str (upcase (if (symbolp active-attr)
                               (symbol-name active-attr)
                             active-attr))))
    (if hint
        (format "%s > %s [%s]: " path attr-str hint)
      (format "%s > %s: " path attr-str))))

(defun tabularium-wizard--breadcrumb-ask (column-index segments question)
  "Build a breadcrumb prefix for a yes/no QUESTION.
COLUMN-INDEX and SEGMENTS are as in `tabularium-wizard--breadcrumb'.

QUESTION is a short Title-Case phrase ending with `?'.  It is
rendered verbatim as the final breadcrumb segment.

No `[y/n]' hint is appended because `y-or-n-p' already adds its own
`(y or n)' suffix.

Example output:
  COLUMN #1 > \"...\" > \"...\" > text > Long-form?
  COLUMN #1 > \"...\" > \"...\" > date > Default to today?"
  (let* ((head (tabularium-wizard--breadcrumb-head column-index))
         (rendered-segments
          (mapcar (lambda (s)
                    (cond
                     ((null s) nil)
                     ((and (stringp s) (string-empty-p s)) nil)
                     ((stringp s) (format "\"%s\"" s))
                     (t (prin1-to-string s))))
                  segments))
         (parts (cons head (delq nil rendered-segments)))
         (path (mapconcat #'identity parts " > ")))
    (format "%s > %s " path question)))

;;; ** 1.2 Reading Columns

(defvar tabularium-wizard--column-types
  '(("text"     . text)
    ("integer"  . integer)
    ("number"   . number)
    ("date"     . date)
    ("time"     . time)
    ("datetime" . datetime)
    ("choice"   . choice)
    ("boolean"  . boolean))
  "Alist of column type names to symbols.
Each element is shown in the wizard's type prompt.")

(defvar tabularium-wizard--completion-types
  '(("none"       . nil)
    ("historical" . historical)
    ("recent"     . recent)
    ("vocabulary" . vocabulary)
    ("related"    . related))
  "Alist of completion-source names exposed by the wizard.
Advanced sources (filtered, function, union) are not included
because they require additional configuration best done by
editing the schema file directly.")

(defun tabularium--wizard-formula-of (column)
  "Return the formula inside COLUMN's `:computed', or nil.
Only the `tabularium-compute' form yields one: a raw SQL string or a
lambda has no formula to re-offer, and editing such a column leaves
its definition alone rather than proposing something that would
replace it."
  (let ((c (plist-get column :computed)))
    (and (consp c) (eq (car c) 'tabularium-compute) (cadr c))))

(defun tabularium--wizard-read-formula (prompt &optional initial declared-type)
  "Read a computed-column formula, returning the Lisp form.
PROMPT is the minibuffer prompt, INITIAL a form to offer for editing,
and DECLARED-TYPE the column type already chosen---a formula whose
result cannot be that type is queried before it is accepted.  The
answer is read, not evaluated, and is checked against
the operator table before being accepted---an unknown operator or a
wrong argument count is easier to fix while the wizard is open than
after the schema file has been written.

`tabularium-compute' is added by the caller, so what is typed here is
the formula alone: =(* qty price)=, not the wrapper around it."
  (let (form)
    (while (null form)
      (let ((answer (read-string prompt
                                 (and initial (prin1-to-string initial))
                                 'tabularium-wizard--formula-history)))
        (cond
         ((string-empty-p (string-trim answer))
          (setq form 'done))
         (t
          (condition-case err
              (let ((parsed (car (read-from-string answer))))
                (tabularium--compute-validate parsed)
                ;; A type the formula cannot produce is queried rather
                ;; than refused, since the check reads the operator
                ;; alone and cannot see through `if'.
                (let ((warn (or (tabularium--compute-type-mismatch
                                 parsed declared-type)
                                (let ((txt (tabularium--compute-text-operands
                                            parsed
                                            (ignore-errors
                                              (tabularium--schema-columns)))))
                                  (when txt
                                    (format
                                     "Arithmetic on text column%s %s, which counts as 0"
                                     (if (cdr txt) "s" "")
                                     (mapconcat #'symbol-name txt ", ")))))))
                  (if (and warn (not (y-or-n-p (format "%s.  Keep it? " warn))))
                      (setq initial parsed)
                    (setq form parsed))))
            (error
             (message "%s" (error-message-string err))
             (sit-for 2)))))))
    (unless (eq form 'done) form)))

(defvar tabularium-wizard--formula-history nil
  "Minibuffer history for computed-column formulae.")

(defun tabularium--wizard-read-validated (prompt type &optional initial allow-empty)
  "Read a string for PROMPT, looping until input is valid for TYPE.
TYPE is passed to `tabularium--validate-column-value'.  INITIAL, when
given, pre-fills the minibuffer (used by edit-mode prompts).  When
ALLOW-EMPTY is non-nil an empty row returns nil; otherwise empty
input is rejected (the create wizard reaches this prompt only after
the user opts in to a default).  Returns the validated string, or nil
for an accepted empty row."
  (let ((result nil)
        (current-initial initial)
        (done nil))
    (while (not done)
      (let* ((input (read-string prompt current-initial))
             (trimmed (string-trim input))
             (err (cond
                   ((string-empty-p trimmed)
                    (unless allow-empty
                      "A value is required"))
                   (t (tabularium--validate-column-value trimmed type)))))
        (cond
         ((and (string-empty-p trimmed) allow-empty)
          (setq result nil done t))
         (err
          (message "%s" err)
          (sit-for 1.0)
          (setq current-initial trimmed))
         (t
          (setq result trimmed done t)))))
    result))

(defun tabularium-wizard--read-column-edit-default (type choices boolean-pair current bc ask)
  "Read a default value in edit mode for a column of TYPE.
CHOICES and BOOLEAN-PAIR are the column's choice list / boolean pair (if
any); CURRENT is the column's existing default; BC and ASK are the
breadcrumb-prompt closures from `tabularium--wizard-read-column'.  The
current default pre-fills the prompt and an empty row removes it.
Returns the new default (string, number, or symbol) or nil."
  (pcase type
    ((or 'date 'time 'datetime)
     (let ((now-word (if (eq type 'date) "today" "now")))
       (if (y-or-n-p (funcall ask (format "Default to %s?" now-word)))
           (if (eq type 'date) 'today 'now)
         (let* ((fmt (pcase type
                       ('date "YYYY-MM-DD")
                       ('time "HH:MM[:SS]")
                       ('datetime "YYYY-MM-DD HH:MM[:SS]")))
                (v (tabularium--wizard-read-validated
                    (funcall bc 'default (concat fmt ", empty for none"))
                    type (and (stringp current) current) t)))
           (if (or (null v) (string-empty-p v)) nil v)))))
    ('choice
     (let ((v (completing-read
               (funcall bc 'default "empty for none")
               (cons "" choices) nil t nil nil
               (if current (format "%s" current) ""))))
       (if (string-empty-p v) nil v)))
    ('boolean
     (let ((v (completing-read
               (funcall bc 'default "empty for none")
               (cons "" (or boolean-pair tabularium--boolean-pair-anchors))
               nil t nil nil
               (if current (format "%s" current) ""))))
       (if (string-empty-p v) nil v)))
    ('integer
     (let ((v (tabularium--wizard-read-validated
               (funcall bc 'default "empty for none") 'integer
               (and current (format "%s" current)) t)))
       (and v (not (string-empty-p v)) (string-to-number v))))
    ('number
     (let ((v (tabularium--wizard-read-validated
               (funcall bc 'default "empty for none") 'number
               (and current (format "%s" current)) t)))
       (and v (not (string-empty-p v)) (string-to-number v))))
    (_
     (let ((v (read-string (funcall bc 'default "empty for none")
                           (and current (format "%s" current)))))
       (if (string-empty-p v) nil v)))))

(defun tabularium--wizard-read-column (column-index existing-columns &optional existing-column)
  "Interactively read a single column definition.
COLUMN-INDEX is the 1-based ordinal shown in the prompt.
EXISTING-COLUMNS is the list of columns already defined; used for
the `related' completion source which needs to pick a sibling
column.

EXISTING-COLUMN, when non-nil, is the column plist being edited: every
prompt then pre-fills with that column's current value, the label may
be kept as offered, and the default and width prompts are asked
directly (rather than behind a yes/no gate) with an empty row meaning
\"no default\" / \"auto width\".

The prompt sequence is label -> id -> type -> type specifics -> required
-> default -> width -> computed -> long -> indexed.  Asking for the
label first lets the wizard suggest a sluggified ID as a default, so the
user can accept it as offered.  When a column is edited, the properties
the wizard does not ask about are kept as they were.

Returns a column plist, or nil when an empty label is entered to finish
the column-definition phase (create mode only)."
  (let* ((ex existing-column)
         (ex-label (and ex (or (plist-get ex :label)
                               (symbol-name (plist-get ex :name)))))
         (ex-type (and ex (plist-get ex :type)))
         (ex-choices (and ex (plist-get ex :choice)))
         (ex-boolean-pair (and ex (plist-get ex :boolean-pair)))
         (ex-complete (and ex (plist-get ex :complete)))
         (ex-default (and ex (plist-get ex :default)))
         (ex-width (and ex (plist-get ex :width)))
         (ex-decimals (and ex (plist-get ex :decimals)))
         (label (tabularium-wizard--read-column-label column-index ex-label))
         column)
    (unless (string-empty-p label)
      (let* ((suggested-id
              ;; The seed's id, unless the label was changed, so that
              ;; the answer just given is not ignored.
              (if (and ex (equal label ex-label))
                  (symbol-name (plist-get ex :name))
                (let ((s (tabularium--wizard-slugify label)))
                  (if (string-empty-p s) "column" s))))
             (id-slug (tabularium-wizard--read-column-name column-index label
                                                           suggested-id))
             (type-name (completing-read
                         (tabularium-wizard--breadcrumb
                          column-index (list label id-slug) 'type)
                         tabularium-wizard--column-types nil t nil nil
                         (if ex
                             (or (car (rassq ex-type
                                             tabularium-wizard--column-types))
                                 "text")
                           "text")))
             (type (alist-get type-name tabularium-wizard--column-types
                              nil nil #'equal))
             (segs (list label id-slug type))
             (bc (lambda (attr &optional hint)
                   (tabularium-wizard--breadcrumb column-index segs attr hint)))
             (ask (lambda (question)
                    (tabularium-wizard--breadcrumb-ask
                     column-index segs question)))
             (choices nil)
             (boolean-pair nil)
             (completion nil)
             (vocabulary-file nil)
             (related-column nil)
             (default nil)
             (width nil)
             (decimals ex-decimals)
             (long nil)
             (required nil)
             (indexed 'unasked)
             (computed-formula nil))
        (when (eq type 'choice)
          (setq choices (tabularium-wizard--read-choices
                         segs column-index (and ex ex-choices))))
        ;; Boolean: the pair is chosen now, so that the column is locked
        ;; to one style.
        (when (eq type 'boolean)
          (let* ((pair-labels (mapcar (lambda (p)
                                        (format "%s / %s" (car p) (cadr p)))
                                      tabularium--boolean-pairs))
                 (picked (completing-read
                          (funcall bc 'pair)
                          pair-labels nil t nil nil
                          (if (and ex ex-boolean-pair)
                              (format "%s / %s"
                                      (car ex-boolean-pair)
                                      (cadr ex-boolean-pair))
                            (car pair-labels)))))
            (setq boolean-pair
                  (nth (cl-position picked pair-labels :test #'equal)
                       tabularium--boolean-pairs))))
        (when (eq type 'text)
          (let* ((comp-default
                  (if ex
                      (cond
                       ((null ex-complete) "none")
                       ((symbolp ex-complete)
                        (or (car (rassq ex-complete
                                        tabularium-wizard--completion-types))
                            "none"))
                       ((consp ex-complete)
                        (or (car (rassq (plist-get ex-complete :type)
                                        tabularium-wizard--completion-types))
                            "none"))
                       (t "none"))
                    "none"))
                 (comp-name (completing-read
                             (funcall bc 'completion)
                             tabularium-wizard--completion-types nil t nil nil
                             comp-default))
                 (comp-sym (alist-get comp-name
                                      tabularium-wizard--completion-types
                                      nil nil #'equal)))
            (setq completion comp-sym)
            (pcase completion
              ('vocabulary
               (setq vocabulary-file
                     (read-file-name (funcall bc 'vocabulary-file) nil
                                     (and (consp ex-complete)
                                          (plist-get ex-complete :source)))))
              ('related
               (let ((sibling-names
                      (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                              existing-columns)))
                 (if sibling-names
                     (setq related-column
                           (intern
                            (let ((tabularium--candidate-columns existing-columns))
                              (tabularium--complete-column
                               (funcall bc 'related-column)
                               sibling-names nil t nil nil
                               (and (consp ex-complete)
                                    (symbolp (plist-get ex-complete :column))
                                    (symbol-name
                                     (plist-get ex-complete :column)))))))
                   (message
                    "No column is defined yet to relate to; completion is set to none")
                   (sit-for 1.5)
                   (setq completion nil)))))))
        (setq required
              (y-or-n-p (funcall ask "Required?")))
        ;; Behind a yes-or-no gate in both modes; editing, it asks whether
        ;; to change the default.
        (when (and ex ex-default)
          (setq default ex-default))
        (if (and ex ex-default)
            (when (y-or-n-p (funcall ask "Change the default value?"))
              (setq default (tabularium-wizard--read-column-edit-default
                             type choices boolean-pair ex-default bc ask)))
          (when (y-or-n-p (funcall ask "Default value?"))
            (setq default
                  (pcase type
                    ('date (if (y-or-n-p (funcall ask "Default to today?"))
                               'today
                             (tabularium--wizard-read-validated
                              (funcall bc 'date-format "YYYY-MM-DD")
                              'date)))
                    ('time (if (y-or-n-p (funcall ask "Default to now?"))
                               'now
                             (tabularium--wizard-read-validated
                              (funcall bc 'time-format "HH:MM[:SS]")
                              'time)))
                    ('datetime (if (y-or-n-p (funcall ask "Default to now?"))
                                   'now
                                 (tabularium--wizard-read-validated
                                  (funcall bc 'datetime-format
                                           "YYYY-MM-DD HH:MM[:SS]")
                                  'datetime)))
                    ('choice (completing-read (funcall bc 'default) choices nil t))
                    ('integer (string-to-number
                               (tabularium--wizard-read-validated
                                (funcall bc 'default) 'integer)))
                    ('number (string-to-number
                              (tabularium--wizard-read-validated
                               (funcall bc 'default) 'number)))
                    ('boolean (completing-read
                               (funcall bc 'default)
                               (or boolean-pair
                                   tabularium--boolean-pair-anchors)
                               nil t))
                    (_ (read-string (funcall bc 'default)))))))
        (when (and ex ex-width)
          (setq width ex-width))
        (if (and ex ex-width)
            (when (y-or-n-p (funcall ask "Change the width?"))
              (let ((w (tabularium--wizard-read-validated
                        (funcall bc 'width "empty for auto") 'integer
                        (number-to-string ex-width) t)))
                ;; Empty removes it; that is what the hint says.
                (setq width (and w (not (string-empty-p w))
                                 (string-to-number w)))))
          (when (y-or-n-p (funcall ask "Set width?"))
            (setq width (string-to-number
                         (tabularium--wizard-read-validated
                          (funcall bc 'width) 'integer)))))
        ;; Decimal places, for a number: display only, the value keeps
        ;; every digit it has.
        (when (eq type 'number)
          (when (y-or-n-p (funcall ask (if decimals "Change the decimal places?"
                                         "Set decimal places?")))
            (let ((d (tabularium--wizard-read-validated
                      (funcall bc 'decimals "empty to show as stored") 'integer
                      (and decimals (number-to-string decimals)) t)))
              (setq decimals (and d (not (string-empty-p d))
                                  (max 0 (string-to-number d)))))))
        ;; A computed column is defined here, since the formula is
        ;; what makes it computed; `tabularium-compute' is supplied
        ;; rather than typed.
        (when (y-or-n-p (funcall ask "Computed?"))
          (setq computed-formula
                (tabularium--wizard-read-formula
                 (funcall bc 'formula)
                 (and ex (tabularium--wizard-formula-of ex))
                 type)))
        (when (eq type 'text)
          (setq long
                (y-or-n-p (funcall ask "Long-form?"))))
        ;; Not asked of a computed column, which stores nothing, nor of a
        ;; key or a unique column, which SQLite indexes.
        (unless (or computed-formula
                    (and ex (or (plist-get ex :pk) (plist-get ex :unique))))
          (setq indexed (y-or-n-p (funcall ask "Indexed?"))))
        (setq column (list :name (intern id-slug)
                           :label label
                           :type type))
        (when choices
          (setq column (plist-put column :choice choices)))
        (when boolean-pair
          (setq column (plist-put column :boolean-pair boolean-pair)))
        (cond
         ((memq completion '(historical recent))
          (setq column (plist-put column :complete completion)))
         ((and (eq completion 'vocabulary) vocabulary-file)
          (setq column (plist-put column :complete
                                  (list :type 'vocabulary
                                        :source vocabulary-file))))
         ((and (eq completion 'related) related-column)
          (setq column (plist-put column :complete
                                  (list :type 'related
                                        :column related-column)))))
        (when required
          (setq column (plist-put column :required t)))
        (when default
          (setq column (plist-put column :default default)))
        (when width
          (setq column (plist-put column :width width)))
        (when (and decimals (eq type 'number))
          (setq column (plist-put column :decimals decimals)))
        (when long
          (setq column (plist-put column :long t)))
        ;; Editing, every property the wizard does not ask about is
        ;; kept as it was: a foreign key, a pattern, a unique
        ;; constraint.
        (when ex
          (let ((asked '(:name :label :type :choice :boolean-pair :complete
                         :required :default :width :decimals :long :computed
                         :index))
                (rest ex))
            (while rest
              (let ((key (pop rest)) (value (pop rest)))
                (unless (memq key asked)
                  (setq column (plist-put column key value)))))))
        ;; A foreign key is indexed unless it says otherwise; any other
        ;; column only when it says so.
        (cond
         ((eq indexed 'unasked)
          (when (and ex (plist-member ex :index) (not computed-formula))
            (setq column (plist-put column :index (plist-get ex :index)))))
         ((plist-get column :fk)
          (unless indexed
            (setq column (plist-put column :index nil))))
         (indexed
          (setq column (plist-put column :index t))))
        (when computed-formula
          (setq column (plist-put column :computed
                                  (list 'tabularium-compute computed-formula)))
          ;; A computed column has no stored value, so `:required' and
          ;; `:default', asked before "Computed?", are dropped here.
          (setq column (plist-put column :required nil))
          (setq column (plist-put column :default nil)))))
    column))

(defun tabularium-wizard--read-column-label (column-index &optional default)
  "Read the display label for the column at COLUMN-INDEX.
With no DEFAULT, empty input ends the column-definition loop.  When
DEFAULT is given (edit mode) it pre-fills the prompt and is returned on
empty input, so the loop is not ended.  Return the label string."
  (read-string (tabularium-wizard--breadcrumb
                column-index nil 'label
                (if default
                    (format "current \"%s\", empty to keep" default)
                  "empty to finish"))
               nil nil default))

(defun tabularium-wizard--read-column-name (column-index label suggested)
  "Read a column's ID (code identifier).
COLUMN-INDEX is the ordinal; LABEL is the already-entered display
label (shown in the breadcrumb); SUGGESTED is a sluggified
default offered in square brackets and used when the answer is empty.

Loops until the input is a valid Lisp symbol or the user accepts
the suggested slug.  Returns the chosen ID string."
  (let ((result nil))
    (while (null result)
      (let* ((raw (read-string
                   (tabularium-wizard--breadcrumb
                    column-index (list label) 'id suggested)
                   nil nil suggested))
             (trimmed (string-trim raw)))
        (cond
         ((string-empty-p trimmed)
          (setq result suggested))
         ((string-match-p "\\`[a-z][a-z0-9_]*\\'" trimmed)
          (setq result trimmed))
         (t
          (let ((slug (tabularium--wizard-slugify trimmed)))
            (cond
             ((string-empty-p slug)
              (message "`%s' has no characters an identifier can use; enter another" trimmed)
              (sit-for 1.5))
             ((y-or-n-p (tabularium--prompt "`%s' is not a valid identifier; use `%s'? "
                                            trimmed slug))
              (setq result slug))
             (t nil)))))))
    result))

(defun tabularium-wizard--read-choices (segments column-index &optional defaults)
  "Read a list of choices.
SEGMENTS is the breadcrumb segment list inherited from the parent
column prompt; COLUMN-INDEX is the same column's ordinal.  Each prompt is
rendered as e.g.,
  COLUMN #1 > \"color\" > \"Color\" > choice > CHOICE #1 [empty to finish]:
One choice per prompt; commas are kept verbatim.  An empty row ends
the list.  DEFAULTS, when given (edit mode), pre-fills successive
prompts with the current choices so they can be kept or changed."
  (let ((choices '())
        (choice nil)
        (n 1))
    (while (not (string-empty-p
                 (setq choice (string-trim
                               (read-string
                                (tabularium-wizard--breadcrumb
                                 column-index segments
                                 (format "choice #%d" n)
                                 "empty to finish")
                                nil nil (nth (1- n) defaults))))))
      (push choice choices)
      (setq n (1+ n)))
    (nreverse choices)))

(defvar tabularium-wizard--pending-rows nil
  "Rows the wizard read but could not yet insert, as (ROWS . COLUMNS).
The shape is taken before the table exists, so the data have to wait
for something to go into.  Consumed by whatever creates the table.")

(defun tabularium--wizard-insert-pending ()
  "Insert any rows the wizard read, into the table now in place.

The rows go in against the schema that was *built*, not the one the
file implied: the wizard seeds from the header row and the user then
decides the rest, so by now the two may differ in type, order, and
which columns exist at all."
  (when tabularium-wizard--pending-rows
    (let ((rows (car tabularium-wizard--pending-rows)))
      (setq tabularium-wizard--pending-rows nil)
      (let ((n (tabularium--import-insert-rows
                rows (tabularium--schema-columns))))
        (message "Imported %d row%s" n (if (= 1 n) "" "s"))
        n))))

(cl-defun tabularium--wizard-read-columns (&optional seeds)
  "Read column definitions, one at a time, starting from SEEDS if given.

Offers to take the column *names* from a data file first.  Each name
then goes through the same prompts a hand-written column does, with
its id and label already filled in---so the tedious part is read from
the file and the decisions are still asked.

Returns a list of column plists."
  (let ((columns '())
        (column nil)
        (has-primary nil)
        (idx 1))
    ;; No file question: an import passes its answer as SEEDS.
    (when (y-or-n-p "Add an auto-increment row-ID column first (recommended)? ")
      (push '(:name row_id :label "<id>" :type integer :pk t :auto-primary t
              :width 5)
            columns)
      (setq has-primary t)
      ;; A column the file already marked primary keeps its place and
      ;; its values; it just stops being the key.
      (setq seeds (mapcar (lambda (c)
                            (if (plist-get c :pk)
                                (plist-put (copy-sequence c) :pk nil)
                              c))
                          seeds)))
    (dolist (seed seeds)
      (let ((c (tabularium--wizard-read-column idx (reverse columns) seed)))
        (when c
          (when (and (plist-get c :pk) has-primary)
            (message "A primary key is already defined; ignoring :pk on this column")
            (setq c (plist-put c :pk nil)))
          (when (plist-get c :pk) (setq has-primary t))
          (push c columns)
          (setq idx (1+ idx)))))
    ;; Then any further columns, asked from scratch.  A file describes
    ;; what was collected; a schema may want more than that.
    (while (setq column (tabularium--wizard-read-column idx (reverse columns)))
      (when (and (plist-get column :pk) has-primary)
        (message "A primary key is already defined; ignoring :pk on this column")
        (setq column (plist-put column :pk nil)))
      (when (plist-get column :pk)
        (setq has-primary t))
      (push column columns)
      (setq idx (1+ idx)))
    (setq columns (nreverse columns))
    ;; A table needs a primary key, which identifies a row for undo,
    ;; marks, sorting, and every foreign key.
    (while (and columns
                (not (cl-find-if (lambda (f) (plist-get f :pk)) columns)))
      (if (y-or-n-p "No column is the primary key.  Add a row-ID column? ")
          (push '(:name row_id :label "<id>" :type integer :pk t :auto-primary t
                  :width 5)
                columns)
        (let* ((names (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                              columns))
               (pick (let ((tabularium--candidate-columns columns))
                       (tabularium--complete-column
                        "Which column is the primary key? " names nil t))))
          (setq columns
                (mapcar (lambda (c)
                          (if (equal (symbol-name (plist-get c :name)) pick)
                              (plist-put (copy-sequence c) :pk t)
                            c))
                        columns)))))
    columns))

;;; ** 1.3 Writing the Schema File

(defun tabularium--wizard-format-column (column)
  "Format a single COLUMN plist as a string suitable for the schema file.
A `:computed' column is written on its own line, since a formula is the
part of a definition most likely to be read and edited later and
should not be buried at the end of a long line."
  (let ((items '())
        (computed (plist-get column :computed)))
    (push (format ":name %s" (plist-get column :name)) items)
    ;; Only when there is one, or a column with no label gets the label
    ;; "nil".
    (when (plist-get column :label)
      (push (format ":label \"%s\"" (plist-get column :label)) items))
    (push (format ":type %s" (plist-get column :type)) items)
    (when (plist-get column :pk)
      (push ":pk t" items))
    (when (plist-get column :required)
      (push ":required t" items))
    (when (plist-get column :width)
      (push (format ":width %d" (plist-get column :width)) items))
    (when (plist-get column :long)
      (push ":long t" items))
    (when (plist-get column :complete)
      ;; `:complete' may be a bare symbol or a plist; either prints with
      ;; %S.
      (push (format ":complete %S" (plist-get column :complete)) items))
    (when (plist-get column :choice)
      (push (format ":choice %S" (plist-get column :choice)) items))
    (when (plist-get column :boolean-pair)
      (push (format ":boolean-pair %S" (plist-get column :boolean-pair)) items))
    (when (plist-get column :pattern)
      (push (format ":pattern %S" (plist-get column :pattern)) items))
    (when (plist-get column :pattern-help)
      (push (format ":pattern-help %S" (plist-get column :pattern-help)) items))
    (when (plist-get column :validate)
      (push (format ":validate %S" (plist-get column :validate)) items))
    (when (plist-get column :default)
      (let ((def (plist-get column :default)))
        (push (format ":default %s"
                      (if (or (symbolp def) (numberp def))
                          def
                        (format "\"%s\"" def)))
              items)))
    ;; Anything this function does not know about is carried through
    ;; verbatim, since it rewrites a schema after every edit.
    (let ((known '(:name :label :type :pk :required :width :long
                   :complete :choice :boolean-pair :pattern :pattern-help
                   :validate :default :computed))
          (rest column))
      (while rest
        (let ((k (pop rest)) (v (pop rest)))
          (unless (memq k known)
            (push (format "%s %S" k v) items)))))
    (if computed
        ;; The formula goes last and on its own line, since it is the
        ;; longest part and the most read.  `%S' round-trips through
        ;; `read'.
        (concat "(" (string-join (nreverse items) " ") "\n"
                (format "      :computed %S" computed) ")")
      (concat "(" (string-join (nreverse items) " ") ")"))))

(defun tabularium-wizard--format-schema-property (key value)
  "Format a single KEY/VALUE pair for inclusion in a schema definition.
Returns a string of the form `  :KEY VALUE\\n', pretty-printed
when VALUE is a list, with sensible indentation for readability.
Used by `tabularium--wizard-generate-schema-file' when carrying
schema-level properties forward from an existing schema.

Values that are not self-evaluating---non-nil lists and non-keyword
symbols such as `asc'---are quoted, so the emitted schema file
reads them as literal data rather than evaluating them (an
unquoted `asc' would signal a void-variable error on load)."
  (let* ((needs-quote (or (and (consp value))
                          (and (symbolp value)
                               value
                               (not (eq value t))
                               (not (keywordp value)))))
         (printed (if (and (listp value) value)
                      (let ((pp-escape-newlines nil))
                        (string-trim (pp-to-string value)))
                    (prin1-to-string value)))
         (value-str (if needs-quote (concat "'" printed) printed)))
    (format "  %s %s\n" key value-str)))

(defun tabularium--wizard-generate-schema-file (name db-file columns
                                                     &optional feature-name
                                                     extra-properties)
  "Generate contents for a schema file.
NAME is the internal name of the table, DB-FILE is the database path,
COLUMNS is the list of column definitions, FEATURE-NAME is the
feature to provide (defaults to NAME-slug-schema), and
EXTRA-PROPERTIES is an optional plist of additional schema-level
properties to include (e.g., `:default-sort', `:views',
`:highlight', `:quick-entry-columns', `:backend',
`:connection').  EXTRA-PROPERTIES are emitted after `:columns' in
the order they appear in the plist."
  (let* ((slug (let ((s (tabularium--wizard-filename-slug name)))
                 (if (string-empty-p s) "database" s)))
         (feature (or feature-name (intern (concat slug "-schema")))))
    (with-temp-buffer
      (insert (format ";;; %s.el --- Schema for %s  -*- lexical-binding: t; -*-\n\n"
                      feature name))
      (insert ";;; Commentary:\n\n")
      (insert (format ";; Schema definition for the %s database.\n" name))
      (insert (format ";; Database file: %s\n" (abbreviate-file-name db-file)))
      (insert ";;\n")
      (insert ";; This file is automatically loaded when the database is opened.\n")
      (insert ";; Add custom functions below the schema definition.\n\n")
      (insert ";;; Code:\n\n")
      (insert "(require 'tabularium)\n\n")
      (insert ";;; Schema Definition\n\n")
      (insert (format "(tabularium-define-schema \"%s\"\n" name))
      (insert (format "  :file \"%s\"\n" (abbreviate-file-name db-file)))
      (insert "  :columns\n")
      (insert "  '(")
      (let ((first t))
        (dolist (column columns)
          (if first
              (setq first nil)
            (insert "\n    "))
          (insert (tabularium--wizard-format-column column))))
      (insert ")")
      (when extra-properties
        (let ((tail extra-properties))
          (while tail
            (let ((key (car tail))
                  (value (cadr tail)))
              (insert "\n")
              (insert (tabularium-wizard--format-schema-property key value)))
            (setq tail (cddr tail)))))
      (insert ")\n\n")
      (insert ";;; Custom Functions\n\n")
      (insert ";; Add database-specific functions here.\n")
      (insert ";; Examples:\n")
      (insert ";;\n")
      (insert (format ";;   (defun %s-count-by-column (column value)\n" slug))
      (insert ";;     \"Count rows where COLUMN equals VALUE.\"\n")
      (insert ";;     (interactive ...)\n")
      (insert ";;     ...)\n")
      (insert ";;\n")
      (insert (format ";;   (defhydra %s-hydra (:color blue :hint nil)\n" slug))
      (insert ";;     \"Custom hydra for this database.\"\n")
      (insert ";;     ...)\n\n")
      (insert (format "(provide '%s)\n\n" feature))
      (insert (format ";;; %s.el ends here\n" feature))
      (buffer-string))))

;;; ** 1.4 Creating the Database

(defun tabularium--default-database-label ()
  "Return an unused generic label for a new database.
\"New Database\", numbered as a label is where a registered database
already shows it."
  (tabularium--unique-database-label "New Database"))

(defun tabularium-wizard--read-database-label (&optional prompt)
  "Read a label for a new database, falling back to a generic one.
PROMPT defaults to a standard one naming the fallback, so the user can
see what an empty answer will give them."
  (let* ((fallback (tabularium--default-database-label))
         (answer (read-string
                  (or prompt
                      (format "Database label [%s]: " fallback)))))
    (if (string-empty-p (string-trim answer)) fallback (string-trim answer))))

(defun tabularium-wizard--table-name (label)
  "Return the internal name of the first table of a database labeled LABEL.
LABEL itself when it is an identifier, and otherwise an identifier
made from it, free among the tables known."
  (if (string-match-p "\\`[A-Za-z0-9_-]+\\'" label)
      label
    (tabularium--next-free-name
     (let ((slug (tabularium--wizard-slugify label)))
       (if (string-empty-p slug) "database" slug))
     (lambda (c)
       (or (assoc c tabularium-schemata)
           (cl-some (lambda (r) (equal (plist-get r :name) c))
                    tabularium--registry-list))))))

(defun tabularium-wizard--finalize (label db-file columns &optional extra-properties writer key)
  "Write schema, register, and open a wizard-built database.
LABEL, DB-FILE, and COLUMNS come from any of the wizard entry points
\(regular, shorthand, header-row, from-schema-file).  Writes the
schema file, loads it, adds the registered database, opens the
database (which creates the .db file via the table-create path),
and offers to open the schema file for further editing.
EXTRA-PROPERTIES is an optional plist of schema-level properties
to carry over (used by `tabularium-database-create-from-schema-file'
to preserve views, highlight rules, etc. from the source
schema).  WRITER, when given, is called with the schema file's path
to write it, in place of the one schema COLUMNS would make: a copy of
a database of several tables writes them all.  KEY, when given, is the
internal name of the first table, in place of one made from LABEL.
Common tail for all of the `tabularium-create-database-*' commands."
  (when (null columns)
    (user-error "Cannot create a database with no columns"))
  ;; LABEL is what the database is called; its first table is keyed by
  ;; an identifier made from it, free among the tables known.
  (let* ((name (or key (tabularium-wizard--table-name label)))
         (db-file (expand-file-name db-file))
         (schema-file (tabularium--registry-schema-file-for-db db-file))
         (dir (file-name-directory db-file)))
    (when (file-exists-p db-file)
      (unless (yes-or-no-p (format "Database %s exists.  Overwrite? " db-file))
        (user-error "Canceled")))
    (when (file-exists-p schema-file)
      (unless (yes-or-no-p (format "Schema %s exists.  Overwrite? " schema-file))
        (user-error "Canceled")))
    (unless (file-exists-p dir)
      (make-directory dir t))
    (if writer
        (funcall writer schema-file)
      (let ((schema-content (tabularium--wizard-generate-schema-file
                             name db-file columns nil extra-properties)))
        (with-temp-file schema-file
          (insert schema-content))))
    (message "Created schema file: %s" schema-file)
    ;; Loaded now, so that a file that does not parse signals early.
    (unless (tabularium--registry-load-schema-file schema-file)
      (user-error
       "Failed to load generated schema %s.  Edit the file to fix it"
       schema-file))
    (tabularium--registry-add
     (list :name name
           :file db-file
           :schema-file schema-file
           :last-used (float-time)))
    (unless (equal label name)
      (tabularium--record-database-label db-file label))
    ;; The database file does not exist yet, since this call creates it.
    (let ((tabularium--creating-database t))
      (tabularium-database-open name))
    (tabularium--registry-refresh-if-visible)
    (when (y-or-n-p "Open schema file for editing? ")
      (find-file schema-file))))

;;;###autoload (autoload 'tabularium-database-create "tabularium" nil t)
(defun tabularium-database-create (label db-file)
  "Create a new database labeled LABEL at DB-FILE using an interactive wizard.
Walks through column definition, creates the schema and database files,
registers the database, and opens it.

LABEL is shown in the registry and form title bars; it may contain
spaces and punctuation.  The database filename and the internal name
of its first table are derived from a sluggified version of LABEL to
keep them filesystem- and symbol-safe."
  (interactive
   (let* ((label (tabularium-wizard--read-database-label))
          (default-dir (expand-file-name "~/"))
          (slug (tabularium--wizard-filename-slug label))
          (default-base (concat (if (string-empty-p slug) "database" slug) ".db"))
          (db-file (read-file-name "Database file: " default-dir default-base
                                   nil default-base)))
     (list label db-file)))
  (let ((columns (let ((tabularium--wizard-table-label label))
                   (tabularium--read-columns-by-method))))
    (if (eq columns 'manual)
        ;; By hand: the key alone to start from, and the schema file
        ;; opened to write the rest in.
        (progn
          (tabularium-wizard--finalize
           label db-file
           (list (list :name 'row_id :label "<id>" :type 'integer :pk t
                       :auto-primary t :width 5)))
          (find-file (tabularium--registry-schema-file-for-db db-file)))
      (tabularium-wizard--finalize label db-file columns))))

;;; ** 1.5 Shorthand Spec Parser

(defun tabularium-wizard--parse-shorthand-flag (flag)
  "Classify a single FLAG token from the shorthand syntax.

Recognized flags:

  pk              the column is the primary key
  req             the column must be filled
  long            the column opens in a side window for editing
  hist            complete from what the column already holds
  lab=Family_Name the column's label; underscores stand for spaces
  w=14            the column's width
  dec=2           the decimal places a number column is shown with
  d=Major         the column's default value
  c=SOURCE        a named completion source
  Open|Closed     a choice list

Named for the schema properties they set: `pk' is what the property
is called everywhere else, and a shorthand with its own word for the
same thing is a second vocabulary to learn.  Underscores stand for
spaces because tokens are split on whitespace, and a label is the one
property that usually has some.

Returns one of:

  \(:plist KEY VALUE\) for a boolean flag.
  \(:choice (\"a\" \"b\" \"c\")\) for a pipe-separated list.
  \(:unknown FLAG\) otherwise; the caller collects these and refuses
  the spec, so a mistyped flag cannot reach the schema unnoticed."
  (cond
   ((or (string= flag "req") (string= flag "required"))
    (list :plist :required t))
   ;; `pk', as the schema property is spelled everywhere else.
   ((string= flag "pk")
    (list :plist :pk t))
   ((string= flag "long")
    (list :plist :long t))
   ((string= flag "hist")
    (list :plist :complete 'historical))
   ;; Underscores stand for spaces, since tokens are split on whitespace.
   ((string-match "\\`\\(lab\\|w\\|dec\\|d\\|c\\)=\\(.*\\)\\'" flag)
    (let ((key (match-string 1 flag))
          (val (replace-regexp-in-string "_" " " (match-string 2 flag))))
      (cond
       ((string= key "lab") (list :plist :label val))
       ((string= key "w")
        (if (string-match-p "\\`[0-9]+\\'" val)
            (list :plist :width (string-to-number val))
          (list :unknown flag)))
       ((string= key "dec")
        (if (string-match-p "\\`[0-9]+\\'" val)
            (list :plist :decimals (string-to-number val))
          (list :unknown flag)))
       ((string= key "d") (list :plist :default val))
       ((string= key "c") (list :plist :complete (intern val))))))
   ((string-match-p "|" flag)
    (list :choice (split-string flag "|" t "[ \t]+")))
   (t (list :unknown flag))))

(defun tabularium-wizard--column-to-shorthand (column)
  "Render COLUMN as one shorthand token."
  (let* ((id (symbol-name (plist-get column :name)))
         (type (or (plist-get column :type) 'text))
         (parts (list (format "%s:%s" id type))))
    (when (plist-get column :pk) (push "pk" parts))
    (when (plist-get column :required) (push "req" parts))
    (when (plist-get column :long) (push "long" parts))
    (let ((label (plist-get column :label)))
      ;; Only when it says something the id does not: a label that is
      ;; just the id title-cased is noise in a line meant to be read.
      (when (and label
                 (not (equal (downcase label) (downcase id)))
                 (not (equal (tabularium--wizard-slugify label) id)))
        (push (format "lab=%s" (replace-regexp-in-string " " "_" label))
              parts)))
    (when (plist-get column :width)
      (push (format "w=%d" (plist-get column :width)) parts))
    (when (stringp (plist-get column :default))
      (push (format "d=%s"
                    (replace-regexp-in-string " " "_" (plist-get column :default)))
            parts))
    (let ((c (plist-get column :complete)))
      (cond ((eq c 'historical) (push "hist" parts))
            ((symbolp c) (when c (push (format "c=%s" c) parts)))))
    (let ((choices (plist-get column :choice)))
      (when choices (push (string-join choices "|") parts)))
    (string-join (nreverse parts) ":")))

(defun tabularium--columns-to-shorthand (columns)
  "Render COLUMNS as a shorthand line.
Computed columns are left out: a formula is Lisp, and cramming one
into a colon-separated token would be a worse notation than the one it
already has.  `Manual' is where those are written."
  (string-join
   (mapcar #'tabularium-wizard--column-to-shorthand
           (cl-remove-if #'tabularium--computed-column-p columns))
   " "))

(defun tabularium--parse-shorthand (spec)
  "Parse SPEC, a shorthand wizard spec string, into a columns list.
Each column in SPEC is `NAME:TYPE[:FLAG[:FLAG...]]'.  Columns are
separated by commas or semicolons, with spaces about them as wanted,
or by whitespace alone where SPEC holds neither; a pipe separates the
choices of a `choice' column, not columns.  Types are any of `text', `integer',
`number', `date', `time', `datetime', `choice', `boolean'.  Flags may be any
of: `pk', `req', `long', `hist', `lab=', `w=', `dec=', `d=', `c=', or a
pipe-separated list of choices for `choice' columns (e.g.,
`Open|Closed|Pending').  An unrecognized flag is an error rather
than a silent omission, since it would otherwise leave the schema
quietly different from what was asked for.

If no column declares `:pk' the standard
`row_id:integer:pk' column is automatically prepended.
Multiple `:pk' declarations are reduced to the first, with a
warning."
  (let* ((tokens (if (string-match-p "[,;]" spec)
                     (seq-remove #'string-empty-p
                                 (mapcar #'string-trim (split-string spec "[,;]")))
                   (split-string spec nil t)))
         (valid-types (mapcar #'cdr tabularium-wizard--column-types))
         (columns '())
         (unknown-flags '())
         (has-primary nil))
    (dolist (tok tokens)
      (let* ((parts (mapcar #'string-trim (split-string tok ":")))
             (id-str (car parts))
             (type-str (cadr parts))
             (flag-strs (cddr parts)))
        (when (string-empty-p id-str)
          (user-error "Shorthand: empty column name in token `%s'" tok))
        (unless type-str
          (user-error "Shorthand: missing type for column `%s'" id-str))
        (let* ((id-slug (tabularium--wizard-slugify id-str))
               (id (intern (if (string-empty-p id-slug) id-str id-slug)))
               (type (intern type-str))
               (label (tabularium--wizard-titlecase id-slug))
               (plist (list :name id :label label :type type)))
          (unless (memq type valid-types)
            (user-error "Shorthand: unknown type `%s' for column `%s'"
                        type-str id-str))
          (dolist (flag flag-strs)
            (pcase (tabularium-wizard--parse-shorthand-flag flag)
              (`(:plist ,key ,val)
               (when (and (eq key :pk) has-primary)
                 (message
                  "Shorthand: ignoring extra :pk on `%s' (already set)"
                  id)
                 (setq val nil))
               (when val
                 (setq plist (plist-put plist key val))
                 (when (eq key :pk) (setq has-primary t))))
              (`(:choice ,choices)
               (setq plist (plist-put plist :choice choices)))
              (`(:unknown ,f)
               ;; Collected rather than reported here, where the message
               ;; that follows would hide it.
               (push (cons f id) unknown-flags))))
          (when (eq type 'boolean)
            (setq plist (plist-put plist :boolean-pair
                                   (car tabularium--boolean-pairs))))
          (push plist columns))))
    (when unknown-flags
      (user-error
       "Shorthand: unknown flag%s %s.  \
Flags are: pk, req, long, hist, lab=TEXT, w=N, dec=N, d=VALUE, c=SOURCE, \
or a pipe-separated choice list"
       (if (= 1 (length unknown-flags)) "" "s")
       (mapconcat (lambda (u) (format-message "`%s' on `%s'" (car u) (cdr u)))
                  (nreverse unknown-flags) ", ")))
    (setq columns (nreverse columns))
    (unless has-primary
      (push '(:name row_id :label "<id>" :type integer :pk t :auto-primary t :width 5) columns))
    columns))

;;;###autoload (autoload 'tabularium-database-create-shorthand "tabularium" nil t)
(defun tabularium-database-create-shorthand (label db-file spec)
  "Create a new database labeled LABEL at DB-FILE from a one-line SPEC string.
SPEC is a compact column specification of the form
`NAME:TYPE[:FLAG[:FLAG...]] NAME:TYPE...'.

Example:
  row_id:integer:pk date:date status:choice:Open|Closed amount:number

Flags are those `tabularium--parse-shorthand' accepts: `pk', `req'
or `required', `long', `hist', `lab=', `w=', `dec=', `d=', `c=', or a
pipe-separated list of choices for a `choice' column.  Types: text,
integer, number, date, time, datetime, choice, boolean.  Labels
default to the title-cased ID;
if no `:pk' is declared, the standard `row_id' integer primary
key is prepended automatically.

For an interactive walkthrough of every column property, use
`tabularium-database-create' instead."
  (interactive
   (let* ((label (tabularium-wizard--read-database-label))
          (default-dir (expand-file-name "~/"))
          (slug (tabularium--wizard-filename-slug label))
          (default-base (concat (if (string-empty-p slug) "database" slug)
                                ".db"))
          (db-file (read-file-name "Database file: " default-dir default-base
                                   nil default-base))
          (spec (read-string (tabularium--prompt "Spec [e.g., date:date amount:number notes:text:long]: "))))
     (list label db-file spec)))
  (tabularium-wizard--finalize label db-file
                               (tabularium--parse-shorthand spec)))

;;; ** 1.6 Header-Row Parser

(defun tabularium-wizard--parse-header-row (line)
  "Parse a single header LINE into a list of text columns.
Auto-detects the separator: tab > pipe > comma.  Each column name
is preserved verbatim as the label and sluggified into the column
id; the standard `row_id:integer:pk' column is prepended."
  (let* ((trimmed (string-trim line))
         (sep (cond ((string-match-p "\t" trimmed) "\t")
                    ((string-match-p "|" trimmed) "|")
                    ((string-match-p "," trimmed) ",")
                    (t nil)))
         (cols (if sep
                   (mapcar #'string-trim (split-string trimmed sep))
                 (list trimmed))))
    (when (or (null cols) (and (= (length cols) 1)
                               (string-empty-p (car cols))))
      (user-error "Header parser: no columns found in `%s'" line))
    (let ((columns '())
          (seen-ids (make-hash-table :test 'equal))
          (idx 1))
      (dolist (col cols)
        (let* ((slug (tabularium--wizard-slugify col))
               (base (if (string-empty-p slug) (format "column%d" idx) slug))
               (id-str (if (gethash base seen-ids)
                           (let ((n 2))
                             (while (gethash (format "%s_%d" base n) seen-ids)
                               (cl-incf n))
                             (format "%s_%d" base n))
                         base)))
          (puthash id-str t seen-ids)
          (push (list :name (intern id-str)
                      :label (if (string-empty-p col) (format "Column %d" idx) col)
                      :type 'text)
                columns))
        (cl-incf idx))
      (cons '(:name row_id :label "<id>" :type integer :pk t :auto-primary t :width 5)
            (nreverse columns)))))

;;;###autoload (autoload 'tabularium-database-create-from-header "tabularium" nil t)
(defun tabularium-database-create-from-header (label db-file header)
  "Create a new database labeled LABEL at DB-FILE from a pasted HEADER row.
HEADER is a single line of column names separated by tabs, pipes,
or commas (auto-detected, in that priority order).  Every column
becomes a `:type text' column; the standard `row_id' integer
primary key is prepended automatically.  Refine column types
afterward either by editing the schema file or by accepting the
prompt that appears on success.

This command is the fastest way to bootstrap a database from a
copied spreadsheet header; use `tabularium-import' to
import the data rows along with the header."
  (interactive
   (let* ((label (tabularium-wizard--read-database-label))
          (default-dir (expand-file-name "~/"))
          (slug (tabularium--wizard-filename-slug label))
          (default-base (concat (if (string-empty-p slug) "database" slug)
                                ".db"))
          (db-file (read-file-name "Database file: " default-dir default-base
                                   nil default-base))
          (header (read-string "Header row [tab-, pipe-, or comma-separated]: ")))
     (list label db-file header)))
  (tabularium-wizard--finalize label db-file
                               (tabularium-wizard--parse-header-row header)))

;;; * 2 Copying a Database

(defun tabularium--same-file-p (a b)
  "Return non-nil when paths A and B name the same file."
  (and a b (equal (file-truename (expand-file-name a))
                  (file-truename (expand-file-name b)))))

(defun tabularium--declared-table-order (file)
  "Return the table order of FILE, keeping the schemata still declared.
What a schema file can write back: `tabularium-define-table-order'
refuses a name it does not know, and a file that did not load would
lose every table it declares."
  (seq-filter #'tabularium--get-schema (tabularium--table-order-for file)))

(defun tabularium--save-as-rename (name map)
  "Return what NAME is called in the copy MAP describes."
  (or (cdr (assoc name map)) name))

(defun tabularium-wizard--save-as-name (name map)
  "Return NAME, a column a join names TABLE_COLUMN, with TABLE renamed by MAP."
  (let ((s (symbol-name name))
        (best nil))
    (dolist (pair map)
      (let ((prefix (concat (car pair) "_")))
        (when (and (string-prefix-p prefix s)
                   (> (length prefix) (length (car best))))
          (setq best (cons prefix (concat (cdr pair) "_"))))))
    (if best
        (intern (concat (cdr best) (substring s (length (car best)))))
      name)))

(defun tabularium-wizard--save-as-formula (form map)
  "Return FORM with the schema each `children' names renamed by MAP.
The one place a formula names a schema rather than a column: a
`parent' is found through its foreign key, which is renamed with the column."
  (cond ((not (consp form)) form)
        ((and (eq (car form) 'children) (stringp (cadr form)))
         (cl-list* 'children (tabularium--save-as-rename (cadr form) map)
                   (cddr form)))
        ((proper-list-p form)
         (mapcar (lambda (f) (tabularium-wizard--save-as-formula f map)) form))
        (t form)))

(defun tabularium--save-as-columns (columns map &optional names)
  "Return COLUMNS with their foreign keys and formulae renamed by MAP.
With NAMES, the column names are renamed too, as those of a join are."
  (mapcar
   (lambda (column)
     (let ((copy (copy-sequence column))
           (fk (plist-get column :fk)))
       (cond ((stringp fk)
              (setq copy (plist-put copy :fk (tabularium--save-as-rename fk map))))
             ((and (consp fk) (plist-get fk :schema))
              (setq copy (plist-put copy :fk
                                    (plist-put (copy-sequence fk) :schema
                                               (tabularium--save-as-rename
                                                (plist-get fk :schema) map))))))
       (when (plist-get copy :computed)
         (setq copy (plist-put copy :computed
                               (tabularium-wizard--save-as-formula
                                (plist-get copy :computed) map))))
       (when names
         (setq copy (plist-put copy :name (tabularium-wizard--save-as-name
                                           (plist-get copy :name) map))))
       copy))
   columns))

(defun tabularium--save-as-pivot (spec map)
  "Return pivot SPEC with its source renamed by MAP.
A pivot over a join reads the columns of the join, whose names carry
the names of the tables joined, so those are renamed along with them."
  (let* ((spec (copy-sequence spec))
         (over-join (tabularium-join-p (plist-get spec :source)))
         (rename (lambda (f)
                   (cond ((not over-join) f)
                         ((consp f) (cons (tabularium-wizard--save-as-name (car f) map) (cdr f)))
                         ((and f (symbolp f)) (tabularium-wizard--save-as-name f map))
                         (t f)))))
    (setq spec (plist-put spec :source (tabularium--save-as-rename
                                        (plist-get spec :source) map)))
    (when over-join
      (setq spec (plist-put spec :rows (mapcar rename (plist-get spec :rows))))
      (when (plist-get spec :across)
        (setq spec (plist-put spec :across (funcall rename (plist-get spec :across)))))
      (when (plist-get spec :measures)
        (setq spec (plist-put spec :measures
                              (mapcar (lambda (m)
                                        (if (and (consp m) (cadr m))
                                            (list (car m) (funcall rename (cadr m)))
                                          m))
                                      (plist-get spec :measures))))))
    spec))

(defun tabularium--save-as-schemata (primary new-name db-file)
  "Return the schemata of a copy of the database of PRIMARY at DB-FILE.

Every schema on the file of PRIMARY is carried, since a join or pivot
is nothing without the tables it reads.  PRIMARY becomes NEW-NAME, and
each other schema keeps its name where that is free and takes the next
free suffix where it is not: a schema name is global, and the
source's own are still loaded.  Names already on DB-FILE count as
free, since the copy replaces them.  Foreign keys, formulae that name a
schema, joins, pivots, and the table order are renamed to match.
Tables keep their SQL names, which belong to the new file alone.

Returns (DEFINITIONS . ORDER): DEFINITIONS as (NAME . PLIST) in the
order the source declares them, ORDER the table order, renamed."
  (let* ((file (plist-get (tabularium--get-schema primary) :file))
         (names (tabularium--registry-schemata-for-file file))
         (taken (list new-name))
         (map '()))
    (dolist (n names)
      (let ((new (if (equal n primary)
                     new-name
                   (tabularium--next-free-name
                    n (lambda (c)
                        (or (member c taken)
                            (let ((held (assoc c tabularium-schemata)))
                              (and held
                                   (not (tabularium--same-file-p
                                         (plist-get (cdr held) :file) db-file))))))))))
        (push new taken)
        (push (cons n new) map)))
    (setq map (nreverse map))
    (cons
     (mapcar
      (lambda (n)
        (let* ((plist (tabularium--get-schema n))
               (new (tabularium--save-as-rename n map))
               (join (plist-get plist :join))
               (pivot (plist-get plist :pivot)))
          (cons new
                (append
                 (list :file db-file
                       :table (cond (join (tabularium--join-view-name new))
                                    (pivot (tabularium--pivot-view-name new))
                                    (t (tabularium-schema-table plist))))
                 (and (plist-get plist :label) (list :label (plist-get plist :label)))
                 (and (plist-get plist :read-only) (list :read-only t))
                 (list :columns (tabularium--save-as-columns
                                 (plist-get plist :columns) map
                                 (or join (and pivot (tabularium-join-p
                                                      (plist-get pivot :source))))))
                 (and join
                      (list :join
                            (mapcar (lambda (e)
                                      (plist-put (copy-sequence e) :table
                                                 (tabularium--save-as-rename
                                                  (plist-get e :table) map)))
                                    join)))
                 (and pivot (list :pivot (tabularium--save-as-pivot pivot map)))
                 (tabularium-wizard--schema-carry-over-properties plist)))))
      names)
     (mapcar (lambda (n) (tabularium--save-as-rename n map))
             (tabularium--declared-table-order file)))))

;;;###autoload (autoload 'tabularium-database-create-from-schema-file "tabularium" nil t)
(defun tabularium-database-create-from-schema-file (source-schema-file label db-file)
  "Create a database labeled LABEL at DB-FILE from SOURCE-SCHEMA-FILE.
Reads the database SOURCE-SCHEMA-FILE declares and writes a new schema
file that mirrors every table, join, and pivot of it, with the same
columns, foreign keys, saved views, highlight rules, default sort, backend
choice, and table order, but with `:file' pointing at DB-FILE.  The
new database itself is empty; only the schema is carried over.

The table the source opens on takes an internal name made from LABEL,
as the first table of a database made by `tabularium-database-create'
does.  Every other schema keeps its name, or takes a suffix where the
source still holds it, and each foreign key, join, pivot, and `children'
formula is renamed to match.

Use this as a \"save as\" for schemata: keep the structure of an
existing database while starting fresh with no rows.  Not carried
over: `:file' (replaced) and `:export-file' (would clash with the
source's exports)."
  (interactive
   (let* ((source (read-file-name
                   "Source schema file: "
                   (expand-file-name "~/") nil t nil
                   (lambda (f)
                     (or (file-directory-p f)
                         (string-suffix-p tabularium-schema-file-suffix f)))))
          (label (tabularium-wizard--read-database-label))
          (default-dir (expand-file-name "~/"))
          (slug (tabularium--wizard-filename-slug label))
          (default-base (concat (if (string-empty-p slug) "database" slug)
                                ".db"))
          (db-file (read-file-name "New database file: "
                                   default-dir default-base
                                   nil default-base)))
     (list source label db-file)))
  (let ((source-schema-file (expand-file-name source-schema-file))
        ;; An internal name, never the label, which may hold spaces.
        (name (tabularium-wizard--table-name label)))
    (unless (file-exists-p source-schema-file)
      (user-error "Source schema file not found: %s" source-schema-file))
    ;; Load the source schema so that its properties can be read.  It
    ;; stays loaded, harmlessly, since its :file is unchanged.
    (let ((source-name (tabularium--registry-load-schema-file
                        source-schema-file)))
      (unless source-name
        (user-error "Failed to load source schema file %s" source-schema-file))
      (when (equal source-name name)
        (user-error
         "New name must differ from the source schema's name (%s)"
         source-name))
      (let* ((file (plist-get (tabularium--get-schema source-name) :file))
             (siblings (tabularium--registry-schemata-for-file file))
             (held (plist-get (tabularium--get-schema name) :file))
             ;; The copy is named for the table the source opens on, and
             ;; never for a join or pivot over one.
             (primary (or (car (tabularium--declared-table-order file))
                          (if (tabularium-derived-p source-name)
                              (or (cl-find-if-not #'tabularium-derived-p siblings)
                                  source-name)
                            source-name))))
        (when (and held (not (tabularium--same-file-p held db-file)))
          (user-error "`%s' already names a table of another database; the copy needs another label"
                      name))
        ;; A join names its columns after the tables it joins, and the
        ;; first table of the copy takes NAME, made from LABEL.
        (when (and (cl-some #'tabularium-join-p siblings)
                   (not (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" name)))
          (user-error "`%s' holds a join, whose columns are named after its tables; the copy's label must begin with a letter and hold no hyphen"
                      (file-name-nondirectory source-schema-file)))
        (let* ((built (tabularium--save-as-schemata
                       primary name (expand-file-name db-file)))
               (defs (car built))
               (order (cdr built))
               (columns (plist-get (cdr (assoc name defs)) :columns)))
          (unless columns
            (user-error "Source schema %s has no :columns" primary))
          (tabularium-wizard--finalize
           label db-file columns nil
           (lambda (_schema-file)
             ;; What an earlier copy left on the same file goes first;
             ;; the overwrite was confirmed before this runs.
             (setq tabularium-schemata
                   (cl-remove-if (lambda (e)
                                   (and (tabularium--same-file-p
                                         (plist-get (cdr e) :file) db-file)
                                        (not (assoc (car e) defs))))
                                 tabularium-schemata))
             (dolist (d defs)
               (apply #'tabularium-define-schema (car d) (cdr d)))
             (when order
               (apply #'tabularium-define-table-order order))
             (tabularium--save-schema-to-file name))
           name)
          (message "Created %s from %s (%d table%s, with views and formatting)"
                   label (file-name-nondirectory source-schema-file)
                   (length defs) (if (cdr defs) "s" "")))))))

(defun tabularium-wizard--highlight-rule-round-trippable-p (rule)
  "Return non-nil if RULE can be safely written to a schema file and re-read.
A rule is round-trippable when its `:test', if present, is either
absent or a literal lambda list (a cons whose car is the symbol
`lambda').  Closures and byte-compiled function objects cannot be
emitted to a `.el' file without breaking the reader, so rules
containing them are filtered out and the user is notified."
  (let ((test (plist-get rule :test)))
    (or (null test)
        (and (consp test) (eq (car test) 'lambda)))))

(defun tabularium-wizard--schema-carry-over-properties (source)
  "Return the schema-level properties of SOURCE a copy should carry.
Returns a plist suitable for the EXTRA-PROPERTIES argument of
`tabularium-wizard--finalize'.  `:file' and `:columns' are emitted
by the generator itself and excluded here.  `:export-file' is
excluded because the new database should not write into the
source database's export path.  `:highlight' rules whose `:test'
is a compiled closure (rather than a literal lambda list) cannot
round-trip through the generated schema file and are filtered out
with a message."
  (let ((carry-keys '(:default-sort :ordinal :order-column :order-within :display-column :views :highlight
                      :quick-entry-columns :backend :connection))
        (result '()))
    (dolist (key (reverse carry-keys))
      (let ((value (plist-get source key)))
        (when (eq key :highlight)
          (let* ((safe (cl-remove-if-not
                        #'tabularium-wizard--highlight-rule-round-trippable-p value))
                 (dropped (- (length value) (length safe))))
            (when (> dropped 0)
              (message
               "Deleted %d highlight rule%s with a non-literal :test, which a schema file cannot hold"
               dropped (if (= 1 dropped) "" "s")))
            (setq value (and safe safe))))
        (when (or value (and (eq key :ordinal) (plist-member source :ordinal)))
          (setq result (cons key (cons value result))))))
    result))

;;; * 3 Provide

(provide 'tabularium-wizard)

;;; tabularium-wizard.el ends here
