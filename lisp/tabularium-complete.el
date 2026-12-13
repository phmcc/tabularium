;;; tabularium-complete.el --- Completion and autofill for Tabularium  -*- lexical-binding: t; -*-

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

;; Completion of a column's values while they are entered, and the
;; autofill of columns related to one just filled.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-schema)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium--get-row-by-id "tabularium-entry")
(defvar tabularium-form-editing-id)
(defvar tabularium--form-values)

;;; * 1 Completion

;; Completion types: historical, recent, fixed, vocabulary, related,
;; filtered, function, union, each described in Info node
;; `(tabularium) Completion Sources'.

;;; ** 1.1 Column-Value Validation

;;; *** 1.1.1 Dates and Times

(defun tabularium-complete--leap-year-p (year)
  "Return non-nil when YEAR is a leap year.
Judged by the proleptic Gregorian calendar."
  (and (zerop (% year 4))
       (or (not (zerop (% year 100)))
           (zerop (% year 400)))))

(defun tabularium-complete--days-in-month (month year)
  "Return the days in MONTH of YEAR, or nil if MONTH is invalid."
  (when (and (>= month 1) (<= month 12))
    (if (= month 2)
        (if (tabularium-complete--leap-year-p year) 29 28)
      (nth (1- month) '(31 nil 31 30 31 30 31 31 30 31 30 31)))))

(defun tabularium-complete--calendar-date-valid-p (year month day)
  "Return non-nil when YEAR, MONTH, and DAY name a real calendar date."
  (let ((last (tabularium-complete--days-in-month month year)))
    (and last (>= day 1) (<= day last))))

(defun tabularium-complete--clock-time-valid-p (hour minute second)
  "Return non-nil when HOUR:MINUTE:SECOND is a real time of day.
SECOND may be nil when the value carries no seconds column."
  (and (<= 0 hour 23)
       (<= 0 minute 59)
       (or (null second) (<= 0 second 59))))

(defun tabularium-complete--date-parts-valid-p (value)
  "Return non-nil when VALUE, an ISO date string, names a real date.
VALUE must already have matched the YYYY-MM-DD shape; this checks
that the month and day are in range, so `2026-07-89' and
`2025-02-29' are rejected while `2024-02-29' is not."
  (let ((y (string-to-number (substring value 0 4)))
        (m (string-to-number (substring value 5 7)))
        (d (string-to-number (substring value 8 10))))
    (tabularium-complete--calendar-date-valid-p y m d)))

(defun tabularium-complete--time-parts-valid-p (value)
  "Return non-nil when VALUE, an HH:MM[:SS] string, names a real time.
VALUE must already have matched the shape; this checks the ranges,
so `25:00' and `12:61' are rejected."
  (let ((h (string-to-number (substring value 0 2)))
        (mi (string-to-number (substring value 3 5)))
        (s (when (> (length value) 5)
             (string-to-number (substring value 6 8)))))
    (tabularium-complete--clock-time-valid-p h mi s)))

;;; *** 1.1.2 Column Values

(defun tabularium--validate-column-value (value type)
  "Check whether VALUE is acceptable input for a column of TYPE.
Returns nil when valid, or an error string when invalid.

Empty values are always valid (so users can clear a column).
Date validation is strict YYYY-MM-DD; time accepts HH:MM and
HH:MM:SS with leading zeros; datetime accepts YYYY-MM-DD HH:MM
and YYYY-MM-DDTHH:MM (with optional :SS); integer rejects
decimals; number accepts integers and decimals.  Other types
pass through.

Date and time values are checked against the calendar as well as
the format, so a well-shaped but impossible value such as
`2026-07-89' or `12:61' is rejected."
  (cond
   ((or (null value) (and (stringp value) (string-empty-p value)))
    nil)
   ((eq type 'integer)
    (unless (string-match-p "\\`-?[0-9]+\\'" value)
      (format-message "Invalid integer: `%s'" value)))
   ((eq type 'number)
    (unless (string-match-p "\\`-?[0-9]+\\(\\.[0-9]+\\)?\\'" value)
      (format-message "Invalid number: `%s'" value)))
   ((eq type 'date)
    (cond
     ((not (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"
                           value))
      (format-message "Invalid date: `%s'.  Expected YYYY-MM-DD" value))
     ((not (tabularium-complete--date-parts-valid-p value))
      (format-message "No such date: `%s'" value))))
   ((eq type 'time)
    (cond
     ((not (string-match-p
            "\\`[0-9]\\{2\\}:[0-9]\\{2\\}\\(:[0-9]\\{2\\}\\)?\\'"
            value))
      (format-message "Invalid time: `%s'.  Expected HH:MM or HH:MM:SS" value))
     ((not (tabularium-complete--time-parts-valid-p value))
      (format-message "No such time: `%s'" value))))
   ((eq type 'datetime)
    (cond
     ((not (string-match-p
            "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[T ][0-9]\\{2\\}:[0-9]\\{2\\}\\(:[0-9]\\{2\\}\\)?\\'"
            value))
      (format-message
       "Invalid datetime: `%s'.  Expected YYYY-MM-DD HH:MM[:SS]"
       value))
     ((not (and (tabularium-complete--date-parts-valid-p (substring value 0 10))
                (tabularium-complete--time-parts-valid-p (substring value 11))))
      (format-message "No such datetime: `%s'" value))))
   (t nil)))

(defun tabularium--validate-pattern (value column)
  "Check VALUE against COLUMN's `:pattern' regexp, if any.
Returns nil when valid (or no pattern declared), or an error
string.  Empty values are always valid.  When `:pattern-help' is
declared on the column, it is used verbatim as the error message;
otherwise a generic message is generated from the pattern itself.

Pattern matching is always case-sensitive regardless of the
ambient `case-fold-search'.  A schema author who wants
case-insensitive matching should write the regexp accordingly
\(e.g., \"[A-Za-z]+\" instead of \"[A-Z]+\")."
  (let ((pattern (plist-get column :pattern))
        ;; Patterns the schema declares are kept as written: their
        ;; character classes are deliberate.
        (case-fold-search nil))
    (cond
     ((or (null pattern) (null value)
          (and (stringp value) (string-empty-p value)))
      nil)
     ((not (stringp pattern))
      (format-message "Column %s: `:pattern' must be a regexp string, not %S"
                      (plist-get column :name) pattern))
     ((string-match-p pattern value) nil)
     (t (or (plist-get column :pattern-help)
            (format-message "Invalid value `%s': does not match pattern `%s'"
                            value pattern))))))

(defun tabularium-complete--validate-custom (value column)
  "Check VALUE against COLUMN's `:validate' function, if any.
The function takes the value and returns nil when it is valid, or the
message to show when it is not; an error it signals is reported the
same way.  An empty value is not checked, since clearing a column is
always allowed.  `:validate' takes a function, such as a lambda, not a
form, which would be evaluated once when the schema file loads."
  (let ((validator (plist-get column :validate)))
    (cond
     ((or (null validator) (null value)
          (and (stringp value) (string-empty-p value)))
      nil)
     ((not (functionp validator))
      (format-message "Column %s: `:validate' needs a function, not %S.  \
Wrap the test in a lambda taking the value, e.g. (lambda (v) (unless ... \"message\"))"
                      (plist-get column :name) validator))
     (t (condition-case err
            (funcall validator value)
          (error (format "Validation error: %s"
                         (error-message-string err))))))))

(defun tabularium-complete--validate-unique (value column)
  "Return a message when VALUE is already in a `:unique' COLUMN.

Checked here for the same reason a type is: the database refuses it
either way, but it refuses with `UNIQUE constraint failed:
cases.attending', at the end of a form the user has just filled in.
Saying it at the prompt costs one query and leaves the value
correctable where it was typed."
  (when (and (plist-get column :unique) tabularium--db)
    (let* ((name (symbol-name (plist-get column :name)))
           (primary (tabularium-db-sql-name (tabularium--primary-key-name)))
           (editing (and (boundp 'tabularium-form-editing-id)
                         tabularium-form-editing-id))
           (hit (ignore-errors
                  (caar (tabularium-db-query
                         tabularium--db
                         (format "SELECT %s FROM %s WHERE %s = ?%s LIMIT 1"
                                 primary (tabularium-db-sql-name (tabularium-schema-table))
                                 (tabularium-db-sql-name name)
                                 (if editing
                                     (format " AND %s != %s" primary
                                             (tabularium-db-sql-quote editing))
                                   ""))
                         (list value))))))
      (when hit
        (format-message "`%s' already has that value, in row %s"
                        (or (plist-get column :label) name) hit)))))

(defun tabularium--validate-column-input (value column)
  "Validate VALUE against COLUMN's full validation chain.
Returns nil when valid, or an error string explaining the first
failure.  Checks, in order: type validity, `:pattern' regexp,
uniqueness, the foreign key and its scope, and the custom `:validate'
function.  Empty values short-circuit to nil."
  (when (and value (stringp value) (not (string-empty-p value)))
    (or (tabularium--validate-column-value value (plist-get column :type))
        (tabularium--validate-pattern value column)
        (tabularium-complete--validate-unique value column)
        (tabularium-complete--validate-fk value column)
        (let ((row (tabularium--row-in-progress)))
          (and row (tabularium--scope-violation value column row)))
        (tabularium-complete--validate-custom value column))))

(defun tabularium-complete--value-problem (value column)
  "Return why VALUE is refused for COLUMN, as (REASON . MESSAGE), or nil.
REASON names the check VALUE fails: `type', `choice', `pattern',
`unique', `foreign-key', or `validate', tried in that order.  VALUE is
a string or a number, and an empty value passes every check.  The
checks are those of `tabularium--validate-column-input' but the scope,
which `tabularium--check-scoped-fks' holds a whole row to, and the
choices of a `choice' column and the pair of a `boolean' column
besides, which a form offers rather than checks."
  (let ((type (plist-get column :type))
        (text (if (numberp value) (number-to-string value) value))
        (why nil))
    (when (and (stringp text) (not (string-empty-p text)))
      (cond
       ((setq why (if (numberp value)
                      (and (eq type 'integer) (not (integerp value))
                           (format-message "Invalid integer: `%s'" text))
                    (tabularium--validate-column-value text type)))
        (cons 'type why))
       ((setq why (tabularium-complete--validate-choice text column))
        (cons 'choice why))
       ((setq why (tabularium--validate-pattern text column))
        (cons 'pattern why))
       ((setq why (tabularium-complete--validate-unique text column))
        (cons 'unique why))
       ((setq why (tabularium-complete--validate-fk text column))
        (cons 'foreign-key why))
       ((setq why (tabularium-complete--validate-custom text column))
        (cons 'validate why))))))

(defun tabularium-complete--validate-choice (value column)
  "Return a message when VALUE is not among the values COLUMN permits.
The choices of a `choice' column, and the pair of a `boolean' column
that declares one; any value of any other column."
  (let ((allowed (pcase (plist-get column :type)
                   ('choice (plist-get column :choice))
                   ('boolean (plist-get column :boolean-pair)))))
    (when (and allowed (not (member value allowed)))
      (format-message "`%s' is not a value of `%s', which takes %s"
                      value (tabularium--column-label column)
                      (mapconcat (lambda (c) (format-message "`%s'" c))
                                 allowed ", ")))))

;;; *** 1.1.3 Constraints

(defun tabularium-complete--constraint-problem (err)
  "Return what ERR means in the schema's own terms, or nil.
The value is (CONDITION PROPERTIES MESSAGE): the condition under
`tabularium-error' by which the failure is signaled, a plist of what
failed for `tabularium-error-get', and the message.

SQLite says `UNIQUE constraint failed: procedures.patient_id,
procedures.visit_date' and stops there.  It is accurate and names a
rule the user wrote, but in the database's vocabulary rather than the
schema's---and it arrives as a backtrace at the end of a form the
user has just filled in."
  (let ((text (error-message-string err))
        (table (ignore-errors (tabularium--current-table))))
    (cond
     ((string-match "UNIQUE constraint failed: \\(.*?\\)\"" text)
      (let* ((cols (mapcar (lambda (c)
                             (car (last (split-string (string-trim c) "\\."))))
                           (split-string (match-string 1 text) ",")))
             (names (mapcar #'intern cols))
             (keys (ignore-errors
                     (mapcar (lambda (c) (plist-get c :name))
                             (tabularium--primary-key-columns))))
             (reason (if (and keys (equal (sort (copy-sequence names) #'string<)
                                          (sort (copy-sequence keys) #'string<)))
                         'key
                       'unique)))
        (list 'tabularium-duplicate-value
              (list :table table :column (if (cdr names) names (car names))
                    :reason reason)
              (if (cdr cols)
                  ;; A key of several columns: say so, and say which.  Past
                  ;; three, the count---the same line the rest of the
                  ;; package draws.
                  (format "New row conflicts with an existing row on the key (%s)"
                          (if (> (length cols) 3)
                              (format "%d columns" (length cols))
                            (mapconcat (lambda (c)
                                         (format-message "`%s'" c))
                                       cols ", ")))
                (format "New row conflicts with an existing row in unique column %s"
                        (format-message "`%s'" (car cols)))))))
     ((string-match "NOT NULL constraint failed: [^.]*\\.\\([a-z_0-9]+\\)" text)
      (list 'tabularium-missing-value
            (list :table table :column (intern (match-string 1 text))
                  :reason 'required)
            (format-message "`%s' cannot be empty" (match-string 1 text))))
     ((string-match-p "foreign key mismatch" text)
      ;; A different fault from a failed constraint: the foreign key
      ;; itself is wrong, usually because the parent's columns are not
      ;; unique.
      (list 'tabularium-error (list :table table)
            "The parent table's key does not match this foreign key.  Rebuild it with `t B'"))
     ((string-match-p "FOREIGN KEY constraint" text)
      ;; SQLite names neither the column nor the parent, and the
      ;; parent row is almost always not there yet, so name the
      ;; parents this schema refers to.
      (let ((parents (delete-dups
                      (delq nil
                            (mapcar (lambda (pair)
                                      (let ((p (plist-get (cdr pair) :schema)))
                                        (and p (tabularium-table-label p))))
                                    (ignore-errors (tabularium-schema-fks)))))))
        (list 'tabularium-missing-parent
              (list :table table :reason 'foreign-key)
              (if parents
                  (format "No matching row in %s.  Import or add those first"
                          (mapconcat (lambda (p)
                                       (format-message "`%s'" p))
                                     parents " or "))
                "That value names no row in the table it points at"))))
     ((string-match-p "CHECK constraint" text)
      (list 'tabularium-invalid-value (list :table table :reason 'choice)
            "That value is outside what the column allows"))
     (t nil))))

(defun tabularium--constraint-message (err)
  "Return what ERR means in the schema's own terms, or nil.
The message of `tabularium-complete--constraint-problem'."
  (nth 2 (tabularium-complete--constraint-problem err)))

(defmacro tabularium--reporting-constraints (&rest body)
  "Run BODY, turning a constraint failure into a message worth reading.
The failure is signaled by the condition of
`tabularium-complete--constraint-problem'."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (error
      (if-let* ((problem (tabularium-complete--constraint-problem err)))
          (tabularium--refuse (nth 0 problem) (nth 1 problem) "%s" (nth 2 problem))
        (signal (car err) (cdr err))))))

(defun tabularium-complete--refused-value-condition (reason)
  "Return the condition by which a value refused for REASON is signaled."
  (pcase reason
    ('required 'tabularium-missing-value)
    ('unique 'tabularium-duplicate-value)
    ('foreign-key 'tabularium-missing-parent)
    (_ 'tabularium-invalid-value)))

(defun tabularium--check-row-values (values &optional old row-id)
  "Signal when a value of VALUES fails a test of its column.
VALUES is an alist of the open table's columns and their values.  OLD
is the row as it stands, and ROW-ID its identifier, when the row is
saved already: a value OLD holds already is passed over, since a row is
not refused for a value it was saved with, and the row does not
duplicate itself.  A value given to a computed column is refused,
since such a column stores nothing.  The condition is that of
`tabularium-complete--refused-value-condition', and its reason is that of
`tabularium-complete--value-problem', or `computed'."
  (let ((table (tabularium--current-table))
        (tabularium-form-editing-id row-id))
    (dolist (cell values)
      (let* ((name (car cell))
             (value (cdr cell))
             (column (tabularium--column-by-name name))
             (problem
              (cond
               ((null column) nil)
               ((and old (equal (format "%s" (or value ""))
                                (format "%s" (or (alist-get name old) ""))))
                nil)
               ((tabularium--computed-column-p column)
                (and (not (tabularium--blank-p value))
                     (cons 'computed
                           (format-message "`%s' is computed, and takes no value"
                                           (tabularium--column-label column)))))
               (t (tabularium-complete--value-problem value column)))))
        (when problem
          (tabularium--refuse (tabularium-complete--refused-value-condition (car problem))
                              (list :table table :column name :value value
                                    :reason (car problem) :row row-id)
                              "%s" (cdr problem)))))))

(defun tabularium--check-required-values (values)
  "Signal when VALUES omits a value of a column the open table requires.
VALUES is an alist of columns and values, a whole new row.  A column
declared `:required' is checked; a column of the key, by
`tabularium--insert-row'."
  (dolist (column (tabularium--schema-columns))
    (let ((name (plist-get column :name)))
      (when (and (plist-get column :required)
                 (not (plist-get column :pk))
                 (not (tabularium--computed-column-p column))
                 (tabularium--blank-p (alist-get name values)))
        (tabularium--refuse 'tabularium-missing-value
                            (list :table (tabularium--current-table)
                                  :column name :value (alist-get name values)
                                  :reason 'required)
                            "Required column `%s' is empty"
                            (tabularium--column-label column))))))

;;; *** 1.1.4 Foreign Key Values

(defun tabularium-complete--validate-fk (value column)
  "Return an error string when VALUE names no row in COLUMN's parent.

Checked here as well as by the database because a table created before
its foreign key was declared carries no constraint: SQLite adds one only at
CREATE TABLE, and rewriting a table to add it would be a migration.
This makes the foreign key hold for new input either way, and turns a
constraint failure into a message naming the parent."
  (let* ((fk (tabularium-column-fk column))
         (parent (and fk (tabularium--fk-parent fk)))
         (target (and parent (tabularium--fk-target fk))))
    (when (and parent target tabularium--db)
      (let* ((table (tabularium-schema-table parent))
             (found (ignore-errors
                      (tabularium-db-query
                       tabularium--db
                       (format "SELECT 1 FROM %s WHERE %s = %s LIMIT 1"
                               (tabularium-db-sql-name table)
                               (tabularium-db-sql-name target)
                               (tabularium-db-sql-quote value))))))
        (unless found
          (format "No row in %s with %s = %s"
                  (plist-get fk :schema) target value))))))

(defcustom tabularium-fk-display-separator " | "
  "Separator between the parts of a foreign key column's completion candidate.

A catalog row shows as \"Cholecystectomy | Laparoscopic | 47562\" when
its `:fk' names several `:display' columns.  The same bar
`tabularium-row-find' puts between a row's columns, so the two pickers
read alike."
  :type 'string
  :group 'tabularium)

(defun tabularium--fk-candidates (column &optional row)
  "Return completion candidates for COLUMN from its parent's live rows.

Each candidate is the key value, annotated with the parent's
`:display' column when one is named---a case number means little on
its own, and the diagnosis beside it means a great deal.  The
annotation is display only; the value entered is the key.

ROW is the row being entered, as an alist.  A foreign key with a `:scope'
offers only the parent rows that agree with it on every scoped column;
without ROW, every parent row is offered."
  (let* ((fk (tabularium-column-fk column))
         (parent (and fk (tabularium--fk-parent fk)))
         (target (and parent (tabularium--fk-target fk)))
         (display (plist-get fk :display))
         ;; One column or several.  Several is what makes a catalog
         ;; usable: "Cholecystectomy" alone does not say which row, and
         ;; the approach and the code do.
         (shown (cond ((null display) nil)
                      ((listp display) display)
                      (t (list display))))
         (scope (and row (tabularium--fk-scope fk))))
    (when (and parent target tabularium--db)
      (let* ((table (tabularium-schema-table parent))
             ;; A column the parent computes in SQL is shown by its
             ;; expression, read in the parent's rows; one computed in
             ;; Emacs Lisp has nothing to show here.
             (cols (string-join
                    (cons (tabularium-db-sql-name target)
                          (mapcar (lambda (d)
                                    (let ((c (cl-find-if
                                              (lambda (f) (eq (plist-get f :name) d))
                                              (plist-get parent :columns))))
                                      (if (and c (tabularium--computed-column-p c))
                                          (let ((expr (tabularium--in-schema
                                                          (plist-get fk :schema)
                                                        (tabularium--computed-sql-expression c))))
                                            (if expr (format "(%s)" expr) "NULL"))
                                        (tabularium-db-sql-name d))))
                                  shown))
                    ", "))
             (rows (ignore-errors
                     (tabularium-db-query
                      tabularium--db
                      (format "SELECT %s FROM %s%s ORDER BY %s"
                              cols (tabularium-db-sql-name table)
                              (if scope
                                  (concat " WHERE "
                                          (mapconcat
                                           (lambda (p)
                                             (format "%s = ?" (tabularium-db-sql-name (cdr p))))
                                           scope " AND "))
                                "")
                              (if shown "2" "1"))
                      (mapcar (lambda (p) (alist-get (car p) row)) scope)))))
        (mapcar
         (lambda (r)
           (let* ((key (format "%s" (nth 0 r)))
                  (parts (delq nil
                               (mapcar (lambda (v)
                                         (let ((str (format "%s" (or v ""))))
                                           (unless (string-empty-p str) str)))
                                       (cdr r)))))
             (if parts
                 ;; The candidate is the description, so that typing
                 ;; narrows on words the user knows; the key rides
                 ;; along as a property, and is stored.
                 (propertize (string-join parts tabularium-fk-display-separator)
                             'tabularium-fk-value key
                             'tabularium-annotation (format "  #%s" key))
               key)))
         rows)))))

(defun tabularium--fk-candidate-value (answer candidates)
  "Return the key ANSWER stands for among CANDIDATES, or ANSWER itself.

A completion answer comes back as a bare string with the properties
stripped, so the candidate it matched has to be found again to read
the key off it."
  (or (get-text-property 0 'tabularium-fk-value answer)
      (let ((hit (cl-find answer candidates :test #'equal)))
        (and hit (get-text-property 0 'tabularium-fk-value hit)))
      answer))

;;; ** 1.2 Boolean Pairs

(defvar tabularium--boolean-pairs
  '(("yes" "no")
    ("Yes" "No")
    ("YES" "NO")
    ("true" "false")
    ("True" "False")
    ("TRUE" "FALSE")
    ("t" "f")
    ("T" "F")
    ("y" "n")
    ("Y" "N")
    ("1" "0"))
  "Canonical pairs for `:type boolean' columns.
Each element is a (TRUTHY FALSY) list.  A column's pair is either
declared explicitly via the schema's `:boolean-pair' property or
inferred from the first non-empty value already in the column.
Once a pair is established, the form restricts completion to
those two values to keep the column internally consistent; before
that, it offers both halves of every pair.")

(defvar tabularium--boolean-pair-anchors
  (apply #'append tabularium--boolean-pairs)
  "Initial-pick candidates for a brand-new boolean column.
Both halves of every pair in `tabularium--boolean-pairs', so that the
first value entered may be false as well as true.  Picking one selects
its pair for the rest of the column.")

(defun tabularium-complete--boolean-pair-for-value (value)
  "Return the (TRUTHY FALSY) pair containing VALUE, or nil.
VALUE is compared case-sensitively against rows in
`tabularium--boolean-pairs'."
  (when (and value (stringp value) (not (string-empty-p value)))
    (cl-find-if (lambda (pair) (member value pair))
                tabularium--boolean-pairs)))

(defun tabularium--boolean-pair-for (column)
  "Return the (TRUTHY FALSY) pair governing COLUMN, or nil if none yet.
Resolution order: explicit `:boolean-pair' on the column plist
takes precedence; otherwise, the column is sampled for the first
non-empty value and matched against `tabularium--boolean-pairs'.
If neither source yields a value, nil is returned so the caller
falls back to the canonical anchor list."
  (or
   ;; 1. Explicit schema declaration, as a list, which the wizard
   ;; writes, or a dotted pair, which a hand-edited file may use.
   ;; `proper-list-p' guards `length'.
   (let ((declared (plist-get column :boolean-pair)))
     (cond
      ((and (proper-list-p declared) (= (length declared) 2)) declared)
      ((and (consp declared) (cdr declared) (atom (cdr declared)))
       (list (car declared) (cdr declared)))
      (t nil)))
   (when (and tabularium--db tabularium--open-table)
     (let* ((col-name (tabularium-db-sql-name (plist-get column :name)))
            (primary (tabularium--primary-key-name))
            (sql (format
                  "SELECT %s FROM %s WHERE %s IS NOT NULL AND %s != '' LIMIT 1"
                  col-name (tabularium-db-sql-name (tabularium-schema-table))
                  col-name col-name)))
       (ignore primary)
       (condition-case _
           (let* ((rows (tabularium-db-query tabularium--db sql))
                  (sample (and rows (caar rows))))
             (tabularium-complete--boolean-pair-for-value sample))
         (error nil))))))

(defun tabularium--invalidate-data-cache ()
  "Invalidate the caches drawn from the rows: completion and paired columns.
Called after a write that changes rows alone.  The compiled formulae of
`tabularium--computed-cache' are kept, since a compilation reads only
schemata: the formula, the columns it names, and the formulae of the
columns it reads in its own table and through its foreign keys.  Every
compiled formula thrown away on each write was compiled again at the
next read, which in a table whose formulae read many columns of a
parent cost more than the write."
  (clrhash tabularium--completion-cache)
  (clrhash tabularium--paired-column-cache)
  (setq tabularium--cache-timestamp nil))

(defun tabularium--invalidate-cache ()
  "Invalidate every cache: those drawn from rows, and the compiled formulae.
Called after a change that may reach a schema: a column added, deleted,
retyped, relabeled, or given a formula, a schema loaded or reloaded, a
database closed, and an undo of any of these.  A write of rows alone
calls `tabularium--invalidate-data-cache' instead, so that a caller not
known to write rows alone clears the compiled formulae too, at the cost
of compiling them again, rather than keeping one that is stale."
  (tabularium--invalidate-data-cache)
  (clrhash tabularium--computed-cache))

(defun tabularium-complete--load-vocabulary-file (file)
  "Load vocabulary from FILE, using cache if unchanged.
FILE should contain one value per line.  Empty lines and lines
starting with # are ignored."
  (let* ((expanded (expand-file-name file))
         (cached (gethash expanded tabularium--vocabulary-cache))
         (current-mtime (when (file-exists-p expanded)
                          (float-time (file-attribute-modification-time
                                       (file-attributes expanded))))))
    (cond
     ((not current-mtime)
      (message "Tabularium: vocabulary file not found: %s" expanded)
      nil)
     ((and cached (= (car cached) current-mtime))
      (cdr cached))
     (t
      (let ((values (with-temp-buffer
                      (insert-file-contents expanded)
                      (let ((lines '()))
                        (goto-char (point-min))
                        (while (not (eobp))
                          (let ((line (string-trim
                                       (buffer-substring-no-properties
                                        (line-beginning-position)
                                        (line-end-position)))))
                            (unless (or (string-empty-p line)
                                        (string-prefix-p "#" line))
                              (push line lines)))
                          (forward-line 1))
                        (nreverse lines)))))
        (puthash expanded (cons current-mtime values) tabularium--vocabulary-cache)
        values)))))

(defun tabularium--get-historical-values (column-name &optional limit)
  "Get distinct historical values for COLUMN-NAME, ranked by frequency.
Optional LIMIT restricts the number of results."
  (tabularium--ensure-db)
  (let* ((c (tabularium-db-sql-name column-name))
         (sql (format "SELECT %s, COUNT(*) as freq FROM %s
                      WHERE %s IS NOT NULL AND %s != ''
                      GROUP BY %s ORDER BY freq DESC%s"
                      c (tabularium-db-sql-name (tabularium-schema-table))
                      c c c
                      (if limit (format " LIMIT %d" limit) ""))))
    (mapcar #'car (tabularium-db-query tabularium--db sql))))

(defun tabularium-complete--get-recent-values (column-name &optional limit)
  "Get distinct historical values for COLUMN-NAME, ranked by recency.
Most recently used values appear first.
Optional LIMIT restricts the number of results."
  (tabularium--ensure-db)
  (let* ((c (tabularium-db-sql-name column-name))
         (sql (format "SELECT %s, MAX(rowid) as latest FROM %s
                      WHERE %s IS NOT NULL AND %s != ''
                      GROUP BY %s ORDER BY latest DESC%s"
                      c (tabularium-db-sql-name (tabularium-schema-table))
                      c c c
                      (if limit (format " LIMIT %d" limit) ""))))
    (mapcar #'car (tabularium-db-query tabularium--db sql))))

(defun tabularium-complete--get-filtered-values (column-name where-clause &optional limit)
  "Get historical values for COLUMN-NAME filtered by WHERE-CLAUSE.
Optional LIMIT restricts the number of results."
  (tabularium--ensure-db)
  (let* ((c (tabularium-db-sql-name column-name))
         (sql (format "SELECT %s, COUNT(*) as freq FROM %s
                      WHERE %s IS NOT NULL AND %s != '' AND (%s)
                      GROUP BY %s ORDER BY freq DESC%s"
                      c (tabularium-db-sql-name (tabularium-schema-table))
                      c c where-clause c
                      (if limit (format " LIMIT %d" limit) ""))))
    (condition-case err
        (mapcar #'car (tabularium-db-query tabularium--db sql))
      (error
       (message "Tabularium: filtered completion error: %s" (error-message-string err))
       nil))))

(defun tabularium-complete--get-related-values (column-name related-column related-value &optional limit)
  "Get COLUMN-NAME values co-occurring with RELATED-VALUE.
RELATED-VALUE is looked for in RELATED-COLUMN.
Returns values ranked by frequency of co-occurrence.
Optional LIMIT restricts the number of results."
  (tabularium--ensure-db)
  (if (or (null related-value)
          (and (stringp related-value) (string-empty-p related-value)))
      (tabularium--get-historical-values column-name limit)
    (let* ((c (tabularium-db-sql-name column-name))
           (sql (format "SELECT %s, COUNT(*) as freq FROM %s
                        WHERE %s IS NOT NULL AND %s != ''
                        AND %s = %s
                        GROUP BY %s ORDER BY freq DESC%s"
                        c (tabularium-db-sql-name (tabularium-schema-table))
                        c c
                        (tabularium-db-sql-name related-column)
                        (tabularium-db-sql-quote related-value)
                        c
                        (if limit (format " LIMIT %d" limit) ""))))
      (condition-case err
          (let ((results (mapcar #'car (tabularium-db-query tabularium--db sql))))
            (or results (tabularium--get-historical-values column-name limit)))
        (error
         (message "Tabularium: related completion error: %s" (error-message-string err))
         (tabularium--get-historical-values column-name limit))))))

(defun tabularium-complete--parse-complete-spec (complete-spec)
  "Parse COMPLETE-SPEC into a normalized plist.
Handles both simple symbols and extended plist forms.
Returns a plist with at least :type key, or nil."
  (cond
   ((null complete-spec)
    nil)
   ((symbolp complete-spec)
    (list :type complete-spec))
   ((and (listp complete-spec) (plist-get complete-spec :type))
    complete-spec)
   ((and (listp complete-spec) (symbolp (car complete-spec)))
    (pcase (car complete-spec)
      ('vocabulary
       (if (stringp (cadr complete-spec))
           (list :type 'vocabulary :source (cadr complete-spec))
         (list :type 'vocabulary :values (cdr complete-spec))))
      ('related
       (list :type 'related :column (cadr complete-spec)))
      ('filtered
       (list :type 'filtered :where (cadr complete-spec)))
      ('function
       (list :type 'function :fn (cadr complete-spec)))
      ('union
       (list :type 'union :sources (cdr complete-spec)))
      (_
       (message "Tabularium: unknown completion shorthand: %S" complete-spec)
       nil)))
   (t
    (message "Tabularium: invalid completion spec: %S" complete-spec)
    nil)))

(defun tabularium--get-completion-candidates (column &optional context)
  "Get completion candidates for COLUMN.
CONTEXT is an optional alist of current column values (for related completion).
Returns a list of strings.

A column's `:choice' list is always offered.  With a `:complete'
source as well, the source's candidates come first, in its order, and
the choices it did not offer follow; a `choice' column's candidates
are its choices alone."
  (let ((choices (plist-get column :choice))
        (found (tabularium-complete--source-candidates column context)))
    (if (null choices)
        found
      (let ((first (if (eq (plist-get column :type) 'choice)
                       (cl-remove-if-not (lambda (v) (member v choices)) found)
                     found)))
        (append first (cl-remove-if (lambda (c) (member c first)) choices))))))

(defun tabularium-complete--source-candidates (column &optional context)
  "Return the candidates of COLUMN's `:complete' source, or nil.
CONTEXT is an optional alist of current column values (for related completion)."
  (let* ((column-name (plist-get column :name))
         (complete-spec (plist-get column :complete))
         (choices (plist-get column :choice))
         (parsed (tabularium-complete--parse-complete-spec complete-spec)))

    (when parsed
      (let* ((comp-type (plist-get parsed :type))
             (limit (plist-get parsed :limit))
             (cache-key (format "%s:%s:%s"
                                (tabularium--current-table)
                                column-name
                                comp-type)))

        (when (memq comp-type '(historical recent filtered))
          (when (or (null tabularium--cache-timestamp)
                    (> (- (float-time) tabularium--cache-timestamp) tabularium-cache-ttl))
            (tabularium--invalidate-data-cache)
            (setq tabularium--cache-timestamp (float-time))))

        (pcase comp-type
          ('historical
           (or (gethash cache-key tabularium--completion-cache)
               (let ((values (tabularium--get-historical-values
                              (symbol-name column-name) limit)))
                 (puthash cache-key values tabularium--completion-cache)
                 values)))

          ('recent
           (or (gethash cache-key tabularium--completion-cache)
               (let ((values (tabularium-complete--get-recent-values
                              (symbol-name column-name) limit)))
                 (puthash cache-key values tabularium--completion-cache)
                 values)))

          ('fixed
           (or choices (plist-get parsed :values)))

          ('vocabulary
           (let ((source (plist-get parsed :source))
                 (values (plist-get parsed :values)))
             (when tabularium-debug
               (message "Tabularium DEBUG: vocabulary source=%S values=%S" source values))
             (cond
              (source
               (let ((loaded (tabularium-complete--load-vocabulary-file source)))
                 (when tabularium-debug
                   (message "Tabularium DEBUG: loaded %d values from %s"
                            (length loaded) source))
                 loaded))
              (values values)
              (t nil))))

          ('related
           (let* ((related-column (plist-get parsed :column))
                  (related-value (when context
                                   (alist-get related-column context))))
             (tabularium-complete--get-related-values
              (symbol-name column-name)
              (symbol-name related-column)
              related-value
              limit)))

          ('filtered
           (let ((where-clause (plist-get parsed :where)))
             (or (gethash (format "%s:%s" cache-key where-clause)
                          tabularium--completion-cache)
                 (let ((values (tabularium-complete--get-filtered-values
                                (symbol-name column-name) where-clause limit)))
                   (puthash (format "%s:%s" cache-key where-clause)
                            values tabularium--completion-cache)
                   values))))

          ('function
           (let ((fn (plist-get parsed :fn)))
             (when (and fn (fboundp fn))
               (condition-case err
                   (funcall fn column-name context)
                 (error
                  (message "Tabularium: completion function error: %s"
                           (error-message-string err))
                  nil)))))

          ('union
           (let ((sources (plist-get parsed :sources))
                 (all-values '()))
             (dolist (source sources)
               (let* ((temp-column (plist-put (copy-sequence column) :complete source))
                      (sub-values (tabularium-complete--source-candidates temp-column context)))
                 (setq all-values (append all-values sub-values))))
             (delete-dups all-values)))

          (_
           (message "Tabularium: unknown completion type: %s" comp-type)
           nil))))))

;;;###autoload (autoload 'tabularium-completion-debug "tabularium" nil t)
(defun tabularium-completion-debug (column-name)
  "Debug completion configuration for COLUMN-NAME."
  (interactive
   (list (tabularium--complete-column "Column: "
                                      (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                              (tabularium--schema-columns)))))
  (tabularium--ensure-db)
  (let* ((column-def (tabularium--column-by-name (intern column-name)))
         (complete-spec (plist-get column-def :complete))
         (parsed (tabularium-complete--parse-complete-spec complete-spec))
         (candidates (tabularium--get-completion-candidates column-def)))
    (with-help-window "*Tabularium Completion Debug*"
      (princ (format "Column: %s\n" column-name))
      (princ (format "Raw :complete spec: %S\n" complete-spec))
      (princ (format "Parsed spec: %S\n" parsed))
      (princ (format "Completion type: %s\n" (plist-get parsed :type)))
      (princ (format "\nCandidates (%d):\n" (length candidates)))
      (dolist (c (seq-take candidates 20))
        (princ (format "  %s\n" c)))
      (when (> (length candidates) 20)
        (princ (format "  ... and %d more\n" (- (length candidates) 20)))))))

;;;###autoload (autoload 'tabularium-completion-clear-cache "tabularium" nil t)
(defun tabularium-completion-clear-cache ()
  "Clear the vocabulary file cache."
  (interactive)
  (clrhash tabularium--vocabulary-cache)
  (message "Vocabulary cache cleared"))

;;; * 2 Autofill

(defun tabularium-complete--autofill-key (value)
  "Return VALUE as the autofill cache compares it: as text.
A form holds the 12 of a foreign key as entered, and the database returns it
as a number; the two are one value."
  (and (not (tabularium--blank-p value)) (format "%s" value)))

(defun tabularium-complete--build-autofill-cache (source-column target-column &optional method)
  "Build a mapping from the values of SOURCE-COLUMN to those of TARGET-COLUMN.
Returns a hash table where each source value, as text, maps to the
target value stored beside it in the row added most recently, METHOD
being `recent', or to the one stored beside it most often, the most
recent of those equally often stored, METHOD being `frequent'.  METHOD
defaults to `tabularium-autofill-method'.

The value stored most often was all there was: a value entered anew
did not fill the column until it had been entered more often than the
one before it, and the column seemed stuck on that one."
  (tabularium--ensure-db)
  (let* ((mapping (make-hash-table :test 'equal))
         (sql (format "SELECT %s, %s, COUNT(*) AS freq, MAX(rowid) AS latest FROM %s
                      WHERE %s IS NOT NULL AND %s != ''
                      AND %s IS NOT NULL AND %s != ''
                      GROUP BY %s, %s ORDER BY %s"
                      (tabularium-db-sql-name source-column)
                      (tabularium-db-sql-name target-column)
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name source-column)
                      (tabularium-db-sql-name source-column)
                      (tabularium-db-sql-name target-column)
                      (tabularium-db-sql-name target-column)
                      (tabularium-db-sql-name source-column)
                      (tabularium-db-sql-name target-column)
                      (if (eq (or method tabularium-autofill-method) 'frequent)
                          "freq DESC, latest DESC"
                        "latest DESC")))
         (rows (condition-case err
                   (tabularium-db-query tabularium--db sql)
                 (error
                  (when tabularium-debug
                    (message "DEBUG build-autofill-cache SQL ERROR: %s" (error-message-string err)))
                  nil))))
    (when tabularium-debug
      (message "DEBUG build-autofill-cache: %s->%s, %d rows"
               source-column target-column (length rows)))
    ;; The rows are in the order METHOD prefers, so the first pairing
    ;; of each source value is the one taken.
    (dolist (row rows)
      (let ((source-val (tabularium-complete--autofill-key (nth 0 row)))
            (target-val (nth 1 row)))
        (when (and source-val target-val
                   (not (gethash source-val mapping)))
          (puthash source-val target-val mapping))))
    mapping))

(defun tabularium-complete--get-autofill-value (source-column source-value target-column
                                                              &optional method)
  "Get the TARGET-COLUMN value stored beside SOURCE-VALUE, as METHOD chooses.
SOURCE-COLUMN is the column that was just filled, TARGET-COLUMN is the
column to auto-fill, and METHOD is `recent' or `frequent', as for
`tabularium-complete--build-autofill-cache'."
  (tabularium--ensure-db)
  (let* ((method (or method tabularium-autofill-method))
         (schema-name (tabularium--current-table))
         (cache-key (format "%s:%s->%s:%s" schema-name source-column target-column method))
         (mapping (or (gethash cache-key tabularium--paired-column-cache)
                      (let ((new-mapping (tabularium-complete--build-autofill-cache
                                          (symbol-name source-column)
                                          (symbol-name target-column)
                                          method)))
                        (when tabularium-debug
                          (message "DEBUG get-autofill-value: built cache for %s->%s, %d rows"
                                   source-column target-column (hash-table-count new-mapping)))
                        (puthash cache-key new-mapping tabularium--paired-column-cache)
                        new-mapping)))
         (result (gethash (tabularium-complete--autofill-key source-value) mapping)))
    (when tabularium-debug
      (message "DEBUG get-autofill-value: lookup `%s' in %s->%s = %s"
               source-value source-column target-column (or result "NIL")))
    result))

(defun tabularium-complete--autofill-parent-value (child-key parent-column row)
  "Return PARENT-COLUMN of the parent row of ROW through CHILD-KEY, or nil.
CHILD-KEY is the plist of the column holding the foreign key, and ROW an
alist of the values entered.  Nil when the foreign key is empty, its
parent is not loaded, or PARENT-COLUMN is not a stored column of the
parent."
  (let* ((fk (plist-get child-key :fk))
         (parent (tabularium--fk-parent fk))
         (pairs (and parent (tabularium--fk-column-pairs fk (plist-get child-key :name))))
         (stored (and parent
                      (cl-find-if (lambda (c) (and (eq (plist-get c :name) parent-column)
                                                   (not (tabularium--computed-column-p c))))
                                  (plist-get parent :columns)))))
    (when (and stored
               (cl-notany (lambda (p) (tabularium--blank-p (alist-get (car p) row))) pairs))
      (tabularium--ensure-db)
      (caar (ignore-errors
              (tabularium-db-query
               tabularium--db
               (format "SELECT %s FROM %s WHERE %s LIMIT 1"
                       (tabularium-db-sql-name parent-column)
                       (tabularium-db-sql-name (tabularium-schema-table parent))
                       (mapconcat (lambda (p) (format "%s = ?"
                                                      (tabularium-db-sql-name (cdr p))))
                                  pairs " AND "))
               (mapcar (lambda (p) (alist-get (car p) row)) pairs)))))))

(defun tabularium--autofill-value (column columns row)
  "Return the value with which COLUMN is filled, given ROW, or nil.
COLUMNS are the columns of its table, and ROW an alist of the values
entered, its source among them.  A value that a `choice' column does
not accept is not offered."
  (when-let* ((source (tabularium--autofill-source column))
              (value (alist-get (car source) row))
              ((not (tabularium--blank-p value)))
              (found (if (cdr source)
                         (when-let* ((child-key (cl-find (car source) columns
                                                         :key (lambda (c) (plist-get c :name)))))
                           (tabularium-complete--autofill-parent-value child-key (cdr source) row))
                       (tabularium-complete--get-autofill-value
                        (car source) value (plist-get column :name)
                        (tabularium--autofill-method column)))))
    (unless (or (tabularium--blank-p found)
                (and (eq (plist-get column :type) 'choice)
                     (plist-get column :choice)
                     (not (member (format "%s" found) (plist-get column :choice)))))
      found)))

(defun tabularium--find-autofill-targets (source-column-name &optional columns)
  "Return the columns filled when SOURCE-COLUMN-NAME is entered.
Those of COLUMNS, the open table's columns by default, whose
`:autofill' names it."
  (cl-remove-if-not
   (lambda (c) (eq (car (tabularium--autofill-source c)) source-column-name))
   (or columns (tabularium--schema-columns))))

;;; * 3 Writing Rows

;; What every command that writes a row goes through, however its values
;; were entered: a form, prompts, a paste, or an import.  A foreign key left
;; empty is written as NULL, which the database does not look up; a
;; foreign key with a `:scope' is held to it; and in a table ordered by hand,
;; a new row is given its place.

;;; ** 3.1 Values

(defun tabularium--blank-p (value)
  "Return non-nil when VALUE is empty: nil, or a string of blanks."
  (or (null value)
      (and (stringp value) (string-empty-p (string-trim value)))))

(defun tabularium-complete--fk-columns ()
  "Return the open table's columns that hold foreign keys, as symbols.
Every column of a foreign key over several columns, not only the one that
declares it."
  (delete-dups
   (cl-mapcan (lambda (pair)
                (mapcar #'car (tabularium--fk-column-pairs (cdr pair) (car pair))))
              (tabularium-schema-fks))))

(defun tabularium--write-ready (data)
  "Return DATA, an alist of column values, as it is to be written.
A foreign key left empty becomes NULL: the database looks a foreign key
up in its parent, and an empty string is the key of no row, so an
optional foreign key left empty was refused.  A `:unique' column left
empty becomes NULL as well: a unique column holds any number of NULLs
but one empty string, so the second row to leave it empty was refused.
An assigned key left empty is left out, for the database to assign, and
one given as digits is given as a number."
  (let ((pk (and (tabularium--assigned-key-p) (tabularium--primary-key-name)))
        (child-keys (tabularium-complete--fk-columns))
        (unique (delq nil (mapcar (lambda (c)
                                    (and (plist-get c :unique) (plist-get c :name)))
                                  (ignore-errors (tabularium--schema-columns))))))
    (delq nil
          (mapcar
           (lambda (cell)
             (let ((name (car cell))
                   (value (cdr cell)))
               (cond
                ((and pk (eq name pk))
                 (cond ((tabularium--blank-p value) nil)
                       ((and (stringp value)
                             (string-match-p "\\`[0-9]+\\'" (string-trim value)))
                        (cons name (string-to-number value)))
                       (t cell)))
                ((and (or (memq name child-keys) (memq name unique))
                      (tabularium--blank-p value))
                 (cons name nil))
                (t cell))))
           data))))

(defun tabularium--insert-row (data &optional place)
  "Insert DATA as a new row of the open table.
DATA is an alist of column names and values.  It is made ready with
`tabularium--write-ready' and held to the scopes of its foreign keys before
it is written.  In a table ordered by hand, PLACE is the row's order
value; given none, a row whose order column is empty goes after the
last, the last of its group in a table ordered within groups.

Returns (ID . DATA): the row's id, which is its key, the one given or
the one the database assigned, or its `rowid' for a key of several
columns; and the values written, the key among them, as an undo entry
wants them."
  (let* ((data (tabularium--write-ready data))
         (order (tabularium--schema-order-column))
         (pk (tabularium--primary-key-name))
         (assigned (tabularium--assigned-key-p)))
    ;; A key of text, or a column of a key of several, is the row's data.
    ;; Left empty, it was written as it was, and the row named by an
    ;; empty key, or with a key of several, by none.
    (unless assigned
      (dolist (column (tabularium--primary-key-columns))
        (when (tabularium--blank-p (alist-get (plist-get column :name) data))
          (tabularium--refuse 'tabularium-missing-value
                              (list :table (tabularium--current-table)
                                    :column (plist-get column :name) :reason 'key)
                              "Key column `%s' cannot be empty"
                              (plist-get column :name)))))
    (when order
      (cond
       (place
        (setq data (cons (cons order place) (assq-delete-all order data))))
       ((tabularium--blank-p (alist-get order data))
        (setq data (cons (cons order (tabularium--order-after-last
                                      (tabularium--order-group-of data)))
                         (assq-delete-all order data))))))
    (tabularium--check-scoped-fks data)
    (tabularium-db-insert tabularium--db (tabularium-schema-table) data)
    (let* ((given (alist-get pk data))
           (id (or given (tabularium-db-last-insert-id tabularium--db))))
      (when (and assigned given)
        (tabularium-db-note-key tabularium--db (tabularium-schema-table)
                                (symbol-name pk) given))
      (when (and assigned (not given))
        (setq data (cons (cons pk id) data)))
      (cons id data))))

;;; ** 3.2 Scoped Foreign Keys

(defvar tabularium--row-in-progress nil
  "The values of a row being entered at prompts, as an alist.
Bound while a row is read one value at a time, where no form holds
the values already given, so that a scoped foreign key can be checked against
them.")

(defun tabularium--row-in-progress ()
  "Return the values of the row being entered, or nil when unknown.
Those of the prompts under way, or of the form in the current buffer."
  (or tabularium--row-in-progress
      (and (derived-mode-p 'tabularium-form-mode)
           (bound-and-true-p tabularium--form-values))))

(defun tabularium-complete--scoped-fks ()
  "Return the open table's scoped foreign keys, as (COLUMN FK . PAIRS) lists."
  (delq nil
        (mapcar (lambda (pair)
                  (let ((scope (tabularium--fk-scope (cdr pair))))
                    (and scope (cons (car pair) (cons (cdr pair) scope)))))
                (tabularium-schema-fks))))

(defun tabularium-complete--scope-unset (column-name pairs row)
  "Return a message naming the first scoped column empty in ROW, or nil.
COLUMN-NAME is the foreign key's column and PAIRS its scope."
  (when-let* ((empty (cl-find-if (lambda (p) (tabularium--blank-p (alist-get (car p) row)))
                                 pairs)))
    (format-message "Column `%s' is empty.  Set it before choosing `%s'"
                    (tabularium--column-label (car empty))
                    (tabularium--column-label column-name))))

(defun tabularium-complete--scope-description (pairs row)
  "Describe the values of ROW in the scoped columns PAIRS."
  (mapconcat (lambda (p) (format-message "`%s' %s" (tabularium--column-label (car p))
                                         (alist-get (car p) row)))
             pairs " and "))

(defun tabularium--scope-refusal (column row)
  "Return why COLUMN, a scoped foreign key, cannot yet be chosen for ROW.
Either a scoped column of ROW is empty, or no parent row agrees with
ROW on the scoped columns, so there is nothing to choose from."
  (let* ((fk (tabularium-column-fk column))
         (pairs (and fk (tabularium--fk-scope fk)))
         (name (plist-get column :name)))
    (when pairs
      (or (tabularium-complete--scope-unset name pairs row)
          (let* ((parent (tabularium--fk-parent fk))
                 ;; A parent this connection cannot read, as one in
                 ;; another file, is not known to hold no rows.
                 (hits (and parent tabularium--db
                            (condition-case nil
                                (tabularium-db-query
                                 tabularium--db
                                 (format "SELECT 1 FROM %s WHERE %s LIMIT 1"
                                         (tabularium-db-sql-name
                                          (tabularium-schema-table parent))
                                         (mapconcat
                                          (lambda (p)
                                            (format "%s = ?" (tabularium-db-sql-name (cdr p))))
                                          pairs " AND "))
                                 (mapcar (lambda (p) (alist-get (car p) row)) pairs))
                              (error 'unknown)))))
            (when (and parent tabularium--db (null hits))
              (format-message "No rows in `%s' match %s"
                              (tabularium-table-label (plist-get fk :schema))
                              (tabularium-complete--scope-description pairs row))))))))

(defun tabularium--scope-violation (value column row)
  "Return why VALUE in COLUMN, a scoped foreign key, does not fit ROW, or nil.
VALUE must name a parent row that agrees with ROW on every scoped
column.  A VALUE naming no parent row at all is left to the foreign key's own
check, which says so in its own words."
  (let* ((fk (tabularium-column-fk column))
         (pairs (and fk (not (tabularium--blank-p value)) (tabularium--fk-scope fk)))
         (parent (and pairs (tabularium--fk-parent fk)))
         (target (and parent (tabularium--fk-target fk))))
    (when (and target tabularium--db)
      (or (tabularium-complete--scope-unset (plist-get column :name) pairs row)
          (let ((found (ignore-errors
                         (tabularium-db-query-single
                          tabularium--db
                          (format "SELECT %s FROM %s WHERE %s = ? LIMIT 1"
                                  (tabularium-db-sql-names (mapcar #'cdr pairs))
                                  (tabularium-db-sql-name (tabularium-schema-table parent))
                                  (tabularium-db-sql-name target))
                          (list value)))))
            (when found
              (let ((mismatch
                     (cl-loop for p in pairs
                              for theirs in found
                              unless (equal (format "%s" (or theirs ""))
                                            (format "%s" (or (alist-get (car p) row) "")))
                              return (list (car p) theirs (alist-get (car p) row)))))
                (when mismatch
                  (format-message "Row %s of `%s' has `%s' %s, not %s"
                                  value (plist-get fk :schema)
                                  (nth 0 mismatch) (nth 1 mismatch) (nth 2 mismatch))))))))))

(defun tabularium--check-scoped-fks (row &optional changed)
  "Signal when a scoped foreign key of ROW names a parent row outside its scope.
ROW is the whole row as it is to be written, an alist.  CHANGED, when
given, is the list of columns being written; a foreign key is checked only
when it, or a column of its scope, is among them."
  (dolist (scoped-fk (tabularium-complete--scoped-fks))
    (let* ((name (nth 0 scoped-fk))
           (pairs (nthcdr 2 scoped-fk))
           (value (alist-get name row)))
      (when (and (not (tabularium--blank-p value))
                 (or (null changed)
                     (memq name changed)
                     (cl-some (lambda (p) (memq (car p) changed)) pairs)))
        (when-let* ((why (tabularium--scope-violation
                          value (tabularium--column-by-name name) row)))
          (tabularium--refuse 'tabularium-invalid-value
                              (list :table (tabularium--current-table)
                                    :column name :value value :reason 'scope)
                              "%s" why))))))

(defun tabularium-complete--fks-out-of-scope (old new)
  "Return the scoped foreign keys put out of scope by NEW, an edit of OLD.
OLD and NEW are whole rows, as alists.  A foreign key is returned, as
\(COLUMN . VALUE), when a column of its scope changed and the foreign key
itself did not: the edit took the row out from under it."
  (let ((out '()))
    (dolist (scoped-fk (tabularium-complete--scoped-fks))
      (let* ((name (nth 0 scoped-fk))
             (pairs (nthcdr 2 scoped-fk))
             (value (alist-get name new)))
        (when (and (not (tabularium--blank-p value))
                   (equal (format "%s" value) (format "%s" (or (alist-get name old) "")))
                   (cl-some (lambda (p)
                              (not (equal (format "%s" (or (alist-get (car p) old) ""))
                                          (format "%s" (or (alist-get (car p) new) "")))))
                            pairs)
                   (tabularium--scope-violation
                    value (tabularium--column-by-name name) new))
          (push (cons name value) out))))
    (nreverse out)))

(defun tabularium--confirm-clearing-fks (old edit)
  "Return EDIT of row OLD, with the foreign keys it puts out of scope cleared.
EDIT is an alist of the columns being written.  A change to a column of
a foreign key's scope takes the row out from under the foreign key, so
the foreign key is cleared with it when the user agrees, and the change
is refused otherwise."
  (let* ((new (append edit (cl-remove-if (lambda (c) (assq (car c) edit)) old)))
         (out-of-scope (tabularium-complete--fks-out-of-scope old new))
         (differs (lambda (column)
                    (not (equal (format "%s" (or (alist-get column old) ""))
                                (format "%s" (or (alist-get column new) "")))))))
    (when out-of-scope
      (let ((moved (delete-dups
                    (cl-loop for scoped-fk in (tabularium-complete--scoped-fks)
                             when (assq (car scoped-fk) out-of-scope)
                             append (cl-loop for p in (nthcdr 2 scoped-fk)
                                             when (funcall differs (car p))
                                             collect (car p)))))
            (quoted (lambda (u) (format-message "`%s' %s" (car u) (cdr u)))))
        (unless (y-or-n-p
                 (format-message "Changing %s takes %s out of scope.  Clear %s? "
                                 (mapconcat (lambda (c) (format-message "`%s'" c))
                                            moved ", ")
                                 (mapconcat quoted out-of-scope ", ")
                                 (if (cdr out-of-scope) "them" "it")))
          (user-error "Canceled"))
        ;; In place of the values the edit carries for them, which a
        ;; form carries for every column.
        (setq edit (append (cl-remove-if (lambda (c) (assq (car c) out-of-scope)) edit)
                           (mapcar (lambda (u) (cons (car u) nil)) out-of-scope)))))
    edit))

(defun tabularium--cell-write-refusal (id column value)
  "Return why COLUMN of row ID may not be set to VALUE, or nil.
For the commands that write one column across many rows, which skip
such a row and say why rather than ask about each: a row's assigned
key does not change, a column that cannot be empty is not emptied, a
scoped foreign key holds to its scope, and a change to a column of a scope
does not take a row out from under its foreign key."
  (cond
   ((tabularium--fixed-key-p column)
    (format-message "`%s' is the row's key, which does not change" column))
   ((and (tabularium--blank-p value)
         (when-let* ((plist (tabularium--column-by-name column)))
           (tabularium--column-required-p plist)))
    (format-message "`%s' cannot be empty" column))
   ((tabularium-complete--scoped-fks)
    (let* ((old (tabularium--get-row-by-id id))
           (new (cons (cons column value) (assq-delete-all column (copy-alist old))))
           (plist (tabularium--column-by-name column)))
      (or (and plist (tabularium--scope-violation value plist new))
          (when-let* ((out-of-scope (tabularium-complete--fks-out-of-scope old new)))
            (format-message "it would take %s out of scope"
                            (mapconcat (lambda (u) (format-message "`%s' %s" (car u) (cdr u)))
                                       out-of-scope ", "))))))))

;;; ** 3.3 Hand Order

(defun tabularium--require-hand-order (what)
  "Signal unless the open table is ordered by hand.
WHAT names the operation, for the message.  Only an order column says
where a row stands; elsewhere rows stand where their data puts them."
  (unless (tabularium--schema-order-column)
    (user-error "`%s' is ordered by its data; declare `:order-column' to %s"
                (tabularium-table-label (tabularium--current-table))
                what)))

(defun tabularium--order-group-of (data)
  "Return the group of the hand order that DATA, a row's values, falls in.
As (COLUMN . VALUE) pairs, one for each column the open table is
ordered within; nil for a table ordered by hand as a whole."
  (mapcar (lambda (g) (cons g (alist-get g data)))
          (tabularium--order-group-columns)))

(defun tabularium--order-group-of-row (id)
  "Return the group of the hand order that row ID falls in, or nil.
As `tabularium--order-group-of' does."
  (and id (tabularium--order-group-columns)
       (tabularium--order-group-of (tabularium--get-row-by-id id))))

(defun tabularium--order-same-group-p (a b)
  "Return non-nil when A and B are one group of the hand order.
Values are compared as text, so the 3 a form holds and the 3 the
database returns are one case."
  (equal (mapcar (lambda (g) (and (not (tabularium--blank-p (cdr g)))
                                  (format "%s" (cdr g))))
                 a)
         (mapcar (lambda (g) (and (not (tabularium--blank-p (cdr g)))
                                  (format "%s" (cdr g))))
                 b)))

(defun tabularium-complete--order-group-where (group)
  "Return (CLAUSE . ARGS) holding a query to the rows of GROUP.
CLAUSE is empty for no group."
  (if (null group)
      (cons "" nil)
    (cons (concat " WHERE "
                  (mapconcat (lambda (g)
                               (if (tabularium--blank-p (cdr g))
                                   (format "%s IS NULL" (tabularium-db-sql-name (car g)))
                                 (format "%s = ?" (tabularium-db-sql-name (car g)))))
                             group " AND "))
          (delq nil (mapcar (lambda (g) (and (not (tabularium--blank-p (cdr g)))
                                             (cdr g)))
                            group)))))

(defun tabularium--hand-order (&optional excluding group)
  "Return the rows of the open table in hand order, as (ID VALUE) lists.
Ordered by the order column, ties broken by key, as the view orders
them by default.  Rows whose ids are in EXCLUDING are left out.  In a
table ordered within groups, the rows of GROUP alone, a list as
`tabularium--order-group-of' returns."
  (let ((order (tabularium-db-sql-name (tabularium--schema-order-column)))
        (key (tabularium-db-sql-name (tabularium--primary-key-name)))
        (where (tabularium-complete--order-group-where group)))
    (cl-remove-if (lambda (r) (member (car r) excluding))
                  (tabularium-db-query
                   tabularium--db
                   (format "SELECT %s, %s FROM %s%s ORDER BY %s ASC, %s ASC"
                           key order (tabularium-db-sql-name (tabularium-schema-table))
                           (car where) order key)
                   (cdr where)))))

(defun tabularium--order-after-last (&optional group)
  "Return the order value that places a new row after the last.
The last of GROUP, in a table ordered within groups."
  (let* ((where (tabularium-complete--order-group-where group))
         (top (tabularium-db-query-scalar
               tabularium--db
               (format "SELECT MAX(%s) FROM %s%s"
                       (tabularium-db-sql-name (tabularium--schema-order-column))
                       (tabularium-db-sql-name (tabularium-schema-table))
                       (car where))
               (cdr where))))
    (+ (if (numberp top) top 0) 10)))

(defun tabularium--order-fill-blanks ()
  "Number the rows of the open table that have no order value.
In a table ordered by hand, each group holding such a row, or the
table as a whole without groups, is numbered again by tens in the
order it shows: the rows without a value first, as an ascending order
puts them, then the others by their values, each by key within.
Written without an undo entry, as other upkeep of a table is.  Returns
the number of rows given a value."
  (let ((order (tabularium--schema-order-column))
        (filled 0))
    (when order
      (let* ((table (tabularium-db-sql-name (tabularium-schema-table)))
             (groups (tabularium--order-group-columns))
             (blank (let ((order (tabularium-db-sql-name order)))
                      (format "(%s IS NULL OR %s = '')" order order)))
             (found (tabularium-db-query
                     tabularium--db
                     (format "SELECT DISTINCT %s FROM %s WHERE %s"
                             (if groups (tabularium-db-sql-names groups) "1")
                             table blank))))
        (when found
          (tabularium-db-with-transaction tabularium--db
            (dolist (values found)
              (let* ((group (and groups (cl-mapcar #'cons groups values)))
                     (rows (cl-stable-sort
                            (tabularium--hand-order nil group)
                            (lambda (a b) (and (tabularium--blank-p (cadr a))
                                               (not (tabularium--blank-p (cadr b))))))))
                (cl-incf filled (cl-count-if (lambda (r) (tabularium--blank-p (cadr r))) rows))
                (tabularium--order-renumber rows)))))))
    filled))

(defun tabularium--order-regrouped (old edits)
  "Return EDITS, placing the row after the last of the group it joins.
OLD is the row's values before the change, and EDITS the values
changed, both alists.  In a table ordered within groups, a row moved to
another group kept its order value, which placed it nowhere in
particular among the rows of that group, beside one of them or between
two; it goes after their last instead, as a row entered there does.
EDITS that give the row an order value of its own are left as they
are; a form gives every column, and an unchanged one is no such value."
  (let* ((order (tabularium--schema-order-column))
         (text (lambda (v) (and (not (tabularium--blank-p v)) (format "%s" v))))
         (given (and order (assq order edits)))
         (to (and order (tabularium--order-group-columns)
                  (tabularium--order-group-of (append edits old)))))
    (if (and to
             (or (null given)
                 (equal (funcall text (cdr given))
                        (funcall text (alist-get order old))))
             (not (tabularium--order-same-group-p (tabularium--order-group-of old) to)))
        (cons (cons order (tabularium--order-after-last to))
              (assq-delete-all order (copy-alist edits)))
      edits)))

(defun tabularium--write-cell (id column value old)
  "Write VALUE into COLUMN of row ID, where it was OLD; return the undo entries.
For the commands that write one column across many rows.  A row
written into another group of the hand order goes after the last of
that group, as `tabularium--order-regrouped' places it."
  (let* ((row (and (memq column (tabularium--order-group-columns))
                   (tabularium--get-row-by-id id)))
         (changes (if row
                      (tabularium--order-regrouped row (list (cons column value)))
                    (list (cons column value)))))
    (tabularium-db-update tabularium--db (tabularium-schema-table)
                          (tabularium--write-ready changes)
                          (tabularium--primary-key-name) id)
    (mapcar (lambda (c)
              (list :type 'update :row id :column (car c)
                    :old (if (eq (car c) column) old (alist-get (car c) row))
                    :new (cdr c)))
            changes)))

(defun tabularium--order-set (id old new)
  "Set the order value of row ID from OLD to NEW, returning the undo entry."
  (let ((order (tabularium--schema-order-column)))
    (tabularium-db-update tabularium--db (tabularium-schema-table)
                          (list (cons order new))
                          (tabularium--primary-key-name) id)
    (list :type 'update :row id :column order :old old :new new)))

(defun tabularium--order-slots (count before &optional excluding group)
  "Make room for COUNT rows before row BEFORE, and return their order values.
BEFORE is a row id, or nil to place the rows after the last.  Rows
whose ids are in EXCLUDING are left out of the order, as rows being
moved are.  In a table ordered within groups, the order is that of
GROUP, or of BEFORE's group when GROUP is not given.

Returns (VALUES . OPS).  The values fall between the neighbors when
the gap allows; when it does not, the order column alone is renumbered
in steps of ten, and OPS undo the renumbering."
  (let* ((group (or group (tabularium--order-group-of-row before)))
         (rows (tabularium--hand-order excluding group))
         (idx (and before (cl-position before rows :key #'car :test #'equal)))
         (values (delq nil (mapcar (lambda (r) (and (numberp (cadr r)) (cadr r))) rows))))
    (cond
     ((null idx)
      (let ((top (if values (apply #'max values) 0)))
        (cons (number-sequence (+ top 10) (+ top (* 10 count)) 10) nil)))
     (t
      (let* ((next (cadr (nth idx rows)))
             (prev (cond ((> idx 0) (cadr (nth (1- idx) rows)))
                         ((numberp next) (- next (* 10 (1+ count)))))))
        (if (and (numberp next) (numberp prev) (> (- next prev) count))
            (let ((step (/ (- next prev) (1+ count))))
              (cons (cl-loop for i from 1 to count collect (+ prev (* i step)))
                    nil))
          (tabularium--order-renumber rows idx count)))))))

(defun tabularium--order-renumber (rows &optional gap-at count)
  "Renumber ROWS by tens, writing only their order column.
ROWS are (ID VALUE) lists in hand order.  COUNT values are left free
before the row at index GAP-AT, for rows about to be placed there.
Returns (FREE . OPS): the values left free, and the undo entries for
the values that changed."
  (let ((value 0) (free '()) (ops '()))
    (cl-loop for r in rows
             for i from 0
             do (when (eql i gap-at)
                  (dotimes (_ count)
                    (setq value (+ value 10))
                    (push value free)))
             (setq value (+ value 10))
             (unless (equal (cadr r) value)
               (push (tabularium--order-set (car r) (cadr r) value) ops)))
    (cons (nreverse free) (nreverse ops))))

;;; * 4 Provide

(provide 'tabularium-complete)

;;; tabularium-complete.el ends here
