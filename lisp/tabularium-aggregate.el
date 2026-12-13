;;; tabularium-aggregate.el --- Counts and aggregates for Tabularium  -*- lexical-binding: t; -*-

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

;; Counting rows that answer a description, and aggregating the
;; values of a column.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-complete)
(require 'tabularium-wizard)
(require 'tabularium-registry)
(require 'tabularium-import)
(require 'tabularium-filter)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--leading-columns "tabularium-edit")
(declare-function tabularium--view-column-visible-p "tabularium-view")
(declare-function tabularium--view-ordered-visible-columns "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-aggregate--summary-column)
(defvar tabularium-aggregate--summary-show-all-values)
(defvar tabularium-summary-mode-map)

;;; * 1 Counting Rows

;; The count commands mirror the filter and highlight rule types---
;; substring, exact, regexp, numeric, datetime, unique, duplicate---
;; and differ from them only in reporting rather than acting.  Each has
;; a capitalized variant that counts within the current view instead of
;; the whole table, the same lowercase/uppercase split the fill and
;; export families use.

(defun tabularium-aggregate--count-typed-columns (pred label)
  "Prompt for a column subset restricted by PRED, described by LABEL.
PRED takes a column plist, and LABEL is lowercase, as \"numeric\".  A
column computed in Emacs Lisp is not offered, since the count is taken
in SQL.  Returns a list of column-name strings; the `<<ALL>>' sentinel
or an empty answer means every eligible column."
  (let* ((sql (tabularium--filterable-column-names))
         (names (cl-remove-if
                 (lambda (name) (or (not (member name sql))
                                    (tabularium--hidden-made-key-p name)))
                 (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                         (cl-remove-if-not pred (tabularium--schema-columns)))))
         (selected (progn
                     (unless names
                       (user-error "This table has no %s columns" label))
                     (tabularium--complete-columns
                      (format "%s columns [<<ALL>>, or comma-separated]: "
                              (upcase-initials label))
                      (cons "<<ALL>>" names) nil t nil nil "<<ALL>>"))))
    (if (or (null selected) (member "<<ALL>>" selected)) names selected)))

(defun tabularium-aggregate--count-numeric-args ()
  "Read the columns, comparison, and operands of a numeric count."
  (let* ((columns (tabularium-aggregate--count-typed-columns
                   #'tabularium--numeric-column-p "numeric"))
         (choice (completing-read
                  "Comparison: "
                  (append '(">" ">=" "<" "<=" "=" "!=")
                          (tabularium--interval-choices))
                  nil t))
         (interval (tabularium--interval-op choice))
         (value (if interval (read-string "From: ")
                  (read-string (format "Value %s " choice))))
         (value2 (when interval (read-string "To: "))))
    (list columns (or interval (intern choice)) value value2)))

(defun tabularium-aggregate--count-datetime-args ()
  "Read the columns, comparison, and operands of a chronological count."
  (let* ((columns (tabularium-aggregate--count-typed-columns
                   (lambda (f) (memq (plist-get f :type) '(date time datetime)))
                   "date or time"))
         (type (tabularium--datetime-column-type columns))
         (hint (tabularium--datetime-format-hint type))
         (choice (completing-read
                  "Comparison: "
                  (append '("before" "after" "exact")
                          (tabularium--interval-choices))
                  nil t))
         (interval (tabularium--interval-op choice))
         (op (or interval
                 (pcase choice ("before" 'before) ("after" 'after) (_ '=))))
         (value (tabularium--wizard-read-validated
                 (format "%s [%s]: " (if interval "From" "Value") hint) type))
         (value2 (when interval
                   (tabularium--wizard-read-validated
                    (format "To [%s]: " hint) type))))
    (list columns op value value2)))

(defun tabularium-aggregate--count-rows (columns op value &optional value2 visible)
  "Return the number of rows where COLUMNS satisfy OP against VALUE.
COLUMNS is a list of column-name strings; the per-column conditions are
joined with OR, so a row counts once however many of its columns
match.  VALUE2 is the upper bound of an interval comparison.  With
VISIBLE non-nil the active filter is applied as well, which is what
makes the capitalized variants count what is on screen rather than
what is in the table.  A regular expression is matched in Emacs, as a
regexp filter is, since SQLite has no operator for it."
  (tabularium--ensure-db)
  ;; Counting reads values, and a SQL-computed column has values---so
  ;; the default set is what can be queried, not only what is stored.
  ;; An Emacs Lisp computed column has no SQL form and stays out.
  (let* ((search-columns (or columns
                             (cl-remove-if #'tabularium--hidden-made-key-p
                                           (tabularium--filterable-column-names))))
         (filter (and visible (tabularium--row-filter-clause)))
         (table (tabularium-db-sql-name (tabularium-schema-table))))
    (if (eq op 'regexp)
        (let ((rows (tabularium-db-query
                     tabularium--db
                     (format "SELECT %s FROM %s%s"
                             (mapconcat #'tabularium--column-sql-ref search-columns ", ")
                             table (if filter (format " WHERE %s" filter) ""))))
              (case-fold-search (not tabularium-case-sensitive)))
          (cl-count-if (lambda (row)
                         (cl-some (lambda (v) (and v (string-match-p value (format "%s" v))))
                                  row))
                       rows))
      (let* ((conditions (mapcar (lambda (f)
                                   (tabularium--filter-column-condition
                                    f op value value2))
                                 search-columns))
             (rule (format "(%s)" (string-join conditions " OR ")))
             (where (if filter (format "%s AND (%s)" rule filter) rule)))
        (or (caar (tabularium-db-query
                   tabularium--db
                   (format "SELECT COUNT(*) FROM %s WHERE %s" table where)))
            0)))))

(defun tabularium-aggregate--count-report (label columns op value &optional value2 visible)
  "Count rows matching and report the total.
LABEL names the rule type in the message; COLUMNS, OP, VALUE, VALUE2,
and VISIBLE are passed to `tabularium-aggregate--count-rows'."
  (let ((n (tabularium-aggregate--count-rows columns op value value2 visible)))
    (message "%s%s: %d row%s%s"
             label (if visible " (visible)" "")
             n (if (= n 1) "" "s")
             (if columns
                 (format " (in %s)" (tabularium--format-column-names
                                     (mapcar #'tabularium--column-label columns)))
               ""))
    n))

(defun tabularium-aggregate--count-read-args (&optional prompt)
  "Read a search value and a column set for a count command.
PROMPT defaults to a generic one.  Returns (VALUE COLUMNS)."
  (let ((value (read-string (or prompt "Count value: ")
                            nil 'tabularium-search-history))
        (columns (tabularium--column-crm 'sql)))
    (list value columns)))

;;;###autoload (autoload 'tabularium-count-substring "tabularium" nil t)
(defun tabularium-count-substring (value &optional columns visible)
  "Count rows where VALUE appears in COLUMNS.
COLUMNS nil means every stored column.  With VISIBLE non-nil, counts
only rows the active filter admits.  Matching honors
`tabularium-case-sensitive'."
  (interactive (tabularium-aggregate--count-read-args "Count rows containing: "))
  (tabularium-aggregate--count-report "Containing" columns nil value nil visible))

;;;###autoload (autoload 'tabularium-count-visible-substring "tabularium" nil t)
(defun tabularium-count-visible-substring (value &optional columns)
  "Count rows in the current view where VALUE appears in COLUMNS."
  (interactive (tabularium-aggregate--count-read-args
                "Count visible rows containing: "))
  (tabularium-count-substring value columns t))

;;;###autoload (autoload 'tabularium-count-exact "tabularium" nil t)
(defun tabularium-count-exact (value &optional columns visible)
  "Count rows where COLUMNS equal VALUE exactly, in view if VISIBLE."
  (interactive (tabularium-aggregate--count-read-args "Count rows equal to: "))
  (tabularium-aggregate--count-report "Equal to" columns '= value nil visible))

;;;###autoload (autoload 'tabularium-count-visible-exact "tabularium" nil t)
(defun tabularium-count-visible-exact (value &optional columns)
  "Count rows in the current view where COLUMNS equal VALUE exactly."
  (interactive (tabularium-aggregate--count-read-args
                "Count visible rows equal to: "))
  (tabularium-count-exact value columns t))

;;;###autoload (autoload 'tabularium-count-regexp "tabularium" nil t)
(defun tabularium-count-regexp (pattern &optional columns visible)
  "Count rows whose COLUMNS match the regexp PATTERN, in view if VISIBLE."
  (interactive (tabularium-aggregate--count-read-args "Count rows matching regexp: "))
  (tabularium-aggregate--count-report "Matching" columns 'regexp pattern nil visible))

;;;###autoload (autoload 'tabularium-count-visible-regexp "tabularium" nil t)
(defun tabularium-count-visible-regexp (pattern &optional columns)
  "Count rows in the current view whose COLUMNS match the regexp PATTERN."
  (interactive (tabularium-aggregate--count-read-args
                "Count visible rows matching regexp: "))
  (tabularium-count-regexp pattern columns t))

;;;###autoload (autoload 'tabularium-count-numeric "tabularium" nil t)
(defun tabularium-count-numeric (columns op value &optional value2 visible)
  "Count rows where COLUMNS satisfy the numeric comparison OP against VALUE.
Only the rows in view, with VISIBLE.
VALUE2 is the upper bound when OP is one of the interval comparisons."
  (interactive (tabularium-aggregate--count-numeric-args))
  (tabularium-aggregate--count-report "Numeric match" columns op value value2 visible))

;;;###autoload (autoload 'tabularium-count-visible-numeric "tabularium" nil t)
(defun tabularium-count-visible-numeric (columns op value &optional value2)
  "Count rows in the current view whose COLUMNS satisfy OP against VALUE.
VALUE2 is the upper bound of an interval comparison."
  (interactive (tabularium-aggregate--count-numeric-args))
  (tabularium-count-numeric columns op value value2 t))

;;;###autoload (autoload 'tabularium-count-datetime "tabularium" nil t)
(defun tabularium-count-datetime (columns op value &optional value2 visible)
  "Count rows where COLUMNS satisfy the chronological comparison OP.
VALUE, and VALUE2 for an interval, are its operands; only the rows in
view, with VISIBLE."
  (interactive (tabularium-aggregate--count-datetime-args))
  (tabularium-aggregate--count-report "Chronological match" columns op value value2 visible))

;;;###autoload (autoload 'tabularium-count-visible-datetime "tabularium" nil t)
(defun tabularium-count-visible-datetime (columns op value &optional value2)
  "Count rows in the current view whose COLUMNS satisfy OP against VALUE.
VALUE2 is the upper bound of an interval comparison."
  (interactive (tabularium-aggregate--count-datetime-args))
  (tabularium-count-datetime columns op value value2 t))

;;;###autoload (autoload 'tabularium-count-unique "tabularium" nil t)
(defun tabularium-count-unique (&optional columns visible)
  "Count rows whose value in COLUMNS occurs exactly once, in view if VISIBLE."
  (interactive (list (tabularium--column-crm 'sql)))
  (tabularium-aggregate--count-report "Unique" columns 'unique nil nil visible))

;;;###autoload (autoload 'tabularium-count-visible-unique "tabularium" nil t)
(defun tabularium-count-visible-unique (&optional columns)
  "Count rows in the current view whose value in COLUMNS occurs once."
  (interactive (list (tabularium--column-crm 'sql)))
  (tabularium-count-unique columns t))

;;;###autoload (autoload 'tabularium-count-duplicate "tabularium" nil t)
(defun tabularium-count-duplicate (&optional columns visible)
  "Count rows whose value in COLUMNS occurs more than once, in view if VISIBLE."
  (interactive (list (tabularium--column-crm 'sql)))
  (tabularium-aggregate--count-report "Duplicate" columns 'duplicate nil nil visible))

;;;###autoload (autoload 'tabularium-count-visible-duplicate "tabularium" nil t)
(defun tabularium-count-visible-duplicate (&optional columns)
  "Count rows in the current view whose value in COLUMNS repeats."
  (interactive (list (tabularium--column-crm 'sql)))
  (tabularium-count-duplicate columns t))

;;;###autoload (autoload 'tabularium-count-tally "tabularium" nil t)
(defun tabularium-count-tally ()
  "Report the number of rows and columns in the table."
  (interactive)
  (tabularium--ensure-db)
  (let ((rows (or (caar (tabularium-db-query
                         tabularium--db
                         (format "SELECT COUNT(*) FROM %s"
                                 (tabularium-db-sql-name (tabularium-schema-table)))))
                  0))
        (cols (length (tabularium--schema-columns))))
    (message "%d row%s, %d column%s"
             rows (if (= rows 1) "" "s")
             cols (if (= cols 1) "" "s"))))

;;;###autoload (autoload 'tabularium-count-visible-tally "tabularium" nil t)
(defun tabularium-count-visible-tally ()
  "Report the number of rows and columns currently shown."
  (interactive)
  (let ((rows (length tabulated-list-entries))
        (cols (length (cl-remove-if-not #'tabularium--view-column-visible-p
                                        (tabularium--schema-columns)))))
    (message "%d row%s, %d column%s (visible)"
             rows (if (= rows 1) "" "s")
             cols (if (= cols 1) "" "s"))))

;;; * 2 Statistics

(defun tabularium-aggregate--read-column (prompt names)
  "Read one of the columns NAMES with PROMPT, and return its name.
PROMPT is a question without its colon.  The column at point is the
default where it is one of NAMES; an empty answer with no default is
refused, since it names no column."
  (let* ((names (cl-remove-if #'tabularium--hidden-made-key-p names))
         (here (tabularium--column-name-at-point))
         (default (and here (member (symbol-name here) names)
                       (symbol-name here)))
         (name (tabularium--complete-column
                (format-prompt prompt (and default
                                           (tabularium--column-label default)))
                names nil t nil nil default)))
    (if (string-empty-p name)
        (user-error "No column chosen")
      name)))

;;;###autoload (autoload 'tabularium-aggregate-sum "tabularium" nil t)
(defun tabularium-aggregate-sum (column &optional filter-column filter-value)
  "Calculate sum of COLUMN values.
Optionally filter by FILTER-COLUMN matching FILTER-VALUE."
  (interactive
   (let* ((numeric-columns (cl-remove-if-not
                            (lambda (f)
                              (tabularium--numeric-column-p f))
                            (tabularium--schema-columns)))
          (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                numeric-columns))
          (column (tabularium-aggregate--read-column "Sum column" column-names)))
     (if current-prefix-arg
         (let* ((all-columns (tabularium--stored-column-names))
                (filter-column (tabularium-aggregate--read-column
                                "Filter by column" all-columns))
                (candidates (tabularium--get-historical-values filter-column))
                (filter-value (completing-read "Filter value: " candidates)))
           (list column filter-column filter-value))
       (list column nil nil))))
  (tabularium--ensure-db)
  (let* ((where (if (and filter-column filter-value (not (string-empty-p filter-value)))
                    (format "WHERE %s" (tabularium-db-build-like-clause
                                        (tabularium-db-sql-name filter-column)
                                        filter-value tabularium-case-sensitive))
                  ""))
         (sql (format "SELECT SUM(%s) FROM %s %s" (tabularium-db-sql-name column)
                      (tabularium-db-sql-name (tabularium-schema-table)) where))
         (result (caar (tabularium-db-query tabularium--db sql))))
    (if (and filter-column filter-value (not (string-empty-p filter-value)))
        (message "Sum of %s (where %s contains %s): %s"
                 (tabularium--column-label column)
                 (tabularium--column-label filter-column) filter-value (or result 0))
      (message "Sum of %s: %s" (tabularium--column-label column) (or result 0)))))

;;;###autoload (autoload 'tabularium-aggregate-min-max "tabularium" nil t)
(defun tabularium-aggregate-min-max (column &optional filter-column filter-value)
  "Show minimum and maximum values of COLUMN.
Optionally filter by FILTER-COLUMN matching FILTER-VALUE."
  (interactive
   (let* ((numeric-columns (cl-remove-if-not
                            (lambda (f)
                              (tabularium--numeric-column-p f))
                            (tabularium--schema-columns)))
          (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                numeric-columns))
          (column (tabularium-aggregate--read-column "Min/Max column" column-names)))
     (if current-prefix-arg
         (let* ((all-columns (tabularium--stored-column-names))
                (filter-column (tabularium-aggregate--read-column
                                "Filter by column" all-columns))
                (candidates (tabularium--get-historical-values filter-column))
                (filter-value (completing-read "Filter value: " candidates)))
           (list column filter-column filter-value))
       (list column nil nil))))
  (tabularium--ensure-db)
  (let* ((where (if (and filter-column filter-value (not (string-empty-p filter-value)))
                    (format "WHERE %s" (tabularium-db-build-like-clause
                                        (tabularium-db-sql-name filter-column)
                                        filter-value tabularium-case-sensitive))
                  ""))
         (sql (format "SELECT MIN(%s), MAX(%s) FROM %s %s"
                      (tabularium-db-sql-name column) (tabularium-db-sql-name column)
                      (tabularium-db-sql-name (tabularium-schema-table)) where))
         (result (car (tabularium-db-query tabularium--db sql)))
         (min-val (car result))
         (max-val (cadr result)))
    (if (and filter-column filter-value (not (string-empty-p filter-value)))
        (message "%s (where %s contains %s): min = %s, max = %s"
                 (tabularium--column-label column)
                 (tabularium--column-label filter-column) filter-value
                 (or min-val "N/A") (or max-val "N/A"))
      (message "%s: min = %s, max = %s" (tabularium--column-label column)
               (or min-val "N/A") (or max-val "N/A")))))

(defun tabularium-aggregate--get-numeric-values (column &optional filter-column filter-value)
  "Get all numeric values for COLUMN as a list sorted ascending.
Optionally filter by FILTER-COLUMN matching FILTER-VALUE.

Two things this has to get right, and did not:

Empty cells are excluded in SQL as well as null ones.  SQLite stores
every type in a TEXT-affinity column happily, so a blank reads back as
the empty string rather than NULL, and the first `cl-reduce' over the
result then failed with a `wrong-type-argument'.

Ordering is numeric.  `ORDER BY' on a column SQLite treats as text
sorts \"1922\" before \"-700\", which would have silently corrupted the
minimum, the maximum, and every percentile---a wrong answer rather
than an error, and so the worse of the two faults.

Values that still are not numbers are dropped in Lisp, since a column
of mixed content should yield statistics over the numbers it holds
rather than refuse or miscount."
  (tabularium--ensure-db)
  ;; A computed column is an expression, not a column: referring to it
  ;; by name would be a SQL error, and one computed in Emacs Lisp has
  ;; no SQL form at all.
  (let* ((ref (or (tabularium--column-sql-ref column)
                  (user-error
                   "Column `%s' is computed in Emacs Lisp; statistics need a stored or SQL-computed column"
                   (tabularium--column-label column))))
         (present (format "%s IS NOT NULL AND %s != ''" ref ref))
         (where (if (and filter-column filter-value
                         (not (string-empty-p filter-value)))
                    (format "WHERE %s AND %s"
                            (tabularium-db-build-like-clause
                             (tabularium-db-sql-name filter-column)
                             filter-value tabularium-case-sensitive)
                            present)
                  (format "WHERE %s" present)))
         (sql (format "SELECT %s FROM %s %s ORDER BY CAST(%s AS REAL) ASC"
                      ref (tabularium-db-sql-name (tabularium-schema-table)) where ref))
         (results (tabularium-db-query tabularium--db sql)))
    (delq nil
          (mapcar (lambda (row)
                    (let ((v (car row)))
                      (cond
                       ((numberp v) v)
                       ((and (stringp v)
                             (string-match-p
                              "\\`[ \t]*-?[0-9]+\\(\\.[0-9]+\\)?[ \t]*\\'" v))
                        (string-to-number v))
                       (t nil))))
                  results))))

(defun tabularium-aggregate--calculate-percentile (sorted-values percentile)
  "Calculate PERCENTILE (0-100) from SORTED-VALUES list."
  (when sorted-values
    (let* ((n (length sorted-values))
           (rank (/ (* percentile (1- n)) 100.0))
           (lower-idx (floor rank))
           (upper-idx (ceiling rank))
           (fraction (- rank lower-idx)))
      (if (= lower-idx upper-idx)
          (float (nth lower-idx sorted-values))
        (+ (* (- 1 fraction) (nth lower-idx sorted-values))
           (* fraction (nth upper-idx sorted-values)))))))

(defun tabularium-aggregate--calculate-std-dev (values mean)
  "Calculate the sample standard deviation of VALUES given MEAN.
The divisor is coerced to a float: with integer VALUES and an integer
MEAN the sum of squared deviations is an integer too, and integer
division would silently truncate the variance before the square root."
  (when (> (length values) 1)
    (let* ((n (length values))
           (sum-sq-diff (cl-reduce #'+
                                   (mapcar (lambda (v)
                                             (expt (- v mean) 2))
                                           values))))
      (sqrt (/ sum-sq-diff (float (1- n)))))))  ; the sample deviation, over n - 1

;;;###autoload (autoload 'tabularium-aggregate-mean-sd "tabularium" nil t)
(defun tabularium-aggregate-mean-sd (column &optional filter-column filter-value)
  "Show mean ± standard deviation for COLUMN.
Optionally filter by FILTER-COLUMN matching FILTER-VALUE."
  (interactive
   (let* ((numeric-columns (cl-remove-if-not
                            (lambda (f)
                              (tabularium--numeric-column-p f))
                            (tabularium--schema-columns)))
          (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                numeric-columns))
          (column (tabularium-aggregate--read-column "Mean ± SD column" column-names)))
     (if current-prefix-arg
         (let* ((all-columns (tabularium--stored-column-names))
                (filter-column (tabularium-aggregate--read-column
                                "Filter by column" all-columns))
                (candidates (tabularium--get-historical-values filter-column))
                (filter-value (completing-read "Filter value: " candidates)))
           (list column filter-column filter-value))
       (list column nil nil))))
  (let* ((values (tabularium-aggregate--get-numeric-values column filter-column filter-value))
         (n (length values)))
    (if (< n 2)
        (message "Mean ± SD needs at least two values; %d given" n)
      (let* ((mean (/ (cl-reduce #'+ values) (float n)))
             (sd (tabularium-aggregate--calculate-std-dev values mean))
             (filter-info (if (and filter-column filter-value (not (string-empty-p filter-value)))
                              (format " (where %s ≈ %s)"
                                      (tabularium--column-label filter-column)
                                      filter-value)
                            "")))
        (message "%s%s: %.2f ± %.2f (n = %d)"
                 (tabularium--column-label column) filter-info mean sd n)))))

;;;###autoload (autoload 'tabularium-aggregate-median-iqr "tabularium" nil t)
(defun tabularium-aggregate-median-iqr (column &optional filter-column filter-value)
  "Show median [Q1, Q3] (interquartile range) for COLUMN.
Optionally filter by FILTER-COLUMN matching FILTER-VALUE."
  (interactive
   (let* ((numeric-columns (cl-remove-if-not
                            (lambda (f)
                              (tabularium--numeric-column-p f))
                            (tabularium--schema-columns)))
          (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                numeric-columns))
          (column (tabularium-aggregate--read-column "Median [Q1, Q3] column" column-names)))
     (if current-prefix-arg
         (let* ((all-columns (tabularium--stored-column-names))
                (filter-column (tabularium-aggregate--read-column
                                "Filter by column" all-columns))
                (candidates (tabularium--get-historical-values filter-column))
                (filter-value (completing-read "Filter value: " candidates)))
           (list column filter-column filter-value))
       (list column nil nil))))
  (let* ((values (tabularium-aggregate--get-numeric-values column filter-column filter-value))
         (n (length values)))
    (if (< n 1)
        (message "No values found for %s" (tabularium--column-label column))
      (let* ((q1 (tabularium-aggregate--calculate-percentile values 25))
             (median (tabularium-aggregate--calculate-percentile values 50))
             (q3 (tabularium-aggregate--calculate-percentile values 75))
             (filter-info (if (and filter-column filter-value (not (string-empty-p filter-value)))
                              (format " (where %s ≈ %s)"
                                      (tabularium--column-label filter-column)
                                      filter-value)
                            "")))
        (message "%s%s: %.2f [%.2f, %.2f] (n = %d)"
                 (tabularium--column-label column) filter-info median q1 q3 n)))))

;;; ** 2.1 Statistics of Visible Rows

;;;###autoload (autoload 'tabularium-aggregate-visible-sum "tabularium" nil t)
(defun tabularium-aggregate-visible-sum ()
  "Calculate sum of a numeric column for currently visible rows."
  (interactive)
  (pcase-let* ((`(,label ,column-idx ,_type) (tabularium-aggregate--visible-numeric-column))
               (sum 0)
               (max-decimals 0))
    (dolist (row tabulated-list-entries)
      (let* ((row (cadr row))
             (val-str (substring-no-properties (format "%s" (aref row column-idx))))
             (val (string-to-number val-str))
             (dot-pos (string-match "\\." val-str))
             (decimals (if dot-pos (- (length val-str) dot-pos 1) 0)))
        (setq max-decimals (max max-decimals decimals))
        (setq sum (+ sum val))))
    (message "Sum of %s (visible): %s" label
             (if (> max-decimals 0)
                 (format (format "%%.%df" max-decimals) sum)
               (format "%d" (round sum))))))

(defun tabularium-aggregate--visible-numeric-column ()
  "Prompt for a visible numeric column.
Returns (LABEL COLUMN-IDX COLUMN-TYPE), where LABEL names the column
in messages, and COLUMN-IDX is the
column's place in a row as the view draws it: among the columns shown,
in the order shown, past the freeze indicator and the ordinal."
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let* ((visible (tabularium--view-ordered-visible-columns))
         (numeric-columns (cl-remove-if-not #'tabularium--numeric-column-p visible))
         (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) numeric-columns))
         (name (tabularium-aggregate--read-column "Column" column-names))
         (column (cl-find-if (lambda (f) (string= (symbol-name (plist-get f :name)) name))
                             numeric-columns))
         (column-idx (+ (tabularium--leading-columns)
                        (cl-position column visible))))
    (list (tabularium--column-label column) column-idx (plist-get column :type))))

(defun tabularium-aggregate--visible-column-values (column-idx)
  "Extract numeric values from visible rows at COLUMN-IDX."
  (let ((vals '()))
    (dolist (row tabulated-list-entries)
      (let* ((val-str (substring-no-properties (format "%s" (aref (cadr row) column-idx))))
             (val (and (not (string-empty-p val-str))
                       (string-to-number val-str))))
        (when (and val (not (zerop val))
                   (not (string-empty-p val-str)))
          (push val vals))
        (when (and (not (string-empty-p val-str))
                   (zerop (string-to-number val-str))
                   (string-match-p "^0" val-str))
          (push 0 vals))))
    (sort vals #'<)))

;;;###autoload (autoload 'tabularium-aggregate-visible-min-max "tabularium" nil t)
(defun tabularium-aggregate-visible-min-max ()
  "Show min and max of a numeric column for visible rows."
  (interactive)
  (pcase-let ((`(,name ,idx ,_type) (tabularium-aggregate--visible-numeric-column)))
    (let ((vals (tabularium-aggregate--visible-column-values idx)))
      (if vals
          (message "%s (visible): min = %s, max = %s"
                   name (car vals) (car (last vals)))
        (message "%s (visible): no numeric values" name)))))

;;;###autoload (autoload 'tabularium-aggregate-visible-mean-sd "tabularium" nil t)
(defun tabularium-aggregate-visible-mean-sd ()
  "Show mean ± SD of a numeric column for visible rows."
  (interactive)
  (pcase-let ((`(,name ,idx ,_type) (tabularium-aggregate--visible-numeric-column)))
    (let ((vals (tabularium-aggregate--visible-column-values idx)))
      (if (< (length vals) 2)
          (message "%s (visible): at least two values are needed" name)
        (let* ((n (length vals))
               (mean (/ (apply #'+ vals) (float n)))
               (sq-diffs (mapcar (lambda (v) (expt (- v mean) 2)) vals))
               (sd (sqrt (/ (apply #'+ sq-diffs) (float (1- n))))))
          (message "%s (visible): %.2f ± %.2f (n = %d)" name mean sd n))))))

;;;###autoload (autoload 'tabularium-aggregate-visible-median-iqr "tabularium" nil t)
(defun tabularium-aggregate-visible-median-iqr ()
  "Show median [Q1, Q3] of a numeric column for visible rows."
  (interactive)
  (pcase-let ((`(,name ,idx ,_type) (tabularium-aggregate--visible-numeric-column)))
    (let ((vals (tabularium-aggregate--visible-column-values idx)))
      (if (null vals)
          (message "%s (visible): no numeric values" name)
        (let* ((n (length vals))
               (median (tabularium-aggregate--calculate-percentile vals 50))
               (q1 (tabularium-aggregate--calculate-percentile vals 25))
               (q3 (tabularium-aggregate--calculate-percentile vals 75)))
          (message "%s (visible): %.2f [%.2f, %.2f] (n = %d)"
                   name median q1 q3 n))))))

;;; * 3 Column Summary

(defvar tabularium-aggregate--summary-force-all-values nil
  "Bound while rendering to force the whole frequency table.
The renderer builds the buffer from scratch and `tabularium-summary-mode'
clears buffer-local variables on the way, so the preference is carried
in dynamically and written back to the fresh buffer afterward.")

;;;###autoload (autoload 'tabularium-aggregate-column-summary "tabularium" nil t)
(defun tabularium-aggregate-column-summary (column)
  "Show a comprehensive summary of COLUMN.
Adapts output based on column type: numeric columns get
descriptive statistics (mean, median, SD, IQR, range) while
all columns get metadata, null counts, unique value counts,
and a frequency table (all values if ≤20 unique, otherwise
top 10 and bottom 5; `tabularium-summary-values' toggles the
whole list on)."
  (interactive
   ;; The columns that can be summarized: the stored ones, and those
   ;; computed in SQL, whose expressions the queries can use.
   (let ((column-names (tabularium--filterable-column-names)))
     (list (tabularium-aggregate--read-column "Column summary" column-names))))
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (column-spec (cl-find column (tabularium--schema-columns)
                               :key (lambda (f) (symbol-name (plist-get f :name)))
                               :test #'string=))
         (column-type (or (and column-spec (plist-get column-spec :type)) 'text))
         (numericp (and column-spec (tabularium--numeric-column-p column-spec)))
         ;; A computed column is an expression; naming it would be a SQL
         ;; error, and one computed in Emacs Lisp has no SQL form.
         (ref (or (tabularium--column-sql-ref column)
                  (user-error
                   "Column `%s' is computed in Emacs Lisp; a summary needs a stored or SQL-computed column"
                   (tabularium--column-label column))))
         (total-rows (caar (tabularium-db-query
                            tabularium--db
                            (format "SELECT COUNT(*) FROM %s"
                                    (tabularium-db-sql-name (tabularium-schema-table))))))
         (non-null (caar (tabularium-db-query
                          tabularium--db
                          (format "SELECT COUNT(%s) FROM %s WHERE %s IS NOT NULL AND %s != ''"
                                  ref (tabularium-db-sql-name (tabularium-schema-table))
                                  ref ref))))
         (null-count (- total-rows non-null))
         (unique-count (caar (tabularium-db-query
                              tabularium--db
                              (format "SELECT COUNT(DISTINCT %s) FROM %s WHERE %s IS NOT NULL AND %s != ''"
                                      ref (tabularium-db-sql-name (tabularium-schema-table))
                                      ref ref))))
         (freq-results (tabularium-db-query
                        tabularium--db
                        (format "SELECT %s, COUNT(*) as cnt FROM %s WHERE %s IS NOT NULL AND %s != '' GROUP BY %s ORDER BY cnt DESC"
                                ref (tabularium-db-sql-name (tabularium-schema-table))
                                ref ref ref)))
         (buf (tabularium--kept-buffer "*Tabularium Column Details*"
                                       'tabularium-summary-mode t)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Titled with labels, as the table and column are known by.
        (tabularium--details-begin
         (format "%s: %s" (tabularium-table-label schema-name)
                 (or (and column-spec (plist-get column-spec :label)) column)))
        (tabularium--details-section "Column info")
        (tabularium--details-field "Type" column-type)
        (tabularium--details-field "Total" total-rows)
        (tabularium--details-field "Non-null" non-null)
        (tabularium--details-field
         "Null/empty" (format "%d (%.1f%%)" null-count
                              (if (> total-rows 0)
                                  (* 100.0 (/ null-count (float total-rows)))
                                0.0)))
        (tabularium--details-field "Unique" unique-count)
        (when numericp
          (let* ((values (tabularium-aggregate--get-numeric-values column))
                 (n (length values)))
            (when (> n 0)
              (let* ((sum (cl-reduce #'+ values))
                     (mean (/ sum (float n)))
                     (sd (if (> n 1) (tabularium-aggregate--calculate-std-dev values mean) 0))
                     (min-val (car values))
                     (max-val (car (last values)))
                     (q1 (tabularium-aggregate--calculate-percentile values 25))
                     (med (tabularium-aggregate--calculate-percentile values 50))
                     (q3 (tabularium-aggregate--calculate-percentile values 75)))
                (tabularium--details-section "Descriptive statistics")
                (tabularium--details-field "N" n)
                (tabularium--details-field "Sum" (format "%.2f" sum))
                (tabularium--details-field "Mean ± SD" (format "%.2f ± %.2f" mean sd))
                (tabularium--details-field "Median [IQR]"
                                           (format "%.2f [%.2f, %.2f]" med q1 q3))
                (tabularium--details-field "Range"
                                           (format "%.2f to %.2f" min-val max-val))))))
        (when freq-results
          (let* ((n-results (length freq-results))
                 ;; Short lists show whole anyway; `v' forces the rest.
                 (show-all (or tabularium-aggregate--summary-force-all-values
                               (<= n-results 20)))
                 (freq-total (cl-reduce #'+ (mapcar #'cadr freq-results)))
                 (most (if show-all freq-results (seq-take freq-results 10)))
                 (least (unless show-all (seq-take (reverse freq-results) 5)))
                 ;; Size the value and count columns across every row
                 ;; displayed, most and least common together.  Values
                 ;; are capped at 30 columns.
                 (displayed (append most least))
                 (valw (apply #'max 5
                              (mapcar (lambda (r)
                                        (min 30 (length (format "%s" (or (car r) "(empty)")))))
                                      displayed)))
                 (cntw (apply #'max 5
                              (mapcar (lambda (r)
                                        (length (number-to-string (cadr r))))
                                      displayed)))
                 (hdr (format (format "  %%-%ds  %%%ds  %%6s\n" valw cntw)
                              "Value" "Count" "%"))
                 (sep (propertize (concat "  " (make-string (+ valw cntw 10) ?─) "\n")
                                  'face 'shadow))
                 (rowfmt (format "  %%-%ds  %%%dd  %%5.1f%%%%\n" valw cntw)))
            (cl-flet ((emit-row
                        (row)
                        (let* ((raw (format "%s" (or (car row) "(empty)")))
                               (val (truncate-string-to-width raw 30 nil nil "…"))
                               (cnt (cadr row)))
                          (insert (format rowfmt val cnt
                                          (* 100.0 (/ cnt (float freq-total))))))))
              (tabularium--details-section (format "Values (%d unique)" n-results))
              (if show-all
                  (progn
                    (insert hdr sep)
                    (dolist (row freq-results) (emit-row row)))
                (insert (propertize "  Most common\n" 'face 'bold))
                (insert "\n" hdr sep)
                (dolist (row most) (emit-row row))
                (when (> n-results 15)
                  (insert (format "\n  … %d more …\n\n" (- n-results 15))))
                (insert (propertize "  Least common\n" 'face 'bold))
                (insert "\n" hdr sep)
                (dolist (row least) (emit-row row))))))
        ;; Footer.  `v' only means something past twenty values, where
        ;; the list is shortened.
        (apply #'tabularium--details-end
               tabularium-summary-mode-map
               (and (> (length freq-results) 20)
                    (list (list (if tabularium-aggregate--summary-force-all-values
                                    "Hide values"
                                  "Show all values")
                                '(tabularium-summary-values "v"))))))
      (tabularium-summary-mode)
      ;; Kept, so that the toggle and the revert function need not parse
      ;; the text.
      (setq-local tabularium-aggregate--summary-column column)
      (setq-local tabularium-aggregate--summary-show-all-values
                  tabularium-aggregate--summary-force-all-values)
      (goto-char (point-min)))
    (tabularium--pop-to-buffer buf)))

(defvar-local tabularium-aggregate--summary-column nil
  "The column the current summary buffer describes.
Recorded so the values toggle and the revert function know what to
re-render without parsing it back out of the rendered text.")

(defvar-local tabularium-aggregate--summary-show-all-values nil
  "Non-nil when this summary is listing every distinct value.
Buffer-local, so two summaries can differ, and read by the revert
function so refreshing keeps whichever length is on screen.")

(defun tabularium-summary-values ()
  "Toggle between the abbreviated frequency table and the whole list.
The summary shows the most and least common values, which answers
\"what is common here\" but not \"what values exist at all\".  For a
column being used as a category the second question is the one worth
asking, and it has no other answer short of a query.

Redraws this buffer rather than opening another: the listing is the
same report at a different length, and two buffers describing one
column would only need reconciling."
  (interactive)
  (unless (derived-mode-p 'tabularium-summary-mode)
    (user-error "Not in a Tabularium summary"))
  (let* ((column (or tabularium-aggregate--summary-column
                     (user-error "No column recorded for this summary")))
         (show (not tabularium-aggregate--summary-show-all-values))
         (tabularium-aggregate--summary-force-all-values show))
    (tabularium-aggregate-column-summary column)
    (message "%s" (if show "Showing all values" "Hiding values"))))

(defvar tabularium-summary-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "g") #'revert-buffer)
    (define-key map (kbd "=") #'revert-buffer)
    (define-key map (kbd "v") #'tabularium-summary-values)
    map)
  "Keymap for `tabularium-summary-mode'.")

(define-derived-mode tabularium-summary-mode special-mode "Tabularium Summary"
  "Mode for displaying Tabularium column summaries."
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                ;; The column is recorded when the buffer is built, so it
                ;; need not be read back out of the heading---and the
                ;; refresh keeps whichever length is currently shown.
                (when-let* ((column (or tabularium-aggregate--summary-column
                                        (save-excursion
                                          (goto-char (point-min))
                                          (when (re-search-forward
                                                 "\\]: \\([^ ]+\\)" nil t)
                                            (match-string 1))))))
                  (let ((tabularium-aggregate--summary-force-all-values
                         tabularium-aggregate--summary-show-all-values))
                    (tabularium-aggregate-column-summary column))))))

;;; * 4 Provide

(provide 'tabularium-aggregate)

;;; tabularium-aggregate.el ends here
