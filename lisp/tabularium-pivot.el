;;; tabularium-pivot.el --- Pivot tables for Tabularium  -*- lexical-binding: t; -*-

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

;; Pivot tables: read-only tables that group a table or join by row
;; fields, spread a column's values across, and measure each cell.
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
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-wizard)
(require 'tabularium-undo)
(require 'tabularium-registry)
(require 'tabularium-import)
(require 'tabularium-join)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium-view "tabularium-view")

;;; * 1 Pivots

;; A pivot is a schema like a join: a `:pivot' spec instead of rows of
;; its own, compiled to a SQLite view that sorting, filtering,
;; highlighting, counting, and export read like any other relation.
;; Where a join sets tables side by side, a pivot folds one into groups.
;;
;; The shape:
;;
;;   :pivot (:source "cases"
;;           :rows (surgeon_id (op_date :by year))
;;           :across approach
;;           :values ("Open" "Laparoscopic" "Robotic")
;;           :measures ((:count) (:sum ebl) (:mean los))
;;           :totals t)
;;
;; `:source' names a table or join of the same database.  `:rows' are
;; the columns rows are grouped by, each a column or (COLUMN :by X): a
;; period for a date, one of `year', `quarter', `month', `week', and
;; `day', or a bin width for a number.  `:across' is the column whose
;; values become columns, which is cross-tabulation, and `:values' says
;; which of them.  They are written out, so a value first entered
;; tomorrow does not reshape a view that saved views and highlights are
;; keyed on; a `choice' column needs none written.  `:measures' are what
;; each cell holds, a count of rows by default, and `:totals' adds a
;; column per measure over every value, listed or not.

(defcustom tabularium-pivot-max-values 24
  "Most values of an `:across' column a pivot gives columns to.

Each value becomes a column for every measure, so a column with a
hundred values makes a view too wide to read and a SELECT the length
of a page.  More than this is refused where the values are chosen,
rather than cut short without a word."
  :type 'integer
  :group 'tabularium-schema)

(defcustom tabularium-pivot-decimals 2
  "Decimal places a pivot rounds a mean or median to, or nil to leave it.
A mean of integers is seldom an integer, and SQLite prints every digit
it has.  The column shows as many places, trailing zeros included, as
its `:decimals' says."
  :type '(choice (integer :tag "Places") (const :tag "Unrounded" nil))
  :group 'tabularium-display)

(defcustom tabularium-pivot-total-label "T"
  "What a pivot's total column is called, before its measure.
Short by default, as the measures are written short (n, Σ EBL, mean
LOS), since a pivot's columns are many and a screen is not wide."
  :type 'string
  :group 'tabularium-display)

(defconst tabularium-pivot-periods
  '((year    "CAST(strftime('%%Y', %1$s) AS INTEGER)" integer)
    (quarter "(strftime('%%Y', %1$s) || '-Q' || ((CAST(strftime('%%m', %1$s) AS INTEGER) + 2) / 3))" text)
    (month   "strftime('%%Y-%%m', %1$s)" text)
    (week    "strftime('%%Y-W%%W', %1$s)" text)
    (day     "date(%1$s)" date))
  "Periods a date may be grouped by: the SQL of each, and the type it gives.

A year is a number, so it sorts and filters as one.  A quarter, month,
or week is text that sorts in order because it leads with the year.
Weeks begin on Monday and count from the first Monday of the year,
which is SQLite's `%W'; ISO weeks need a newer SQLite than many Emacs
builds are compiled against.")

(defconst tabularium-pivot-measures
  '((:count "COUNT(%s)"            "Count"   integer)
    (:sum   "COALESCE(SUM(%s), 0)" "Sum of"  nil)
    (:mean  "AVG(%s)"              "Mean of" number)
    (:median nil                   "Median of" number)
    (:mode  nil                    "Mode of" nil)
    (:min   "MIN(%s)"              "Min of"  nil)
    (:max   "MAX(%s)"              "Max of"  nil))
  "The aggregates a pivot measure may name: its SQL, label, and type.

A nil type is the column's own, since the least of a set of dates is a
date.  A median and a mode have no SQL template, SQLite having
neither: each is read from window columns that number a group's
values, in order for a median and by how often each occurs for a mode.
A mode is the most frequent value that is not empty, and of several
equally frequent, the one that sorts first.  A sum over no rows is 0,
as it is for `(children TABLE :sum COLUMN)'; a mean, median, mode,
least, or greatest of no rows is empty.")

(defun tabularium-pivot-p (&optional schema)
  "Return non-nil when SCHEMA is a pivot."
  (let ((plist (cond ((stringp schema) (tabularium--get-schema schema))
                     (schema schema)
                     (t (ignore-errors (tabularium--current-schema))))))
    (and plist (plist-get plist :pivot) t)))

(defun tabularium-derived-p (&optional schema)
  "Return non-nil when SCHEMA is a join or a pivot: a view with a spec."
  (or (tabularium-join-p schema) (tabularium-pivot-p schema)))

;;; ** 1.1 Fields and Columns

(defun tabularium-pivot--field-column (field)
  "Return the column FIELD groups on: FIELD itself, or its first element."
  (if (consp field) (car field) field))

(defun tabularium-pivot--field-by (field)
  "Return what FIELD is grouped by: a period, a bin width, or nil."
  (and (consp field) (plist-get (cdr field) :by)))

(defun tabularium-pivot--field-shape-p (field)
  "Return non-nil when FIELD is written as COLUMN or (COLUMN :by X)."
  (let ((column (tabularium-pivot--field-column field)))
    (and column (symbolp column) (not (keywordp column))
         (or (symbolp field)
             (and (proper-list-p field)
                  (or (null (cdr field)) (keywordp (cadr field))))))))

(defun tabularium-pivot--field-name (field)
  "Return the column name the groups of FIELD are shown under.
A column grouped as it is keeps its own id; one grouped by a period or
into bins says how, since the same column may be grouped twice."
  (let ((column (tabularium-pivot--field-column field))
        (by (tabularium-pivot--field-by field)))
    (if (null by)
        column
      (intern (tabularium--import-sanitize-column-name
               (if (numberp by)
                   (format "%s_by_%s" column by)
                 (format "%s_%s" column by)))))))

(defun tabularium-pivot--field-text (field)
  "Return FIELD as a description writes it."
  (let ((column (tabularium-pivot--field-column field))
        (by (tabularium-pivot--field-by field)))
    (cond ((null by) (format "%s" column))
          ((numberp by) (format "%s in bins of %s" column by))
          (t (format "%s by %s" column by)))))

(defun tabularium-pivot--source (spec)
  "Return the schema plist SPEC draws on, or nil when it is not loaded."
  (let ((name (plist-get spec :source)))
    (and (stringp name) (tabularium--get-schema name))))

(defun tabularium-pivot--source-column (spec column)
  "Return the plist of COLUMN in the source of SPEC, or nil."
  (and column (symbolp column)
       (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                   (plist-get (tabularium-pivot--source spec) :columns))))

(defun tabularium-pivot--column-sql (spec column)
  "Return the SQL for COLUMN of the source of SPEC, or nil when it has none.

A stored column is qualified with its relation, since the name of a
parent is read by a subquery that names another.  A computed
column is inlined as the SQL it compiles to, resolved against its own
table as a join resolves it.  One computed in Emacs Lisp has no SQL
form, and a pivot groups and aggregates in SQL or not at all."
  (let* ((name (plist-get spec :source))
         (from (tabularium-pivot--source-column spec column)))
    (cond
     ((null from) nil)
     ((plist-get from :computed)
      (let ((sql (tabularium--in-schema name
                   (ignore-errors
                     (or (tabularium--computed-sql-of from)
                         (let ((raw (plist-get from :computed)))
                           (and (stringp raw) raw)))))))
        (and sql (format "(%s)" sql))))
     (t (format "%s.%s"
                (tabularium-db-sql-name
                 (tabularium-schema-table (tabularium-pivot--source spec)))
                (tabularium-db-sql-name column))))))

(defun tabularium-pivot--column-type (spec column)
  "Return the type of COLUMN in the source of SPEC, `text' where none is said."
  (let ((from (tabularium-pivot--source-column spec column)))
    (or (plist-get from :type)
        (and (plist-get from :computed)
             (tabularium--in-schema (plist-get spec :source)
               (ignore-errors
                 (tabularium-compute-result-type
                  (tabularium--computed-formula-of from)))))
        'text)))

(defun tabularium-pivot--numeric-p (type)
  "Return non-nil when the values of a column of TYPE are numbers."
  (memq type '(integer number)))

(defun tabularium-pivot--bin-sql (expr width)
  "Return SQL putting EXPR in bins WIDTH wide, each named by its lower bound.

Floored rather than truncated: -5 in bins of 10 belongs to -10, and
SQLite's division truncates toward zero.  The correction is written
out because `floor' exists only in builds with the math functions."
  (format "((CAST((%1$s) / %2$s AS INTEGER) - ((%1$s) < 0 AND CAST((%1$s) / %2$s AS INTEGER) * %2$s <> (%1$s))) * %2$s)"
          expr (number-to-string width)))

(defun tabularium-pivot--group-sql (expr by)
  "Return EXPR grouped BY a period or a bin width, or EXPR itself."
  (cond ((null by) expr)
        ((numberp by) (tabularium-pivot--bin-sql expr by))
        (t (format (nth 1 (assq by tabularium-pivot-periods)) expr))))

(defun tabularium-pivot--by-ok-p (spec field)
  "Return non-nil when the grouping of FIELD suits its column in SPEC."
  (let ((by (tabularium-pivot--field-by field))
        (type (tabularium-pivot--column-type
               spec (tabularium-pivot--field-column field))))
    (cond ((null by) t)
          ((numberp by) (and (> by 0) (tabularium-pivot--numeric-p type)))
          ((assq by tabularium-pivot-periods) (memq type '(date datetime text)))
          (t nil))))

(defun tabularium-pivot--field-label (spec field)
  "Return the label of FIELD of SPEC: its column's, and how it is grouped."
  (let* ((column (tabularium-pivot--field-column field))
         (from (tabularium-pivot--source-column spec column))
         (shown (or (plist-get from :label) (format "%s" column)))
         (by (tabularium-pivot--field-by field)))
    (cond ((null by) shown)
          ((numberp by) (format "%s (per %s)" shown by))
          (t (format "%s (%s)" shown by)))))

(defun tabularium-pivot--field-type (spec field)
  "Return the type the groups of FIELD of SPEC have."
  (let ((type (tabularium-pivot--column-type
               spec (tabularium-pivot--field-column field)))
        (by (tabularium-pivot--field-by field)))
    (cond ((null by) type)
          ((numberp by)
           (if (and (eq type 'integer) (integerp by)) 'integer 'number))
          (t (nth 2 (assq by tabularium-pivot-periods))))))

(defun tabularium-pivot--field-display (spec field)
  "Return the parent columns shown beside FIELD of SPEC.
Each is a list (ID LABEL TYPE SQL WIDTH), where WIDTH is the parent
column's own `:width', or nil.

A group of rows sharing a foreign key is a group of one parent, and the key
alone says little of which; its `:display' columns say.  Each is read
by a subquery rather than a join, so rows whose parent is gone still
count, under an empty name: the rows
`tabularium-table-check-integrity' reports."
  (let* ((column (tabularium-pivot--field-column field))
         (from (tabularium-pivot--source-column spec column))
         (fk (and from (not (tabularium-pivot--field-by field))
                  (tabularium-column-fk from)))
         (parent (and fk (tabularium--fk-parent fk)))
         (target (and parent (tabularium--fk-target fk)))
         (display (plist-get fk :display))
         (outer (and target (tabularium-pivot--column-sql spec column))))
    ;; A foreign key over several columns has no one key to look a parent up by.
    (when (and outer (not (cdr (plist-get fk :columns))))
      (delq nil
            (mapcar
             (lambda (d)
               (let ((dcol (cl-find-if (lambda (c) (eq (plist-get c :name) d))
                                       (plist-get parent :columns))))
                 (when (and dcol (not (plist-get dcol :computed)))
                   (list (intern (tabularium--import-sanitize-column-name
                                  (format "%s_%s" column d)))
                         (or (plist-get dcol :label) (symbol-name d))
                         (or (plist-get dcol :type) 'text)
                         (format "(SELECT tabularium_parent.%s FROM %s AS tabularium_parent WHERE tabularium_parent.%s = %s)"
                                 (tabularium-db-sql-name d)
                                 (tabularium-db-sql-name (tabularium-schema-table parent))
                                 (tabularium-db-sql-name target) outer)
                         (plist-get dcol :width)))))
             (if (listp display) display (list display)))))))

;;; ** 1.2 Values and Measures

(defun tabularium-pivot--values (spec)
  "Return the values the column field of SPEC gives columns to.

Each is a (VALUE . LABEL) pair, and a nil value is the blank one.
Written in the spec, so the columns stay where they are: a value first
entered tomorrow does not reshape a view that saved views, highlights,
and hidden columns are keyed on.  It is counted in the total instead,
and `tabularium-table-describe' names it.  A `choice' column needs
none written, since its choices already list what it can hold."
  (let* ((across (plist-get spec :across))
         (from (and across (tabularium-pivot--source-column
                            spec (tabularium-pivot--field-column across))))
         (written (plist-get spec :values)))
    (mapcar (lambda (v)
              (cond ((consp v) v)
                    ((null v) (cons nil "(blank)"))
                    (t (cons v (format "%s" v)))))
            (or (and (proper-list-p written) written)
                (and across (not (tabularium-pivot--field-by across))
                     (plist-get from :choice))))))

(defun tabularium-pivot--value-condition (expr value)
  "Return the SQL condition that EXPR equals VALUE; nil is a blank."
  (if (null value)
      (format "(%1$s IS NULL OR %1$s = '')" expr)
    (format "%s = %s" expr (tabularium-db-sql-quote value))))

(defun tabularium-pivot--written-values (pairs)
  "Return PAIRS as `:values' writes them.
A bare value where the label says nothing more, a pair where it does."
  (mapcar (lambda (p)
            (if (equal (cdr p) (if (car p) (format "%s" (car p)) "(blank)"))
                (car p)
              p))
          pairs))

(defun tabularium-pivot--value-names (pairs)
  "Return PAIRS keyed by a name each can be picked by, unique among them.
Two surgeons may share a surname, so the key goes beside those that do."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (p pairs)
      (puthash (cdr p) (1+ (gethash (cdr p) seen 0)) seen))
    (mapcar (lambda (p)
              (cons (if (> (gethash (cdr p) seen) 1)
                        (format "%s #%s" (cdr p) (car p))
                      (cdr p))
                    p))
            pairs)))

(defun tabularium-pivot--measures (spec)
  "Return the measures of SPEC, a count of rows where it names none."
  (or (plist-get spec :measures) (list (list :count))))

(defun tabularium-pivot--measure-ok-p (spec measure)
  "Return non-nil when MEASURE of SPEC names an aggregate it can compute."
  (and (proper-list-p measure)
       (assq (car measure) tabularium-pivot-measures)
       (<= (length measure) 2)
       (if (cadr measure)
           (tabularium-pivot--column-sql spec (cadr measure))
         (eq (car measure) :count))))

(defun tabularium-pivot--measure-name (measure)
  "Return the id stem of MEASURE: `count', or `sum_ebl'."
  (let ((kind (substring (symbol-name (car measure)) 1)))
    (tabularium--import-sanitize-column-name
     (if (cadr measure) (format "%s_%s" kind (cadr measure)) kind))))

(defun tabularium-pivot--measure-type (spec measure)
  "Return the type MEASURE of SPEC produces."
  (or (nth 3 (assq (car measure) tabularium-pivot-measures))
      (tabularium-pivot--column-type spec (cadr measure))))

(defun tabularium-pivot--window-tag (spec measure)
  "Return the name the window columns of MEASURE of SPEC share.
A median's are tabularium_m1 and upward, a mode's tabularium_o1 and
upward, numbered among the measures of their kind."
  (let ((kind (car-safe measure)))
    (format "tabularium_%s%d"
            (if (eq kind :median) "m" "o")
            (1+ (or (cl-position measure
                                 (cl-remove-if-not (lambda (m) (eq (car-safe m) kind))
                                                   (tabularium-pivot--measures spec))
                                 :test #'equal)
                    0)))))

(defun tabularium-pivot--median-windows (spec groups acc)
  "Return the window columns the medians of SPEC are read from, as SQL.

GROUPS are the expressions rows are grouped by and ACC the column
field's, if there is one.  Each median numbers the values of its
group in order, empty ones last, and counts those that are not empty;
the middle one or two are then averaged, per value of the column field
and over all of them for the total.  Blank and empty are one value of
the column field, as they are everywhere else in a pivot."
  (let ((out '())
        (seen '()))
    (dolist (m (tabularium-pivot--measures spec))
      (when (and (eq (car-safe m) :median) (tabularium-pivot--measure-ok-p spec m))
        (let ((tag (tabularium-pivot--window-tag spec m))
              (expr (tabularium-pivot--column-sql spec (cadr m))))
          (unless (member tag seen)
            (push tag seen)
            (let ((order (format "ORDER BY (%1$s) IS NULL, %1$s" expr))
                  (whole (if groups
                             (format "PARTITION BY %s" (string-join groups ", "))
                           "")))
              (push (format "%s AS %s_v" expr tag) out)
              (when acc
                (let ((part (format "PARTITION BY %s"
                                    (string-join (append groups
                                                         (list (format "NULLIF(%s, '')" acc)))
                                                 ", "))))
                  (push (format "ROW_NUMBER() OVER (%s %s) AS %s_rn" part order tag) out)
                  (push (format "COUNT(%s) OVER (%s) AS %s_n" expr part tag) out)))
              (push (format "ROW_NUMBER() OVER (%s) AS %s_trn"
                            (string-trim (concat whole " " order)) tag)
                    out)
              (push (format "COUNT(%s) OVER (%s) AS %s_tn" expr whole tag) out))))))
    (nreverse out)))

(defun tabularium-pivot--mode-windows (spec groups acc)
  "Return the window columns the modes of SPEC are read from, as SQL.

A cons of two lists, for two levels of derived table: the first counts
how often each value occurs in its group, and the second numbers the
values of the group by that count, a window over a window being one
SQL cannot write in a single level.  GROUPS and ACC are as for
`tabularium-pivot--median-windows'.  Empty values are numbered last,
and values equally frequent in the order they sort, so the first is
the mode."
  (let ((one '()) (two '()) (seen '()))
    (dolist (m (tabularium-pivot--measures spec))
      (when (and (eq (car-safe m) :mode) (tabularium-pivot--measure-ok-p spec m))
        (let ((tag (tabularium-pivot--window-tag spec m))
              (expr (tabularium-pivot--column-sql spec (cadr m))))
          (unless (member tag seen)
            (push tag seen)
            (let* ((part (lambda (&rest more)
                           (let ((keys (append groups (delq nil more))))
                             (if keys
                                 (format "PARTITION BY %s " (string-join keys ", "))
                               ""))))
                   (field (and acc (format "NULLIF(%s, '')" acc)))
                   (empty (format "(%s_v IS NULL OR %s_v = '')" tag tag)))
              (push (format "%s AS %s_v" expr tag) one)
              (when acc
                (push (format "COUNT(*) OVER (%s) AS %s_f"
                              (string-trim (funcall part field expr)) tag)
                      one)
                (push (format "ROW_NUMBER() OVER (%sORDER BY %s, %s_f DESC, %s_v) AS %s_rn"
                              (funcall part field) empty tag tag tag)
                      two))
              (push (format "COUNT(*) OVER (%s) AS %s_tf"
                            (string-trim (funcall part expr)) tag)
                    one)
              (push (format "ROW_NUMBER() OVER (%sORDER BY %s, %s_tf DESC, %s_v) AS %s_trn"
                            (funcall part) empty tag tag tag)
                    two))))))
    (cons (nreverse one) (nreverse two))))

(defun tabularium-pivot--measure-sql (spec measure &optional condition)
  "Return the SQL aggregating MEASURE of SPEC over the rows that meet CONDITION.

The condition goes inside the aggregate as a CASE rather than after
it as `FILTER', which SQLite gained only in 3.30.  A median averages
the middle one or two of the values its window columns number, and a
mode takes the value they number first."
  (let* ((column (cadr measure))
         (expr (if column (tabularium-pivot--column-sql spec column) "*"))
         (arg (if condition
                  (format "CASE WHEN %s THEN %s END" condition (if column expr "1"))
                expr))
         (tag (and (memq (car measure) '(:median :mode))
                   (tabularium-pivot--window-tag spec measure)))
         (sql (pcase (car measure)
                (:median
                 (if condition
                     (format "AVG(CASE WHEN %2$s AND %1$s_rn IN ((%1$s_n + 1) / 2, (%1$s_n + 2) / 2) THEN %1$s_v END)"
                             tag condition)
                   (format "AVG(CASE WHEN %1$s_trn IN ((%1$s_tn + 1) / 2, (%1$s_tn + 2) / 2) THEN %1$s_v END)"
                           tag)))
                (:mode
                 (if condition
                     (format "MAX(CASE WHEN %2$s AND %1$s_rn = 1 THEN %1$s_v END)" tag condition)
                   (format "MAX(CASE WHEN %1$s_trn = 1 THEN %1$s_v END)" tag)))
                (_ (format (nth 1 (assq (car measure) tabularium-pivot-measures)) arg)))))
    (if (and (memq (car measure) '(:mean :median)) (integerp tabularium-pivot-decimals))
        (format "ROUND(%s, %d)" sql tabularium-pivot-decimals)
      sql)))

;;; ** 1.3 Checking a Spec

(defun tabularium-pivot--check-field (spec field where)
  "Signal unless FIELD, written in WHERE of SPEC, can be grouped on."
  (let ((column (tabularium-pivot--field-column field))
        (by (tabularium-pivot--field-by field)))
    (unless (tabularium-pivot--field-shape-p field)
      (user-error "`%S' in `%s' is not a column; write COLUMN or (COLUMN :by X)"
                  field where))
    (unless (tabularium-pivot--source-column spec column)
      (user-error "`%s' has no column `%s'"
                  (tabularium-table-label (plist-get spec :source)) column))
    (unless (tabularium-pivot--column-sql spec column)
      (user-error "`%s' is computed in Emacs Lisp; a pivot groups in SQL"
                  (tabularium-pivot--field-label spec column)))
    (unless (tabularium-pivot--by-ok-p spec field)
      (let ((type (tabularium-pivot--column-type spec column)))
        (cond
         ((numberp by)
          (user-error "`%s' is %s; bins need a positive width and a number column"
                      column type))
         ((assq by tabularium-pivot-periods)
          (user-error "`%s' is %s; a period needs a date" column type))
         (t
          (user-error "`:by %s' on `%s' is neither a period nor a width; expected %s, or a number"
                      by column
                      (mapconcat (lambda (p) (symbol-name (car p)))
                                 tabularium-pivot-periods ", "))))))))

(defun tabularium-pivot--check-measure (spec measure)
  "Signal unless MEASURE of SPEC names an aggregate its column can take."
  (let ((column (and (consp measure) (cadr measure))))
    (unless (and (proper-list-p measure)
                 (assq (car measure) tabularium-pivot-measures)
                 (<= (length measure) 2)
                 (or column (eq (car measure) :count)))
      (user-error "`%S' is not a measure; expected (:count), or (:sum COLUMN) with :mean, :median, :mode, :min, or :max"
                  measure))
    (when column
      (unless (tabularium-pivot--source-column spec column)
        (user-error "`%s' has no column `%s'"
                    (tabularium-table-label (plist-get spec :source)) column))
      (unless (tabularium-pivot--column-sql spec column)
        (user-error "`%s' is computed in Emacs Lisp; a pivot aggregates in SQL"
                    (tabularium-pivot--field-label spec column)))
      (let ((type (tabularium-pivot--column-type spec column)))
        (when (and (memq (car measure) '(:sum :mean :median))
                   (not (tabularium-pivot--numeric-p type)))
          (user-error "`%s' is %s; `%s' needs a number" column type (car measure)))))))

(defun tabularium-pivot--validate (spec)
  "Signal unless SPEC is a usable pivot.

Checked before the view is built rather than when it is read: SQLite
takes a view naming a column no table has, and says so only when the
view is read, in words that name nothing the spec says."
  (unless (and (proper-list-p spec) (keywordp (car spec)) (cl-evenp (length spec)))
    (user-error "`:pivot' must be a plist, as (:source TABLE :rows (COLUMN ...))"))
  (let ((known '(:source :rows :across :values :measures :totals)))
    (cl-loop for key in spec by #'cddr
             unless (memq key known)
             do (user-error "`%s' is not a pivot keyword; expected %s"
                            key (mapconcat #'symbol-name known ", "))))
  (let ((name (plist-get spec :source))
        (rows (plist-get spec :rows))
        (across (plist-get spec :across))
        (seen '()))
    (unless (stringp name)
      (user-error "A pivot needs a `:source' table"))
    (unless (tabularium--get-schema name)
      (user-error "`%s' is not a table in this database" name))
    (unless (proper-list-p rows)
      (user-error "`:rows' must be a list of columns"))
    (unless (or rows across)
      (user-error "A pivot groups by at least one column; give `:rows' or `:across'"))
    (dolist (field rows)
      (tabularium-pivot--check-field spec field ":rows")
      (let ((id (tabularium-pivot--field-name field)))
        (when (memq id seen)
          (user-error "`%s' is grouped on twice" id))
        (push id seen)))
    (when across
      (tabularium-pivot--check-field spec across ":across")
      (when (memq (tabularium-pivot--field-name across) seen)
        (user-error "`%s' is both a row field and the column field"
                    (tabularium-pivot--field-name across)))
      (unless (proper-list-p (plist-get spec :values))
        (user-error "`:values' must be a list"))
      (let ((values (tabularium-pivot--values spec)))
        (unless values
          (user-error "`:across %s' needs `:values', the values given columns; `tabularium-pivot-new' reads them from the data"
                      (tabularium-pivot--field-column across)))
        (when (> (length values) tabularium-pivot-max-values)
          (user-error "`%s' is given %d values; a pivot takes at most %d"
                      (tabularium-pivot--field-column across) (length values)
                      tabularium-pivot-max-values))))
    (unless (proper-list-p (plist-get spec :measures))
      (user-error "`:measures' must be a list"))
    (dolist (measure (tabularium-pivot--measures spec))
      (tabularium-pivot--check-measure spec measure))))

;;; ** 1.4 Columns and SQL

(defun tabularium-pivot--unique-ids (cells)
  "Return CELLS with each id made unique, suffixing `_2' upward."
  (let ((taken '()))
    (mapcar (lambda (cell)
              (let ((id (tabularium--next-free-name
                         (symbol-name (plist-get cell :name))
                         (lambda (c) (member c taken)))))
                (push id taken)
                (plist-put (copy-sequence cell) :name (intern id))))
            cells)))

(defun tabularium-pivot--acc-sql (spec)
  "Return the SQL of the column field of SPEC as grouped, or nil."
  (let ((across (plist-get spec :across)))
    (and across
         (tabularium-pivot--field-shape-p across)
         (tabularium-pivot--by-ok-p spec across)
         (let ((expr (tabularium-pivot--column-sql
                      spec (tabularium-pivot--field-column across))))
           (and expr (tabularium-pivot--group-sql
                      expr (tabularium-pivot--field-by across)))))))

(defun tabularium-pivot--cells (spec)
  "Return the columns pivot SPEC produces, each a plist carrying its SQL.

One list serves the schema and the SELECT alike, so the two cannot
disagree about an id.  Whatever cannot be resolved is left out rather
than signaled: this also runs as a schema file loads, where one
mistake would stop every table declared after it.  What is wrong is
named by `tabularium-pivot--validate', before any view is built."
  (let* ((out (list (list :name 'pivot_row :label "#" :type 'integer
                          :width 5 :pk t :aux t)))
         (acc (tabularium-pivot--acc-sql spec))
         (values (and acc (tabularium-pivot--values spec)))
         (measures (cl-remove-if-not
                    (lambda (m) (tabularium-pivot--measure-ok-p spec m))
                    (tabularium-pivot--measures spec)))
         (several (cdr measures))
         (rows (plist-get spec :rows)))
    ;; The groups, each with its parent's name where it is a foreign key.
    (dolist (field (and (proper-list-p rows) rows))
      (let* ((column (and (tabularium-pivot--field-shape-p field)
                          (tabularium-pivot--field-column field)))
             (expr (and column (tabularium-pivot--by-ok-p spec field)
                        (tabularium-pivot--column-sql spec column))))
        (when expr
          (let ((label (tabularium-pivot--field-label spec field))
                (by (tabularium-pivot--field-by field)))
            (push (list :name (tabularium-pivot--field-name field)
                        :label label
                        :type (tabularium-pivot--field-type spec field)
                        :width (if by
                                   (min 30 (max 8 (length label)))
                                 (plist-get (tabularium-pivot--source-column
                                             spec column)
                                            :width))
                        :sql (tabularium-pivot--group-sql expr by)
                        :group t)
                  out)
            (dolist (d (tabularium-pivot--field-display spec field))
              (push (list :name (nth 0 d) :label (nth 1 d) :type (nth 2 d)
                          ;; As wide as the parent shows it, so names are whole.
                          :width (min 30 (max (length (nth 1 d))
                                              (or (nth 4 d) 8)))
                          :sql (nth 3 d))
                    out))))))
    (dolist (m measures)
      (let* ((stem (tabularium-pivot--measure-name m))
             ;; Written short, as the pivot's name writes it: n, Σ EBL.
             (label (tabularium-pivot--measure-mark spec m))
             (type (tabularium-pivot--measure-type spec m))
             (places (and (memq (car m) '(:mean :median))
                          (integerp tabularium-pivot-decimals)
                          tabularium-pivot-decimals))
             (extra (and places (list :decimals places))))
        (if (null acc)
            (push (append (list :name (intern stem) :label label :type type
                                :width (min 30 (max 8 (length label)))
                                :sql (tabularium-pivot--measure-sql spec m))
                          extra)
                  out)
          (dolist (v values)
            (let ((shown (if several (format "%s: %s" (cdr v) label) (cdr v))))
              (push (append (list :name (intern (tabularium--import-sanitize-column-name
                                                 (format "%s_%s" stem (or (car v) "blank"))))
                                  :label shown :type type
                                  :width (min 30 (max 8 (length shown)))
                                  :sql (tabularium-pivot--measure-sql
                                        spec m (tabularium-pivot--value-condition
                                                acc (car v))))
                            extra)
                    out)))
          (when (plist-get spec :totals)
            (let ((shown (if several
                             (format "%s: %s" tabularium-pivot-total-label label)
                           tabularium-pivot-total-label)))
              (push (append (list :name (intern (format "%s_total" stem))
                                  :label shown :type type
                                  :width (min 30 (max 8 (length shown)))
                                  :sql (tabularium-pivot--measure-sql spec m))
                            extra)
                    out))))))
    (tabularium-pivot--unique-ids (nreverse out))))

(defun tabularium-pivot--written-order (columns written)
  "Return COLUMNS in the order WRITTEN has them.
A column moved with `tabularium-view-column-move' stays where it was
put, as it does in a join.
One the spec has gained since goes after the column it follows in the
spec, so a new value joins its measure rather than the end of the row."
  (let* ((ids (mapcar (lambda (c) (plist-get c :name)) columns))
         (order (cl-remove-if-not (lambda (id) (memq id ids))
                                  (mapcar (lambda (c) (plist-get c :name)) written)))
         (prev nil))
    (dolist (id ids)
      (unless (memq id order)
        (let ((tail (and prev (memq prev order))))
          (if tail
              (setcdr tail (cons id (cdr tail)))
            (push id order))))
      (setq prev id))
    (mapcar (lambda (id) (cl-find-if (lambda (c) (eq (plist-get c :name) id)) columns))
            order)))

(defun tabularium--pivot-columns (spec &optional written)
  "Return the column plists pivot SPEC produces, keeping how WRITTEN looked.

The spec decides which columns exist and what each holds, so editing
it and reloading reshapes the pivot.  A written column keeps only what
was changed about how it looks: its label, its width, its decimal
places, whether it is hidden, and where `tabularium-view-column-move'
put it.

With the source not yet loaded there is nothing to derive from, and
WRITTEN stands until the view is built on connect: a schema file may
declare its tables in any order."
  (if (null (tabularium-pivot--source spec))
      (or written
          (list (list :name 'pivot_row :label "#" :type 'integer :width 5 :pk t
                      :aux t)))
    (tabularium-pivot--written-order
     (mapcar
      (lambda (cell)
        (let* ((id (plist-get cell :name))
               (old (cl-find-if (lambda (c) (eq (plist-get c :name) id)) written))
               (column (list :name id :label (plist-get cell :label)
                             :type (plist-get cell :type))))
          (when (plist-get cell :width)
            (setq column (plist-put column :width (plist-get cell :width))))
          (when (plist-get cell :pk)
            (setq column (plist-put column :pk t)))
          (when (plist-get cell :aux)
            (setq column (plist-put column :aux t)))
          (when (plist-get cell :decimals)
            (setq column (plist-put column :decimals (plist-get cell :decimals))))
          (dolist (key '(:label :width :aux :decimals))
            (when (plist-member old key)
              (setq column (plist-put column key (plist-get old key)))))
          column))
      (tabularium-pivot--cells spec))
     written)))

(defun tabularium-pivot--refresh-columns (name)
  "Derive the columns of pivot NAME again, keeping how they look."
  (let* ((plist (tabularium--get-schema name))
         (columns (tabularium--pivot-columns (plist-get plist :pivot)
                                             (plist-get plist :columns))))
    (unless (equal columns (plist-get plist :columns))
      (setcdr (assoc name tabularium-schemata)
              (plist-put (copy-sequence plist) :columns columns)))))

(defun tabularium-pivot--sql-parts (spec)
  "Return the SELECT items, what they are read FROM, and the groups of SPEC.
With a median or a mode among the measures, what they are read from is
the source with its window columns added, under the source's own name,
so every expression written against the source reads it unchanged.  A
mode takes a second level, numbering what the first one counted."
  (tabularium-pivot--validate spec)
  (let* ((cells (tabularium-pivot--cells spec))
         (groups (delq nil (mapcar (lambda (c)
                                     (and (plist-get c :group) (plist-get c :sql)))
                                   cells)))
         (relation (tabularium-db-sql-name
                    (tabularium-schema-table (tabularium-pivot--source spec))))
         (acc (tabularium-pivot--acc-sql spec))
         (modes (tabularium-pivot--mode-windows spec groups acc))
         (first (append (tabularium-pivot--median-windows spec groups acc)
                        (car modes)))
         (from relation))
    (when first
      (setq from (format "(SELECT *, %s FROM %s) AS %s"
                         (string-join first ", ") from relation)))
    (when (cdr modes)
      (setq from (format "(SELECT *, %s FROM %s) AS %s"
                         (string-join (cdr modes) ", ") from relation)))
    (list (cons (format "ROW_NUMBER() OVER (ORDER BY %s) AS pivot_row"
                        (if groups (string-join groups ", ") "1"))
                (delq nil (mapcar (lambda (c)
                                    (and (plist-get c :sql)
                                         (format "%s AS %s" (plist-get c :sql)
                                                 (tabularium-db-sql-name
                                                  (plist-get c :name)))))
                                  cells)))
          from
          groups)))

(defun tabularium-pivot--sql (spec)
  "Return the SELECT a pivot SPEC describes.
Grouped by the row fields, and numbered in group order as a join
numbers its rows, since no column of a group is a key of its own."
  (pcase-let ((`(,selects ,from ,groups) (tabularium-pivot--sql-parts spec)))
    (format "SELECT %s FROM %s%s"
            (string-join selects ", ")
            from
            (if groups (format " GROUP BY %s" (string-join groups ", ")) ""))))

(defun tabularium--pivot-read-columns (spec)
  "Return every column of the source of SPEC on which SPEC depends."
  (let ((rows (plist-get spec :rows))
        (across (plist-get spec :across)))
    (delete-dups
     (delq nil
           (append (mapcar #'tabularium-pivot--field-column
                           (and (proper-list-p rows) rows))
                   (and across (list (tabularium-pivot--field-column across)))
                   (mapcar (lambda (m) (and (consp m) (cadr m)))
                           (tabularium-pivot--measures spec)))))))

;;; ** 1.5 The View

(defun tabularium--pivot-view-name (name)
  "Return the SQL view name backing the pivot schema NAME."
  (tabularium--import-sanitize-column-name name 0))

(defun tabularium-pivot--check-relation (spec)
  "Signal unless the source of SPEC has every column on which SPEC depends.

Asked of SQLite rather than the schema, since the two disagree exactly
when it matters: a column declared and awaiting
`tabularium-table-rebuild', or one dropped behind the schema's back.  A
view over the gap fails only when it is read, and names neither."
  (let* ((source (tabularium-pivot--source spec))
         (shown (tabularium-table-label (plist-get spec :source)))
         (present (tabularium--relation-column-names
                   (tabularium-schema-table source))))
    (unless present
      (user-error "Cannot read `%s', which the pivot draws on" shown))
    (dolist (column (tabularium--pivot-read-columns spec))
      (unless (or (plist-get (tabularium-pivot--source-column spec column) :computed)
                  (member (symbol-name column) present))
        (user-error "`%s' declares `%s' but its table lacks it; rebuild the table from its schema"
                    shown column)))))

(defun tabularium--pivot-ensure-view (name)
  "Create or refresh the SQLite view backing the pivot schema NAME.

The spec lives in the schema file, which the user edits, so it is
checked against the data on every connect.  The view is replaced only
when its SQL differs from what the database holds, which spares a
change of schema on every refresh."
  (let* ((plist (tabularium--get-schema name))
         (spec (plist-get plist :pivot)))
    (when spec
      (let ((source (tabularium--get-schema (plist-get spec :source))))
        (when (and source (plist-get source :file) (plist-get plist :file)
                   (not (tabularium--same-file-p (plist-get source :file)
                                                 (plist-get plist :file))))
          (user-error "`%s' is in another database; a pivot draws on its own"
                      (tabularium-table-label (plist-get spec :source)))))
      (when (member name (tabularium--derived-closure (plist-get spec :source)))
        (user-error "`%s' reads itself through `%s'"
                    (tabularium-table-label name) (plist-get spec :source)))
      (tabularium-pivot--refresh-columns name)
      (let* ((view (tabularium-schema-table (tabularium--get-schema name)))
             (create (format "CREATE VIEW %s AS %s"
                             (tabularium-db-sql-name view)
                             (tabularium-pivot--sql spec)))
             (held (car (tabularium-db-query
                         tabularium--db
                         "SELECT type, sql FROM sqlite_master WHERE name = ?"
                         (list view)))))
        ;; A copy of a database, or one just opened, has no view yet for
        ;; a join or pivot this one reads until that one is opened.
        (let ((source (plist-get spec :source)))
          (cond ((tabularium-join-p source) (tabularium--join-ensure-view source))
                ((tabularium-pivot-p source) (tabularium--pivot-ensure-view source))))
        (tabularium-pivot--check-relation spec)
        (when (and held (not (equal (car held) "view")))
          (user-error "`%s' is already a %s here; a pivot needs a name of its own"
                      view (car held)))
        (unless (equal (cadr held) create)
          (tabularium-db-execute tabularium--db (format "DROP VIEW IF EXISTS %s"
                                                        (tabularium-db-sql-name view)))
          (tabularium-db-execute tabularium--db create))
        view))))

;;;###autoload (autoload 'tabularium-pivot-define "tabularium")
(defun tabularium-pivot-define (name spec &optional db-file)
  "Define NAME as a pivot over SPEC, in DB-FILE or the open database.

Read-only, as a join is: each row is a group of source rows, and a
value written to one would have no row to go to."
  (tabularium-pivot--validate spec)
  (let ((file (or db-file (tabularium--database-file)))
        (source-file (plist-get (tabularium-pivot--source spec) :file)))
    ;; A view reads only the tables of its own file.
    (unless (and source-file
                 (equal (file-truename (expand-file-name source-file))
                        (file-truename (expand-file-name file))))
      (user-error "`%s' is in another database; a pivot draws on its own"
                  (plist-get spec :source)))
    (when (and tabularium--db (null db-file))
      (tabularium-pivot--check-relation spec))
    (tabularium-define-schema
        name :file file
        :table (tabularium--pivot-view-name name)
        :pivot spec
        :read-only t)
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open name))
    (tabularium--pivot-ensure-view name)
    (tabularium--registry-add
     (list :name name :file file
           :schema-file (tabularium--import-schema-file-default file)
           :last-used (float-time)))
    name))

;;; ** 1.6 Building One

(defun tabularium-pivot--groupable (spec)
  "Return the ids of the columns of the source of SPEC a pivot can read."
  (delq nil (mapcar (lambda (c)
                      (let ((id (plist-get c :name)))
                        (and (tabularium-pivot--column-sql spec id) id)))
                    (plist-get (tabularium-pivot--source spec) :columns))))

(defun tabularium-pivot--data-values (spec field)
  "Return the values of FIELD of SPEC in the data, as (VALUE . LABEL).

Blank is one value however it was stored, and comes last.  A foreign key is
labeled with the first `:display' column of its parent, since a column
headed 12 says less than one headed with the surgeon it stands for."
  (let* ((expr (tabularium-pivot--group-sql
                (tabularium-pivot--column-sql
                 spec (tabularium-pivot--field-column field))
                (tabularium-pivot--field-by field)))
         (display (car (tabularium-pivot--field-display spec field)))
         (rows (tabularium-db-query
                tabularium--db
                (format "SELECT DISTINCT %s%s FROM %s ORDER BY 1"
                        expr (if display (concat ", " (nth 3 display)) "")
                        (tabularium-db-sql-name
                         (tabularium-schema-table (tabularium-pivot--source spec))))))
         (out '())
         (blank nil))
    (dolist (r rows)
      (let ((v (car r))
            (d (cadr r)))
        (if (or (null v) (equal v ""))
            (setq blank t)
          (push (cons v (format "%s" (if (and display d (not (equal d ""))) d v)))
                out))))
    (nconc (nreverse out) (and blank (list (cons nil "(blank)"))))))

(defun tabularium-pivot--read-field (spec column)
  "Read how COLUMN of SPEC is grouped, and return it as a field."
  (let ((type (tabularium-pivot--column-type spec column))
        (from (tabularium-pivot--source-column spec column)))
    (cond
     ((memq type '(date datetime))
      ;; A value, spelled as the spec writes it: `:by year'.
      (let ((by (completing-read
                 (tabularium--prompt "Group `%s' by [exact]: "
                                     (tabularium-pivot--field-label spec column))
                 (cons "exact" (mapcar (lambda (p) (symbol-name (car p)))
                                       tabularium-pivot-periods))
                 nil t nil nil "exact")))
        (if (member by '("exact" "")) column (list column :by (intern by)))))
     ;; A key is a name, not a quantity; binning one groups nothing.
     ((and (tabularium-pivot--numeric-p type)
           (not (plist-get from :pk))
           (not (tabularium-column-fk from)))
      (let ((width nil))
        (while (not width)
          (let ((answer (string-trim
                         (read-string
                          (tabularium--prompt "Bins of `%s' [empty for exact values]: "
                                              (tabularium-pivot--field-label spec column))))))
            (cond ((string-empty-p answer) (setq width 'exact))
                  ((and (string-match-p "\\`[0-9]*\\.?[0-9]+\\'" answer)
                        (> (string-to-number answer) 0))
                   (setq width (string-to-number answer)))
                  (t (message "`%s' is not a positive number" answer)
                     (sit-for 1)))))
        (if (eq width 'exact) column (list column :by width))))
     (t column))))

(defun tabularium-pivot--read-rows (spec)
  "Read the row fields of the pivot SPEC begins."
  (let ((picked (let ((tabularium--candidate-columns
                       (plist-get (tabularium-pivot--source spec) :columns)))
                  (tabularium--complete-columns
                   (tabularium--prompt
                    "Group rows of `%s' by [<<NONE>>, or comma-separated]: "
                    (tabularium-table-label (plist-get spec :source)))
                   (cons "<<NONE>>"
                         (mapcar #'symbol-name (tabularium-pivot--groupable spec)))
                   nil t))))
    ;; An empty answer is not always possible to give: completion that
    ;; takes RET as the first candidate never returns one.  <<NONE>> is.
    (mapcar (lambda (p) (tabularium-pivot--read-field spec (intern p)))
            (delete-dups (cl-remove-if (lambda (p) (or (equal p "<<NONE>>")
                                                       (string-empty-p (string-trim p))))
                                       picked)))))

(defun tabularium-pivot--read-across (spec rows)
  "Read the column field of the pivot SPEC begins with ROWS, or nil."
  (let* ((taken (mapcar #'tabularium-pivot--field-name rows))
         (ids (cl-remove-if (lambda (s) (memq (intern s) taken))
                            (mapcar #'symbol-name (tabularium-pivot--groupable spec))))
         (pick (let ((tabularium--candidate-columns
                      (plist-get (tabularium-pivot--source spec) :columns)))
                 (tabularium--complete-column "Cross-tabulate by [<<NONE>>]: "
                                              (cons "<<NONE>>" ids)
                                              nil t nil nil "<<NONE>>"))))
    (unless (or (equal pick "<<NONE>>") (string-empty-p (string-trim pick)))
      (tabularium-pivot--read-field spec (intern pick)))))

(defun tabularium-pivot--read-values (spec field)
  "Read which values of FIELD the pivot SPEC gives columns to.

A `choice' column offers its choices in their declared order, then
anything the data holds beside them.  All of them is the default,
which is refused past `tabularium-pivot-max-values' and asked again."
  (let* ((column (tabularium-pivot--field-column field))
         (from (tabularium-pivot--source-column spec column))
         (found (tabularium-pivot--data-values spec field))
         (choices (and (not (tabularium-pivot--field-by field))
                       (plist-get from :choice)))
         (pairs (append (mapcar (lambda (c) (cons c (format "%s" c))) choices)
                        (cl-remove-if (lambda (p) (member (car p) choices)) found)))
         ;; Picked several at once, so a comma inside a value is shown as
         ;; the low comma that looks like one; the separator is a comma.
         (named (mapcar (lambda (n)
                          (cons (car (tabularium--candidates-for-several (list (car n))))
                                (cdr n)))
                        (tabularium-pivot--value-names pairs)))
         (picked nil))
    (unless pairs
      (user-error "`%s' holds no values to cross-tabulate"
                  (tabularium-pivot--field-label spec column)))
    (while (not picked)
      (let* ((answer (tabularium--read-multiple
                      (tabularium--prompt
                       "Columns for the values of `%s' [<<ALL>>, or comma-separated]: "
                       column)
                      (tabularium--mark-sentinels (cons "<<ALL>>" (mapcar #'car named)))
                      nil t nil nil "<<ALL>>"))
             (chosen (if (or (null answer) (member "<<ALL>>" answer))
                         pairs
                       (delq nil (mapcar (lambda (a) (cdr (assoc a named)))
                                         answer)))))
        (if (<= 1 (length chosen) tabularium-pivot-max-values)
            (setq picked chosen)
          (message "%d values chosen; a pivot takes from 1 to %d"
                   (length chosen) tabularium-pivot-max-values)
          (sit-for 2))))
    picked))

(defun tabularium-pivot--read-measures (spec)
  "Read the measures of the pivot SPEC begins, a count of rows by default."
  (let* ((usable (tabularium-pivot--groupable spec))
         (numeric (cl-remove-if-not
                   (lambda (id) (tabularium-pivot--numeric-p
                                 (tabularium-pivot--column-type spec id)))
                   usable))
         (shown (tabularium-table-label (plist-get spec :source)))
         (out '())
         (more t))
    (while more
      ;; A value, spelled as the spec writes it: `(:count)'.  <<DONE>>
      ;; stands in for the end of the list, as it does elsewhere.
      (let ((kind (completing-read
                   (if out "Another measure [<<DONE>>]: " "Measure [count]: ")
                   (tabularium--mark-sentinels
                    (append (and out '("<<DONE>>"))
                            '("count" "sum" "mean" "median" "mode" "min" "max")))
                   nil t nil nil (if out "<<DONE>>" "count"))))
        (cond
         ((member kind '("<<DONE>>" "")) (setq more nil))
         ((equal kind "count") (push (list :count) out))
         (t
          (let ((pool (if (member kind '("sum" "mean" "median")) numeric usable)))
            (if (null pool)
                (progn (message "`%s' has no number column; `%s' needs one" shown kind)
                       (sit-for 2))
              (push (list (intern (concat ":" kind))
                          (intern (let ((tabularium--candidate-columns
                                         (plist-get (tabularium-pivot--source spec)
                                                    :columns)))
                                    (tabularium--complete-column
                                     (tabularium--prompt "%s of which column in `%s': "
                                                         (capitalize kind) shown)
                                     (mapcar #'symbol-name pool) nil t))))
                    out)))))))
    (or (nreverse out) (list (list :count)))))

(defun tabularium-pivot--cross-symbol ()
  "Return the sign a suggested label crosses by, as the frame can show it."
  (if (char-displayable-p ?×) "×" "x"))

(defun tabularium-pivot--measure-mark (spec measure)
  "Return MEASURE of SPEC as a label writes it: n, or Σ EBL, or mean LOS."
  (let* ((column (cadr measure))
         (from (tabularium-pivot--source-column spec column))
         (shown (and column (or (plist-get from :label) (format "%s" column)))))
    (pcase (car measure)
      (:count (if shown (format "n %s" shown) "n"))
      (:sum (format "Σ %s" shown))
      (kind (format "%s %s" (substring (symbol-name kind) 1) shown)))))

(defun tabularium-pivot--suggested-label (spec)
  "Return the label to offer for the pivot SPEC describes.
The measures are named after a colon, so two pivots that group alike
and measure differently are told apart by name, not by a number."
  (let ((rows (mapconcat (lambda (f) (tabularium-pivot--field-label spec f))
                         (plist-get spec :rows) ", "))
        (across (plist-get spec :across)))
    (concat "[P] " (tabularium-table-label (plist-get spec :source))
            (if (string-empty-p rows) "" (concat " by " rows))
            (if across
                (format " %s %s" (tabularium-pivot--cross-symbol)
                        (tabularium-pivot--field-label spec across))
              "")
            ": "
            (mapconcat (lambda (m) (tabularium-pivot--measure-mark spec m))
                       (tabularium-pivot--measures spec) ", "))))

(defun tabularium--unique-label (label file)
  "Return LABEL, or LABEL<2> and upward where a table of FILE bears it.
Numbered as `generate-new-buffer-name' numbers a buffer whose name is
taken; a key, which must be an identifier, takes an underscore suffix
instead.  A label that carries a number already is renumbered, not
given two."
  (let* ((shown (mapcar #'tabularium-table-label
                        (tabularium--registry-schemata-for-file file)))
         (base (if (string-match "\\`\\(.*\\)<\\([0-9]+\\)>\\'" label)
                   (match-string 1 label)
                 label)))
    (if (not (member label shown))
        label
      (let ((n 2))
        (while (member (format "%s<%d>" base n) shown)
          (setq n (1+ n)))
        (format "%s<%d>" base n)))))

(defun tabularium--read-table-label (prompt suggested file)
  "Read with PROMPT the name of a new table of FILE, offering SUGGESTED.
An empty answer takes SUGGESTED: a table shown under an empty name is
shown under nothing at all.  A name another table of FILE shows takes
a number, as `tabularium--unique-label' gives it."
  (let* ((offered (tabularium--unique-label suggested file))
         (answer (string-trim (read-string prompt offered))))
    (tabularium--unique-label (if (string-empty-p answer) offered answer) file)))

(defun tabularium-pivot--suggested-name (spec)
  "Return the schema key to offer for the pivot SPEC describes.
Built from ids alone, so it is a name SQL takes as it stands."
  (let ((across (plist-get spec :across)))
    (tabularium--import-sanitize-column-name
     (string-join
      (append (list "pivot" (plist-get spec :source))
              (mapcar (lambda (f) (symbol-name (tabularium-pivot--field-name f)))
                      (plist-get spec :rows))
              (and across
                   (list "x" (symbol-name (tabularium-pivot--field-name across))))
              (mapcar #'tabularium-pivot--measure-name (tabularium-pivot--measures spec)))
      "_"))))

;;;###autoload (autoload 'tabularium-pivot-new "tabularium" nil t)
(defun tabularium-pivot-new ()
  "Build a pivot from a table or join in this database.

The source first, then the columns its rows are grouped by, then
optionally a column whose values become columns, and the measures
each cell holds.  A date may be grouped by a period and a number into
bins, which is what makes a pivot over a case log a table by year
rather than one row a day.

The row and column prompts take <<NONE>>, and the measures default to
a count of rows.  Only both fields empty is refused, since a pivot
groups by something."
  (interactive)
  (tabularium--ensure-db)
  (let ((tables (cl-remove-if-not #'tabularium--get-schema
                                  (tabularium-sibling-tables t)))
        (here (tabularium--current-table)))
    (unless tables
      (user-error "A pivot needs a table to draw on"))
    (let* ((source (tabularium--complete-table "Source table: " tables nil t nil nil
                                               (and (member here tables)
                                                    (not (tabularium-pivot-p here))
                                                    here)))
           (spec (list :source source)))
      (unless (tabularium-pivot--groupable spec)
        (user-error "`%s' has no column a pivot can group on"
                    (tabularium-table-label source)))
      (let* ((rows (tabularium-pivot--read-rows spec))
             (across (tabularium-pivot--read-across spec rows))
             (values (and across (tabularium-pivot--read-values spec across))))
        (unless (or rows across)
          (user-error "A pivot groups by at least one column; none was chosen"))
        (let* ((measures (tabularium-pivot--read-measures spec))
               (totals (and across
                            (y-or-n-p "Add a total column for each measure? "))))
          (setq spec (append spec
                             (and rows (list :rows rows))
                             (and across
                                  (list :across across
                                        :values (tabularium-pivot--written-values
                                                 values)))
                             (list :measures measures)
                             (and totals (list :totals t))))
          (tabularium-pivot--validate spec)
          (let* ((label (tabularium--read-table-label
                         "Name for the pivot table: "
                         (tabularium-pivot--suggested-label spec)
                         (tabularium--database-file)))
                 ;; Free across every table, this database's included:
                 ;; the same pivot built twice is two tables, not one
                 ;; written over the other.
                 (key (tabularium--next-free-name
                       (tabularium-pivot--suggested-name spec)
                       (lambda (c) (assoc c tabularium-schemata)))))
            (tabularium-pivot-define key spec)
            (let ((plist (tabularium--get-schema key)))
              (setcdr (assoc key tabularium-schemata)
                      (plist-put (copy-sequence plist) :label label)))
            (tabularium--save-schema-to-file key)
            (tabularium-view)
            (message "Displaying `%s'" label)))))))

;;; ** 1.7 Describing One

(defun tabularium-pivot--unlisted-values (spec)
  "Return the values of the column field of SPEC that receive no column."
  (let ((listed (mapcar (lambda (p) (and (car p) (format "%s" (car p))))
                        (tabularium-pivot--values spec))))
    (cl-remove-if (lambda (p) (member (and (car p) (format "%s" (car p))) listed))
                  (tabularium-pivot--data-values spec (plist-get spec :across)))))

(defun tabularium--pivot-describe (name)
  "Show what pivot NAME groups and measures, and its SQL.  Return the buffer."
  (tabularium--show-details
   "*Tabularium Pivot Details*"
   (lambda ()
     (tabularium--in-schema name
       (when tabularium--db (ignore-errors (tabularium--ensure-db)))
       (tabularium-pivot--draw name)))))

(defun tabularium-pivot--draw (name)
  "Draw what pivot NAME groups and measures, and its SQL, here."
  (let* ((spec (plist-get (tabularium--get-schema name) :pivot))
         (across (plist-get spec :across))
         (sql (tabularium-pivot--sql spec))
         (unlisted (and across tabularium--db
                        (mapcar #'cdr (ignore-errors
                                        (tabularium-pivot--unlisted-values spec))))))
    (tabularium--details-begin (format "Pivot: %s" (tabularium-table-label name)))
    (tabularium--details-section "General")
    (tabularium--details-field "Source" (plist-get spec :source))
    (when (plist-get spec :rows)
      (tabularium--details-field "Rows" (mapconcat #'tabularium-pivot--field-text
                                                   (plist-get spec :rows) ", ")))
    (when across
      (tabularium--details-field
       "Across" (format "%s: %s%s" (tabularium-pivot--field-text across)
                        (mapconcat #'cdr (tabularium-pivot--values spec) ", ")
                        (if (plist-get spec :totals) ", and a total" ""))))
    ;; As the spec writes them: `count', `mean los'.
    (tabularium--details-field
     "Measures" (mapconcat (lambda (m)
                             (string-trim (format "%s %s" (substring (symbol-name (car m)) 1)
                                                  (or (cadr m) ""))))
                           (tabularium-pivot--measures spec) ", "))
    (when unlisted
      (tabularium--details-field
       "Unlisted" (format "%s; %s"
                          (if (> (length unlisted) 3)
                              (format "%s, and %d more"
                                      (string-join (seq-take unlisted 3) ", ")
                                      (- (length unlisted) 3))
                            (tabularium--and-list unlisted))
                          (if (plist-get spec :totals)
                              "counted in the total alone"
                            "counted in no column"))))
    (tabularium--details-section "SQL")
    (dolist (line (tabularium--details-sql-lines sql))
      (insert line "\n"))
    (tabularium--details-end)))

;;; * 2 Provide

(provide 'tabularium-pivot)

;;; tabularium-pivot.el ends here
