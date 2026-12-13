;;; tabularium-filter.el --- Filtering and find/replace for Tabularium  -*- lexical-binding: t; -*-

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

;; Filter rules over rows and columns, and find and replace.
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
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-complete)
(require 'tabularium-wizard)
(require 'tabularium-undo)
(require 'tabularium-registry)
(require 'tabularium-import)
(require 'tabularium-entry)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--build-order-clause "tabularium-edit")
(declare-function tabularium--highlight-row-alist "tabularium-highlight")
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--refuse-ordinal-at-point "tabularium-edit")
(declare-function tabularium--highlight-read-face "tabularium-highlight")
(declare-function tabularium--id-at-point "tabularium-view")
(declare-function tabularium--view-column-pad "tabularium-view")
(declare-function tabularium--view-ordered-visible-columns "tabularium-view")
(declare-function tabularium--view-update-mark-display "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-filter-mode-map)

;;; * 1 Filter

;;; ** 1.1 SQL of a Rule

(defun tabularium--filter-column-condition (column op value &optional value2)
  "Return the SQL condition for one COLUMN, OP, and VALUE.
OP is nil (substring LIKE), `= ', a numeric comparison
\(`> ' `>= ' `< ' `<= ' `!= '), one of the chronological
comparisons `before', `after', and `between', or `in', for which
VALUE is a list of values.  VALUE is otherwise coerced to a string;
VALUE2 is the upper bound of a `between' range.

The chronological operators compare as text rather than casting to a
number, because ISO date, time, and datetime strings already order
chronologically.

A number compared for equality with a column computed in SQL is
matched as a number and as text.  A stored column converts the value
to its own type before comparing, but an expression has no type to
convert to, and the number 2 it computes is not the text 2."
  (let* ((vstr (format "%s" value))
         (column (or (tabularium--column-sql-ref column)
                     (user-error
                      "Column `%s' is computed in Emacs Lisp and has no SQL form"
                      (tabularium--column-label column))))
         (either (and (string-prefix-p "(" column)
                      (tabularium-filter--numeric-operand-p vstr)
                      (format "(%s, %s)" (string-trim vstr)
                              (tabularium-db-sql-quote vstr)))))
    (pcase op
      ('= (if either
              (format "%s IN %s" column either)
            (format "%s = %s" column (tabularium-db-sql-quote vstr))))
      ('!= (if either
               (format "%s NOT IN %s" column either)
             (format "%s <> %s" column (tabularium-db-sql-quote vstr))))
      ('> (format "CAST(%s AS REAL) > %s" column
                  (tabularium-db-sql-quote vstr)))
      ('>= (format "CAST(%s AS REAL) >= %s" column
                   (tabularium-db-sql-quote vstr)))
      ('< (format "CAST(%s AS REAL) < %s" column
                  (tabularium-db-sql-quote vstr)))
      ('<= (format "CAST(%s AS REAL) <= %s" column
                   (tabularium-db-sql-quote vstr)))
      ('before (format "%s < %s" column (tabularium-db-sql-quote vstr)))
      ('after (format "%s > %s" column (tabularium-db-sql-quote vstr)))
      ;; One of a list of values, as the parents of the rows a child
      ;; view shows; none matches nothing.
      ('in (if value
               (format "%s IN (%s)" column
                       (mapconcat (lambda (v) (tabularium-db-sql-quote (format "%s" v)))
                                  value ", "))
             "0"))
      ('duplicate
       (format "%s IN (SELECT %s FROM %s GROUP BY %s HAVING COUNT(*) > 1)"
               column column (tabularium-db-sql-name (tabularium-schema-table))
               column))
      ('unique
       (format "%s IN (SELECT %s FROM %s GROUP BY %s HAVING COUNT(*) = 1)"
               column column (tabularium-db-sql-name (tabularium-schema-table))
               column))
      ('regexp (tabularium-db-regexp-clause
                tabularium--db column vstr tabularium-case-sensitive))
      ((pred tabularium-filter--interval-op-p)
       (tabularium-filter--interval-bounds-sql op column vstr (format "%s" value2)))
      (_ (tabularium-db-build-like-clause
          column vstr tabularium-case-sensitive)))))

(defun tabularium-filter--rule-sql (rule)
  "Return the SQL condition for a single filter RULE.
A RULE carries `:columns' (a list of column-name strings) and an
optional `:op'.  The same VALUE is tested against every column with
OP and the per-column conditions are joined with OR, so a one-column rule and
a multi-column rule are handled by the same path.  A `:raw' rule
\(from a saved view) supplies its SQL directly."
  (cond
   ((plist-get rule :raw)
    (plist-get rule :sql))
   (t
    (let* ((op (plist-get rule :op))
           (value (plist-get rule :value))
           (columns (or (plist-get rule :columns)
                        (and (plist-get rule :column)
                             (list (plist-get rule :column)))))
           (value2 (plist-get rule :value2))
           (conditions (mapcar (lambda (f)
                                 (tabularium--filter-column-condition
                                  f op value value2))
                               columns)))
      ;; A rule carrying :rows applies only within those row ids, which is
      ;; what lets two rules cover different ranges in one stack.
      (let ((sql (if (cdr conditions)
                     (format "(%s)" (string-join conditions " OR "))
                   (car conditions)))
            (rows (plist-get rule :rows)))
        (if rows
            (format "(%s AND %s IN (%s))"
                    sql
                    (tabularium-db-sql-name (tabularium--primary-key-name))
                    (tabularium--sql-ids rows))
          sql))))))

(defun tabularium--build-filter-clause ()
  "Build a SQL WHERE clause fragment from `tabularium--filter-rules'.
Returns nil if no filters are set.  The foreign key rules come first, each
joined with AND to all that follows, as `tabularium--fk-rule-p' says
they are; the other rules follow, combined as
`tabularium-filter--rules-sql' combines them."
  (let* ((rules (tabularium-filter--row-filter-rules))
         (fk-rules (mapcar (lambda (r) (format "(%s)" (tabularium-filter--rule-sql r)))
                           (cl-remove-if-not #'tabularium--fk-rule-p rules)))
         (rest (tabularium-filter--rules-sql
                (cl-remove-if #'tabularium--fk-rule-p rules))))
    (cond ((null fk-rules) rest)
          ((null rest) (string-join fk-rules " AND "))
          (t (format "%s AND (%s)" (string-join fk-rules " AND ") rest)))))

(defun tabularium-filter--rules-sql (rules)
  "Return the SQL condition that RULES make together, or nil for none.
Each rule is combined with all the rules above it, left to right, as
the stack reads and as `tabularium-filter--row-matches-rules-p' judges it:
with SQL's precedence, a stack of A, OR B, AND C meant A or both B and
C.  Only the first rule may omit a connective; a non-first rule with a
nil `:connective' is joined with an implicit AND, so a malformed stack
can never produce two adjacent parenthesized clauses with nothing
between them."
  (let ((acc nil)
        (n 0))
    (dolist (rule rules)
      (let ((sql (tabularium-filter--rule-sql rule))
            (conn (plist-get rule :connective)))
        (setq acc
              (if (null acc)
                  ;; The first rule has no rule above it to combine
                  ;; with, so its connective may mean negation, as
                  ;; "everything except ...".
                  (if (eq conn 'not)
                      (format "NOT (%s)" sql)
                    (format "(%s)" sql))
                (format "%s %s (%s)"
                        (if (> n 1) (format "(%s)" acc) acc)
                        (pcase conn
                          ('or "OR") ('and-not "AND NOT") ('or-not "OR NOT")
                          (_ "AND"))
                        sql)))
        (cl-incf n)))
    acc))

;;; ** 1.2 Filtering in Emacs

(defcustom tabularium-post-fetch-row-cap 20000
  "Maximum rows fetched when a filter or sort runs in Emacs Lisp.
Filtering or sorting by an elisp `:computed' column cannot be pushed
into SQL, so the rows must be fetched first and processed here.  That
means the page limit can only be applied afterward; this cap bounds
the intermediate fetch.  Exceeding it signals an error rather than
silently truncating, which would show a wrong answer."
  :type 'integer
  :group 'tabularium)

(defun tabularium-filter--column-elisp-computed-p (column)
  "Return non-nil if COLUMN (a name string or symbol) is elisp-computed.
Such a column has no SQL form, so filtering or sorting by it has to
happen in Emacs after the rows are fetched."
  (let* ((sym (if (stringp column) (intern column) column))
         (plist (ignore-errors (tabularium--column-by-name sym))))
    (and plist
         (tabularium--computed-column-p plist)
         (not (tabularium--computed-sql-expression plist)))))

(defun tabularium--filter-elisp-column ()
  "Return the first column computed in Emacs Lisp a row filter rule names.
The column is a symbol; nil when no rule names one."
  (cl-loop for rule in (tabularium-filter--row-filter-rules)
           for column = (cl-find-if #'tabularium-filter--column-elisp-computed-p
                                    (or (plist-get rule :columns)
                                        (and (plist-get rule :column)
                                             (list (plist-get rule :column)))))
           when column return (if (stringp column) (intern column) column)))

(defun tabularium-filter--post-fetch-p ()
  "Return non-nil if any row filter rule names an elisp-computed column."
  (and (tabularium--filter-elisp-column) t))

(defun tabularium-filter--sort-post-fetch-p ()
  "Return non-nil if any sort key in force is an elisp-computed column.
The interactive sort, or the schema's default; see
`tabularium--effective-sort-keys'."
  (cl-some (lambda (k) (tabularium-filter--column-elisp-computed-p (car k)))
           (tabularium--effective-sort-keys)))

(defun tabularium--post-fetch-p ()
  "Return non-nil when filtering or sorting must happen in Emacs."
  (or (tabularium-filter--post-fetch-p) (tabularium-filter--sort-post-fetch-p)))

(defun tabularium-filter--ordered-ids ()
  "Return the keys of the rows the filter admits, in the order of the sort.
Both are judged in Emacs, as the view judges them when a filter rule or
sort key names a column computed in Emacs Lisp, over every row of the
table, up to `tabularium-post-fetch-row-cap'."
  (let* ((all (tabularium--schema-columns))
         (in-lisp (cl-remove-if-not
                   (lambda (c) (tabularium-filter--column-elisp-computed-p
                                (plist-get c :name)))
                   all))
         (rows (tabularium-db-query
                tabularium--db
                (format "SELECT %s FROM %s LIMIT %d"
                        (string-join
                         (cons (tabularium-db-sql-name (tabularium--primary-key-name))
                               (tabularium--build-select-with-computed all))
                         ", ")
                        (tabularium-db-sql-name (tabularium-schema-table))
                        (1+ tabularium-post-fetch-row-cap)))))
    (when (> (length rows) tabularium-post-fetch-row-cap)
      (user-error
       "Filtering or sorting by a computed column needs more than %d rows; raise `tabularium-post-fetch-row-cap'"
       tabularium-post-fetch-row-cap))
    (mapcar #'car (tabularium--post-fetch-process
                   (tabularium--apply-elisp-computed rows all in-lisp 1)
                   all 1 tabularium-post-fetch-row-cap))))

(defun tabularium--row-selection ()
  "Return (WHERE . ORDER), SQL for the rows the view admits, in its order.
WHERE is the condition of the filter, nil for none, and ORDER the
ordering of the sort, as `tabularium--build-filter-clause' and
`tabularium--build-order-clause' give them.  When a filter rule or sort
key names a column computed in Emacs Lisp, which has no SQL form, the
rows are judged in Emacs, and WHERE and ORDER name their keys."
  (if (not (tabularium--post-fetch-p))
      (cons (tabularium--build-filter-clause) (tabularium--build-order-clause))
    (let ((ids (tabularium-filter--ordered-ids))
          (key (tabularium-db-sql-name (tabularium--primary-key-name)))
          (n -1))
      (if (null ids)
          (cons "0" key)
        (cons (format "%s IN (%s)" key (tabularium--sql-ids ids))
              (format "CASE %s %s END" key
                      (mapconcat (lambda (id)
                                   (format "WHEN %s THEN %d"
                                           (tabularium-db-sql-quote id) (cl-incf n)))
                                 ids " ")))))))

(defun tabularium--row-filter-clause ()
  "Return an SQL condition that admits the rows the filter admits, or nil.
As `tabularium--build-filter-clause', but a filter that names a column
computed in Emacs Lisp is judged in Emacs; see `tabularium--row-selection'."
  (if (tabularium-filter--post-fetch-p)
      (car (tabularium--row-selection))
    (tabularium--build-filter-clause)))

(defun tabularium-filter--value-matches-p (value op target &optional target2)
  "Return non-nil if VALUE satisfies OP against TARGET (and TARGET2).
The Emacs-side twin of `tabularium--filter-column-condition', used when a
rule cannot be expressed in SQL.  Comparison follows the same rules:
numeric operators compare numerically, chronological ones compare ISO
text, and the default is a substring test honoring
`tabularium-case-sensitive'."
  (let ((v (if value (format "%s" value) ""))
        (tv (format "%s" target)))
    (pcase op
      ('in (member v (mapcar (lambda (x) (format "%s" x)) target)))
      ('= (string= v tv))
      ('!= (not (string= v tv)))
      ('> (> (string-to-number v) (string-to-number tv)))
      ('>= (>= (string-to-number v) (string-to-number tv)))
      ('< (< (string-to-number v) (string-to-number tv)))
      ('<= (<= (string-to-number v) (string-to-number tv)))
      ('before (string< v tv))
      ('after (string> v tv))
      ((pred tabularium-filter--interval-op-p)
       (tabularium-filter--interval-matches-p op v tv (format "%s" target2)))
      ('regexp (let ((case-fold-search (not tabularium-case-sensitive)))
                 (and (string-match-p tv v) t)))
      (_ (let ((case-fold-search (not tabularium-case-sensitive)))
           (and (string-match-p (regexp-quote tv) v) t))))))

(defun tabularium-filter--rule-matches-p (rule alist)
  "Return non-nil if ALIST satisfies RULE.
ALIST maps column names to values for one row.  As in SQL, the rule's
value is tested against every column in `:columns' and the results are
joined with OR."
  (let ((op (plist-get rule :op))
        (value (plist-get rule :value))
        (value2 (plist-get rule :value2))
        (columns (or (plist-get rule :columns)
                     (and (plist-get rule :column)
                          (list (plist-get rule :column))))))
    ;; A rule limited to certain rows never applies outside them.
    (when (and (plist-get rule :rows)
               (not (member (cdr (assq (tabularium--primary-key-name) alist))
                            (plist-get rule :rows))))
      (setq columns nil))
    (cl-some (lambda (f)
               (let ((sym (if (stringp f) (intern f) f)))
                 (tabularium-filter--value-matches-p
                  (cdr (assq sym alist)) op value value2)))
             columns)))

(defun tabularium-filter--row-matches-filter-stack-p (alist)
  "Return non-nil if ALIST satisfies the whole filter stack.
Rules combine left to right with their connectives, exactly as
`tabularium--build-filter-clause' composes the SQL, and every foreign key
rule must hold as well."
  (and (cl-every (lambda (r) (tabularium-filter--rule-matches-p r alist))
                 (cl-remove-if-not #'tabularium--fk-rule-p
                                   (tabularium-filter--row-filter-rules)))
       (tabularium-filter--row-matches-rules-p
        (cl-remove-if #'tabularium--fk-rule-p (tabularium-filter--row-filter-rules))
        alist)))

(defun tabularium-filter--row-matches-rules-p (rules alist)
  "Return non-nil if ALIST satisfies RULES, combined left to right."
  (let ((result t)
        (first t))
    (dolist (rule rules)
      (let ((v (tabularium-filter--rule-matches-p rule alist))
            (conn (plist-get rule :connective)))
        (cond
         ;; Mirrors the SQL: a leading `not' inverts the first rule.
         (first (setq result (if (eq conn 'not) (not v) v)))
         ((eq conn 'or) (setq result (or result v)))
         ((eq conn 'and-not) (setq result (and result (not v))))
         ((eq conn 'or-not) (setq result (or result (not v))))
         (t (setq result (and result v)))))
      (setq first nil))
    result))

(defun tabularium-filter--compare-values (a b)
  "Compare A and B, numerically when both look numeric, else as text.
Returns a negative number, zero, or a positive number."
  (let ((sa (if a (format "%s" a) ""))
        (sb (if b (format "%s" b) "")))
    (if (and (string-match-p "\\`[-+]?[0-9.]+\\'" sa)
             (string-match-p "\\`[-+]?[0-9.]+\\'" sb))
        (let ((na (string-to-number sa)) (nb (string-to-number sb)))
          (cond ((< na nb) -1) ((> na nb) 1) (t 0)))
      (cond ((string< sa sb) -1) ((string< sb sa) 1) (t 0)))))

(defun tabularium--post-fetch-process (rows visible-columns display-offset limit)
  "Filter, sort, and truncate ROWS in Emacs, to LIMIT rows.
VISIBLE-COLUMNS and DISPLAY-OFFSET place each column in the view.
Used when a filter rule or sort key names an elisp-computed column, whose
value exists only after `tabularium--apply-elisp-computed' has run.  The
whole filter stack is evaluated here (splitting it would be wrong for
`OR' connectives), then every sort key is applied, then LIMIT.

Signals an error when a referenced computed column is not visible, since
its value is not present in the fetched rows.  A key of the schema's
default sort that names a hidden one is passed over instead: the view
is still opened, sorted by the keys it can read.

ROWS lead with the key, which breaks the ties the other keys leave."
  (let ((names (mapcar (lambda (f) (plist-get f :name)) visible-columns))
        (key (tabularium--primary-key-name))
        (keys (tabularium--effective-sort-keys)))
    (dolist (column (append
                     (cl-mapcan (lambda (r)
                                  (copy-sequence
                                   (or (plist-get r :columns)
                                       (and (plist-get r :column)
                                            (list (plist-get r :column))))))
                                tabularium--filter-rules)
                     (mapcar #'car tabularium--sort-columns)))
      (let ((sym (if (stringp column) (intern column) column)))
        (when (and (tabularium-filter--column-elisp-computed-p sym)
                   (not (memq sym names)))
          (user-error
           "Column `%s' is computed in Emacs Lisp; show the column to filter or sort by it"
           (tabularium--column-label sym)))))
    (let* ((alist-of (lambda (row)
                       (tabularium--highlight-row-alist row visible-columns
                                                        display-offset)))
           (kept (if tabularium--filter-rules
                     (cl-remove-if-not
                      (lambda (row)
                        (tabularium-filter--row-matches-filter-stack-p
                         (funcall alist-of row)))
                      rows)
                   rows))
           (value-of (lambda (k row)
                       (if (eq (car k) key)
                           (car row)
                         (let ((pos (cl-position (car k) names)))
                           (and pos (nth (+ display-offset pos) row))))))
           (sorted
            (sort (copy-sequence kept)
                  (lambda (a b)
                    (let ((res nil) (done nil))
                      (dolist (k keys)
                        (unless done
                          (let ((cmp (tabularium-filter--compare-values
                                      (funcall value-of k a)
                                      (funcall value-of k b))))
                            (unless (zerop cmp)
                              (setq res (if (eq (cdr k) 'desc)
                                            (> cmp 0)
                                          (< cmp 0))
                                    done t)))))
                      res)))))
      (if (> (length sorted) limit)
          (seq-take sorted limit)
        sorted))))

;;; ** 1.3 Column Rules

(defun tabularium-filter--row-filter-rules ()
  "Return the row-scoped rules of the filter stack.
A rule with no `:scope' is a row rule, so existing stacks and saved
views keep their meaning."
  (cl-remove-if (lambda (r) (eq (plist-get r :scope) 'column))
                tabularium--filter-rules))

(defun tabularium--column-filter-rules ()
  "Return the column-scoped rules of the filter stack.
These select which columns stay on screen, judged over the values in
each column rather than over each row."
  (cl-remove-if-not (lambda (r) (eq (plist-get r :scope) 'column))
                    tabularium--filter-rules))

(defun tabularium-filter--column-rule-values (rule rows idx display-offset)
  "Return the values of ROWS that RULE judges for the column at IDX.
DISPLAY-OFFSET places the column in the view.
A rule carrying `:rows' is judged only over those row ids, so a column
rule can ask about one row or a range rather than the whole column."
  (let ((ids (plist-get rule :rows)))
    (mapcar (lambda (r) (nth (+ display-offset idx) r))
            (if ids
                (cl-remove-if-not (lambda (r) (member (car r) ids)) rows)
              rows))))

(defun tabularium-filter--column-rule-matches-p (rule values)
  "Return non-nil if VALUES, one column's cells, satisfy RULE.
A column matches when any of its cells does---the column analog of a
row matching when the tested column does.  The `nonempty' operator is
the exception: it asks only whether the column holds any value at all,
which is what hides columns that are empty in the current view."
  (let ((op (plist-get rule :op))
        (value (plist-get rule :value))
        (value2 (plist-get rule :value2)))
    (if (eq op 'nonempty)
        (cl-some (lambda (v)
                   (and v (not (string-empty-p (string-trim (format "%s" v))))))
                 values)
      (cl-some (lambda (v)
                 (tabularium-filter--value-matches-p v op value value2))
               values))))

(defun tabularium-filter--column-matches-rules-p (column-name rows idx display-offset)
  "Return non-nil if COLUMN-NAME, at IDX, passes the rule stack over ROWS.
DISPLAY-OFFSET places the column in the view.
Each rule is judged over the rows it names, so rules restricted to
different rows can share one stack.  A rule carrying `:columns' applies
only to those columns: for any other column it is skipped entirely, so
the column passes through untouched rather than being judged---and
possibly hidden---by a rule that was never meant for it.  The first
applicable rule is the base; a column no rule applies to is kept."
  (let ((result t)
        (first t))
    (dolist (rule (tabularium--column-filter-rules))
      (let ((cols (plist-get rule :columns)))
        (when (or (null cols) (memq column-name cols))
          (let ((m (tabularium-filter--column-rule-matches-p
                    rule (tabularium-filter--column-rule-values
                          rule rows idx display-offset)))
                (conn (plist-get rule :connective)))
            (cond
             ;; Mirrors the row path: the first rule combines with
             ;; nothing, so its connective says only whether it is
             ;; inverted.
             (first (setq result (if (eq conn 'not) (not m) m)))
             ((eq conn 'or) (setq result (or result m)))
             ((eq conn 'and-not) (setq result (and result (not m))))
             ((eq conn 'or-not) (setq result (or result (not m))))
             (t (setq result (and result m))))
            (setq first nil)))))
    result))

(defun tabularium--column-rules-delete (rows visible-columns display-offset)
  "Return the ids of VISIBLE-COLUMNS that the column rules reject.
ROWS are the fetched rows and DISPLAY-OFFSET the leading primary-key
slot.  The primary key is never rejected, since it identifies the row."
  (let ((primary (tabularium--primary-key-name))
        (drop '())
        (idx -1))
    (dolist (f visible-columns)
      (cl-incf idx)
      (let ((id (plist-get f :name)))
        (unless (eq id primary)
          (unless (tabularium-filter--column-matches-rules-p id rows idx display-offset)
            (push id drop)))))
    (nreverse drop)))

;;; ** 1.4 Intervals

(defun tabularium-filter--numeric-operand-p (value)
  "Return non-nil when VALUE is read as a bare number.
Used to tell a numeric `between' from a chronological one: ISO
date strings order correctly as text, so the two share an operator,
but \"10\" sorts before \"5\" as text and after it as a number."
  (and value
       (string-match-p "\\`-?[0-9]+\\(\\.[0-9]+\\)?\\'"
                       (string-trim (format "%s" value)))))

(defconst tabularium-filter--interval-ops
  '((between       "[RANGE]"     "∈" nil)
    (between-x     "(RANGE)"     "∈" nil)
    (between-l     "[RANGE)"     "∈" nil)
    (between-r     "(RANGE]"     "∈" nil)
    (not-between   "NOT [RANGE]" "∉" t)
    (not-between-x "NOT (RANGE)" "∉" t)
    (not-between-l "NOT [RANGE)" "∉" t)
    (not-between-r "NOT (RANGE]" "∉" t))
  "The interval comparisons: OP, prompt notation, display glyph, negated.
Mathematical bracket notation names them because it is unambiguous
about the ends without needing a gloss: a square bracket includes the
bound and a parenthesis excludes it.

The complement is spelled `NOT' rather than `!' because `!' is
already the negation dispatcher in Orderless and similar completion
styles---typing it there subtracts candidates instead of selecting
them, so the four forms it was meant to name were the four it hid.
The word also gives them a shared prefix, so typing `NOT' narrows to
exactly those four, and the capitalization matches the other literal
choices the prompts offer: `AND', `AND NOT', `<<RANGE>>'.  `between'
is the closed interval and keeps its name for
the sake of rules already written to schema files.")

(defun tabularium--interval-choices ()
  "Return the interval notations, in table order, for an operator prompt."
  (mapcar #'cadr tabularium-filter--interval-ops))

(defun tabularium--interval-op (choice)
  "Return the interval operator CHOICE names, or nil when it names none.
CHOICE is a string from an operator prompt, matched against the
notations in `tabularium-filter--interval-ops'."
  (car (cl-find-if (lambda (row) (equal (cadr row) choice))
                   tabularium-filter--interval-ops)))

(defun tabularium-filter--interval-glyph (op)
  "Return the display glyph for interval operator OP."
  (nth 2 (assq op tabularium-filter--interval-ops)))

(defun tabularium-filter--interval-negated-p (op)
  "Return non-nil when interval operator OP admits values outside the range."
  (nth 3 (assq op tabularium-filter--interval-ops)))

(defun tabularium-filter--interval-base-op (op)
  "Return the un-negated interval operator matching OP.
The negated forms are exactly the complement of their positive twins,
so both the SQL and the predicate are written once and wrapped."
  (pcase op
    ('not-between 'between)
    ('not-between-x 'between-x)
    ('not-between-l 'between-l)
    ('not-between-r 'between-r)
    (_ op)))

(defun tabularium-filter--interval-op-p (op)
  "Return non-nil when OP is one of the interval comparisons."
  (and (assq op tabularium-filter--interval-ops) t))

(defun tabularium-filter--interval-bounds-sql (op column lo hi)
  "Return SQL comparing COLUMN against the interval OP spanning LO to HI.
Numeric bounds are cast so SQLite compares them as numbers; date bounds
are quoted and compared as text, where ISO order is chronological order
anyway.  SQL BETWEEN would serve the closed case, but it is closed on
both ends and most of these forms are not, so all of them are written
as a pair of comparisons and share one code path.  A negated operator
wraps that pair in NOT."
  (let* ((base (tabularium-filter--interval-base-op op))
         (numeric (and (tabularium-filter--numeric-operand-p lo)
                       (tabularium-filter--numeric-operand-p hi)))
         (lhs (if numeric (format "CAST(%s AS REAL)" column) column))
         (a (if numeric (string-trim lo) (tabularium-db-sql-quote lo)))
         (b (if numeric (string-trim hi) (tabularium-db-sql-quote hi)))
         (lo-op (if (memq base '(between between-l)) ">=" ">"))
         (hi-op (if (memq base '(between between-r)) "<=" "<"))
         (clause (format "(%s %s %s AND %s %s %s)" lhs lo-op a lhs hi-op b)))
    (if (tabularium-filter--interval-negated-p op)
        (format "NOT %s" clause)
      clause)))

(defun tabularium-filter--interval-matches-p (op value lo hi)
  "Return non-nil when VALUE falls inside the interval OP spanning LO to HI.
The post-fetch counterpart of `tabularium-filter--interval-bounds-sql', and
it draws the same numeric/chronological distinction: \"10\" sorts
before \"5\" as text and after it as a number."
  (let* ((base (tabularium-filter--interval-base-op op))
         (numeric (and (tabularium-filter--numeric-operand-p lo)
                       (tabularium-filter--numeric-operand-p hi)
                       (tabularium-filter--numeric-operand-p value)))
         (inside
          (if numeric
              (let ((v (string-to-number value))
                    (a (string-to-number lo))
                    (b (string-to-number hi)))
                (and (if (memq base '(between between-l)) (>= v a) (> v a))
                     (if (memq base '(between between-r)) (<= v b) (< v b))))
            (and (if (memq base '(between between-l))
                     (not (string< value lo))
                   (string> value lo))
                 (if (memq base '(between between-r))
                     (not (string> value hi))
                   (string< value hi))))))
    (if (tabularium-filter--interval-negated-p op) (not inside) inside)))

;;; ** 1.5 Descriptions of Rules

(defun tabularium-filter--quote-value (value)
  "Return VALUE for display, quoted unless it is read as a number.
Quoting keeps a text operand visually distinct from a numeric one, so
={name} ≈ \"2023\"= is plainly a substring test rather than arithmetic."
  (let ((str (format "%s" value)))
    (if (string-match-p "\\`-?[0-9.]+\\'" str)
        str
      (format "\"%s\"" str))))

(defun tabularium-filter--rule-desc--1 (rule)
  "Return a human-readable description for a single filter RULE.
Scope is shown by the brackets: \"[…]\" for a rule that selects rows and
\"{…}\" for one that selects columns, matching the bracket/brace pairs
used by the cell-motion keys."
  (cond
   ((eq (plist-get rule :scope) 'column)
    (let* ((op (plist-get rule :op))
           (rows (plist-get rule :rows))
           (cols (plist-get rule :columns))
           ;; A column rule acts on columns, the ={…}= scope with `*' for
           ;; all, and is judged over rows, the =[…]= search set.
           (target (if rows
                       (format "[%s]{%s}"
                               (tabularium--format-rows rows)
                               (tabularium--format-column-names
                                (mapcar #'tabularium--column-label cols)))
                     (format "{%s}" (tabularium--format-column-names
                                     (mapcar #'tabularium--column-label cols))))))
      (if (eq op 'nonempty)
          (format "%s non-empty" target)
        (format "%s %s %s" target
                (pcase op
                  ('= "=") ('!= "≠") ('> ">") ('>= "≥") ('< "<") ('<= "≤")
                  ('before "<") ('after ">") ('regexp "~")
                  ((pred tabularium-filter--interval-op-p)
                   (tabularium-filter--interval-glyph op))
                  (_ "≈"))
                (if (tabularium-filter--interval-op-p op)
                    (format "%s..%s"
                            (tabularium-filter--quote-value (plist-get rule :value))
                            (tabularium-filter--quote-value (plist-get rule :value2)))
                  (tabularium-filter--quote-value (plist-get rule :value)))))))
   ((plist-get rule :raw)
    (or (plist-get rule :desc) "view"))
   (t
    (let* ((op (plist-get rule :op))
           (value (plist-get rule :value))
           (columns (or (plist-get rule :columns)
                        (and (plist-get rule :column)
                             (list (plist-get rule :column)))))
           ;; Columns are named by their labels, as the header line names
           ;; them; `tabularium--column-label' takes the symbols of a rule
           ;; built by the detail view and the strings of one built by a
           ;; filter command alike.
           (column-str (let ((ns (mapcar #'tabularium--column-label columns)))
                         (if (> (length ns) 3)
                             (format "%d columns" (length ns))
                           (string-join ns ","))))
           (rows-str (if (plist-get rule :rows)
                         (format "[%s]"
                                 (tabularium--format-rows
                                  (plist-get rule :rows)))
                       ""))
           (op-str (pcase op
                     ('in "∈")
                     ('= "=") ('!= "≠") ('> ">") ('>= "≥")
                     ('< "<") ('<= "≤")
                     ('before "<") ('after ">")
                     ((pred tabularium-filter--interval-op-p)
                      (tabularium-filter--interval-glyph op))
                     ('regexp "~") ('duplicate "∈ dups") ('unique "∉ dups")
                     (_ "≈"))))
      (if (tabularium-filter--interval-op-p op)
          (format "%s{%s} %s %s..%s" rows-str column-str op-str
                  (tabularium-filter--quote-value value)
                  (tabularium-filter--quote-value (plist-get rule :value2)))
        (format "%s{%s} %s %s" rows-str column-str op-str
                (if (eq op 'in)
                    (if (<= (length value) 5)
                        (format "(%s)" (mapconcat #'tabularium-filter--quote-value value ", "))
                      (format "%d values" (length value)))
                  ;; A foreign key rule shows its parent row as the parent
                  ;; table names it, not by the key that it stores.
                  (or (plist-get rule :shown)
                      (tabularium-filter--quote-value value)))))))))

(defun tabularium-filter--rule-desc (rule)
  "Describe RULE, noting where it came from when a foreign key put it there.

A rule opened by `tabularium-view-children' is marked rather than
locked: the mark says why
the view is narrow, and removing it shows the whole table, which is a
reasonable thing to want after looking at one parent's rows."
  (let ((desc (tabularium-filter--rule-desc--1 rule))
        (from (plist-get rule :from-fk)))
    (if from
        (concat desc "; "
                (propertize (format "← %s" (tabularium-table-label from))
                            'face 'tabularium-fk-arrow-backward))
      desc)))

(defconst tabularium-filter--connective-symbols
  '((nil . "") (not . "¬ ") (and . " ∧ ") (or . " ∨ ")
    (and-not . " ∧¬ ") (or-not . " ∨¬ "))
  "Alist mapping logical connectives to display symbols.
A filter rule's connective combines it with the rules above:
conjunction (∧, AND), disjunction (∨, OR), and their negated
forms (∧¬, ∨¬).  The first rule has no connective (nil).")

(defun tabularium--filter-description (&optional full)
  "Return a human-readable description of all filter rules.
When more than three rules are active the middle rules are
elided as `…' to keep the modeline compact---e.g.,
=(a) ∧ … ∧ (d)=.  With FULL non-nil every rule is shown in full,
for contexts (prompts, the rules buffer) where space is ample.

The foreign key rules come first, joined to the rest by ∧ as the SQL joins
them; the rest, when there are several, are bracketed together."
  (when tabularium--filter-rules
    (let* ((fk-rules (mapcar (lambda (r) (concat "(" (tabularium-filter--rule-desc r) ")"))
                             (cl-remove-if-not #'tabularium--fk-rule-p
                                               tabularium--filter-rules)))
           (others (cl-remove-if #'tabularium--fk-rule-p tabularium--filter-rules))
           (parts '()))
      (dolist (rule others)
        (let ((connective-sym (alist-get (plist-get rule :connective)
                                         tabularium-filter--connective-symbols))
              (desc (tabularium-filter--rule-desc rule)))
          (push (concat (if parts connective-sym
                          (if (eq (plist-get rule :connective) 'not) connective-sym ""))
                        "(" desc ")")
                parts)))
      (setq parts (nreverse parts))
      (let ((rest (cond ((null parts) nil)
                        ((and (not full) (> (length parts) 3))
                         ;; Keep the first and last rule, eliding the
                         ;; middle with `…'; each part after the first
                         ;; carries its own connective glyph.
                         (concat (car parts) " …" (car (last parts))))
                        (t (string-join parts)))))
        (string-join (append fk-rules
                             (and rest (list (if (and fk-rules (cdr parts))
                                                 (concat "[" rest "]")
                                               rest))))
                     " ∧ ")))))

(defface tabularium-modeline-filter
  '((t (:inherit font-lock-warning-face)))
  "Face for the description of the filter in force, in the mode line.
Used by `tabularium--update-mode-name' to set the description apart
within `mode-name'."
  :group 'tabularium-faces)

(defun tabularium--update-mode-name ()
  "Set `mode-name' from the state of the view.
`Tabularium' is followed by `[RO]' when the table refuses modification,
and then by one bracketed description: that of the filter in force, in
`tabularium-modeline-filter', or else the name of the saved view
in force.

The name is worked out from that state alone.  Every command that
changes the state calls this function, as every refresh does, so that
none of them writes over what another has written."
  (let ((desc (tabularium--filter-description)))
    (setq mode-name
          (concat "Tabularium"
                  (and (ignore-errors (tabularium-schema-read-only-p)) "[RO]")
                  (cond
                   (desc
                    (concat "["
                            (propertize desc 'face
                                        'tabularium-modeline-filter)
                            "]"))
                   (tabularium--current-view
                    (format "[%s]" tabularium--current-view)))))
    (force-mode-line-update)))

;;; ** 1.6 Reading Rules

(defconst tabularium-filter--rule-types
  '("substring" "exact" "regexp" "numeric" "datetime" "unique" "duplicates")
  "Rule types shared by the filter and highlight stacks.
The same word means the same test on either side, so one vocabulary
describes both.")

(defun tabularium-filter--rule-type-column-types (rule-type)
  "Return the column types RULE-TYPE can sensibly search, or nil for any.
The rule type is chosen before the search set, so this is what narrows
the columns the search-set prompt offers: a numeric test is not offered
a text column to run against."
  (pcase rule-type
    ("numeric" '(integer number))
    ("datetime" '(date time datetime))
    (_ nil)))

(defun tabularium-filter--read-search-columns (column-types)
  "Prompt for the columns to search, restricted to COLUMN-TYPES when given.
The `<<ALL>>' sentinel (or an empty answer) searches every eligible
column.  Returns a list of column-name strings."
  (let* ((columns (tabularium--schema-columns))
         (eligible (if column-types
                       (cl-remove-if-not
                        (lambda (f) (memq (plist-get f :type) column-types))
                        columns)
                     columns))
         (names (cl-remove-if #'tabularium--hidden-made-key-p
                              (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                      eligible))))
    (unless names
      (user-error "No columns of the required type for this rule"))
    (let ((chosen (tabularium--complete-columns
                   "Search columns [<<ALL>>, or comma-separated]: "
                   (cons "<<ALL>>" names) nil t nil nil "<<ALL>>")))
      (if (or (null chosen) (member "<<ALL>>" chosen)) names chosen))))

(defun tabularium--read-row-restriction (prompt)
  "Return the row ids a rule should be limited to, or nil for every row.
PROMPT always offers <<ALL>> (every row) and <<RANGE>> (a custom
id/range restriction).  When rows are marked it also offers <<MARKED>>,
which becomes the default and shows the marked count; otherwise the
default is <<ALL>>, so the common every-row case takes the default.

Prompting every time---rather than only when rows happen to be marked---
keeps the restriction discoverable and puts <<RANGE>> within reach even
with nothing marked.  It is the row analog of
`tabularium-filter--read-column-restriction'; marks are the spreadsheet-style
way to gather rows first, offered as <<MARKED>> rather than applied
silently, since rows are often marked for something else entirely.

Choosing <<RANGE>> asks for rows or ranges of rows (\"1,3,5-9\"), parsed
by `tabularium--parse-row-spec': by their keys, or by their display
values when the table declares an integer display column.  An empty answer, like
<<ALL>>, means every row.

Rows may be marked at point, by value, or by position; see
`tabularium-view-mark' and `tabularium-view-mark-range'."
  (let* ((marked tabularium--marked-rows)
         (candidates (if marked
                         '("<<MARKED>>" "<<RANGE>>" "<<ALL>>")
                       '("<<ALL>>" "<<RANGE>>")))
         (default (if marked "<<MARKED>>" "<<ALL>>"))
         (choice (completing-read
                  (if marked
                      (format "%s (%d marked): " prompt (length marked))
                    (format "%s: " prompt))
                  (tabularium--mark-sentinels candidates) nil t nil nil default)))
    (cond
     ((equal choice "<<ALL>>") nil)
     ((equal choice "<<RANGE>>")
      (tabularium--parse-row-spec
       (read-string (tabularium--row-spec-prompt "Rows"))))
     (t (copy-sequence marked)))))

(defun tabularium-filter--read-column-restriction (prompt)
  "Return the column names a column rule may act on, or nil for every column.
PROMPT offers <<ALL>> (every column, and the default) or
a comma-separated list of the visible columns.  A column rule so
restricted hides---or, for a highlight, tints---only the chosen columns
and leaves the rest untouched, which is the column analog of
`tabularium--read-row-restriction'.  There is no way to mark columns, so
this prompt is the only way to scope a column rule to particular columns.
Returns a list of column-name symbols, or nil meaning every column."
  (let* ((columns (tabularium--view-ordered-visible-columns))
         (names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns)))
    (when names
      (let ((chosen (tabularium--complete-columns
                     (format "%s [<<ALL>>, or comma-separated]: " prompt)
                     (cons "<<ALL>>" names) nil t nil nil "<<ALL>>")))
        (unless (or (null chosen) (member "<<ALL>>" chosen))
          (mapcar #'intern chosen))))))

(defun tabularium-filter--read-rule-operand (rule-type dt-types)
  "Prompt for the operand of RULE-TYPE, naming the prompt after the operator.
DT-TYPES lists the date/time types of the columns of the table, which
give the format hint and the validation of a chronological operand.
Returns the list (OP VALUE VALUE2); a rule type that takes no operand
returns nil for both values.  A datetime rule adds, as a fourth
element, the date/time type the operand suits, which decides the
columns then offered."
  (pcase rule-type
    ("substring" (list nil (read-string "Substring: ") nil))
    ("exact" (list '= (read-string "String: ") nil))
    ("regexp" (list 'regexp (read-regexp "Regexp: ") nil))
    ("unique" (list 'unique nil nil))
    ("duplicates" (list 'duplicate nil nil))
    ("numeric"
     (let* ((choice (completing-read
                     "Comparison: "
                     (append '(">" ">=" "<" "<=" "=" "!=")
                             (tabularium--interval-choices))
                     nil t))
            (interval (tabularium--interval-op choice)))
       (if interval
           (list interval (read-string "From: ") (read-string "To: "))
         (let ((op (intern choice)))
           (list op (read-string (pcase op
                                   ('> "Greater than: ")
                                   ('>= "At least: ")
                                   ('< "Less than: ")
                                   ('<= "At most: ")
                                   ('= "Equals: ")
                                   (_ "Not equal to: ")))
                 nil)))))
    ("datetime"
     (let* ((choice (completing-read
                     "Comparison: "
                     (append '("before" "after" "exact")
                             (tabularium--interval-choices))
                     nil t))
            (op (pcase choice
                  ("before" 'before)
                  ("after" 'after)
                  ("exact" '=)
                  (_ (or (tabularium--interval-op choice) 'between))))
            (operand (tabularium--read-datetime-operand
                      (pcase op
                        ('before "Before")
                        ('after "After")
                        ('= "Equals")
                        (_ "From"))
                      (or dt-types '(datetime))))
            (type (cdr operand)))
       (list op (car operand)
             (unless (memq op '(before after =))
               (tabularium--wizard-read-validated
                (format "To [%s]: " (tabularium--datetime-format-hint type))
                type))
             type)))))

(defun tabularium--read-rule (feature)
  "Ask the shared questions of a new rule of FEATURE, `filter' or `highlight'.
The order runs from the test to what it applies to:

  rule type -> operand -> target -> search set -> row range

This mirrors the direct commands---`tabularium-view-filter-substring'
and its siblings name the rule type themselves and pick up at the
operand---so reaching the dispatcher from a direct command feels like
continuing the same conversation rather than starting a different one.

The rule types are all offered, since no columns have been chosen yet
to narrow them by; a type that no chosen column can support is caught
when the search set is read.

Returns a plist with :target, :rule-type, :op, :value, :value2, :columns,
:rows, :columns, and (for highlight) :face."
  (let* ((label (if (eq feature 'highlight) "Highlight" "Filter"))
         (rule-type (completing-read (format "%s rule type: " label)
                                     tabularium-filter--rule-types nil t))
         (dt-types (when (equal rule-type "datetime")
                     (or (tabularium--datetime-types (tabularium--schema-columns))
                         (user-error "No date, time, or datetime columns in this table"))))
         (operand (tabularium-filter--read-rule-operand rule-type dt-types))
         ;; The most common target leads and is the default: values for
         ;; highlight, rows for filter.
         (targets (if (eq feature 'highlight)
                      '("values" "rows" "columns")
                    '("rows" "columns")))
         (target (completing-read (format "%s target: " label)
                                  targets nil t nil nil (car targets)))
         ;; A column rule searches rows; everything else searches
         ;; columns, a value rule both.  The search set is narrowed to
         ;; the types the rule can test.
         (columns (unless (equal target "columns")
                    (tabularium-filter--read-search-columns
                     (if (nth 3 operand)
                         (tabularium--datetime-compatible-types (nth 3 operand))
                       (tabularium-filter--rule-type-column-types rule-type)))))
         ;; A column rule may also be scoped to the columns it can
         ;; hide or tint.  Row and value rules name their search set
         ;; instead.
         (col-restriction (when (equal target "columns")
                            (tabularium-filter--read-column-restriction
                             "Restrict to columns")))
         ;; Every target takes a row restriction: a column rule is judged
         ;; over these rows; a row or value rule applies only within them.
         (rows (tabularium--read-row-restriction "Search rows")))
    (list :target target :rule-type rule-type
          :op (nth 0 operand) :value (nth 1 operand) :value2 (nth 2 operand)
          :columns columns :rows rows :columns col-restriction
          :face (when (eq feature 'highlight)
                  (tabularium--highlight-read-face)))))

(defun tabularium--datetime-column-type (columns)
  "Return the shared date/time type of COLUMNS, or `datetime' when mixed.
COLUMNS is a list of column-name strings.  The type selects the input
format and validation for the chronological prompts."
  (let ((types (delete-dups
                (delq nil
                      (mapcar (lambda (n)
                                (plist-get (tabularium--column-by-name
                                            (if (stringp n) (intern n) n))
                                           :type))
                              columns)))))
    (if (= 1 (length types)) (car types) 'datetime)))

(defun tabularium--datetime-format-hint (type)
  "Return the input-format hint string for a date/time TYPE."
  (pcase type
    ('date "YYYY-MM-DD")
    ('time "HH:MM[:SS]")
    (_ "YYYY-MM-DD HH:MM[:SS]")))

(defun tabularium--datetime-types (columns)
  "Return the date/time types of the column plists COLUMNS, in a fixed order."
  (cl-remove-if-not
   (lambda (type)
     (cl-some (lambda (f) (eq (plist-get f :type) type)) columns))
   '(date time datetime)))

(defun tabularium--datetime-compatible-types (type)
  "Return the column types that an operand of date/time TYPE may be compared to.
A date and a datetime compare in ISO order as text, so either operand
suits either column; a time compares only with times."
  (if (eq type 'time) '(time) '(date datetime)))

(defun tabularium-filter--datetime-columns-for (columns type)
  "Return the column plists of COLUMNS that an operand of TYPE suits."
  (let ((types (tabularium--datetime-compatible-types type)))
    (cl-remove-if-not (lambda (f) (memq (plist-get f :type) types))
                      columns)))

(defun tabularium--read-datetime-operand (label types)
  "Read a date/time operand valid for one of TYPES, prompting with LABEL.
TYPES lists the date/time types of the columns the operand may be
compared with; the prompt names the format of each.  The operand is
read before the columns, so its format decides which columns are then
offered.  Return a cons of the operand and the first type it suits."
  (let ((hint (mapconcat #'tabularium--datetime-format-hint types " or "))
        (initial nil)
        (result nil))
    (while (not result)
      (let* ((value (string-trim
                     (read-string (format "%s [%s]: " label hint) initial)))
             (type (unless (string-empty-p value)
                     (cl-find-if (lambda (type)
                                   (null (tabularium--validate-column-value
                                          value type)))
                                 types))))
        (if type
            (setq result (cons value type))
          (message "%s"
                   (cond ((string-empty-p value) "A value is required")
                         ((cdr types)
                          (format-message "Invalid value: `%s'.  Expected %s"
                                          value hint))
                         (t (tabularium--validate-column-value
                             value (car types)))))
          (sit-for 1.0)
          (setq initial value))))
    result))

(defun tabularium-filter--prompt-connective ()
  "Prompt for a logical connective if filter rules already exist.
Returns a connective symbol (`and', `or', `and-not', `or-not') for a
rule joining those above it, or for the first rule either nil or
`not'---the first rule has nothing to combine with, so its
connective says only whether it is inverted."
  ;; Values, lowercase as the rule records them; a foreign key rule is
  ;; always joined with AND.
  (if (cl-remove-if #'tabularium--fk-rule-p tabularium--filter-rules)
      (let ((choice (completing-read "Logical connective: "
                                     '("and" "or" "and not" "or not")
                                     nil t nil nil "and")))
        (cdr (assoc choice '(("and" . and) ("or" . or)
                             ("and not" . and-not)
                             ("or not" . or-not)))))
    ;; The first rule combines with nothing, so the only question is
    ;; whether it is taken as it stands or inverted.
    (let ((choice (completing-read "Match: " '("match" "not")
                                   nil t nil nil "match")))
      (when (equal choice "not") 'not))))

(defun tabularium-filter--add-rule (rule)
  "Add RULE to the filter stack, prompting for a connective if needed.
The change is recorded for undo before it is made.  If applying the new
rule makes the view query fail, the rule is removed again and the error
re-signaled, so one malformed rule cannot leave the whole filter stack
stuck and needing a full reset."
  (let ((connective (tabularium-filter--prompt-connective))
        (previous tabularium--filter-rules))
    (tabularium--filter-push-undo)
    (setq tabularium--filter-fk-latest nil)
    (setq tabularium--filter-rules
          (append tabularium--filter-rules
                  (list (plist-put rule :connective connective))))
    (tabularium--update-mode-name)
    (condition-case err
        (revert-buffer)
      (error
       (setq tabularium--filter-rules previous)
       (tabularium--update-mode-name)
       (ignore-errors (revert-buffer))
       (tabularium-filter--sync)
       (user-error "Filter rule not applied: %s"
                   (error-message-string err))))
    (tabularium-filter--sync)))

;;; ** 1.7 Filter Commands

(defun tabularium-view-filter-add ()
  "Add a filter rule, asking the shared questions of a new rule.
Asks for the rule type and its operand, then the target (rows or
columns), then the set to search, then the row range---see
`tabularium--read-rule'.  A row rule keeps rows whose searched columns
satisfy the test; a column rule keeps columns in which some searched
row does.  The type-specific commands
\(`tabularium-view-filter-substring', `tabularium-view-filter-numeric',
and so on) name the rule type themselves and so skip that step."
  (interactive)
  (tabularium--ensure-db)
  (let* ((spec (tabularium--read-rule 'filter))
         (op (plist-get spec :op))
         (value (plist-get spec :value))
         (value2 (plist-get spec :value2)))
    (if (equal (plist-get spec :target) "columns")
        (tabularium-filter--add-rule
         (append (list :scope 'column :op op :value value)
                 (when value2 (list :value2 value2))
                 (when (plist-get spec :rows)
                   (list :rows (plist-get spec :rows)))
                 (when (plist-get spec :columns)
                   (list :columns (plist-get spec :columns)))))
      (tabularium-filter--add-rule
       (append (list :columns (or (plist-get spec :columns)
                                  (tabularium--filterable-column-names))
                     :op op :value value)
               (when value2 (list :value2 value2))
               (when (plist-get spec :rows)
                 (list :rows (plist-get spec :rows))))))))

(defun tabularium-view-filter-substring (columns value)
  "Add a substring filter rule: VALUE appears in any of COLUMNS.
COLUMNS is a list of column-name strings; nil means every stored
column.  The same VALUE is tested against each column and the
per-column conditions are joined with OR.  When filters already exist,
prompts for a logical connective (AND, OR, AND NOT, OR NOT).

Interactively VALUE is read first, then the columns, with
`completing-read-multiple' (the `<<ALL>>' sentinel, or an empty
answer, means every column)---the same selector the mark and
highlight commands use."
  (interactive
   (let* ((value (read-string
                  (if tabularium--filter-rules
                      (format "Add to filter [%s], containing: "
                              (tabularium--filter-description))
                    "Filter contains: ")
                  nil 'tabularium-search-history))
          (columns (tabularium--column-crm 'sql)))
     (list columns value)))
  (tabularium--ensure-db)
  (let ((search-columns (or columns (tabularium--filterable-column-names))))
    (tabularium-filter--add-rule
     (list :columns search-columns :value value))))

;;;###autoload (autoload 'tabularium-view-filter-exact "tabularium" nil t)
(defun tabularium-view-filter-exact (columns value)
  "Add an exact-match filter rule: VALUE equals a cell in any of COLUMNS.
COLUMNS is a list of column-name strings; nil means every stored
column.  Unlike `tabularium-view-filter-substring', matches the
complete cell value rather than a substring.

Interactively VALUE is read first, then the columns, with
`completing-read-multiple' (the `<<ALL>>' sentinel means every
column)."
  (interactive
   (let* ((value (read-string
                  (if tabularium--filter-rules
                      (format "Add to filter [%s], equal to: "
                              (tabularium--filter-description))
                    "Filter exact: ")
                  nil 'tabularium-search-history))
          (columns (tabularium--column-crm 'sql)))
     (list columns value)))
  (tabularium--ensure-db)
  (let ((search-columns (or columns (tabularium--filterable-column-names))))
    (tabularium-filter--add-rule
     (list :columns search-columns :value value :op '=))))

;;;###autoload (autoload 'tabularium-view-filter-numeric "tabularium" nil t)
(defun tabularium-view-filter-numeric (columns op value &optional value2)
  "Add a numeric comparison filter: COLUMNS OP VALUE, or VALUE2 above it.
COLUMNS is a list of column-name strings; nil means every numeric
column.  OP is one of the comparison symbols `> ', `>= ', `< ',
`<= ', `= ', `!= '.  The comparison is applied to every column and
the per-column conditions are joined with OR.

Interactively the operator and its operands are read first, then the
columns; only numeric (`integer'/`number') columns are offered in the
`completing-read-multiple' selector (the `<<ALL>>' sentinel means
every numeric column)."
  (interactive
   (let* ((numeric-names
           (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                   (cl-remove-if-not
                    (lambda (f)
                      (memq (plist-get f :type) '(integer number)))
                    (tabularium--schema-columns))))
          (_ (unless numeric-names
               (user-error "No integer or number columns in this table")))
          ;; Named by their notation: a square bracket includes the bound,
          ;; a parenthesis excludes it.
          (op-choice (completing-read
                      "Operator: "
                      (append '(">" ">=" "<" "<=" "=" "!=")
                              (tabularium--interval-choices))
                      nil t))
          (interval (tabularium--interval-op op-choice))
          (value (if interval
                     (read-string "From: ")
                   (read-string (format "Value %s " op-choice))))
          (value2 (when interval (read-string "To: ")))
          (selected (tabularium--complete-columns
                     "Numeric columns [<<ALL>>, or comma-separated]: "
                     (cons "<<ALL>>" numeric-names) nil t nil nil "<<ALL>>"))
          (columns (if (or (null selected) (member "<<ALL>>" selected))
                       numeric-names
                     selected)))
     (list columns (or interval (intern op-choice)) value value2)))
  (tabularium--ensure-db)
  (let ((search-columns (or columns
                            (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                    (cl-remove-if-not
                                     (lambda (f)
                                       (memq (plist-get f :type)
                                             '(integer number)))
                                     (tabularium--schema-columns))))))
    (tabularium-filter--add-rule
     (list :columns search-columns :value value :value2 value2 :op op))))

;;;###autoload (autoload 'tabularium-view-filter-at-point "tabularium" nil t)
(cl-defun tabularium-view-filter-at-point ()
  "Add an exact-match filter on the cell at point.
Filters the current view to rows whose value in the column at
point equals the value of the cell at point---the table analog
of \"filter by this value\".  Operates on the actual stored value,
so a long column truncated in the display still matches in full.
Computed columns have no stored value and are rejected.

With rows marked, adds a filter rule keeping just those rows and
clears the marks.  Having gathered a set by hand, the natural next
step is to look at just that set---and because it joins the filter
stack it can be listed, removed, and combined like any other rule."
  (interactive)
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (when tabularium--marked-rows
    ;; Added to the filter stack rather than set as a view range, so
    ;; that it is a rule like any other: listed, removable, and
    ;; combinable.
    (let* ((ids (tabularium--sorted-ids tabularium--marked-rows))
           (primary (symbol-name (tabularium--primary-key-name))))
      (tabularium-filter--add-rule
       (list :raw t
             :sql (format "%s IN (%s)" (tabularium-db-sql-name primary)
                          (tabularium--sql-ids ids))
             :desc (format "[%s]" (tabularium--format-rows ids))))
      (setq tabularium--marked-rows nil)
      (tabularium--view-update-mark-display)
      (message "Filtered to %d marked row%s"
               (length ids) (if (= 1 (length ids)) "" "s"))
      (cl-return-from tabularium-view-filter-at-point nil)))
  (tabularium--refuse-ordinal-at-point "filtered on")
  (let ((column (tabularium--column-name-at-point))
        (id (tabularium--id-at-point)))
    (unless column (user-error "No column at point"))
    (unless id (user-error "No row at point"))
    (when (tabularium--computed-column-p (tabularium--column-by-name column))
      (user-error "Cannot filter at point on a computed column"))
    (tabularium--ensure-db)
    (let* ((col (symbol-name column))
           (primary (symbol-name (tabularium--primary-key-name)))
           (value (tabularium-db-query-scalar
                   tabularium--db
                   (format "SELECT %s FROM %s WHERE %s = ?"
                           (tabularium-db-sql-name col)
                           (tabularium-db-sql-name (tabularium-schema-table))
                           (tabularium-db-sql-name primary))
                   (list id))))
      (tabularium-filter--add-rule
       (list :columns (list col) :value (if value (format "%s" value) "") :op '=)))))

;;;###autoload (autoload 'tabularium-view-filter-datetime "tabularium" nil t)
(defun tabularium-view-filter-datetime (columns op value &optional value2)
  "Add a chronological filter: COLUMNS OP VALUE.
COLUMNS is a list of column-name strings.  OP is `before', `after',
`= ' (exact), or `between'; VALUE is an ISO date/time string and
VALUE2 the upper bound of a `between' range.  The comparison is
applied to every column and the per-column conditions are joined with OR.

One command covers date, time, and datetime columns: ISO strings
\(\"YYYY-MM-DD\", \"HH:MM\", \"YYYY-MM-DD HH:MM\") order chronologically as
text, so the same comparison expresses \"earlier/later than\" for all
three.

Interactively the comparison and its operands are read first, in any
format of the date/time columns of the table, then the columns; only
the date, time, and datetime columns that the operand's format suits
are offered (the `<<ALL>>' sentinel means every such column), and
computed columns backed by a SQL expression are included."
  (interactive
   (let* ((dt-columns
           (cl-remove-if-not
            (lambda (f) (memq (plist-get f :type) '(date time datetime)))
            (tabularium--schema-columns)))
          (_ (unless dt-columns
               (user-error "No date, time, or datetime columns in this table")))
          (op-name (completing-read
                    "Comparison: "
                    (append '("before" "after" "exact")
                            (tabularium--interval-choices))
                    nil t))
          (op (pcase op-name
                ("before" 'before)
                ("after" 'after)
                ("exact" '=)
                (_ (tabularium--interval-op op-name))))
          (operand (tabularium--read-datetime-operand
                    (if (tabularium-filter--interval-op-p op) "From" "Value")
                    (tabularium--datetime-types dt-columns)))
          (type (cdr operand))
          (v2 (when (tabularium-filter--interval-op-p op)
                (tabularium--wizard-read-validated
                 (format "To [%s]: " (tabularium--datetime-format-hint type))
                 type)))
          (names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                         (tabularium-filter--datetime-columns-for dt-columns type)))
          (selected (tabularium--complete-columns
                     "Date/time columns [<<ALL>>, or comma-separated]: "
                     (cons "<<ALL>>" names) nil t nil nil "<<ALL>>"))
          (columns (if (or (null selected) (member "<<ALL>>" selected))
                       names
                     selected)))
     (list columns op (car operand) v2)))
  (tabularium--ensure-db)
  (tabularium-filter--add-rule
   (append (list :columns columns :value value :op op)
           (when value2 (list :value2 value2)))))

;;;###autoload (autoload 'tabularium-view-filter-column "tabularium" nil t)
(defun tabularium-view-filter-column (op value &optional value2 rows)
  "Add a column-scoped filter rule: keep columns whose values satisfy it.
ROWS, when given, are the row ids the rule judges.
OP is a comparison operator as used by the row filters, or `nonempty'.
VALUE (and VALUE2 for a range) are the operands.

This is the column transpose of a row filter.  Where a row rule keeps
rows whose column satisfies a test, a column rule keeps columns in which
some cell does; columns that fail are hidden.  The rule joins the same
stack as the row rules and combines with the same connectives, so the
filter list shows both kinds together, column rules marked `col:'.

Because the test is over values rather than names, it is judged on the
rows actually fetched.  To choose columns by what they are called
instead, use `tabularium-view-select-columns'."
  (interactive
   (let* ((type (completing-read
                 "Column rule type: "
                 '("non-empty" "substring" "exact" "regexp"
                   "numeric" "datetime")
                 nil t))
          (op (pcase type
                ("non-empty" 'nonempty)
                ("substring" nil)
                ("exact" '=)
                ("regexp" 'regexp)
                ("numeric" (intern (completing-read
                                    "Comparison: "
                                    '(">" ">=" "<" "<=" "=" "!=") nil t)))
                ("datetime" (pcase (completing-read
                                    "Comparison: "
                                    '("before" "after" "exact" "range") nil t)
                              ("before" 'before)
                              ("after" 'after)
                              ("exact" '=)
                              ("range" 'between)))))
          (value (unless (eq op 'nonempty)
                   (read-string (format "Keep columns with a value %s: "
                                        (or op "containing")))))
          (v2 (when (tabularium-filter--interval-op-p op)
                (read-string "Upper bound: "))))
     (list op value v2)))
  (tabularium--ensure-db)
  (tabularium-filter--add-rule
   (append (list :scope 'column :op op :value value)
           (when value2 (list :value2 value2))
           (when rows (list :rows rows)))))

;;;###autoload (autoload 'tabularium-view-filter-duplicates "tabularium" nil t)
(defun tabularium-view-filter-duplicates (columns)
  "Keep rows whose value in COLUMNS is shared with another row.
COLUMNS is a list of column-name strings.  The row-filter counterpart of
the duplicates highlight rule: where that tints repeated values, this
narrows the view to them, which is how duplicate rows are found.

Only stored and SQL-expression columns are offered, since the test is a
grouped count evaluated by the database."
  (interactive
   (list (or (tabularium--column-crm
              nil "Duplicate in columns [<<ALL>>, or comma-separated]: ")
             (tabularium--filterable-column-names))))
  (tabularium--ensure-db)
  (tabularium-filter--add-rule (list :columns columns :op 'duplicate)))

;;;###autoload (autoload 'tabularium-view-filter-unique "tabularium" nil t)
(defun tabularium-view-filter-unique (columns)
  "Keep rows whose value in COLUMNS appears exactly once.
The complement of `tabularium-view-filter-duplicates', for isolating
the rows that stand alone."
  (interactive
   (list (or (tabularium--column-crm
              nil "Unique in columns [<<ALL>>, or comma-separated]: ")
             (tabularium--filterable-column-names))))
  (tabularium--ensure-db)
  (tabularium-filter--add-rule (list :columns columns :op 'unique)))

;;;###autoload (autoload 'tabularium-view-filter-regexp "tabularium" nil t)
(defun tabularium-view-filter-regexp (columns regexp)
  "Add a regexp filter: rows where any of COLUMNS matches REGEXP.
COLUMNS is a list of column-name strings; nil means every filterable
column.  The pattern is a POSIX regexp evaluated by the database, so it
requires a backend with a regexp operator.

The built-in SQLite backend has none---SQLite parses the REGEXP
operator but ships no implementation, and Emacs' SQLite support cannot
register one---so this command signals an error there.  On SQLite, use
`tabularium-view-highlight-regexp', which matches in Emacs, or the
substring filter for literal text."
  (interactive
   (let ((regexp (read-regexp "Filter matching regexp: ")))
     (when (string-empty-p regexp)
       (user-error "Empty regexp"))
     (list (tabularium--column-crm
            'sql "Regexp columns [<<ALL>>, or comma-separated]: ")
           regexp)))
  (tabularium--ensure-db)
  ;; Fail before the rule is added when the backend cannot match regexps,
  ;; so the filter stack is never left holding an unusable rule.
  (tabularium-db-regexp-clause tabularium--db
                               (car (or columns
                                        (tabularium--filterable-column-names)))
                               regexp tabularium-case-sensitive)
  (tabularium-filter--add-rule
   (list :columns (or columns (tabularium--filterable-column-names))
         :value regexp :op 'regexp)))

(defun tabularium-filter--rule-label (index rule)
  "Return a numbered `completing-read' label for filter RULE at INDEX."
  (format "%d. %s%s" index
          (let ((sym (alist-get (plist-get rule :connective)
                                tabularium-filter--connective-symbols)))
            ;; SYM is padded; one trailing space keeps it from the text.
            (if (string-empty-p sym) ""
              (concat (string-trim sym) " ")))
          (tabularium-filter--rule-desc rule)))

(defun tabularium-view-filter-remove (target)
  "Remove filter rules from the current view.
TARGET is a 1-based rule index, or the symbol `all' to remove
every rule.

Interactively every rule is listed, each numbered in evaluation
order, alongside the `<<ALL>>' sentinel (the default).  Selecting
`<<ALL>>' clears the whole filter stack; selecting one rule
removes just that rule, and the connective of whatever rule
becomes first is cleared, as `tabularium-view-highlight-remove'
removes highlight rules."
  (interactive
   (if (null tabularium--filter-rules)
       (user-error "No filter rules to remove")
     (let* ((labels (cl-loop for rule in tabularium--filter-rules
                             for i from 1
                             collect (cons (tabularium-filter--rule-label
                                            i rule)
                                           i)))
            (choice (completing-read
                     "Remove filter [<<ALL>>]: "
                     (tabularium--mark-sentinels (cons "<<ALL>>" (mapcar #'car labels)))
                     nil t nil nil "<<ALL>>")))
       (list (if (equal choice "<<ALL>>")
                 'all
               (cdr (assoc choice labels)))))))
  (cond
   ((eq target 'all)
    (let ((n (length tabularium--filter-rules)))
      (tabularium--filter-push-undo)
      (setq tabularium--filter-rules nil)
      (tabularium--update-mode-name)
      (revert-buffer)
      (tabularium-filter--sync)
      (message "Removed %d filter rule%s" n (if (= n 1) "" "s"))))
   ((null target)
    (message "No filter rule selected"))
   (t
    (let ((index (1- target)))
      (setq tabularium--filter-rules
            (cl-remove-if (let ((i -1))
                            (lambda (_) (= (cl-incf i) index)))
                          tabularium--filter-rules))
      ;; The rule that is now first must carry no connective.
      (when (and tabularium--filter-rules
                 (plist-get (car tabularium--filter-rules) :connective))
        (setq tabularium--filter-rules
              (cons (plist-put (copy-sequence
                                (car tabularium--filter-rules))
                               :connective nil)
                    (cdr tabularium--filter-rules))))
      (tabularium--update-mode-name)
      (revert-buffer)
      (tabularium-filter--sync)
      (if tabularium--filter-rules
          (message "Filter: %s" (tabularium--filter-description))
        (message "All filters removed"))))))

;;;###autoload (autoload 'tabularium-view-widen "tabularium" nil t)
(defun tabularium-view-widen ()
  "Remove the filter rule added last, showing more of the table.
Called again, it removes the one before, until the whole table is shown.
The rule a followed foreign key added counts as added when the foreign
key was followed, and its rules for the columns of the foreign key go
together.  Undoable."
  (interactive)
  (let* ((fk-rules (cl-remove-if-not #'tabularium--fk-rule-p tabularium--filter-rules))
         (others (cl-remove-if #'tabularium--fk-rule-p tabularium--filter-rules))
         (gone (cond ((null tabularium--filter-rules)
                      (user-error "No filter rules to remove"))
                     ((or (null others) (and fk-rules tabularium--filter-fk-latest))
                      fk-rules)
                     (t (last others)))))
    (tabularium--filter-push-undo)
    (setq tabularium--filter-rules
          (cl-remove-if (lambda (r) (memq r gone)) tabularium--filter-rules))
    (setq tabularium--filter-fk-latest nil)
    ;; The first of the rules besides the foreign keys combines with nothing;
    ;; it keeps only a negation it had.
    (let ((first (cl-find-if-not #'tabularium--fk-rule-p tabularium--filter-rules)))
      (when (and first (plist-get first :connective))
        (setq tabularium--filter-rules
              (mapcar (lambda (r)
                        (if (eq r first)
                            (plist-put (copy-sequence r) :connective
                                       (and (memq (plist-get r :connective)
                                                  '(not and-not or-not))
                                            'not))
                          r))
                      tabularium--filter-rules))))
    (tabularium--update-mode-name)
    (revert-buffer)
    (tabularium-filter--sync)
    (message "Removed %s%s"
             (mapconcat (lambda (r) (concat "(" (tabularium-filter--rule-desc r) ")"))
                        gone " ∧ ")
             (if tabularium--filter-rules
                 (format "; %d rule%s left" (length tabularium--filter-rules)
                         (if (cdr tabularium--filter-rules) "s" ""))
               "; the whole table is shown"))))

(defun tabularium-view-filter-remove-all ()
  "Remove every filter rule.
A direct equivalent of choosing `<<ALL>>' in
`tabularium-view-filter-remove'."
  (interactive)
  (if (null tabularium--filter-rules)
      (user-error "No filter rules to remove")
    (tabularium-view-filter-remove 'all)))

(defun tabularium-view-filter-cycle-connective ()
  "Cycle the logical connective of a filter rule.
A rule's connective combines it with the rules above; cycles
through conjunction → disjunction → negated conjunction → negated
disjunction (and → or → and-not → or-not → and)."
  (interactive)
  ;; Foreign key rules take no connective, and the first of the others
  ;; combines with nothing.
  (let ((cyclable (cdr (cl-loop for rule in tabularium--filter-rules
                                for i from 1
                                unless (tabularium--fk-rule-p rule)
                                collect (cons i rule)))))
    (unless cyclable
      (user-error "Cycling a connective needs at least two filter rules besides a foreign key rule"))
    (tabularium-filter--cycle-chosen cyclable)))

(defun tabularium-filter--cycle-chosen (cyclable)
  "Ask which of CYCLABLE to cycle the connective of, and cycle it.
CYCLABLE is a list of (POSITION . RULE), POSITION counting from 1."
  (let* ((descs (cl-loop for (i . rule) in cyclable
                         collect (format "%d: %s%s" i
                                         (let ((sym (alist-get (plist-get rule :connective)
                                                               tabularium-filter--connective-symbols)))
                                           (if (string-empty-p sym) "" sym))
                                         (tabularium-filter--rule-desc rule))))
         (choice (completing-read "Cycle connective on rule: " descs nil t))
         (idx (1- (string-to-number (car (split-string choice ":")))))
         (rule (nth idx tabularium--filter-rules))
         (cycle '(and or and-not or-not))
         (current (plist-get rule :connective))
         (next (or (cadr (memq current cycle)) 'and))
         (new-rule (plist-put (copy-sequence rule) :connective next)))
    (setf (nth idx tabularium--filter-rules) new-rule)
    (tabularium--update-mode-name)
    (revert-buffer)
    (tabularium-filter--sync)
    (message "Filter: %s" (tabularium--filter-description))))

;;; ** 1.8 Filter Rule List Buffer

(defvar-local tabularium-filter--view nil
  "The view buffer whose filter rules a filter rule list buffer edits.")

(defvar-local tabularium-filter--marks nil
  "List of 1-based rule indices marked for removal in the buffer.")

(defvar-local tabularium-filter--first-pos nil
  "Buffer position of the first rule row, for cursor placement.")

(defvar-local tabularium-filter--first-line nil
  "Line number of the first rule row, for bounded cursor motion.")

(defvar-local tabularium-filter--last-line nil
  "Line number of the last rule row, for bounded cursor motion.")

(defun tabularium-filter--refresh ()
  "Redraw the filter rule list buffer from the owning view's rules.
Uses the single-line box ornament of a lightweight side buffer, and
lists every filter rule in evaluation order with its connective in a
column of its own, key hints faced like the registry's, and the
cursor left on the first rule."
  (let ((inhibit-read-only t)
        (rules (with-current-buffer tabularium-filter--view
                 tabularium--filter-rules))
        (marks tabularium-filter--marks)
        (first-pos nil)
        (first-line nil)
        (last-line nil))
    (erase-buffer)
    (insert (tabularium--make-box-header "Filter Rule List" 80 'single)
            "\n\n")
    (insert (format "  %-3s %-5s %s\n" "#" "Conn" "Filter"))
    (insert (propertize (concat "  " (make-string 76 ?─) "\n")
                        'face 'shadow))
    (if (null rules)
        (insert (propertize "  No filter rules.\n" 'face 'shadow))
      (let ((n 0)
            ;; Where the rules besides the foreign keys begin: the first of
            ;; them is joined to the foreign keys with AND.
            (first-other (1+ (or (cl-position-if-not #'tabularium--fk-rule-p rules)
                                 (length rules)))))
        (dolist (rule rules)
          (cl-incf n)
          (let* ((connective (plist-get rule :connective))
                 (connective-str
                  (cond
                   ((tabularium--fk-rule-p rule) (if (= n 1) "" "∧"))
                   ((and (= n first-other) (> n 1))
                    (if (eq connective 'not) "∧¬" "∧"))
                   ((= n first-other) (if (eq connective 'not) "¬" ""))
                   (t (pcase connective
                        ('and "∧") ('or "∨")
                        ('and-not "∧¬") ('or-not "∨¬")
                        (_ "∧")))))
                 (marked (memq n marks))
                 (start (point))
                 (line (line-number-at-pos start)))
            (unless first-pos
              (setq first-pos start first-line line))
            (setq last-line line)
            (insert (propertize
                     (format "%s %-3d %-5s %s\n"
                             (if marked
                                 (propertize "*" 'face 'tabularium-marked)
                               " ")
                             n connective-str
                             (with-current-buffer tabularium-filter--view
                               (tabularium-filter--rule-desc rule)))
                     'tabularium-filter-n n
                     'face (and marked 'tabularium-marked)))))))
    (insert "\n")
    (insert (tabularium--make-box-footer 80 'single) "\n")
    (insert (format "  Total: %d rule%s\n\n"
                    (length rules)
                    (if (= 1 (length rules)) "" "s")))
    (let ((map tabularium-filter-mode-map))
      (insert
       (tabularium--hint-line
        map
        '("Nav" (tabularium-filter-next "TAB")
          (tabularium-filter-previous "<backtab>" "S-TAB"))
        '("Move" (tabularium-filter-move-up "M-p")
          (tabularium-filter-move-down "M-n"))
        '("Cycle connective" (tabularium-filter-cycle-connective "y")))
       (tabularium--hint-line
        map
        '("Mark" (tabularium-filter-mark "m"))
        '("Unmark" (tabularium-filter-unmark "u"))
        '("Unmark all" (tabularium-filter-unmark-all "U"))
        '("Toggle" (tabularium-filter-toggle-marks "t"))
        '("Remove" (tabularium-filter-remove "x"))
        '("Remove all" (tabularium-filter-remove-all "X")))
       (tabularium--hint-line
        map
        '("Insert" (tabularium-filter-insert "I"))
        '("Add" (tabularium-filter-add "A"))
        '("Modify" (tabularium-filter-modify "RET")))
       (tabularium--hint-line
        map
        '("Quit" (quit-window "q"))
        '("Refresh" (tabularium-filter-revert "g") (tabularium-filter-revert "=")))))
    (setq tabularium-filter--first-pos (or first-pos (point-min)))
    (setq tabularium-filter--first-line (or first-line 5))
    (setq tabularium-filter--last-line (or last-line 5))
    (goto-char tabularium-filter--first-pos)))

(defun tabularium-filter--sync ()
  "Refresh an open filter rule list buffer, if any.
Called after the filter stack changes so the list buffer stays in
step with the view without a manual refresh."
  (let ((buf (tabularium--kept-buffer "*Tabularium Filter Rule List*"
                                      'tabularium-filter-mode)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (when (derived-mode-p 'tabularium-filter-mode)
          (let ((saved-n (tabularium-filter--n-at-point)))
            (tabularium-filter--refresh)
            (when saved-n
              (tabularium-filter--goto-n saved-n))))))))

(defun tabularium-filter--n-at-point ()
  "Return the rule index on the current line, or nil."
  (get-text-property (line-beginning-position) 'tabularium-filter-n))

(defun tabularium-filter--goto-n (n)
  "Move point to the line of rule index N, if present.
Point is only moved when N is found; return the position, or nil."
  (let ((pos (save-excursion
               (goto-char (point-min))
               (let (found)
                 (while (and (not found) (not (eobp)))
                   (when (eql n (get-text-property (line-beginning-position)
                                                   'tabularium-filter-n))
                     (setq found (line-beginning-position)))
                   (forward-line 1))
                 found))))
    (when pos (goto-char pos) pos)))

(defun tabularium-filter-mark ()
  "Mark the filter rule at point for removal, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-filter--n-at-point)))
    (unless n (user-error "No filter rule at point"))
    (cl-pushnew n tabularium-filter--marks)
    (tabularium-filter--refresh)
    (or (tabularium-filter--goto-n (1+ n))
        (tabularium-filter--goto-n n))))

(defun tabularium-filter-unmark ()
  "Unmark the filter rule at point, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-filter--n-at-point)))
    (unless n (user-error "No filter rule at point"))
    (setq tabularium-filter--marks
          (delq n tabularium-filter--marks))
    (tabularium-filter--refresh)
    (or (tabularium-filter--goto-n (1+ n))
        (tabularium-filter--goto-n n))))

(defun tabularium-filter-unmark-all ()
  "Clear every mark in the filter rule list buffer."
  (interactive)
  (setq tabularium-filter--marks nil)
  (tabularium-filter--refresh))

(defun tabularium-filter-next ()
  "Move to the next filter rule, wrapping at the end."
  (interactive)
  (tabularium--list-step 1
                         (or tabularium-filter--first-line 5)
                         (or tabularium-filter--last-line 5)))

(defun tabularium-filter-previous ()
  "Move to the previous filter rule, wrapping at the start."
  (interactive)
  (tabularium--list-step -1
                         (or tabularium-filter--first-line 5)
                         (or tabularium-filter--last-line 5)))

(defun tabularium-filter-remove ()
  "Remove the marked filter rules, or the rule at point if none marked."
  (interactive)
  (let* ((nums (or tabularium-filter--marks
                   (when-let* ((n (tabularium-filter--n-at-point)))
                     (list n))))
         (view tabularium-filter--view))
    ;; A detail view's own rule is removed like any other: it is marked
    ;; in the list, and removing it shows the whole table again.
    (unless nums (user-error "No filter rule marked or at point"))
    (with-current-buffer view
      ;; The rule that is now first carries no connective.
      (let ((i 0))
        (setq tabularium--filter-rules
              (cl-remove-if (lambda (_)
                              (memq (cl-incf i) nums))
                            tabularium--filter-rules)))
      (when (and tabularium--filter-rules
                 (plist-get (car tabularium--filter-rules) :connective))
        (tabularium--filter-push-undo)
        (setq tabularium--filter-rules
              (cons (plist-put (copy-sequence
                                (car tabularium--filter-rules))
                               :connective nil)
                    (cdr tabularium--filter-rules))))
      (tabularium--update-mode-name)
      (revert-buffer))
    (setq tabularium-filter--marks nil)
    (tabularium-filter--refresh)
    (message "Removed %d filter rule%s"
             (length nums) (if (= 1 (length nums)) "" "s"))))

(defun tabularium-filter-remove-all ()
  "Remove every filter rule from the owning view."
  (interactive)
  (with-current-buffer tabularium-filter--view
    (tabularium--filter-push-undo)
    (setq tabularium--filter-rules nil)
    (tabularium--update-mode-name)
    (revert-buffer))
  (setq tabularium-filter--marks nil)
  (tabularium-filter--refresh)
  (message "Removed all filter rules"))

(defun tabularium-filter-toggle-marks ()
  "Toggle every mark in the filter rule list buffer."
  (interactive)
  (let* ((rules (with-current-buffer tabularium-filter--view
                  tabularium--filter-rules))
         (all (number-sequence 1 (length rules)))
         (n-at (tabularium-filter--n-at-point)))
    (setq tabularium-filter--marks
          (cl-set-difference all tabularium-filter--marks))
    (tabularium-filter--refresh)
    (when n-at (tabularium-filter--goto-n n-at))))

(defun tabularium-filter-cycle-connective ()
  "Cycle the logical connective of the filter rule at point.
Cycles conjunction → disjunction → negated conjunction → negated
disjunction (and → or → and-not → or-not → and).  The first rule
has no connective and cannot be cycled, nor can a foreign key rule, which is
joined with AND whatever it says."
  (interactive)
  (let ((n (tabularium-filter--n-at-point))
        (view tabularium-filter--view))
    (unless n (user-error "No filter rule at point"))
    (with-current-buffer view
      (let ((rules tabularium--filter-rules))
        (when (tabularium--fk-rule-p (nth (1- n) rules))
          (user-error "A foreign key rule narrows the whole filter, and has no connective"))
        (when (= n (1+ (or (cl-position-if-not #'tabularium--fk-rule-p rules) 0)))
          (user-error "The first filter rule has no connective"))))
    (with-current-buffer view
      (let* ((idx (1- n))
             (rule (nth idx tabularium--filter-rules))
             (cycle '(and or and-not or-not))
             (current (plist-get rule :connective))
             (next (or (cadr (memq current cycle)) 'and)))
        (setf (nth idx tabularium--filter-rules)
              (plist-put (copy-sequence rule) :connective next))
        (tabularium--update-mode-name)
        (revert-buffer)))
    (tabularium-filter--refresh)
    (tabularium-filter--goto-n n)))

(defun tabularium-filter-revert ()
  "Refresh the filter rule list buffer."
  (interactive)
  (tabularium-filter--refresh))

(defun tabularium-filter--move (direction)
  "Move the filter rule at point one step in DIRECTION (`up' or `down').
Reorders `tabularium--filter-rules' in the owning view.  The logical
connective belongs to the line, not the rule, so each position keeps
its connective across the move (the first line always carries none);
only the rule data are reordered."
  (let ((n (tabularium-filter--n-at-point))
        (view tabularium-filter--view))
    (unless n (user-error "No filter rule at point"))
    (with-current-buffer view
      (let* ((rules (copy-sequence tabularium--filter-rules))
             (len (length rules))
             (i (1- n))
             (j (if (eq direction 'up) (1- i) (1+ i)))
             ;; Connectives belong to the position, not the rule, so they
             ;; are read by position and applied again after the move.
             (conns (mapcar (lambda (r) (plist-get r :connective)) rules)))
        (when (or (< j 0) (>= j len))
          (user-error "Cannot move %s any further" direction))
        (let ((tmp (nth i rules)))
          (setf (nth i rules) (nth j rules))
          (setf (nth j rules) tmp))
        (setq rules
              (cl-loop for rule in rules
                       for idx from 0
                       collect (plist-put (copy-sequence rule)
                                          :connective
                                          (if (= idx 0) nil (nth idx conns)))))
        (tabularium--filter-push-undo)
        (setq tabularium--filter-rules rules)
        (tabularium--update-mode-name)
        (revert-buffer)))
    (tabularium-filter--refresh)
    (tabularium-filter--goto-n (if (eq direction 'up) (1- n) (1+ n)))))

(defun tabularium-filter-move-up ()
  "Move the filter rule at point one position earlier."
  (interactive)
  (tabularium-filter--move 'up))

(defun tabularium-filter-move-down ()
  "Move the filter rule at point one position later."
  (interactive)
  (tabularium-filter--move 'down))

(defun tabularium-filter-modify ()
  "Re-enter the filter rule at point.
Removes the rule and restarts `tabularium-view-filter-add' from the
top, so the scope---rows or columns---is asked again along with
the rule type and its operands.  The replacement is added at the end
of the stack."
  (interactive)
  (let ((n (tabularium-filter--n-at-point))
        (view tabularium-filter--view))
    (unless n (user-error "No filter rule at point"))
    (with-current-buffer view
      (tabularium--filter-push-undo)
      (let ((rules (copy-sequence tabularium--filter-rules))
            (i 0))
        (setq tabularium--filter-rules
              (cl-remove-if (lambda (_) (= (cl-incf i) n)) rules))
        ;; The first rule never carries a connective.
        (when tabularium--filter-rules
          (setf (car tabularium--filter-rules)
                (plist-put (copy-sequence (car tabularium--filter-rules))
                           :connective nil)))
        (tabularium--update-mode-name)
        (call-interactively #'tabularium-view-filter-add)))
    (tabularium-filter--refresh)))

(defun tabularium-filter-add ()
  "Add a new filter rule at the end of the stack.
Runs the same dispatcher as `tabularium-view-filter-add' in the owning
view; the list buffer refreshes automatically."
  (interactive)
  (with-current-buffer tabularium-filter--view
    (call-interactively #'tabularium-view-filter-add)))

(defun tabularium-filter-insert ()
  "Insert a new filter rule before the rule at point.
Prompts for a rule as `tabularium-filter-add' does, then moves it to
the current line.  With no rule at point (empty list) it simply adds."
  (interactive)
  (let* ((n (tabularium-filter--n-at-point))
         (view tabularium-filter--view)
         (before (with-current-buffer view (length tabularium--filter-rules))))
    (with-current-buffer view
      (call-interactively #'tabularium-view-filter-add))
    (let ((after (with-current-buffer view (length tabularium--filter-rules))))
      (when (and n (> after before))
        (with-current-buffer view
          (let* ((rules (copy-sequence tabularium--filter-rules))
                 (new-rule (car (last rules)))
                 (without (butlast rules))
                 (idx (1- n))
                 (spliced (append (seq-take without idx)
                                  (list new-rule)
                                  (seq-drop without idx))))
            ;; The first line carries no connective, and a later rule left
            ;; without one has AND.
            (setq spliced
                  (cl-loop for rule in spliced
                           for i from 0
                           collect
                           (cond
                            ((and (= i 0) (plist-get rule :connective))
                             (plist-put (copy-sequence rule) :connective nil))
                            ((and (> i 0) (null (plist-get rule :connective)))
                             (plist-put (copy-sequence rule) :connective 'and))
                            (t rule))))
            (tabularium--filter-push-undo)
            (setq tabularium--filter-rules spliced)
            (tabularium--update-mode-name)
            (revert-buffer)))
        (tabularium-filter--refresh)
        (tabularium-filter--goto-n n)))))

(defvar tabularium-filter-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "m") #'tabularium-filter-mark)
    (define-key map (kbd "u") #'tabularium-filter-unmark)
    (define-key map (kbd "U") #'tabularium-filter-unmark-all)
    (define-key map (kbd "t") #'tabularium-filter-toggle-marks)
    (define-key map (kbd "x") #'tabularium-filter-remove)
    (define-key map (kbd "X") #'tabularium-filter-remove-all)
    (define-key map (kbd "y") #'tabularium-filter-cycle-connective)
    (define-key map (kbd "M-p") #'tabularium-filter-move-up)
    (define-key map (kbd "M-n") #'tabularium-filter-move-down)
    (define-key map (kbd "M-<up>") #'tabularium-filter-move-up)
    (define-key map (kbd "M-<down>") #'tabularium-filter-move-down)
    (define-key map (kbd "RET") #'tabularium-filter-modify)
    (define-key map (kbd "g") #'tabularium-filter-revert)
    (define-key map (kbd "=") #'tabularium-filter-revert)
    (define-key map (kbd "n") #'tabularium-filter-next)
    (define-key map (kbd "p") #'tabularium-filter-previous)
    (define-key map (kbd "TAB") #'tabularium-filter-next)
    (define-key map (kbd "<backtab>") #'tabularium-filter-previous)
    (define-key map (kbd "I") #'tabularium-filter-insert)
    (define-key map (kbd "A") #'tabularium-filter-add)
    (define-key map (kbd "<down>") #'tabularium-filter-next)
    (define-key map (kbd "<up>") #'tabularium-filter-previous)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-filter-mode'.")

(define-derived-mode tabularium-filter-mode special-mode
  "Tabularium-Filter"
  "Major mode for the interactive filter rule list buffer.
Lists every filter rule of a view in evaluation order, with its
connective shown in a dedicated column.  Rules can be marked
and removed and their connective cycled, without leaving the
buffer.  A companion to the single-line filter description shown
in the modeline."
  (setq-local revert-buffer-function
              (lambda (&rest _) (tabularium-filter--refresh))))

;;;###autoload (autoload 'tabularium-view-filter-buffer "tabularium" nil t)
(defun tabularium-view-filter-buffer ()
  "Open the interactive filter rule list buffer for the current view.
Lists every filter rule numbered in evaluation order, with keys
to mark and remove rules and cycle their connectives."
  (interactive)
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let ((view (current-buffer))
        (buf (tabularium--kept-buffer "*Tabularium Filter Rule List*"
                                      'tabularium-filter-mode t)))
    (with-current-buffer buf
      (tabularium-filter-mode)
      (setq tabularium-filter--view view)
      (setq tabularium-filter--marks nil)
      (tabularium-filter--refresh))
    (tabularium--pop-to-buffer buf)
    (with-current-buffer buf
      (goto-char (or tabularium-filter--first-pos (point-min))))))

;;; * 2 Find and Replace

;;; ** 2.1 Replacement

(defvar tabularium-filter--replace-scope nil
  "Scope description for replace messages: nil, \"marked\", or \"visible\".")

(defvar tabularium-search-history nil
  "Minibuffer history for tabularium search and substring-match prompts.
Shared across `tabularium-replace-substring', `tabularium-replace-exact',
`tabularium-replace-query', the `tabularium-view-mark-*' family, the
`tabularium-count-substring' value prompt, and their visible-scope
variants.  `previous-history-element' recalls a previous search
term in any of these prompts.")

(defvar tabularium-replace-history nil
  "Minibuffer history for tabularium replacement-value prompts.
Used for the `with:' prompt in every replace command and visible-scope
variant.  Distinct from `tabularium-search-history' so search terms and
replacement terms can be recalled independently.")

(defvar tabularium-regexp-history nil
  "Minibuffer history for tabularium regexp prompts.
Shared across `tabularium-replace-regexp', `tabularium-view-mark-regexp',
and their visible-scope variants.")

(defun tabularium-view-toggle-case-sensitive ()
  "Toggle case sensitivity for replace and mark operations."
  (interactive)
  (setq tabularium-case-sensitive (not tabularium-case-sensitive))
  (message "Case-sensitive matching: %s" (if tabularium-case-sensitive "ON" "OFF")))

(defun tabularium-filter--replace-rejects-value (column-name value &optional id)
  "Return an error string when VALUE may not be stored in COLUMN-NAME.
COLUMN-NAME is a column name as a string or symbol; VALUE is the
result of applying a replacement to a cell.  Returns nil when the
value is acceptable.  ID, when given, is the row the cell is in, which
may refuse the value too: its key does not change, and its scoped
foreign keys hold to their scopes.

The replace commands gate their *column list* on the replacement
text with `tabularium--columns-accepting-value', which settles the
choice columns---a choice column takes only its declared values, so
the replacement text can be judged on its own.  A typed column
cannot: what lands in the cell is the result of substituting into
the old value, not the replacement text itself.  Replacing `2026'
with `20XX' across a database leaves `20XX-05-18' in every date
column, which SQLite stores without complaint because dates are
TEXT---and every later read of that column then fails.  So the
result is validated here, per cell, immediately before the write."
  (let* ((sym (if (stringp column-name) (intern column-name) column-name))
         (column (tabularium--column-by-name sym)))
    (when column
      (or (tabularium--validate-column-input value column)
          (and id (tabularium--cell-write-refusal id sym value))))))

(defun tabularium-filter--replace-condition (column value comparison)
  "Return the SQL condition by which COLUMN matches VALUE, and its parameters.
The value is (CONDITION . PARAMETERS).  COMPARISON follows the column
and precedes the placeholder, as \" = \" or \" LIKE \".  An empty VALUE
matches a blank cell, NULL or empty, as a new default fills them: a column
added to a table holds NULL in every row, and an empty string matched
none of them."
  (let ((column (tabularium-db-sql-name column)))
    (if (string-empty-p value)
        (cons (format "(%s IS NULL OR %s = '')" column column) nil)
      (cons (format "%s%s?" column comparison) (list value)))))

(defun tabularium-filter--refuse-empty-search (value)
  "Refuse VALUE, an empty value searched for within cells.
Every cell holds the empty string, so that it was found everywhere and
the replacement written between every character."
  (when (string-empty-p value)
    (user-error "%s" (substitute-command-keys
                      "An empty value is part of every cell; \\[tabularium-replace-exact] with an empty value replaces blank cells"))))

(defun tabularium-replace-substring (old-value new-value &optional columns)
  "Replace substring OLD-VALUE with NEW-VALUE across COLUMNS.
COLUMNS is a list of column name strings.  If nil, searches all columns.
If rows are marked, only operates on marked rows; marks are cleared after."
  (interactive
   (progn
     (tabularium--ensure-writable "replace in rows")
     (let* ((old-value (read-string "Replace value: " nil 'tabularium-search-history))
            (_ (tabularium-filter--refuse-empty-search old-value))
            (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
            (columns (tabularium--column-crm)))
       (list old-value new-value columns))))
  (tabularium--ensure-writable "replace in rows")
  (tabularium--ensure-db)
  (tabularium-filter--refuse-empty-search old-value)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (marked-ids tabularium--marked-rows)
         (id-constraint (when marked-ids
                          (format " AND %s IN (%s)"
                                  (tabularium-db-sql-name primary-name)
                                  (tabularium--sql-ids marked-ids))))
         (requested-columns (or columns (tabularium--stored-column-names)))
         (acc-rej (tabularium--columns-accepting-value requested-columns new-value))
         (search-columns (car acc-rej))
         (protected-columns (cdr acc-rej))
         (like-op (tabularium-db-like-op tabularium-case-sensitive))
         (esc (tabularium-db-like-escape-clause tabularium-case-sensitive))
         (case-fold (not tabularium-case-sensitive))
         (all-undo-ops '())
         (skipped 0)
         (skipped-columns '())
         (total-replaced 0))
    (when (and (null search-columns) requested-columns)
      (user-error "Cannot replace in selected columns: choice columns only accept their defined values"))
    (dolist (column search-columns)
      (let* ((count-sql (format "SELECT COUNT(*) FROM %s WHERE %s %s ?%s%s"
                                (tabularium-db-sql-name (tabularium-schema-table))
                                (tabularium-db-sql-name column) like-op esc
                                (or id-constraint "")))
             (count (caar (tabularium-db-query tabularium--db count-sql
                                               (list (tabularium-db-like-pattern old-value tabularium-case-sensitive))))))
        (when (> count 0)
          (setq total-replaced (+ total-replaced count)))))
    (if (zerop total-replaced)
        (message "No rows found containing `%s'%s%s" old-value
                 (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")
                 (if protected-columns
                     (format " (%d protected)" (length protected-columns))
                   ""))
      (when (yes-or-no-p (tabularium--prompt "Replace `%s' → `%s' in %d %s%s? "
                                             old-value new-value total-replaced
                                             (if (= 1 total-replaced) "cell" "cells")
                                             (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")))
        ;; In one transaction, so that a bulk replace is one commit.
        (tabularium-db-with-transaction tabularium--db
          (dolist (column search-columns)
            (let* ((select-sql (format "SELECT %s, %s FROM %s WHERE %s %s ?%s%s"
                                       (tabularium-db-sql-name primary-name)
                                       (tabularium-db-sql-name column)
                                       (tabularium-db-sql-name (tabularium-schema-table))
                                       (tabularium-db-sql-name column) like-op
                                       esc (or id-constraint "")))
                   (rows (tabularium-db-query tabularium--db select-sql
                                              (list (tabularium-db-like-pattern old-value tabularium-case-sensitive)))))
              (dolist (row rows)
                (let* ((id (car row))
                       (current-val (format "%s" (cadr row)))
                       (case-fold-search case-fold)
                       (updated-val (replace-regexp-in-string
                                     (regexp-quote old-value) new-value current-val t t)))
                  (unless (string= current-val updated-val)
                    ;; The substituted result, not the replacement text, is
                    ;; what lands in the cell---so it is validated here.
                    (let ((verr (tabularium-filter--replace-rejects-value column updated-val id)))
                      (if verr
                          (progn
                            (cl-incf skipped)
                            (cl-pushnew column skipped-columns :test #'string=)
                            (message "Skipped row %s (%s): %s" id column verr))
                        (condition-case err
                            (progn
                              (dolist (op (tabularium--write-cell id (intern column) updated-val current-val))
                                (push op all-undo-ops)))
                          (error
                           (cl-incf skipped)
                           (cl-pushnew column skipped-columns :test #'string=)
                           (message "Skipped row %s (%s): %s" id column (error-message-string err))))))))))))
        (let ((num-replaced (length all-undo-ops)))
          (when all-undo-ops
            (tabularium--undo-push
             (if (= 1 num-replaced)
                 (car all-undo-ops)
               (list :type 'multi :ops (nreverse all-undo-ops)))))
          (tabularium--invalidate-data-cache)
          (when marked-ids
            (setq tabularium--marked-rows nil))
          (when (derived-mode-p 'tabularium-view-mode)
            (let ((inhibit-message t))
              (revert-buffer)))
          (message "Replaced %d%s%s" num-replaced
                   (if (> skipped 0)
                       (format ", skipped %d (%s constraint)"
                               skipped (string-join (nreverse skipped-columns) ", "))
                     "")
                   (if protected-columns
                       (format " (%d protected)" (length protected-columns))
                     "")))))))

(defun tabularium-replace-exact (old-value new-value &optional columns)
  "Replace exact OLD-VALUE with NEW-VALUE across COLUMNS.
Unlike `tabularium-replace-substring', matches the entire cell value.
An empty OLD-VALUE matches the blank cells, NULL or empty.
COLUMNS is a list of column name strings.  If nil, searches all columns.
If rows are marked, only operates on marked rows; marks are cleared after."
  (interactive
   (progn
     (tabularium--ensure-writable "replace in rows")
     (let* ((old-value (read-string "Replace exact value: " nil 'tabularium-search-history))
            (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
            (columns (tabularium--column-crm)))
       (list old-value new-value columns))))
  (tabularium--ensure-writable "replace in rows")
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (marked-ids tabularium--marked-rows)
         (id-constraint (when marked-ids
                          (format " AND %s IN (%s)"
                                  (tabularium-db-sql-name primary-name)
                                  (tabularium--sql-ids marked-ids))))
         (requested-columns (or columns (tabularium--stored-column-names)))
         (acc-rej (tabularium--columns-accepting-value requested-columns new-value))
         (search-columns (car acc-rej))
         (protected-columns (cdr acc-rej))
         (collate (tabularium-db-collate tabularium-case-sensitive))
         (all-undo-ops '())
         (skipped 0)
         (skipped-columns '())
         (total-replaced 0))
    (when (and (null search-columns) requested-columns)
      (user-error "Cannot replace in selected columns: choice columns only accept their defined values"))
    (dolist (column search-columns)
      (let* ((match (tabularium-filter--replace-condition
                     column old-value (concat collate " = ")))
             (count-sql (format "SELECT COUNT(*) FROM %s WHERE %s%s"
                                (tabularium-db-sql-name (tabularium-schema-table))
                                (car match) (or id-constraint "")))
             (count (caar (tabularium-db-query tabularium--db count-sql
                                               (cdr match)))))
        (when (> count 0)
          (setq total-replaced (+ total-replaced count)))))
    (if (zerop total-replaced)
        (message "No rows found with exact value `%s'%s%s" old-value
                 (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")
                 (if protected-columns
                     (format " (%d protected)" (length protected-columns))
                   ""))
      (when (yes-or-no-p (tabularium--prompt "Replace `%s' → `%s' in %d %s%s? "
                                             old-value new-value total-replaced
                                             (if (= 1 total-replaced) "cell" "cells")
                                             (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")))
        (tabularium-db-with-transaction tabularium--db
          (dolist (column search-columns)
            (let* ((match (tabularium-filter--replace-condition
                           column old-value (concat collate " = ")))
                   (select-sql (format "SELECT %s, %s FROM %s WHERE %s%s"
                                       (tabularium-db-sql-name primary-name)
                                       (tabularium-db-sql-name column)
                                       (tabularium-db-sql-name (tabularium-schema-table))
                                       (car match) (or id-constraint "")))
                   (rows (tabularium-db-query tabularium--db select-sql
                                              (cdr match))))
              (dolist (row rows)
                (let* ((id (car row))
                       (verr (tabularium-filter--replace-rejects-value column new-value id)))
                  (if verr
                      (progn
                        (cl-incf skipped)
                        (cl-pushnew column skipped-columns :test #'string=)
                        (message "Skipped row %s (%s): %s" id column verr))
                    (condition-case err
                        (progn
                          ;; The value the cell held, NULL or not, for undo.
                          (dolist (op (tabularium--write-cell id (intern column) new-value (cadr row)))
                            (push op all-undo-ops)))
                      (error
                       (cl-incf skipped)
                       (cl-pushnew column skipped-columns :test #'string=)
                       (message "Skipped row %s (%s): %s" id column (error-message-string err))))))))))
        (let ((num-replaced (length all-undo-ops)))
          (when all-undo-ops
            (tabularium--undo-push
             (if (= 1 num-replaced)
                 (car all-undo-ops)
               (list :type 'multi :ops (nreverse all-undo-ops)))))
          (tabularium--invalidate-data-cache)
          (when marked-ids
            (setq tabularium--marked-rows nil))
          (when (derived-mode-p 'tabularium-view-mode)
            (let ((inhibit-message t))
              (revert-buffer)))
          (message "Replaced %d%s%s" num-replaced
                   (if (> skipped 0)
                       (format ", skipped %d (%s constraint)"
                               skipped (string-join (nreverse skipped-columns) ", "))
                     "")
                   (if protected-columns
                       (format " (%d protected)" (length protected-columns))
                     "")))))))

(defun tabularium-replace-pattern (pattern replacement &optional columns)
  "Replace cells matching SQL PATTERN with REPLACEMENT across COLUMNS.
Uses GLOB or LIKE per `tabularium-case-sensitive'.  An empty PATTERN
matches the blank cells, NULL or empty.  Nil COLUMNS means all."
  (interactive
   (progn
     (tabularium--ensure-writable "replace in rows")
     (let* ((pattern (read-string (format "SQL %s pattern: " (tabularium-db-like-op tabularium-case-sensitive))))
            (replacement (read-string (tabularium--prompt "Replace matches of `%s' with: " pattern) nil 'tabularium-replace-history))
            (columns (tabularium--column-crm)))
       (list pattern replacement columns))))
  (tabularium--ensure-writable "replace in rows")
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (marked-ids tabularium--marked-rows)
         (id-constraint (when marked-ids
                          (format " AND %s IN (%s)"
                                  (tabularium-db-sql-name primary-name)
                                  (tabularium--sql-ids marked-ids))))
         (requested-columns (or columns (tabularium--stored-column-names)))
         (acc-rej (tabularium--columns-accepting-value requested-columns replacement))
         (search-columns (car acc-rej))
         (protected-columns (cdr acc-rej))
         (like-op (tabularium-db-like-op tabularium-case-sensitive))
         (all-undo-ops '())
         (skipped 0)
         (skipped-columns '())
         (total-replaced 0))
    (when (and (null search-columns) requested-columns)
      (user-error "Cannot replace in selected columns: choice columns only accept their defined values"))
    (dolist (column search-columns)
      (let* ((match (tabularium-filter--replace-condition
                     column pattern (format " %s " like-op)))
             (count-sql (format "SELECT COUNT(*) FROM %s WHERE %s%s"
                                (tabularium-db-sql-name (tabularium-schema-table))
                                (car match) (or id-constraint "")))
             (count (caar (tabularium-db-query tabularium--db count-sql
                                               (cdr match)))))
        (when (> count 0)
          (setq total-replaced (+ total-replaced count)))))
    (if (zerop total-replaced)
        (message "No rows match pattern `%s'%s%s" pattern
                 (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")
                 (if protected-columns
                     (format " (%d protected)" (length protected-columns))
                   ""))
      (when (yes-or-no-p (tabularium--prompt "Replace %d %s matching `%s' → `%s'%s? "
                                             total-replaced
                                             (if (= 1 total-replaced) "cell" "cells")
                                             pattern replacement
                                             (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")))
        (tabularium-db-with-transaction tabularium--db
          (dolist (column search-columns)
            (let* ((match (tabularium-filter--replace-condition
                           column pattern (format " %s " like-op)))
                   (select-sql (format "SELECT %s, %s FROM %s WHERE %s%s"
                                       (tabularium-db-sql-name primary-name)
                                       (tabularium-db-sql-name column)
                                       (tabularium-db-sql-name (tabularium-schema-table))
                                       (car match) (or id-constraint "")))
                   (rows (tabularium-db-query tabularium--db select-sql
                                              (cdr match))))
              (dolist (row rows)
                (let* ((id (car row))
                       (old-val (cadr row))
                       (verr (tabularium-filter--replace-rejects-value column replacement id)))
                  (if verr
                      (progn
                        (cl-incf skipped)
                        (cl-pushnew column skipped-columns :test #'string=)
                        (message "Skipped row %s (%s): %s" id column verr))
                    (condition-case err
                        (progn
                          (dolist (op (tabularium--write-cell id (intern column) replacement old-val))
                            (push op all-undo-ops)))
                      (error
                       (cl-incf skipped)
                       (cl-pushnew column skipped-columns :test #'string=)
                       (message "Skipped row %s (%s): %s" id column (error-message-string err))))))))))
        (let ((num-replaced (length all-undo-ops)))
          (when all-undo-ops
            (tabularium--undo-push
             (if (= 1 num-replaced)
                 (car all-undo-ops)
               (list :type 'multi :ops (nreverse all-undo-ops)))))
          (tabularium--invalidate-data-cache)
          (when marked-ids
            (setq tabularium--marked-rows nil))
          (when (derived-mode-p 'tabularium-view-mode)
            (let ((inhibit-message t))
              (revert-buffer)))
          (message "Replaced %d%s%s" num-replaced
                   (if (> skipped 0)
                       (format ", skipped %d (%s constraint)"
                               skipped (string-join (nreverse skipped-columns) ", "))
                     "")
                   (if protected-columns
                       (format " (%d protected)" (length protected-columns))
                     "")))))))

(defun tabularium-replace-regexp (regexp replacement &optional columns)
  "Replace cells matching Emacs REGEXP with REPLACEMENT across COLUMNS.
REPLACEMENT can include \\\\& and \\\\N.  Nil COLUMNS means all."
  (interactive
   (progn
     (tabularium--ensure-writable "replace in rows")
     (let* ((regexp (read-string "Replace regexp: " nil 'tabularium-regexp-history))
            (replacement (read-string (tabularium--prompt "Replace matches of `%s' with: " regexp) nil 'tabularium-replace-history))
            (columns (tabularium--column-crm)))
       (list regexp replacement columns))))
  (tabularium--ensure-writable "replace in rows")
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (marked-ids tabularium--marked-rows)
         (requested-columns (or columns (tabularium--stored-column-names)))
         (acc-rej (tabularium--columns-accepting-value requested-columns replacement))
         (search-columns (car acc-rej))
         (protected-columns (cdr acc-rej))
         (case-fold (not tabularium-case-sensitive))
         (all-undo-ops '())
         (skipped 0)
         (skipped-columns '())
         (total-replaced 0))
    (when (and (null search-columns) requested-columns)
      (user-error "Cannot replace in selected columns: choice columns only accept their defined values"))
    ;; Batched in one transaction.
    (tabularium-db-with-transaction tabularium--db
      (dolist (column search-columns)
        (let* ((id-constraint (when marked-ids
                                (format " WHERE %s IN (%s)"
                                        (tabularium-db-sql-name primary-name)
                                        (tabularium--sql-ids marked-ids))))
               (sql (format "SELECT %s, %s FROM %s%s"
                            (tabularium-db-sql-name primary-name)
                            (tabularium-db-sql-name column)
                            (tabularium-db-sql-name (tabularium-schema-table))
                            (or id-constraint "")))
               (rows (tabularium-db-query tabularium--db sql nil)))
          (dolist (row rows)
            (let* ((id (car row))
                   (val (cadr row))
                   (val-str (if val (format "%s" val) "")))
              (when (let ((case-fold-search case-fold))
                      (string-match regexp val-str))
                (let ((new-val (if (string-empty-p val-str)
                                   ;; `replace-regexp-in-string' returns an
                                   ;; empty string as it is, so that `^$'
                                   ;; would replace no blank cell.
                                   (replace-match replacement nil nil val-str)
                                 (replace-regexp-in-string regexp replacement val-str
                                                           nil nil))))
                  (unless (string= val-str new-val)
                    ;; The substituted result, not the replacement text, is
                    ;; what lands in the cell---so it is validated here.
                    (let ((verr (tabularium-filter--replace-rejects-value column new-val id)))
                      (if verr
                          (progn
                            (cl-incf skipped)
                            (cl-pushnew column skipped-columns :test #'string=)
                            (message "Skipped row %s (%s): %s" id column verr))
                        (condition-case err
                            (progn
                              (dolist (op (tabularium--write-cell id (intern column) new-val val))
                                (push op all-undo-ops))
                              (cl-incf total-replaced))
                          (error
                           (cl-incf skipped)
                           (cl-pushnew column skipped-columns :test #'string=)
                           (message "Skipped row %s (%s): %s" id column (error-message-string err))))))))))))))
    (if (and (zerop total-replaced) (zerop skipped))
        (message "No cells match regexp `%s'%s%s" regexp
                 (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) "")
                 (if protected-columns
                     (format " (%d protected)" (length protected-columns))
                   ""))
      (when all-undo-ops
        (tabularium--undo-push
         (if (= 1 total-replaced)
             (car all-undo-ops)
           (list :type 'multi :ops (nreverse all-undo-ops)))))
      (tabularium--invalidate-data-cache)
      (when marked-ids
        (setq tabularium--marked-rows nil))
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((inhibit-message t))
          (revert-buffer)))
      (message "Replaced %d%s%s" total-replaced
               (if (> skipped 0)
                   (format ", skipped %d (%s constraint)"
                           skipped (string-join (nreverse skipped-columns) ", "))
                 "")
               (if protected-columns
                   (format " (%d protected)" (length protected-columns))
                 "")))))

;;; ** 2.2 Query Replacement

(defun tabularium-replace-query (old-value new-value &optional columns)
  "Replace OLD-VALUE with NEW-VALUE across COLUMNS, asking at each match.
Prompt y/n/!/q at each match, like `query-replace'.  Nil COLUMNS means all."
  (interactive
   (progn
     (tabularium--ensure-writable "replace in rows")
     (let* ((old-value (read-string "Query replace: " nil 'tabularium-search-history))
            (_ (tabularium-filter--refuse-empty-search old-value))
            (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
            (columns (tabularium--column-crm)))
       (list old-value new-value columns))))
  (tabularium--ensure-writable "replace in rows")
  (tabularium--ensure-db)
  (tabularium-filter--refuse-empty-search old-value)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (marked-ids tabularium--marked-rows)
         (id-constraint (when marked-ids
                          (format " AND %s IN (%s)"
                                  (tabularium-db-sql-name primary-name)
                                  (tabularium--sql-ids marked-ids))))
         (requested-columns (or columns (tabularium--stored-column-names)))
         (acc-rej (tabularium--columns-accepting-value requested-columns new-value))
         (search-columns (car acc-rej))
         (protected-columns (cdr acc-rej))
         (replaced 0)
         (skipped 0)
         (replace-all nil)
         (undo-ops '())
         (like-op (tabularium-db-like-op tabularium-case-sensitive))
         (esc (tabularium-db-like-escape-clause tabularium-case-sensitive))
         (case-fold (not tabularium-case-sensitive))
         (in-view-mode (derived-mode-p 'tabularium-view-mode)))
    (when (and (null search-columns) requested-columns)
      (user-error "Cannot replace in selected columns: choice columns only accept their defined values"))
    (let ((all-matches '())
          (column-positions (let ((pos 0))
                              (mapcar (lambda (f)
                                        (prog1 (cons (symbol-name (plist-get f :name)) pos)
                                          (cl-incf pos)))
                                      (tabularium--schema-columns)))))
      (dolist (column search-columns)
        (let* ((select-sql (format "SELECT %s, %s FROM %s WHERE %s %s ?%s%s ORDER BY %s ASC"
                                   (tabularium-db-sql-name primary-name)
                                   (tabularium-db-sql-name column)
                                   (tabularium-db-sql-name (tabularium-schema-table))
                                   (tabularium-db-sql-name column)
                                   like-op esc (or id-constraint "")
                                   (tabularium-db-sql-name primary-name)))
               (rows (tabularium-db-query tabularium--db select-sql
                                          (list (tabularium-db-like-pattern old-value tabularium-case-sensitive)))))
          (dolist (row rows)
            (push (list :name (car row) :column column :value (format "%s" (cadr row)))
                  all-matches))))
      (setq all-matches
            (sort all-matches
                  (lambda (a b)
                    (let ((id-a (plist-get a :name))
                          (id-b (plist-get b :name)))
                      (if (not (equal id-a id-b))
                          (tabularium--id-less-p id-a id-b)
                        (< (or (cdr (assoc (plist-get a :column) column-positions)) 999)
                           (or (cdr (assoc (plist-get b :column) column-positions)) 999)))))))
      (if (null all-matches)
          (message "No matches found for `%s'%s" old-value
                   (if marked-ids (format " (%s rows)" (or tabularium-filter--replace-scope "marked")) ""))
        (unwind-protect
            (catch 'quit
              (dolist (match all-matches)
                (let* ((id (plist-get match :name))
                       (column (plist-get match :column))
                       (current-value (plist-get match :value))
                       (case-fold-search case-fold)
                       (preview (replace-regexp-in-string
                                 (regexp-quote old-value) new-value current-value t t)))
                  (when in-view-mode
                    (tabularium-filter--remove-qr-overlays)
                    (tabularium-filter--highlight-match id column old-value)
                    (recenter))
                  (let ((do-replace replace-all))
                    (unless replace-all
                      (let ((response (read-char-choice
                                       (format-message "[%s] `%s' → `%s'? (y/n/!/q) [ID %s] "
                                                       column current-value preview id)
                                       '(?y ?n ?! ?q))))
                        (pcase response
                          (?q (throw 'quit nil))
                          (?! (setq replace-all t do-replace t))
                          (?n (cl-incf skipped))
                          (?y (setq do-replace t)))))
                    (when do-replace
                      (let* ((case-fold-search case-fold)
                             (updated-value (replace-regexp-in-string
                                             (regexp-quote old-value) new-value current-value t t)))
                        (if (string= current-value updated-value)
                            (cl-incf skipped)
                          ;; The substituted result, not the replacement
                          ;; text, is what lands in the cell.
                          (let ((verr (tabularium-filter--replace-rejects-value
                                       column updated-value id)))
                            (if verr
                                (progn
                                  (cl-incf skipped)
                                  (message "Skipped row %s (%s): %s"
                                           id column verr)
                                  (sit-for 1))
                              (condition-case err
                                  (progn
                                    (dolist (op (tabularium--write-cell id (intern column) updated-value current-value))
                                      (push op undo-ops))
                                    (cl-incf replaced)
                                    (when (and in-view-mode (not replace-all))
                                      (tabularium--invalidate-data-cache)
                                      (let ((inhibit-message t))
                                        (revert-buffer))))
                                (error
                                 (cl-incf skipped)
                                 (message "Skipped row %s (%s): %s" id column (error-message-string err)))))))))))))
          ;; On every exit path, `C-g' included, so that an interrupted
          ;; run stays undoable.
          (when in-view-mode
            (tabularium-filter--remove-qr-overlays))
          (when undo-ops
            (tabularium--undo-push
             (if (= 1 (length undo-ops))
                 (car undo-ops)
               (list :type 'multi :ops (nreverse undo-ops)))))
          (tabularium--invalidate-data-cache)
          (when marked-ids
            (setq tabularium--marked-rows nil))
          (when in-view-mode
            (let ((inhibit-message t))
              (revert-buffer)))
          (message "Replaced %d, skipped %d%s" replaced skipped
                   (if protected-columns
                       (format " (%d protected)" (length protected-columns))
                     "")))))))

(defun tabularium-filter--goto-id (id)
  "Move point to the row with ID in the current view buffer."
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (when (equal (tabulated-list-get-id) id)
        (setq found t))
      (unless found
        (forward-line 1)))
    found))

(defun tabularium-filter--highlight-match (id column-name search-str)
  "Highlight SEARCH-STR in COLUMN-NAME column of row ID.
Returns the overlay, or nil if not in view mode or not found."
  (when (and (derived-mode-p 'tabularium-view-mode)
             (tabularium-filter--goto-id id))
    (let* ((schema-columns (tabularium--schema-columns))
           (column-prompt
            (let ((f (cl-find-if (lambda (f) (string= (symbol-name (plist-get f :name)) column-name))
                                 schema-columns)))
              (when f (plist-get f :label))))
           (col-idx nil)
           (col-start 0))
      (when column-prompt
        (dotimes (i (length tabulated-list-format))
          (when (string= (car (aref tabulated-list-format i)) column-prompt)
            (setq col-idx i)))
        (when col-idx
          (setq col-start tabulated-list-padding)
          (dotimes (i col-idx)
            (setq col-start (+ col-start (cadr (aref tabulated-list-format i))
                               (tabularium--view-column-pad i))))
          (let* ((line-start (line-beginning-position))
                 (col-width (cadr (aref tabulated-list-format col-idx)))
                 (cell-start (+ line-start col-start))
                 (cell-end (+ cell-start col-width))
                 (case-fold-search (not tabularium-case-sensitive))
                 (ov nil))
            (save-excursion
              (goto-char cell-start)
              (when (search-forward search-str cell-end t)
                (setq ov (make-overlay (match-beginning 0) (match-end 0)))
                (overlay-put ov 'tabularium-qr t)
                (overlay-put ov 'face 'tabularium-query-replace)
                (overlay-put ov 'priority 100)
                (goto-char (match-beginning 0))))
            ov))))))

(defun tabularium-filter--remove-qr-overlays ()
  "Remove the overlays with which a query replacement tints its matches."
  (remove-overlays (point-min) (point-max) 'tabularium-qr t))

;;; ** 2.3 Replacement in Visible Rows

(defun tabularium-filter--visible-row-ids ()
  "Return list of row IDs currently visible in the tabulated list."
  (mapcar #'car tabulated-list-entries))

(defvar tabularium--replace-suppress-marks nil
  "When non-nil, the mark column is not drawn during a replace.
The visible-scoped replace commands work by binding the marked set
to the visible rows, which would otherwise light up every row in the
buffer as marked partway through a query replacement.  The rows are a
scope, not a selection the user made, so the indicator is held back.
When the user has marked rows of their own the scope is those marks,
and the indicator is left alone.")

(defmacro tabularium-filter--with-visible-scope (&rest body)
  "Run BODY with the replace scope set to the visible rows.
When rows are already marked, the marks are the scope and are left
displayed---the user chose them.  Otherwise the scope is every
visible row, and the mark column is suppressed for the duration so a
mid-replace refresh does not paint the whole buffer as marked."
  (declare (indent 0) (debug body))
  `(if tabularium--marked-rows
       (let ((tabularium-filter--replace-scope "marked"))
         ,@body)
     (let ((tabularium--marked-rows (tabularium-filter--visible-row-ids))
           (tabularium--replace-suppress-marks t)
           (tabularium-filter--replace-scope "visible"))
       ,@body)))

(defun tabularium-replace-visible-substring (old-value new-value &optional columns)
  "Replace substring OLD-VALUE with NEW-VALUE in COLUMNS of visible rows.
Like `tabularium-replace-substring' but scoped to the current view
\(respecting filters and range limits).  Nil COLUMNS means all columns."
  (interactive
   (let* ((old-value (read-string "Replace (visible): " nil 'tabularium-search-history))
          (_ (tabularium-filter--refuse-empty-search old-value))
          (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
          (columns (tabularium--column-crm)))
     (list old-value new-value columns)))
  (tabularium-filter--with-visible-scope
    (tabularium-replace-substring old-value new-value columns)))

(defun tabularium-replace-visible-exact (old-value new-value &optional columns)
  "Replace exact OLD-VALUE with NEW-VALUE in COLUMNS of visible rows.
Like `tabularium-replace-exact' but scoped to the current view.
Nil COLUMNS means all."
  (interactive
   (let* ((old-value (read-string "Replace exact (visible): " nil 'tabularium-search-history))
          (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
          (columns (tabularium--column-crm)))
     (list old-value new-value columns)))
  (tabularium-filter--with-visible-scope
    (tabularium-replace-exact old-value new-value columns)))

(defun tabularium-replace-visible-regexp (regexp replacement &optional columns)
  "Replace REGEXP with REPLACEMENT in COLUMNS of visible rows.
Like `tabularium-replace-regexp' but scoped to the current view.
Nil COLUMNS means all."
  (interactive
   (let* ((regexp (read-string "Replace regexp (visible): " nil 'tabularium-regexp-history))
          (replacement (read-string (tabularium--prompt "Replace `%s' with: " regexp) nil 'tabularium-replace-history))
          (columns (tabularium--column-crm)))
     (list regexp replacement columns)))
  (tabularium-filter--with-visible-scope
    (tabularium-replace-regexp regexp replacement columns)))

(defun tabularium-replace-visible-query (old-value new-value &optional columns)
  "Query-replace OLD-VALUE with NEW-VALUE in COLUMNS, visible rows only.
Like `tabularium-replace-query' (a `query-replace'-style loop) but
scoped to the current view.  Nil COLUMNS means all."
  (interactive
   (let* ((old-value (read-string "Query replace (visible): " nil 'tabularium-search-history))
          (_ (tabularium-filter--refuse-empty-search old-value))
          (new-value (read-string (tabularium--prompt "Replace `%s' with: " old-value) nil 'tabularium-replace-history))
          (columns (tabularium--column-crm)))
     (list old-value new-value columns)))
  (tabularium-filter--with-visible-scope
    (tabularium-replace-query old-value new-value columns)))

;;; * 3 Provide

(provide 'tabularium-filter)

;;; tabularium-filter.el ends here
