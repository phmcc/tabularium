;;; tabularium-compute.el --- Computed columns for Tabularium  -*- lexical-binding: t; -*-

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

;; Computed columns: the formula language, its compilation to SQL,
;; and its evaluation in Emacs Lisp where SQL cannot express it.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'subr-x)
(require 'tabularium-db)
(require 'tabularium-core)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--column-by-name "tabularium-schema")
(declare-function tabularium--current-schema "tabularium-schema")
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--get-schema "tabularium-schema")
(declare-function tabularium--schema-columns "tabularium-schema")
(declare-function tabularium--database-file "tabularium-schema")
(declare-function tabularium--current-table "tabularium-schema")
(declare-function tabularium--key-name-of "tabularium-undo")
(declare-function tabularium--schema-order-column "tabularium-schema")
(declare-function tabularium--table-column-names "tabularium-schema")
(declare-function tabularium--table-order-for "tabularium-registry")
(declare-function tabularium-schema-table "tabularium-schema")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-compute--sub-alias)
(defvar tabularium-compute--item-alias)
(defvar tabularium-compute--expanding)

;;; * 1 Computed Columns

;; Computed columns can be defined in the schema with:
;;   :computed EXPRESSION
;; Where EXPRESSION can be:
;;   - A string: SQL expression (e.g., "price * quantity")
;;   - A function: Elisp function receiving the row alist, returns computed value
;;   - A plist with :sql or :elisp key for explicit type
;;
;; Example schema:
;;   (:name total :type number :label "Total" :computed "price * quantity")
;;   (:name status :type text :label "Status" :computed (:elisp my-status-fn))
;;   (:name age :type integer :label "Age" :computed (:sql "strftime('%Y', 'now') - birth_year"))

;;; ** 1.1 Evaluation of Computed Columns

(defvar tabularium--computed-cache (make-hash-table :test 'equal)
  "Compiled `:computed' definitions, keyed by their source form.
Keyed by the form rather than by the column, so two columns sharing a
formula share the compilation and a column whose formula changes gets a
fresh one.  A compilation reads schemata alone, so the cache is kept
when rows are written and cleared by `tabularium--invalidate-cache'
when a schema may have changed.")

(defun tabularium--computed-column-p (column)
  "Return non-nil if COLUMN is a computed column."
  (plist-get column :computed))

(defconst tabularium-compute--computed-error-placeholder "<<ERROR>>"
  "Shown in place of a computed value the schema could not produce.
Used both when a computed lambda signals and when the column it
reads has been deleted.  The sentinel brackets mark it as a state,
not data, the same way `<<ALL>>' and the rest do.")

(defun tabularium-compute--column-value (column row-alist)
  "Compute the value for computed COLUMN given ROW-ALIST.
An error raised by a user-supplied lambda is caught and reported once
per refresh, and the cell renders as
`tabularium-compute--computed-error-placeholder'.  A computed column reads
whatever the schema tells it to, including columns that have since
been deleted or values a bad edit left unparseable---and letting that
escape takes down the whole render, which in the worst case leaves a
database that cannot be opened at all.  A single blank cell is the
better failure."
  (let ((computation (tabularium-compute--computed-of column)))
    (condition-case err
        (cond
         ((stringp computation) nil)
         ((functionp computation)
          (funcall computation row-alist))
         ((and (listp computation) (plist-get computation :elisp))
          (let ((fn (plist-get computation :elisp)))
            (if (functionp fn)
                (funcall fn row-alist)
              (eval fn))))
         ((and (listp computation) (plist-get computation :sql))
          nil)
         ;; A formula that would not compile: say so in the cell, and
         ;; name the reason once per refresh rather than once per row.
         ((and (listp computation) (plist-get computation :error))
          (tabularium-compute--computed-report-error
           column (list 'error (plist-get computation :error)))
          tabularium-compute--computed-error-placeholder))
      (error
       (tabularium-compute--computed-report-error column err)
       tabularium-compute--computed-error-placeholder))))

(defvar-local tabularium--computed-errors-seen nil
  "Computed columns that signaled during the current refresh.
Keeps the error report to one message per column per refresh rather
than one per row, which would otherwise flood the echo area.")

(defun tabularium-compute--computed-report-error (column err)
  "Report once that computed COLUMN signaled ERR."
  (let ((id (plist-get column :name)))
    (unless (memq id tabularium--computed-errors-seen)
      (push id tabularium--computed-errors-seen)
      (message "Tabularium: computed column `%s' failed (%s); showing %s"
               id (error-message-string err)
               tabularium-compute--computed-error-placeholder))))

(defun tabularium-compute--computed-resolve (computation)
  "Return COMPUTATION with any `tabularium-compute' form compiled.

A schema file passes its columns as a *quoted* list, so a formula
written there arrives as the literal list (tabularium-compute (* qty
price)) rather than as the macro's expansion---the macro never runs.
Compiling it here is what makes the two spellings equivalent: the
formula behaves the same whether the column plist was quoted in a
schema file or built by code that let the macro expand.

Any other COMPUTATION is returned unchanged, so a raw SQL string, a
lambda, and an already-expanded (:sql ...) or (:elisp ...) plist all
keep working."
  (if (and (consp computation)
           (eq (car computation) 'tabularium-compute)
           (cdr computation))
      ;; A formula that will not compile is reported rather than left
      ;; to signal later, where a signal would abort the whole
      ;; refresh.  `:error' carries the reason for the cell.
      (condition-case err
          (eval (macroexpand-1 computation) t)
        (error (list :error (error-message-string err))))
    computation))

(defun tabularium-compute--computed-of (column)
  "Return COLUMN's `:computed' definition, resolved and cached.
Resolution compiles a formula to SQL or to a function, which is worth
doing once per column rather than once per cell."
  (let ((raw (plist-get column :computed)))
    (when raw
      ;; Keyed by schema as well as by form, since `(parent surname)'
      ;; means a different lookup in every table that declares it.
      (or (gethash (cons (tabularium--current-table) raw)
                   tabularium--computed-cache)
          (puthash (cons (tabularium--current-table) raw)
                   (tabularium-compute--computed-resolve raw)
                   tabularium--computed-cache)))))

(defun tabularium--apply-elisp-computed (rows visible-columns computed-columns
                                              display-offset &optional context-columns)
  "Apply elisp computed column values to ROWS.
VISIBLE-COLUMNS is the ordered list of visible column plists.
COMPUTED-COLUMNS is the subset with elisp :computed specs.
DISPLAY-OFFSET is the column offset for the primary key.

CONTEXT-COLUMNS, when non-nil, is an ordered list of extra stored
column plists whose values the caller appended to each row after
the visible columns (see `tabularium--view-refresh').  They are
folded into the computation alist so a computed column can depend
on a column the user has hidden, but are not themselves written
back; the caller trims them off before display."
  (let ((visible-names (mapcar (lambda (f) (plist-get f :name)) visible-columns)))
    (mapcar
     (lambda (row)
       (let* ((row-list (copy-sequence row))
              (data (nthcdr display-offset row-list))
              (alist (cl-mapcar
                      (lambda (f val) (cons (plist-get f :name) val))
                      visible-columns data)))
         (when context-columns
           (setq alist
                 (append alist
                         (cl-mapcar
                          (lambda (f val) (cons (plist-get f :name) val))
                          context-columns
                          (nthcdr (length visible-columns) data)))))
         ;; Each result goes back into the alist, so that a later column
         ;; can read it.
         (dolist (cf (tabularium-compute--computed-in-dependency-order computed-columns))
           (let* ((name (plist-get cf :name))
                  (value (tabularium-compute--column-value cf alist))
                  (pos (cl-position name visible-names))
                  (idx (when pos (+ display-offset pos))))
             (when value
               (setf (alist-get name alist) value)
               (when idx (setf (nth idx row-list) value)))))
         row-list))
     rows)))

;;; ** 1.2 SQL Expressions

(defun tabularium--computed-sql-expression (column)
  "Get SQL expression for computed COLUMN, or nil if elisp-computed."
  (let ((computation (tabularium-compute--computed-of column)))
    (cond
     ((stringp computation) computation)
     ;; A formula that would not compile has no SQL; the cell reports it.
     ((and (listp computation) (plist-get computation :error)) nil)
     ((and (listp computation) (plist-get computation :sql))
      (plist-get computation :sql))
     (t nil))))

(defconst tabularium-compute--sql-reserved-words
  '("and" "or" "not" "null" "is" "in" "like" "glob" "between" "case" "when"
    "then" "else" "end" "cast" "as" "real" "integer" "text" "blob" "numeric"
    "abs" "coalesce" "ifnull" "nullif" "length" "lower" "upper" "trim"
    "ltrim" "rtrim" "replace" "substr" "instr" "round" "max" "min" "sum"
    "avg" "count" "total" "date" "time" "datetime" "julianday" "strftime"
    "printf" "format" "typeof" "iif" "distinct" "collate" "escape" "asc"
    "desc" "select" "from" "where" "group" "by" "having" "order" "limit"
    "char" "group_concat" "string_agg" "exists" "join" "inner" "left"
    "outer" "cross" "on" "using" "union" "all" "except" "intersect"
    "offset" "with" "over" "partition")
  "SQL keywords and built-in functions that are not column references.
Used by `tabularium-compute--sql-expression-broken-p' to tell an identifier
naming a column from one naming part of the language.")

(defun tabularium-compute--sql-parenthesized-p (expr)
  "Return non-nil when EXPR is already wrapped in one pair of parens.
An outer pair that closes only at the very end is redundant; one that
closes earlier---as in `(a + b) * c'---is not, and the expression
still needs wrapping."
  (let ((s (string-trim expr)))
    (and (string-prefix-p "(" s)
         (string-suffix-p ")" s)
         (let ((depth 0) (i 0) (n (length s)) (ok t))
           (while (< i n)
             (pcase (aref s i)
               (?\( (setq depth (1+ depth)))
               (?\) (setq depth (1- depth))
                    (when (and (zerop depth) (< i (1- n)))
                      (setq ok nil i n))))
             (setq i (1+ i)))
           ok))))

(defun tabularium-compute--sql-wrap (expr)
  "Return EXPR parenthesized, unless it already is.
A raw `:computed' string is written bare---`qty * price'---and must
be wrapped before it can carry an alias.  A compiled formula arrives
already parenthesized, and wrapping it again produced
`((qty * price)) AS total': valid SQL, but it reads as a mistake and
makes every emitted expression harder to compare."
  (if (tabularium-compute--sql-parenthesized-p expr)
      (string-trim expr)
    (format "(%s)" expr)))

(defun tabularium--build-select-with-computed (visible-columns)
  "Build SELECT clause including computed columns for VISIBLE-COLUMNS.
Each visible column contributes exactly one SELECT item, in order:

  * a plain stored column            → the column name, quoted;
  * a SQL-expression computed column → \"(EXPR) AS name\", unless EXPR
    names a column that no longer exists, in which case a literal
    placeholder stands in.  Deleting a column that a SQL-computed
    column reads would otherwise make the whole SELECT fail, and with
    it every attempt to open the database;
  * an elisp `:computed' column      → \"NULL AS name\", a literal
    placeholder.  An elisp-computed column has no physical column,
    so referencing it by name would be a SQL error; the NULL holds
    the slot in the right position and `tabularium--apply-elisp-computed'
    fills in the real value afterward."
  (let ((known
         ;; The columns the table has, asked of the database: the schema
         ;; no longer knows a renamed or dropped name.
         (or (condition-case nil
                 (tabularium--table-column-names)
               (error nil))
             (condition-case nil
                 (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                         (cl-remove-if #'tabularium--computed-column-p
                                       (tabularium--schema-columns)))
               (error nil)))))
    (mapcar (lambda (f)
              (let* ((name (symbol-name (plist-get f :name)))
                     (ref (tabularium-db-sql-name name))
                     (computed (tabularium--computed-column-p f))
                     (sql-expr (tabularium--computed-sql-expression f)))
                (cond
                 ;; A stored column the table does not have reads
                 ;; <<ERROR>>, rather than failing the whole query
                 ;; with "no such column".
                 ((and (not computed) known (not (member name known)))
                  (format "\'%s\' AS %s"
                          tabularium-compute--computed-error-placeholder ref))
                 ((and sql-expr known
                       (tabularium-compute--sql-expression-broken-p sql-expr known))
                  (format "\'%s\' AS %s"
                          tabularium-compute--computed-error-placeholder ref))
                 (sql-expr (format "%s AS %s"
                                   (tabularium-compute--sql-wrap sql-expr) ref))
                 (computed (format "NULL AS %s" ref))
                 (t ref))))
            visible-columns)))

(defun tabularium-sibling-tables (&optional include-self)
  "Return the names of the tables sharing the current table's database.
With INCLUDE-SELF, the current table is among them.

Ordered by `tabularium-table-order' where the database has one,
with anything unlisted following in declaration order.  So `next' and
`previous' move in a sequence the user chose, and a table added since
still appears."
  (let ((file (ignore-errors (tabularium--database-file)))
        (me (tabularium--current-table))
        out)
    (when file
      (dolist (row tabularium-schemata)
        (let ((f (plist-get (cdr row) :file)))
          (when (and f
                     (equal (file-truename (expand-file-name f))
                            (file-truename file))
                     (or include-self (not (equal (car row) me))))
            (push (car row) out)))))
    (setq out (nreverse out))
    (let ((wanted (tabularium--table-order-for file)))
      (if (null wanted)
          out
        (append (cl-remove-if-not (lambda (n) (member n out)) wanted)
                (cl-remove-if (lambda (n) (member n wanted)) out))))))

(defun tabularium-compute--sibling-identifiers ()
  "Return the relation and column names of every table in this database.
What a cross-table formula is allowed to name."
  (let (out)
    (dolist (n (ignore-errors (tabularium-sibling-tables t)))
      (let ((plist (tabularium--get-schema n)))
        (push (or (tabularium-schema-table plist) n) out)
        (dolist (c (plist-get plist :columns))
          (push (symbol-name (plist-get c :name)) out))))
    (push (ignore-errors (tabularium-schema-table)) out)
    (delq nil (delete-dups out))))

(defun tabularium-compute--sql-expression-broken-p (expr known-columns)
  "Return non-nil when EXPR names an identifier absent from KNOWN-COLUMNS.
Identifiers are the bare words in EXPR that are not SQL keywords or
function names and are not numbers.  This is a guard, not a parser: it
exists so a deleted column degrades one computed cell to a placeholder
instead of making every query fail, and it errs toward treating an
unrecognized word as a column."
  (let* ((case-fold-search t)
         ;; The sub-select aliases are the package's own, and a
         ;; cross-table lookup may name any table of this database and
         ;; any of its columns.
         (known-columns
          (append known-columns
                  (list tabularium-compute--sub-alias
                        tabularium-compute--item-alias)
                  (tabularium-compute--sibling-identifiers)))
         ;; Only the parts outside string literals can name a column,
         ;; so that the text of a string is not read as one.
         (bare (tabularium-compute--sql-strip-literals expr))
         (broken nil)
         (start 0))
    ;; A name in double quotes is a name whatever it spells, so that a
    ;; column named `order' is a column.
    (while (and (not broken)
                (string-match
                 "\"\\(\\(?:[^\"]\\|\"\"\\)*\\)\"\\|\\_<\\([A-Za-z_][A-Za-z0-9_]*\\)\\_>"
                 bare start))
      (let ((name (and (match-beginning 1)
                       (string-replace "\"\"" "\"" (match-string 1 bare))))
            (word (match-string 2 bare)))
        (setq start (match-end 0))
        (unless (if name
                    (member name known-columns)
                  (or (member (downcase word) tabularium-compute--sql-reserved-words)
                      (member word known-columns)))
          (setq broken t))))
    broken))

(defun tabularium-compute--sql-strip-literals (expr)
  "Return EXPR with the contents of its single-quoted strings removed.
Doubled quotes are SQLite's escape for a literal quote, so they stay
inside the string rather than ending it.  A name in double quotes is
kept whole, a single quote within it included."
  (let ((out (make-string 0 ?\s))
        (i 0) (n (length expr)) (in-str nil) (in-name nil))
    (while (< i n)
      (let ((c (aref expr i)))
        (cond
         ((and in-str (eq c ?\') (< (1+ i) n) (eq (aref expr (1+ i)) ?\'))
          (setq i (1+ i)))              ; an escaped quote, still inside
         ((and (not in-name) (eq c ?\'))
          (setq in-str (not in-str))
          (setq out (concat out "\'")))
         (in-str nil)                   ; contents dropped
         ((eq c ?\")
          (setq in-name (not in-name))  ; a doubled quote toggles twice
          (setq out (concat out "\"")))
         (t (setq out (concat out (char-to-string c))))))
      (setq i (1+ i)))
    out))

;;; ** 1.3 Dependency Order

(defun tabularium--computed-formula-of (column)
  "Return the formula inside COLUMN's `:computed', or nil.
Only a `tabularium-compute' form has one; a raw lambda's dependencies
cannot be read without running it."
  (let ((c (plist-get column :computed)))
    (and (consp c) (eq (car c) 'tabularium-compute) (cadr c))))

(defun tabularium-compute--computed-depends-on (column names)
  "Return the members of NAMES on which COLUMN's formula depends."
  (let ((formula (tabularium--computed-formula-of column))
        (found '()))
    (when formula
      (letrec ((walk (lambda (form)
                       (cond
                        ((and form (symbolp form) (memq form names))
                         (cl-pushnew form found))
                        ((and (consp form) (not (eq (car form) 'quote)))
                         (mapc walk (cdr form)))))))
        (funcall walk formula)))
    found))

(defun tabularium-compute--computed-in-dependency-order (columns)
  "Return COLUMNS ordered so each follows the computed columns it depends on.

A formula may name another computed column, and that column's value
only exists once it has been computed---so the order they are
declared in is not necessarily the order they can be evaluated in.

Sorted by a plain insertion pass rather than a full topological sort:
the graph is small, and a cycle (which a schema can express and no
ordering can satisfy) leaves the remaining columns in declaration
order rather than looping."
  (let* ((names (mapcar (lambda (f) (plist-get f :name)) columns))
         (pending (copy-sequence columns))
         (done '())
         (placed '())
         (progress t))
    (while (and pending progress)
      (setq progress nil)
      (dolist (f (copy-sequence pending))
        (let ((needs (tabularium-compute--computed-depends-on f names)))
          (when (cl-every (lambda (n) (memq n placed)) needs)
            (push f done)
            (push (plist-get f :name) placed)
            (setq pending (delq f pending))
            (setq progress t)))))
    ;; Anything left is in a cycle; keep it, in declaration order.
    (append (nreverse done) pending)))

;;; ** 1.4 Lambdas of Computed Columns

;; The functions offered to the `:computed' lambdas of schema files, which
;; receive the row as an alist of (FIELD-NAME . VALUE) pairs.

;;; *** 1.4.1 Same-Row Numeric and String Aggregation

(defun tabularium-compute--column-numeric (row-alist name)
  "Return ROW-ALIST's NAME column value coerced to a number, or 0."
  (let ((v (alist-get name row-alist)))
    (cond
     ((null v) 0)
     ((numberp v) v)
     ((stringp v)
      (if (string-empty-p v) 0
        (let ((n (string-to-number v)))
          (if (and (zerop n) (not (string-match-p "\\`0+\\(\\.0*\\)?\\'" v)))
              0
            n))))
     (t 0))))

(defun tabularium-fn-sum-columns (row-alist &rest column-names)
  "Sum the numeric values of COLUMN-NAMES in ROW-ALIST.
Non-numeric and missing values count as 0."
  (apply #'+ 0 (mapcar (lambda (name)
                         (tabularium-compute--column-numeric row-alist name))
                       column-names)))

(defun tabularium-fn-concat-columns (row-alist separator &rest column-names)
  "Concatenate COLUMN-NAMES from ROW-ALIST joined by SEPARATOR.
Empty and missing columns are skipped (no leading or trailing SEPARATOR)."
  (string-join
   (delq nil
         (mapcar (lambda (name)
                   (let ((v (alist-get name row-alist)))
                     (cond
                      ((null v) nil)
                      ((and (stringp v) (string-empty-p v)) nil)
                      (t (format "%s" v)))))
                 column-names))
   separator))

;;; *** 1.4.2 Times and Durations

(defun tabularium-fn-time-now ()
  "Return the current time as an ISO 8601 string (HH:MM:SS).
The companion of `tabularium-fn-now' and `tabularium-fn-today', for the
`:computed' lambdas of `:type time' columns."
  (format-time-string "%H:%M:%S"))

(defun tabularium-compute--parse-datetime (s)
  "Parse S as an ISO 8601 datetime; return an Emacs time value or nil.
Accepts either space or T as the date/time separator.  S may
optionally omit seconds.  Returns nil on empty or unparseable
input rather than signaling an error, so callers can safely
chain results through computed-column arithmetic.  S is read as
universal time, as SQLite reads a timestamp, so that no
daylight-saving change moves a result."
  (when (and s (stringp s) (not (string-empty-p s)))
    (let* ((normalized (string-replace "T" " " s))
           (parsed (ignore-errors (parse-time-string normalized)))
           (sec (nth 0 parsed))
           (min (nth 1 parsed))
           (hr  (nth 2 parsed))
           (day (nth 3 parsed))
           (mon (nth 4 parsed))
           (yr  (nth 5 parsed)))
      (when (and day mon yr)
        (ignore-errors
          (encode-time (list (or sec 0) (or min 0) (or hr 0) day mon yr
                             nil nil t)))))))

(defun tabularium-compute--parse-time (s)
  "Parse S as an HH:MM[:SS] time-of-day; return seconds since midnight or nil.
Empty input and malformed strings return nil so callers can guard
with `when'.  The result is always in the range [0, 86400)."
  (when (and s (stringp s)
             (string-match
              "\\`\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\(?::\\([0-9]\\{2\\}\\)\\)?\\'"
              s))
    (let ((h (string-to-number (match-string 1 s)))
          (m (string-to-number (match-string 2 s)))
          (sec (if (match-string 3 s)
                   (string-to-number (match-string 3 s))
                 0)))
      (+ (* h 3600) (* m 60) sec))))

(defun tabularium-compute--format-time-of-day (seconds)
  "Format SECONDS (an integer count) as HH:MM:SS.
SECONDS is first reduced modulo 86400 so out-of-range or negative
counts wrap into a valid time-of-day."
  (let* ((s (mod seconds 86400))
         (h (/ s 3600))
         (m (/ (mod s 3600) 60))
         (sec (mod s 60)))
    (format "%02d:%02d:%02d" h m sec)))

(defun tabularium-fn-time-add (time seconds)
  "Return TIME plus SECONDS as an HH:MM:SS string.
TIME is an HH:MM or HH:MM:SS string; SECONDS may be negative or
greater than a day.  The result wraps modulo 24 hours so an input
near midnight plus a negative offset returns a valid late-evening
time of day rather than going negative.  Returns nil if TIME is
empty or malformed."
  (when-let* ((base (tabularium-compute--parse-time time)))
    (tabularium-compute--format-time-of-day (+ base (or seconds 0)))))

(defun tabularium-fn-time-diff (start end)
  "Return the difference END − START in integer seconds.
Both arguments are HH:MM or HH:MM:SS strings.  The result is
positive when END is later than START, zero when they are equal,
and negative when END is earlier---no day-wrap inference is
attempted, so callers who want a positive duration across midnight
should pass the arguments themselves with that interpretation, or
use `tabularium-fn-datetime-diff' with full datetime values.
Returns nil if either argument is empty or malformed."
  (let ((s (tabularium-compute--parse-time start))
        (e (tabularium-compute--parse-time end)))
    (when (and s e) (- e s))))

(defun tabularium-fn-seconds-add (datetime seconds)
  "Return DATETIME plus SECONDS as a `YYYY-MM-DD HH:MM:SS' string.
DATETIME accepts either separator form (space or T) on input but
the result is always emitted with a space.  SECONDS may be
negative or large enough to cross multiple day boundaries.
Returns nil if DATETIME is empty or unparseable."
  (when-let* ((base (tabularium-compute--parse-datetime datetime)))
    (format-time-string
     "%Y-%m-%d %H:%M:%S"
     (time-add base (or seconds 0))
     t)))

(defun tabularium-fn-seconds-between (start end)
  "Return the difference END − START in integer seconds across days.
Both arguments are datetime strings (space or T separator).  The
result is signed: positive when END is later, negative when
earlier.  Returns nil if either argument is empty or unparseable.
Use `tabularium-fn-duration-format' to render the result as a
human-readable string."
  (let ((s (tabularium-compute--parse-datetime start))
        (e (tabularium-compute--parse-datetime end)))
    (when (and s e)
      (round (float-time (time-subtract e s))))))

(defun tabularium-fn-duration-format (seconds &optional style)
  "Format SECONDS (an integer count) as a human-readable duration string.
STYLE is a symbol controlling output form:

  `colon'  The default: `H:MM:SS', with hours growing past 24 as
           needed (e.g., 90061 → `25:01:01').
  `units'  `Hh Mm Ss', omitting leading zero components (e.g.,
           90061 → `25h 1m 1s'; 61 → `1m 1s'; 5 → `5s').

A negative SECONDS is rendered with a leading `-' and the
absolute value formatted as above.  Returns nil when SECONDS is
nil."
  (when seconds
    (let* ((neg (< seconds 0))
           (s (abs seconds))
           (h (/ s 3600))
           (m (/ (mod s 3600) 60))
           (sec (mod s 60))
           (body
            (pcase (or style 'colon)
              ('colon (format "%d:%02d:%02d" h m sec))
              ('units
               (cond
                ((> h 0) (format "%dh %dm %ds" h m sec))
                ((> m 0) (format "%dm %ds" m sec))
                (t (format "%ds" sec))))
              (_ (format "%d:%02d:%02d" h m sec)))))
      (if neg (concat "-" body) body))))

(defalias 'tabularium-fn-parse-duration #'tabularium-compute--parse-duration
  "Parse a duration string such as \"2Y 3M 3d\" into an alist of units.")

;;; ** 1.5 Formulae

;; One way to write a computed column, replacing the choice between a
;; SQL expression string and an Emacs Lisp lambda:
;;
;;   (:name total :computed (tabularium-compute (* qty price)))
;;
;; The formula is an ordinary Lisp form.  A symbol in head position
;; names an operator from the table below; any other bare symbol is a
;; column reference, resolved against the row.  There is no parser
;; here---`read' has already done that work---so what follows is a
;; table, a walker, and two emitters.
;;
;; TWO BACKENDS
;;
;; `tabularium-compute' decides at macro-expansion time how the column
;; will be computed:
;;
;;   * every operator in the formula has a SQL form  ->  (:sql "...")
;;     The expression goes into the SELECT.  The column filters and
;;     sorts in the database, like any stored column.
;;
;;   * some operator is Lisp-only                    ->  (:elisp FN)
;;     The column is computed after the fetch.  It still filters and
;;     sorts, through the post-fetch path, but must be visible to do
;;     so and is bounded by `tabularium-post-fetch-row-cap'.
;;
;; Both are shapes `:computed' already accepts, so nothing downstream
;; changes.  The fallback is not a new code path; it is the path Lisp
;; lambdas have always taken.
;;
;; SQL IS THE SPECIFICATION
;;
;; Where the two backends could disagree, the Lisp side is written to
;; match SQLite rather than the reverse---SQLite is the half that
;; cannot be changed.  Three places where this matters:
;;
;;   * `round' rounds half away from zero.  Emacs `round' rounds half
;;     to even, so (round 0.5) is 0 in Lisp and 1 in SQL.
;;   * `substr' is 1-indexed, like SQL and unlike `substring'.
;;   * NULL propagates: any arithmetic touching a null column is null,
;;     rather than treating it as zero.
;;
;; The differential tests exist to keep these honest: every operator
;; with a SQL form is exercised through both emitters against the same
;; rows, and any operator whose two halves cannot be made to agree
;; belongs in the table with `:sql nil'.
;;
;; EQUALITY IS POLYMORPHIC
;;
;; `=' compares numbers as numbers and anything else as strings, so
;; (= status "open") reads the way it looks.  This is a deliberate
;; departure from Lisp, where `=' is numeric and `equal' is general:
;; the design rests on the two backends agreeing, and the most-used
;; operator is the worst possible place for them to diverge.

(defconst tabularium-compute--sub-alias "tabularium_sub"
  "Alias for the inner table in a sub-select.
The aggregate operators query the same table they are selecting from,
so the two need telling apart: unaliased, `region = region' inside the
sub-select would compare the inner row against itself and match
everything.  The name is deliberately unlikely to collide with a real
column.")

(defconst tabularium-compute--item-alias "tabularium_item"
  "The name under which `(children TABLE :list COLUMN)' lists its values.
The values are read in order by an inner sub-select, under this name,
and joined by the outer one.")

(defun tabularium-compute--table ()
  "Return the table name to use when emitting a sub-select.
Read at macro-expansion time, so a schema must be reloaded if its
`:table' changes---which is already true of most of what a schema
file rows."
  (or (ignore-errors (tabularium-schema-table)) "data"))

;;; *** 1.5.1 Coercion

;; Helpers that give Lisp the semantics SQLite has, so a formula means
;; the same thing whichever backend computes it.

(defun tabularium-compute--num (value)
  "Coerce VALUE to a number the way SQLite would, or nil for null.
A number is itself.  A string contributes its leading numeric prefix,
so \"12kg\" is 12 and \"abc\" is 0---SQLite's rule, not Lisp's.  nil
stays nil so that null propagates through arithmetic."
  (cond
   ((null value) nil)
   ((numberp value) value)
   ((stringp value)
    (if (string-match "\\`[ \t]*\\(-?[0-9]+\\(\\.[0-9]+\\)?\\)" value)
        (string-to-number (match-string 1 value))
      0))
   (t 0)))

(defun tabularium-compute--str (value)
  "Coerce VALUE to a string, or nil for null.
Null propagates, matching SQL, where concatenating a null yields null."
  (cond
   ((null value) nil)
   ((stringp value) value)
   (t (format "%s" value))))

(defun tabularium-compute--truthy (value)
  "Return non-nil when VALUE counts as true.
SQLite has no boolean type: zero and null are false, everything else
is true.  The empty string is false as well, since a text column read
as a condition is almost always being tested for emptiness."
  (cond
   ((null value) nil)
   ((numberp value) (/= value 0))
   ((stringp value) (not (string-empty-p value)))
   (t t)))

;;; *** 1.5.2 Operator Implementations

;; Only the operators whose Lisp behavior differs from SQLite's need
;; an implementation here; the rest name a built-in in the table.

(defun tabularium-compute--add (&rest args)
  "Sum ARGS with SQL coercion, returning nil when any argument is null."
  (let ((nums (mapcar #'tabularium-compute--num args)))
    (unless (memq nil nums) (apply #'+ nums))))

(defun tabularium-compute--sub (&rest args)
  "Subtract ARGS with SQL coercion, returning nil when any is null."
  (let ((nums (mapcar #'tabularium-compute--num args)))
    (unless (memq nil nums) (apply #'- nums))))

(defun tabularium-compute--mul (&rest args)
  "Multiply ARGS with SQL coercion, returning nil when any is null."
  (let ((nums (mapcar #'tabularium-compute--num args)))
    (unless (memq nil nums) (apply #'* nums))))

(defun tabularium-compute--div (a b)
  "Divide A by B with SQL coercion, as a real number.
Returns nil when either is null or B is zero: SQLite yields NULL for
division by zero rather than signaling, and a formula that errored
would take the whole render down with it.

Division is real on both sides.  SQLite divides two integers as
integers, so 7/2 there is 3---but the SQL form casts, because a
formula asking for a ratio is asking for a ratio."
  (let ((x (tabularium-compute--num a))
        (y (tabularium-compute--num b)))
    (when (and x y (not (zerop y)))
      (/ (float x) y))))

(defun tabularium-compute--mod (a b)
  "Return A modulo B with SQL coercion, or nil for null or zero B."
  (let ((x (tabularium-compute--num a))
        (y (tabularium-compute--num b)))
    (when (and x y (not (zerop y)))
      ;; `%' truncates toward zero as SQLite's % does; `mod' floors, so
      ;; (mod -7 3) is 2 in Lisp against -1 in SQL.
      (% (truncate x) (truncate y)))))

(defun tabularium-compute--equal (a b)
  "Compare A and B the way SQL `=' does, across types.
Two numbers compare numerically; anything else compares as text.  Lisp
would need `=' for one and `equal' for the other, and picking wrongly
is a silent misfilter rather than an error."
  (cond
   ((or (null a) (null b)) nil)
   ((and (numberp a) (numberp b)) (= a b))
   ((and (tabularium-compute--numeric-string-p a)
         (tabularium-compute--numeric-string-p b))
    (= (tabularium-compute--num a) (tabularium-compute--num b)))
   (t (string= (tabularium-compute--str a) (tabularium-compute--str b)))))

(defun tabularium-compute--numeric-string-p (value)
  "Return non-nil when VALUE is a number or is wholly read as one."
  (or (numberp value)
      (and (stringp value)
           (string-match-p "\\`[ \t]*-?[0-9]+\\(\\.[0-9]+\\)?[ \t]*\\'" value))))

(defun tabularium-compute--not-equal (a b)
  "Return non-nil when A and B differ under `tabularium-compute--equal'."
  (and a b (not (tabularium-compute--equal a b))))

(defun tabularium-compute--compare (op a b)
  "Apply ordering OP to A and B, numerically when both are numeric.
OP is one of the symbols `<', `>', `<=', `>='.  Text compares as text,
which is what makes ISO date strings order chronologically."
  (cond
   ((or (null a) (null b)) nil)
   ((and (tabularium-compute--numeric-string-p a)
         (tabularium-compute--numeric-string-p b))
    (funcall (pcase op ('< #'<) ('> #'>) ('<= #'<=) (_ #'>=))
             (tabularium-compute--num a) (tabularium-compute--num b)))
   (t
    (let ((x (tabularium-compute--str a))
          (y (tabularium-compute--str b)))
      (pcase op
        ('< (string< x y))
        ('> (string> x y))
        ('<= (not (string> x y)))
        (_ (not (string< x y))))))))

(defun tabularium-compute--lt (a b) "A < B." (tabularium-compute--compare '< a b))
(defun tabularium-compute--gt (a b) "A > B." (tabularium-compute--compare '> a b))
(defun tabularium-compute--le (a b) "A <= B." (tabularium-compute--compare '<= a b))
(defun tabularium-compute--ge (a b) "A >= B." (tabularium-compute--compare '>= a b))

(defun tabularium-compute--round (value &optional digits)
  "Round VALUE to DIGITS places, half away from zero.
Emacs `round' rounds half to even, so (round 0.5) is 0 while SQLite's
ROUND(0.5) is 1.  A formula must not depend on which backend ran it,
and SQLite is the half that cannot be changed."
  (let ((n (tabularium-compute--num value))
        (d (if digits (truncate (tabularium-compute--num digits)) 0)))
    (when n
      (let* ((factor (expt 10.0 d))
             (scaled (* (float n) factor))
             (rounded (if (>= scaled 0)
                          (floor (+ scaled 0.5))
                        (ceiling (- scaled 0.5)))))
        (/ rounded factor)))))

(defun tabularium-compute--concat (&rest args)
  "Join ARGS as text, returning nil when any is null.
SQL's || yields NULL if either side is NULL, and a column that
silently dropped a null column would misreport rather than look empty."
  (let ((strs (mapcar #'tabularium-compute--str args)))
    (unless (memq nil strs) (apply #'concat strs))))

(defun tabularium-compute--substr (value start &optional len)
  "Return LEN characters of VALUE from START, counting from 1.
SQL SUBSTR is 1-indexed; `substring' is 0-indexed.  The SQL rule wins,
since a formula that shifted by one depending on the backend would be
the hardest kind of bug to notice."
  (let ((s (tabularium-compute--str value))
        (from (truncate (tabularium-compute--num start))))
    (when s
      (let* ((begin (max 0 (1- from)))
             (end (if len
                      (min (length s)
                           (+ begin (truncate (tabularium-compute--num len))))
                    (length s))))
        (if (>= begin (length s)) "" (substring s begin end))))))

(defun tabularium-compute--length (value)
  "Return the length of VALUE as text, or nil for null."
  (let ((s (tabularium-compute--str value)))
    (when s (length s))))

(defun tabularium-compute--upper (value)
  "Upcase VALUE, or nil for null."
  (let ((s (tabularium-compute--str value))) (when s (upcase s))))

(defun tabularium-compute--letter (value)
  "Return VALUE, a number from 1 to 702, as letters: 1 is A, 27 AA.
Nil for null, or for a number outside that range."
  (let ((n (and value (if (stringp value) (string-to-number value) value))))
    (when (and (integerp n) (<= 1 n 702))
      (if (<= n 26)
          (string (+ 64 n))
        (string (+ 64 (/ (1- n) 26)) (+ 65 (% (1- n) 26)))))))

(defun tabularium-compute--lower (value)
  "Downcase VALUE, or nil for null."
  (let ((s (tabularium-compute--str value))) (when s (downcase s))))

(defun tabularium-compute--trim (value)
  "Trim whitespace from VALUE, or nil for null."
  (let ((s (tabularium-compute--str value))) (when s (string-trim s))))

(defun tabularium-compute--abs (value)
  "Return the absolute value of VALUE, or nil for null."
  (let ((n (tabularium-compute--num value))) (when n (abs n))))

(defun tabularium-compute--coalesce (&rest args)
  "Return the first non-null, non-empty element of ARGS."
  (cl-find-if (lambda (v)
                (and v (not (and (stringp v) (string-empty-p v)))))
              args))

(defun tabularium-compute--empty-p (value)
  "Return non-nil when VALUE is null or the empty string."
  (or (null value) (and (stringp value) (string-empty-p value))))

(defun tabularium-compute--if (condition then else)
  "Return THEN when CONDITION is truthy, else ELSE."
  (if (tabularium-compute--truthy condition) then else))

(defun tabularium-compute--match-clauses (value &rest clauses)
  "Match VALUE against CLAUSES for computed columns.
CLAUSES are (test-value result) pairs, with optional final default."
  (let ((default (if (= (mod (length clauses) 2) 1)
                     (car (last clauses))
                   nil))
        (pairs (if (= (mod (length clauses) 2) 1)
                   (butlast clauses)
                 clauses)))
    (or (cl-loop for (test result) on pairs by #'cddr
                 when (equal value test) return result)
        default)))

(defun tabularium-compute--and (&rest args)
  "Return non-nil when every element of ARGS is truthy."
  (cl-every #'tabularium-compute--truthy args))

(defun tabularium-compute--or (&rest args)
  "Return non-nil when any element of ARGS is truthy."
  (cl-some #'tabularium-compute--truthy args))

(defun tabularium-compute--not (value)
  "Return non-nil when VALUE is not truthy."
  (not (tabularium-compute--truthy value)))

(defun tabularium-compute--max (&rest args)
  "Return the largest of ARGS, ignoring nulls."
  (let ((nums (delq nil (mapcar #'tabularium-compute--num args))))
    (when nums (apply #'max nums))))

(defun tabularium-compute--min (&rest args)
  "Return the smallest of ARGS, ignoring nulls."
  (let ((nums (delq nil (mapcar #'tabularium-compute--num args))))
    (when nums (apply #'min nums))))

;;; *** 1.5.3 Dates, Times, and Durations

(defun tabularium-compute--today ()
  "Return today's date as an ISO string."
  (format-time-string "%Y-%m-%d"))

(defun tabularium-compute--now ()
  "Return the current datetime as an ISO string."
  (format-time-string "%Y-%m-%d %H:%M:%S"))

(defconst tabularium-compute--duration-units
  '((?Y . years) (?M . months) (?w . weeks) (?d . days)
    (?h . hours) (?m . minutes) (?s . seconds))
  "Suffix letters used in a duration string, and what each means.
Case distinguishes the two that would otherwise collide: `M' is
months and `m' is minutes, as in `2Y 3M 3d 14h 35m'.  The rest are
lowercase because nothing collides with them.")

(defun tabularium-compute--parse-duration (spec)
  "Parse SPEC, a duration string like \"2Y 3M 3d 14h 35m\", to an alist.
Returns ((years . N) (months . N) ...) for the units named, or nil when
SPEC names none.  A bare number is read as days, which is the unit
people mean when they do not say."
  (let ((s (string-trim (format "%s" (or spec "")))))
    (cond
     ((string-empty-p s) nil)
     ((string-match-p "\\`-?[0-9]+\\'" s) (list (cons 'days (string-to-number s))))
     (t
      (let ((out '()) (start 0))
        (while (string-match "\\([-+]?[0-9]+\\)\\s-*\\([YMwdhms]\\)" s start)
          (let ((n (string-to-number (match-string 1 s)))
                (unit (cdr (assq (aref (match-string 2 s) 0)
                                 tabularium-compute--duration-units))))
            (setq start (match-end 0))
            (when unit (push (cons unit n) out))))
        (nreverse out))))))

(defun tabularium-compute--decode (value)
  "Return VALUE as a decoded time list, or nil when it cannot be read.
Accepts a date, a clock time, or a datetime, so one operator serves all
three column types: a bare date is midnight on that day, and a bare
clock time is that time today."
  (let ((v (tabularium-compute--str value)))
    (when (and v (not (string-empty-p (string-trim v))))
      (let ((s (string-trim v)))
        ;; Checked against the shapes a column holds before parsing:
        ;; `date-to-time' is lenient, and reads "nonsense" as a time
        ;; near the epoch.
        (unless (string-match-p
                 (concat "\\`\\(?:"
                         "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}"      ; date
                         "\\(?:[T ][0-9]\\{1,2\\}:[0-9]\\{2\\}\\(?::[0-9]\\{2\\}\\)?\\)?"
                         "\\|"
                         "[0-9]\\{1,2\\}:[0-9]\\{2\\}\\(?::[0-9]\\{2\\}\\)?" ; clock
                         "\\)\\'")
                 s)
          (setq s nil))
        (ignore-errors
          (cond
           ((null s) nil)
           ((string-match-p "\\`[0-9]\\{1,2\\}:[0-9]\\{2\\}\\(:[0-9]\\{2\\}\\)?\\'" s)
            (decode-time (date-to-time
                          (format "%s %s" (format-time-string "%Y-%m-%d") s))))
           ((string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" s)
            (decode-time (date-to-time (concat s " 00:00:00"))))
           (t (decode-time (date-to-time s)))))))))

(defun tabularium-compute--time-of (value)
  "Return VALUE as a Lisp time value, or nil when it cannot be read.
Encoded as UTC, so a span is measured in even days regardless of any
daylight-saving change inside it.  Subtracting local timestamps made
1 March to 30 March come out as 28d 23h: the hour the clocks moved is
real elapsed time, but it is not what a date column is asking about."
  (let ((d (tabularium-compute--decode value)))
    (when d
      (encode-time (list (nth 0 d) (nth 1 d) (nth 2 d) (nth 3 d)
                         (nth 4 d) (nth 5 d) nil nil 0)))))

(defun tabularium-compute--shift (value spec sign)
  "Return VALUE shifted by duration SPEC, forward when SIGN is 1.
Calendar units are applied to the decoded columns so that adding a month
lands on the same day of the next month rather than a fixed number of
days later; the clock units are added as seconds.  The result is
rendered in the shape VALUE arrived in."
  (let ((d (tabularium-compute--decode value))
        (parts (tabularium-compute--parse-duration spec)))
    (when (and d parts)
      (let* ((sec (nth 0 d)) (minute (nth 1 d)) (hour (nth 2 d))
             (day (nth 3 d)) (month (nth 4 d)) (year (nth 5 d)))
        (dolist (p parts)
          (let ((n (* sign (cdr p))))
            (pcase (car p)
              ('years (setq year (+ year n)))
              ('months (setq month (+ month n)))
              ('weeks (setq day (+ day (* 7 n))))
              ('days (setq day (+ day n)))
              ('hours (setq hour (+ hour n)))
              ('minutes (setq minute (+ minute n)))
              ('seconds (setq sec (+ sec n))))))
        ;; `encode-time' normalizes out-of-range columns, so month 13
        ;; becomes January of the next year without arithmetic here.
        (tabularium-compute--render-like
         value (encode-time (list sec minute hour day month year nil nil 0)))))))

(defun tabularium-compute--render-like (original time)
  "Format TIME in the shape ORIGINAL was written in.
A date column stays a date, a time column a time; anything else is
rendered as a full datetime, which is what a mixed comparison yields."
  (let ((s (string-trim (tabularium-compute--str original))))
    (cond
     ((string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" s)
      ;; Formatted in UTC to match how the value was encoded, so a shift
      ;; does not come back an hour off across a clock change.
      (format-time-string "%Y-%m-%d" time t))
     ((string-match-p "\\`[0-9]\\{1,2\\}:[0-9]\\{2\\}\\(:[0-9]\\{2\\}\\)?\\'" s)
      (format-time-string "%H:%M:%S" time t))
     (t (format-time-string "%Y-%m-%d %H:%M:%S" time t)))))

(defun tabularium-compute--datetime-diff (from to &optional unit)
  "Return the difference between FROM and TO.

With no UNIT, returns a compound string naming every non-zero part:
\"2Y 3M 6d 2h 15m 35s\", in the same notation
`tabularium-compute--datetime-add' accepts, so a difference can be fed
straight back as a duration.

With UNIT one of `years', `months', `weeks', `days', `hours',
`minutes', or `seconds', returns that count as a whole number.

FROM and TO may each be a date, a clock time, or a datetime---one
operator for all three, since the question is the same whichever way
the columns are typed.  Nil when either is empty or unreadable, and
negative when TO precedes FROM."
  (let ((a (tabularium-compute--time-of from))
        (b (tabularium-compute--time-of to)))
    (when (and a b)
      (let ((secs (round (float-time (time-subtract b a)))))
        (if unit
            (tabularium-compute--in-unit a b secs
                                         (if (symbolp unit) unit (intern (format "%s" unit))))
          (tabularium-compute--format-span a b secs))))))

(defun tabularium-compute--in-unit (from to seconds unit)
  "Return SECONDS between FROM and TO expressed in UNIT, truncated.
Years and months are counted on the calendar rather than divided out of
seconds, because a year is not a fixed number of them."
  (pcase unit
    ('seconds seconds)
    ('minutes (truncate seconds 60))
    ('hours (truncate seconds 3600))
    ('days (truncate seconds 86400))
    ('weeks (truncate seconds 604800))
    ((or 'months 'years)
     (let* ((a (decode-time from t)) (b (decode-time to t))
            (months (+ (* 12 (- (nth 5 b) (nth 5 a)))
                       (- (nth 4 b) (nth 4 a))))
            ;; A partial final month does not count: from the 30th to the
            ;; 1st is not a month, however close the dates look.
            (months (if (and (> months 0) (< (nth 3 b) (nth 3 a)))
                        (1- months)
                      (if (and (< months 0) (> (nth 3 b) (nth 3 a)))
                          (1+ months)
                        months))))
       (if (eq unit 'years) (truncate months 12) months)))
    (_ (user-error "Unknown unit `%s'; use years, months, weeks, days, hours, minutes, or seconds"
                   unit))))

(defun tabularium-compute--format-span (from to seconds)
  "Return the span between FROM and TO, SECONDS long, as a duration string.
Calendar parts are counted on the calendar and the remainder as clock
time, so \"1Y 0M 3d\" means what it says whichever months it crossed.
Zero parts are omitted, except that a zero span reads \"0s\" rather than
as nothing at all."
  (let* ((neg (< seconds 0))
         (months (abs (tabularium-compute--in-unit
                       (if neg to from) (if neg from to)
                       (abs seconds) 'months)))
         (years (/ months 12))
         (rem-months (% months 12))
         ;; Advance the earlier time by whole months, in UTC as
         ;; `--time-of' works, and measure the rest as elapsed time.
         (base (let ((d (decode-time (if neg to from) t)))
                 (encode-time (list (nth 0 d) (nth 1 d) (nth 2 d) (nth 3 d)
                                    (+ (nth 4 d) months) (nth 5 d)
                                    nil nil 0))))
         (rest (abs (round (float-time
                            (time-subtract (if neg from to) base)))))
         (days (/ rest 86400))
         (hours (/ (% rest 86400) 3600))
         (minutes (/ (% rest 3600) 60))
         (secs (% rest 60))
         (parts (delq nil
                      (list (when (> years 0) (format "%dY" years))
                            (when (> rem-months 0) (format "%dM" rem-months))
                            (when (> days 0) (format "%dd" days))
                            (when (> hours 0) (format "%dh" hours))
                            (when (> minutes 0) (format "%dm" minutes))
                            (when (> secs 0) (format "%ds" secs))))))
    (concat (if neg "-" "")
            (if parts (string-join parts " ") "0s"))))

(defun tabularium-compute--datetime-add (value spec)
  "Return VALUE advanced by duration SPEC, e.g. \"2Y 3M 3d 14h 35m\"."
  (tabularium-compute--shift value spec 1))

(defun tabularium-compute--datetime-subtract (value spec)
  "Return VALUE moved back by duration SPEC."
  (tabularium-compute--shift value spec -1))

(defun tabularium-compute--days-between (from to)
  "Return the whole days from FROM to TO, each an ISO date or datetime.
The days are counted in universal time and truncated toward zero, as
the SQL form counts them.  Nil when either is empty or not a date, as
julianday() is null."
  (let ((a (tabularium-compute--parse-datetime (tabularium-compute--str from)))
        (b (tabularium-compute--parse-datetime (tabularium-compute--str to))))
    (when (and a b)
      (truncate (float-time (time-subtract b a)) 86400))))

(defun tabularium-compute--days-add (date days)
  "Return DATE advanced by DAYS, as an ISO date string.
The days are counted on the calendar, as SQLite counts them, so that a
daylight-saving change in between neither repeats nor skips a date."
  (let ((d (tabularium-compute--str date))
        (n (tabularium-compute--num days)))
    (when (and d n (not (string-empty-p d)))
      (let ((p (ignore-errors (parse-time-string d))))
        (when (and (nth 3 p) (nth 4 p) (nth 5 p))
          (format-time-string
           "%Y-%m-%d"
           (encode-time (list 0 0 0 (+ (nth 3 p) (truncate n)) (nth 4 p) (nth 5 p)
                              nil nil t))
           t))))))

(defun tabularium-compute--date-part (datetime)
  "Return the date portion of DATETIME as a `YYYY-MM-DD' string.
DATETIME accepts either separator form (space or T) on input.
Returns nil on empty or unparseable input."
  (when-let* ((parsed (tabularium-compute--parse-datetime datetime)))
    (format-time-string "%Y-%m-%d" parsed t)))

(defun tabularium-compute--time-part (datetime)
  "Return the time-of-day portion of DATETIME as an `HH:MM:SS' string.
DATETIME accepts either separator form (space or T) on input.
Returns nil on empty or unparseable input."
  (when-let* ((parsed (tabularium-compute--parse-datetime datetime)))
    (format-time-string "%H:%M:%S" parsed t)))

(defun tabularium-compute--join-date-time (date time)
  "Combine DATE and TIME into a `YYYY-MM-DD HH:MM:SS' datetime string.
DATE is an ISO date string; TIME is an HH:MM or HH:MM:SS string.
Returns nil if either argument is empty.  The output always
includes seconds; a TIME of `09:30' is emitted as `09:30:00'."
  (when (and date time
             (stringp date) (stringp time)
             (not (string-empty-p date)) (not (string-empty-p time)))
    (let* ((time-secs (tabularium-compute--parse-time time))
           (date-parsed (parse-time-string date))
           (day (nth 3 date-parsed))
           (mon (nth 4 date-parsed))
           (yr  (nth 5 date-parsed)))
      (when (and time-secs day mon yr)
        (let ((base (encode-time (list 0 0 0 day mon yr nil nil t))))
          (format-time-string
           "%Y-%m-%d %H:%M:%S"
           (time-add base time-secs)
           t))))))

(defun tabularium-compute--age (date &optional reference)
  "Return whole completed years from DATE to REFERENCE, today by default.
Nil when DATE is empty or unparseable.  A birthday not yet reached does
not count, so this is an age rather than a rounded span."
  (let ((d (tabularium-compute--str date))
        (r (and reference (tabularium-compute--str reference))))
    (when (and d (not (string-empty-p d)))
      (ignore-errors (tabularium-compute--years-since d r)))))

(defun tabularium-compute--years-since (date &optional reference)
  "Return the number of years between DATE and REFERENCE (default today).
DATE is an ISO date string.  Returns nil if DATE is empty.
The result is the integer number of completed years
\(birthdays not yet reached do not count)."
  (when (and date (not (string-empty-p date)))
    (let* ((ref (or reference (tabularium-compute--today)))
           (p1 (parse-time-string date))
           (p2 (parse-time-string ref))
           (y1 (nth 5 p1)) (m1 (nth 4 p1)) (d1 (nth 3 p1))
           (y2 (nth 5 p2)) (m2 (nth 4 p2)) (d2 (nth 3 p2))
           (years (- y2 y1)))
      (when (or (< m2 m1) (and (= m2 m1) (< d2 d1)))
        (cl-decf years))
      years)))

;;; *** 1.5.4 Lookups

;; These query the current database directly and require an open
;; connection.  They are safe to call inside `:computed' lambdas
;; because computed columns are evaluated only when the database is
;; active.

(defun tabularium-compute--lookup-value (lookup-column lookup-value return-column)
  "Return RETURN-COLUMN from the first row where LOOKUP-COLUMN = LOOKUP-VALUE.
Returns nil when no matching row exists."
  (when (and tabularium--db lookup-column return-column)
    (let* ((sql (format "SELECT %s FROM %s WHERE %s = %s LIMIT 1"
                        (tabularium-db-sql-name return-column)
                        (tabularium-db-sql-name (tabularium-schema-table))
                        (tabularium-db-sql-name lookup-column)
                        (tabularium-db-sql-quote lookup-value)))
           (result (tabularium-db-query-single tabularium--db sql)))
      (car result))))

(defun tabularium-compute--count-matching (column value)
  "Return the count of rows where COLUMN = VALUE."
  (when (and tabularium--db column)
    (let* ((sql (format "SELECT COUNT(*) FROM %s WHERE %s = %s"
                        (tabularium-db-sql-name (tabularium-schema-table))
                        (tabularium-db-sql-name column)
                        (tabularium-db-sql-quote value)))
           (result (tabularium-db-query-single tabularium--db sql)))
      (or (car result) 0))))

(defun tabularium-compute--sum-matching (sum-column filter-column filter-value)
  "Return the sum of SUM-COLUMN across rows where FILTER-COLUMN = FILTER-VALUE."
  (when (and tabularium--db sum-column filter-column)
    (let* ((sql (format "SELECT SUM(%s) FROM %s WHERE %s = %s"
                        (tabularium-db-sql-name sum-column)
                        (tabularium-db-sql-name (tabularium-schema-table))
                        (tabularium-db-sql-name filter-column)
                        (tabularium-db-sql-quote filter-value)))
           (result (tabularium-db-query-single tabularium--db sql)))
      (or (car result) 0))))

(defun tabularium-compute--sum-where (sum-column filter-column filter-value)
  "Sum SUM-COLUMN over rows whose FILTER-COLUMN equals FILTER-VALUE.
Aggregates the whole table, not the current view: a group total that
moved with each filter would be a surprise rather than a total."
  (tabularium-compute--sum-matching sum-column filter-column filter-value))

(defun tabularium-compute--count-where (column value)
  "Count rows whose COLUMN equals VALUE, across the whole table."
  (tabularium-compute--count-matching column value))

(defun tabularium-compute--lookup (key-column key-value return-column)
  "Return RETURN-COLUMN from the first row whose KEY-COLUMN equals KEY-VALUE.
Nil when nothing matches, as the SQL sub-select yields NULL."
  (tabularium-compute--lookup-value key-column key-value return-column))

(defun tabularium-compute--lookup-in (table key value result)
  "Return RESULT from the row of TABLE whose KEY equals VALUE.
TABLE, KEY, and RESULT are names; VALUE is the value to match."
  (when (and tabularium--db value)
    (caar (ignore-errors
            (tabularium-db-query
             tabularium--db
             (format "SELECT %s FROM %s WHERE %s = %s LIMIT 1"
                     (tabularium-db-sql-name (format "%s" result))
                     (tabularium-db-sql-name (format "%s" table))
                     (tabularium-db-sql-name (format "%s" key))
                     (tabularium-db-sql-quote (format "%s" value))))))))

(defun tabularium-compute--result-sql (result)
  "Return RESULT, a column name or a parenthesized expression, as SQL.
A name is quoted; an expression, what `children' carries for a column
the child computes, is used as it is."
  (let ((r (format "%s" result)))
    (if (string-prefix-p "(" r) r (tabularium-db-sql-name r))))

(defun tabularium-compute--aggregate-in (aggregate table column value result)
  "Return AGGREGATE of RESULT over the rows of TABLE whose COLUMN is VALUE.
AGGREGATE is the SQL function, \"SUM\", \"MIN\" or \"MAX\".  A sum over no
rows is 0, as in SQL; the least or greatest of none is nil.  RESULT is
a column name or a parenthesized expression."
  (when (and tabularium--db value)
    (caar (ignore-errors
            (tabularium-db-query
             tabularium--db
             (format (if (equal aggregate "SUM")
                         "SELECT COALESCE(SUM(%s), 0) FROM %s WHERE %s = %s"
                       (concat "SELECT " aggregate "(%s) FROM %s WHERE %s = %s"))
                     (tabularium-compute--result-sql result)
                     (tabularium-db-sql-name (format "%s" table))
                     (tabularium-db-sql-name (format "%s" column))
                     (tabularium-db-sql-quote (format "%s" value))))))))

(defun tabularium-compute--sum-in (table column value result)
  "Sum RESULT over the rows of TABLE whose COLUMN equals VALUE."
  (tabularium-compute--aggregate-in "SUM" table column value result))

(defun tabularium-compute--min-in (table column value result)
  "Return the least RESULT among the rows of TABLE whose COLUMN equals VALUE."
  (tabularium-compute--aggregate-in "MIN" table column value result))

(defun tabularium-compute--max-in (table column value result)
  "Return the greatest RESULT of the rows of TABLE whose COLUMN equals VALUE."
  (tabularium-compute--aggregate-in "MAX" table column value result))

(defun tabularium-compute--list-in (table column value result ordering)
  "Return RESULT of the rows of TABLE whose COLUMN is VALUE, joined by commas.
RESULT is a column name or a parenthesized expression.  The rows are
read in ORDERING, SQL naming the columns that order them; nil when no
row has a RESULT."
  (when (and tabularium--db value)
    (caar (ignore-errors
            (tabularium-db-query
             tabularium--db
             (format "SELECT GROUP_CONCAT(v, ', ') FROM (SELECT %s AS v FROM %s WHERE %s = %s ORDER BY %s)"
                     (tabularium-compute--result-sql result)
                     (tabularium-db-sql-name (format "%s" table))
                     (tabularium-db-sql-name (format "%s" column))
                     (tabularium-db-sql-quote (format "%s" value))
                     ordering))))))

(defun tabularium-compute--count-in (table column value)
  "Count rows of TABLE whose COLUMN equals VALUE."
  (when (and tabularium--db value)
    (caar (ignore-errors
            (tabularium-db-query
             tabularium--db
             (format "SELECT COUNT(*) FROM %s WHERE %s = %s"
                     (tabularium-db-sql-name (format "%s" table))
                     (tabularium-db-sql-name (format "%s" column))
                     (tabularium-db-sql-quote (format "%s" value))))))))

(defun tabularium-compute--lookup-joined (_table _condition &rest _)
  "Signal: a join over several columns has no post-fetch form.

Every other operator has a SQL form and an Emacs Lisp one, so a
formula can still be computed when SQLite cannot express it.  This one
is the exception: the condition arrives already rendered as SQL, which
is the only way a `format' template can carry a clause per column
pair, and there is nothing left to evaluate in Lisp.

Reached only if the column is forced post-fetch, which a SQL-capable
formula is not."
  (user-error "A join over several columns is computed in SQL, not after the fetch"))

;;; *** 1.5.5 Foreign Key Forms

(defun tabularium-compute--fk-holding (fks column)
  "Return the foreign key in FKS whose parent declares COLUMN.

Falls back to the first foreign key when no parent declares the column, so the
error comes from the lookup and names the table it looked in.  Signals
when more than one parent has it; `(parent FK COLUMN)' says which."
  (let ((holders
         (cl-remove-if-not
          (lambda (pair)
            (let ((parent (tabularium--fk-parent (cdr pair))))
              (and parent
                   (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                               (plist-get parent :columns)))))
          fks)))
    (cond
     ((cdr holders)
      (user-error "`%s' is in %s; name the foreign key with (parent FK %s)"
                  column
                  (mapconcat (lambda (p)
                               (format-message "`%s'" (plist-get (cdr p) :schema)))
                             holders " and ")
                  column))
     (holders (car holders))
     (t (car fks)))))

(defun tabularium-compute--parent-lookup (local fk column)
  "Return the `lookup-in' form for COLUMN in the table FK points at.

`lookup-in' rather than `lookup': that one searches the table it is
written in, so `(parent surname)' in `cases' emitted
`SELECT surname FROM cases'---the right column, the wrong table, and
no error to say so.  LOCAL is the column holding the foreign key."
  (let* ((parent (tabularium--fk-parent fk))
         (target (tabularium--fk-target fk)))
    (unless parent
      (user-error "`%s' points at `%s', which is not loaded"
                  local (plist-get fk :schema)))
    (let ((cols (plist-get fk :columns))
          (targets (plist-get fk :target)))
      (if (and (consp cols) (consp targets) (> (length cols) 1)
               (= (length cols) (length targets)))
          ;; A join over several columns: the condition is rendered
          ;; here, since a `format' template cannot grow a clause per
          ;; pair.
          (let ((ptable (tabularium-schema-table parent))
                (me (tabularium-schema-table)))
            (list 'lookup-joined
                  ptable
                  (mapconcat (lambda (pair)
                               (format "%s.%s = %s.%s"
                                       (tabularium-db-sql-name ptable)
                                       (tabularium-db-sql-name (cdr pair))
                                       (tabularium-db-sql-name me)
                                       (tabularium-db-sql-name (car pair))))
                             (cl-mapcar #'cons cols targets)
                             " AND ")
                  (format "%s" column)))
        (let* ((pcolumn (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                                    (plist-get parent :columns)))
               (expr (and pcolumn (tabularium--computed-column-p pcolumn)
                          (tabularium-compute--column-sql (plist-get fk :schema)
                                                          pcolumn))))
          (cond
           ;; A column the parent computes is not in its table; what it
           ;; computes it from is, so its expression is read there.
           (expr
            (list 'lookup-expr
                  (tabularium-schema-table parent)
                  (format "%s" target)
                  local
                  (format "(%s)" expr)))
           ((and pcolumn (tabularium--computed-column-p pcolumn))
            (user-error "`%s' of `%s' is computed in Emacs Lisp; `parent' reads a column computed in SQL"
                        column (plist-get fk :schema)))
           (t
            (list 'lookup-in
                  (tabularium-schema-table parent)
                  (format "%s" target)
                  local
                  (format "%s" column)))))))))

(defun tabularium-compute--column-sql (schema column)
  "Return the SQL that computes COLUMN of SCHEMA, read in SCHEMA, or nil.
Nil when COLUMN is computed in Emacs Lisp.  Signals when its formula
does not compile, as when it reads the column that asks for it, rather
than reporting a formula that failed as one computed in Emacs Lisp."
  (let ((tabularium-compute--expanding
         (tabularium-compute--enter schema (plist-get column :name))))
    (tabularium--in-schema schema
      (let ((computation (tabularium-compute--computed-of column)))
        (when (and (consp computation) (plist-get computation :error))
          (user-error "%s" (plist-get computation :error)))
        (tabularium--computed-sql-expression column)))))

(defconst tabularium-compute--children-aggregates
  '((:sum sum-in sum-joined sum-expr sum-joined-expr)
    (:min min-in min-joined min-expr min-joined-expr)
    (:max max-in max-joined max-expr max-joined-expr)
    (:list list-in list-joined list-expr list-joined-expr))
  "What each `(children TABLE AGGREGATE COLUMN)' becomes.
The operator for a foreign key over one column, then the one for a
foreign key over several; then the same two for a COLUMN the child table
computes.")

(defun tabularium-compute--check-aggregated (child schema aggregate column)
  "Signal unless COLUMN of CHILD, the schema SCHEMA, can take AGGREGATE.
A computed column counts as the type it declares, or failing that the
type its formula produces."
  (let* ((c (and column (symbolp column)
                 (cl-find-if (lambda (f) (eq (plist-get f :name) column))
                             (plist-get child :columns))))
         (type (or (plist-get c :type)
                   (and c (tabularium--computed-column-p c)
                        (tabularium--in-schema schema
                          (ignore-errors
                            (tabularium-compute-result-type
                             (tabularium--computed-formula-of c))))))))
    (cond
     ((null c)
      (user-error "`%s' has no column `%s' to aggregate" schema column))
     ((and (eq aggregate :sum)
           (not (memq type '(integer number))))
      (user-error "`:sum' needs a number; `%s' in `%s' is %s"
                  column schema (or type 'text))))))

(defun tabularium-compute--children (schema &optional aggregate column)
  "Return the lookup `(children SCHEMA [AGGREGATE COLUMN])' stands for.

Without AGGREGATE, how many rows of SCHEMA point at this one.  With it,
their COLUMN summed, least, or greatest---AGGREGATE is `:sum', `:min'
or `:max'---over the same rows.  The case log wanted the worst
Clavien grade of a case's complications, and the language could only
count them.  With `:list', the values of COLUMN in those rows joined
by commas, in the hand order of SCHEMA when it has an order column
and otherwise in the order of its keys: the CPT codes of a case's
procedures, in the order the procedures were placed.

COLUMN may be one SCHEMA computes in SQL.  The subquery reads the child
table, where a computed column is not stored, so its expression is
read there instead, as `parent' reads a parent's.

Not `count-where': that counts within *this* table, and the rows being
counted are in another one.  The child table, its child keys and
COLUMN are resolved here and carried as literals, so the emitted
subquery names them directly."
  (let* ((me (tabularium--current-table))
         (origin (plist-get (tabularium--get-schema me) :copy-of))
         (dep (or (cl-find-if (lambda (d) (equal (car d) schema))
                              (tabularium-child-tables me))
                  ;; A copy has no children of its own; its original's
                  ;; count, through the key the two share.
                  (and origin
                       (cl-find-if (lambda (d) (equal (car d) schema))
                                   (tabularium-child-tables origin))))))
    (unless dep
      (user-error "`%s' does not point at `%s'" schema me))
    (let* ((child (tabularium--get-schema schema))
           (ctable (tabularium-schema-table child))
           (fk (tabularium-column-fk
                (cl-find-if (lambda (c) (eq (plist-get c :name) (cadr dep)))
                            (plist-get child :columns))))
           (cols (and fk (plist-get fk :columns)))
           (targets (and fk (plist-get fk :target)))
           (ops (and aggregate
                     (or (cdr (assq aggregate tabularium-compute--children-aggregates))
                         (user-error "`children' takes :sum, :min, :max, or :list, not %S"
                                     aggregate))))
           ;; The order in which `:list' joins the values: the child's
           ;; hand order, its key breaking ties, or its key alone.
           (ordering
            (and (eq aggregate :list)
                 (mapconcat (lambda (c)
                              (format "%s.%s" (tabularium-db-sql-name ctable)
                                      (tabularium-db-sql-name c)))
                            (delq nil (list (plist-get child :order-column)
                                            (tabularium--key-name-of child)))
                            ", "))))
      (when aggregate
        (tabularium-compute--check-aggregated child schema aggregate column))
      (let* ((computed (and aggregate
                            (cl-find-if (lambda (c)
                                          (and (eq (plist-get c :name) column)
                                               (tabularium--computed-column-p c)))
                                        (plist-get child :columns))))
             (expr (and computed
                        (or (tabularium-compute--column-sql schema computed)
                            (user-error "`%s' in `%s' is computed in Emacs Lisp; `children' aggregates in SQL"
                                        column schema))))
             (operand (if expr (format "(%s)" expr) (and column (symbol-name column)))))
        (if (and (consp cols) (consp targets) (> (length cols) 1)
                 (= (length cols) (length targets)))
            ;; A foreign key over several columns: `count-in' compares
            ;; one child column against this table's key, which is
            ;; then `rowid'.
            (let ((condition
                   (mapconcat (lambda (pair)
                                (format "%s.%s = %s.%s"
                                        (tabularium-db-sql-name ctable)
                                        (tabularium-db-sql-name (car pair))
                                        (tabularium-db-sql-name (tabularium-schema-table))
                                        (tabularium-db-sql-name (cdr pair))))
                              (cl-mapcar #'cons cols targets)
                              " AND ")))
              (if ops
                  (append (list (nth (if expr 3 1) ops) ctable condition operand)
                          (and ordering (list ordering)))
                (list 'count-joined ctable condition)))
          (if ops
              (append (list (nth (if expr 2 0) ops) ctable (symbol-name (cadr dep))
                            (tabularium--primary-key-name) operand)
                      (and ordering (list ordering)))
            (list 'count-in ctable (symbol-name (cadr dep))
                  (tabularium--primary-key-name))))))))

(defun tabularium-compute--sequence (args)
  "Return the count `(sequence GROUP... [:by COLUMN...])' stands for.

ARGS are the operator's arguments.  The row's place, counted from 1,
among the rows of its own table that share its values of the GROUP
columns, or among all of them when no GROUP is named.  The rows are
counted in the order of the `:by' columns, ascending, when they are
given; otherwise in the hand order when the table has an order column,
and otherwise in the order of their keys, which is the order the rows
were entered in.  The key breaks every tie.

The procedures of a case numbered with `(sequence case_id)' run 1, 2,
3 in every case; the cases themselves, numbered with `(sequence :by
date)', run from the first operating day.  Both close up when a row is
deleted, since nothing is stored.  Empty for a row whose GROUP or `:by'
column is empty."
  (let* ((by-at (cl-position :by args))
         (group (if by-at (cl-subseq args 0 by-at) args))
         (by (and by-at (cl-subseq args (1+ by-at))))
         (plist (tabularium--current-schema))
         (me (tabularium-db-sql-name (tabularium-schema-table)))
         (sub (tabularium-db-sql-name tabularium-compute--sub-alias))
         (key (tabularium-db-sql-name (tabularium--key-name-of plist)))
         (order (tabularium--schema-order-column))
         (ordering (cond (by-at by)
                         (order (list order)))))
    (when (and by-at (null by))
      (user-error "`sequence' takes the columns to number by after `:by'"))
    (dolist (c (append group by))
      (let ((column (and (symbolp c) (not (keywordp c))
                         (cl-find-if (lambda (f) (eq (plist-get f :name) c))
                                     (plist-get plist :columns)))))
        (unless (and column (not (tabularium--computed-column-p column)))
          (user-error "`sequence' reads stored columns, and `%s' is none of `%s'"
                      c (tabularium--current-table)))))
    (list 'count-before
          (string-join
           (append
            (mapcar (lambda (g)
                      (let ((g (tabularium-db-sql-name g)))
                        (format "%s.%s = %s.%s" sub g me g)))
                    group)
            ;; Before the row in the order: less on the first column, or
            ;; equal on it and before on the rest, the key last.
            (list
             (let ((rest (format "%s.%s <= %s.%s" sub key me key)))
               (dolist (c (reverse ordering) rest)
                 (setq rest (format "(%1$s.%3$s < %2$s.%3$s OR (%1$s.%3$s = %2$s.%3$s AND %4$s))"
                                    sub me (tabularium-db-sql-name c) rest))))))
           " AND "))))

(defun tabularium-compute--expand-fk (form)
  "Rewrite a `parent', `children', or `sequence' form into a lookup.

The first two are shorthand: the join they need is already declared by
a `:fk', so naming it again in the formula would be saying the same
thing twice and leaving two places to disagree.  The third reads the
table's own key and hand order, which a formula cannot name.

  (parent primary_dx)
    -> (lookup-in \"cases\" \"case_id\" case_id \"primary_dx\")
  (sequence case_id)
    -> (count-before \"\\\"tabularium_sub\\\".\\\"case_id\\\" = ...\")
  (children \"procedures\")
    -> (count-in \"procedures\" \"case_id\" case_id)
  (children \"procedures\" :sum nodes_removed)
    -> (sum-in \"procedures\" \"case_id\" case_id \"nodes_removed\")

Returns FORM unchanged when it is none of them, so the walker can call
this on everything."
  (pcase form
    (`(parent ,column)
     (let* ((fks (tabularium-schema-fks))
            (pair (tabularium-compute--fk-holding fks column)))
       (unless fks
         (user-error "`parent' needs a :fk on this schema"))
       (tabularium-compute--parent-lookup (car pair) (cdr pair) column)))
    (`(parent ,child-key ,column)
     (let ((pair (assq child-key (tabularium-schema-fks))))
       (unless pair
         (user-error "`%s' has no :fk" child-key))
       (tabularium-compute--parent-lookup child-key (cdr pair) column)))
    (`(lookup-in ,schema ,key ,value ,result)
     ;; The schema name becomes its relation, and the two column names
     ;; are carried as strings---the value alone is an expression.
     (let ((plist (tabularium--get-schema
                   (if (stringp schema) schema (format "%s" schema)))))
       (unless plist
         (user-error "`%s' is not a table in this database" schema))
       (list 'lookup-in
             (tabularium-schema-table plist)
             (format "%s" key)
             value
             (format "%s" result))))
    (`(sequence . ,args)
     (tabularium-compute--sequence args))
    (`(children ,schema)
     (tabularium-compute--children schema))
    (`(children ,schema ,aggregate ,column)
     (tabularium-compute--children schema aggregate column))
    (`(children . ,_)
     (user-error "`children' takes a table, or a table, :sum, :min, or :max, and a column"))
    (_ form)))

;;; *** 1.5.6 The Operator Table

;; One row per operator: how it is written in Lisp, how it is computed
;; in Lisp, and how it is written in SQL.  `:sql' nil marks an operator
;; that has no SQL form and so forces the whole formula onto the
;; post-fetch path.

(defconst tabularium-compute-operators
  ;; NAME          :elisp                          :sql                                        :arity
  '((+     :elisp tabularium-compute--add     :sql-infix "+"      :arity (2 . nil))
    (-     :elisp tabularium-compute--sub     :sql-infix "-"      :arity (2 . nil))
    (*     :elisp tabularium-compute--mul     :sql-infix "*"      :arity (2 . nil))
    (/     :elisp tabularium-compute--div
           :sql "(CAST(%s AS REAL) / %s)"                          :arity (2 . 2))
    (mod   :elisp tabularium-compute--mod     :sql-infix "%"      :arity (2 . 2))

    (=     :elisp tabularium-compute--equal      :sql-infix "="   :arity (2 . 2))
    (/=    :elisp tabularium-compute--not-equal  :sql-infix "<>"  :arity (2 . 2))
    (<     :elisp tabularium-compute--lt         :sql-infix "<"   :arity (2 . 2))
    (>     :elisp tabularium-compute--gt         :sql-infix ">"   :arity (2 . 2))
    (<=    :elisp tabularium-compute--le         :sql-infix "<="  :arity (2 . 2))
    (>=    :elisp tabularium-compute--ge         :sql-infix ">="  :arity (2 . 2))

    (and   :elisp tabularium-compute--and     :sql-infix "AND"    :arity (2 . nil))
    (or    :elisp tabularium-compute--or      :sql-infix "OR"     :arity (2 . nil))
    (not   :elisp tabularium-compute--not     :sql "NOT (%s)"     :arity (1 . 1))

    (if    :elisp tabularium-compute--if
           :sql "CASE WHEN %s THEN %s ELSE %s END"                :arity (3 . 3))

    (concat :elisp tabularium-compute--concat :sql-infix "||"     :arity (2 . nil))
    (length :elisp tabularium-compute--length :sql "LENGTH(%s)"   :arity (1 . 1))
    (upper  :elisp tabularium-compute--upper  :sql "UPPER(%s)"    :arity (1 . 1))
    (lower  :elisp tabularium-compute--lower  :sql "LOWER(%s)"    :arity (1 . 1))
    (trim   :elisp tabularium-compute--trim   :sql "TRIM(%s)"     :arity (1 . 1))
    (substr :elisp tabularium-compute--substr :sql "SUBSTR(%s, %s, %s)"
            :sql-short "SUBSTR(%s, %s)"                               :arity (2 . 3))
    ;; A number as a spreadsheet names its columns: 1 is A, 26 Z, 27 AA,
    ;; as far as ZZ.  The parts of a pathology report are lettered so.
    (letter :elisp tabularium-compute--letter
            :sql "(CASE WHEN %1$s BETWEEN 1 AND 26 THEN char(64 + %1$s) WHEN %1$s BETWEEN 27 AND 702 THEN char(64 + (%1$s - 1) / 26) || char(65 + (%1$s - 1) %% 26) END)"
            :arity (1 . 1))

    (abs   :elisp tabularium-compute--abs     :sql "ABS(%s)"      :arity (1 . 1))
    (round :elisp tabularium-compute--round   :sql "ROUND(%s, %s)"
           :sql-short "ROUND(%s)"                                     :arity (1 . 2))
    (max   :elisp tabularium-compute--max     :sql "MAX(%s)"      :arity (2 . nil)
           :sql-variadic t)
    (min   :elisp tabularium-compute--min     :sql "MIN(%s)"      :arity (2 . nil)
           :sql-variadic t)

    (coalesce :elisp tabularium-compute--coalesce :sql "COALESCE(%s)"
              :sql-variadic t                                     :arity (2 . nil))
    (empty-p  :elisp tabularium-compute--empty-p
              :sql "(%1$s IS NULL OR %1$s = '')"                  :arity (1 . 1))

    (today :elisp tabularium-compute--today
           :sql "date('now', 'localtime')"                        :arity (0 . 0))
    (now   :elisp tabularium-compute--now
           :sql "datetime('now', 'localtime')"                    :arity (0 . 0))
    (days-between :elisp tabularium-compute--days-between
                  :sql "CAST(julianday(%2$s) - julianday(%1$s) AS INTEGER)"
                  :arity (2 . 2))
    (days-add :elisp tabularium-compute--days-add
              :sql "date(%s, CAST(%s AS INTEGER) || ' days')"     :arity (2 . 2))

    ;; Date, time, and datetime work, one set of operators for all
    ;; three, in any combination.  None has a SQL form: calendar
    ;; arithmetic is where SQLite and Emacs are least likely to agree.
    (datetime-diff     :elisp tabularium-compute--datetime-diff :sql nil
                       :arity (2 . 3))
    (datetime-add      :elisp tabularium-compute--datetime-add :sql nil
                       :arity (2 . 2))
    (datetime-subtract :elisp tabularium-compute--datetime-subtract :sql nil
                       :arity (2 . 2))
    (datetime-combine :elisp tabularium-compute--join-date-time
                      :sql "(%s || ' ' || %s)"           :arity (2 . 2))
    (datetime-date    :elisp tabularium-compute--date-part
                      :sql "date(%s)"                    :arity (1 . 1))
    (datetime-time    :elisp tabularium-compute--time-part
                      :sql "time(%s)"                    :arity (1 . 1))
    ;; `age' takes an optional reference date, so that a row can be
    ;; aged against one of its own columns.  Only the one-argument
    ;; form compiles: a null reference means today, where SQL gives null.
    (age              :elisp tabularium-compute--age
                      :sql-short "(CAST(strftime('%%Y', 'now', 'localtime') AS INTEGER) \
- CAST(strftime('%%Y', %1$s) AS INTEGER) \
- (strftime('%%m-%%d', 'now', 'localtime') < strftime('%%m-%%d', %1$s)))"
                      :sql nil
                      :arity (1 . 2))
    ;; `case' has no SQL form, since SQLite's CASE is a statement
    ;; shape rather than a call; a formula using it computes after the
    ;; fetch.
    (case             :elisp tabularium-compute--match-clauses :sql nil
                      :arity (2 . nil))

    ;; Aggregates over the same table, with an equality predicate.
    ;; `:sql-scopes' says which operands name a column of the rows aggregated
    ;; (inner) and which are read from the current row (outer).
    (sum-where   :elisp tabularium-compute--sum-where
                 :sql "(SELECT COALESCE(SUM(%1$s), 0) FROM %3$s AS %4$s WHERE %2$s = %5$s)"
                 :sql-subselect t :sql-scopes (inner inner outer)
                 :arity (3 . 3))
    ;; `count-in' is what `children' expands to: a count in a *named*
    ;; table, where `count-where' counts within this one.  The table and
    ;; column arrive as strings, already resolved from the foreign key.
    (count-in    :elisp tabularium-compute--count-in
                 :sql "(SELECT COUNT(*) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer)
                 :arity (3 . 3))
    (count-where :elisp tabularium-compute--count-where
                 :sql "(SELECT COUNT(*) FROM %3$s AS %4$s WHERE %1$s = %5$s)"
                 :sql-subselect t :sql-scopes (inner outer)
                 :arity (2 . 2))
    ;; What `(sequence GROUP...)' becomes: the rows of this table that
    ;; share the row's group and stand at or before it, counted.
    ;; Empty for a row outside every group.
    (count-before :elisp tabularium-compute--lookup-joined
                  :sql "(SELECT NULLIF(COUNT(*), 0) FROM %3$s AS %4$s WHERE %1$s)"
                  :sql-subselect t :sql-scopes (literal)
                  :arity (1 . 1))
    (lookup      :elisp tabularium-compute--lookup
                 :sql "(SELECT %2$s FROM %3$s AS %4$s WHERE %1$s = %5$s LIMIT 1)"
                 :sql-subselect t :sql-scopes (inner outer inner)
                 :arity (3 . 3))
    ;; The cross-table lookup, which names its table: `(lookup-in
    ;; "patients" patient_id patient_id surname)'.
    (lookup-in   :elisp tabularium-compute--lookup-in
                 :sql "(SELECT %1$s.%6$s FROM %1$s WHERE %1$s.%2$s = %5$s LIMIT 1)"
                 :sql-subselect t :sql-scopes (name name outer name)
                 :arity (4 . 4))
    ;; `children' over a foreign key of several columns.  The
    ;; condition is rendered by `tabularium--compute-expand-fks', as
    ;; for `lookup-joined'.
    (count-joined :elisp tabularium-compute--lookup-joined
                  :sql "(SELECT COUNT(*) FROM %1$s WHERE %2$s)"
                  :sql-subselect t :sql-scopes (name literal)
                  :arity (2 . 2))
    ;; `(parent FK COLUMN)' where the parent computes COLUMN in SQL:
    ;; its expression, read in the parent row.  Unqualified names in it
    ;; are the parent's, the table this sub-select reads.
    (lookup-expr :elisp tabularium-compute--lookup-joined
                 :sql "(SELECT %6$s FROM %1$s WHERE %1$s.%2$s = %5$s LIMIT 1)"
                 :sql-subselect t :sql-scopes (name name outer literal)
                 :arity (4 . 4))
    ;; The same over a join of several columns, whose condition
    ;; `tabularium-compute--parent-lookup' renders.
    (lookup-joined :elisp tabularium-compute--lookup-joined
                   ;; %6$s, not %3$s: the third slot is the current
                   ;; table, not the result column.
                   :sql "(SELECT %1$s.%6$s FROM %1$s WHERE %2$s LIMIT 1)"
                   :sql-subselect t :sql-scopes (name literal name)
                   :arity (3 . 3))

    ;; A column of the rows pointing at this one, aggregated: what
    ;; `(children TABLE :sum COLUMN)', `:min', and `:max' become.  A
    ;; sum over no rows is 0; a least or greatest of none is empty.
    (sum-in      :elisp tabularium-compute--sum-in
                 :sql "(SELECT COALESCE(SUM(%1$s.%6$s), 0) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer name)
                 :arity (4 . 4))
    (min-in      :elisp tabularium-compute--min-in
                 :sql "(SELECT MIN(%1$s.%6$s) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer name)
                 :arity (4 . 4))
    (max-in      :elisp tabularium-compute--max-in
                 :sql "(SELECT MAX(%1$s.%6$s) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer name)
                 :arity (4 . 4))
    (sum-joined  :elisp tabularium-compute--lookup-joined
                 :sql "(SELECT COALESCE(SUM(%1$s.%6$s), 0) FROM %1$s WHERE %2$s)"
                 :sql-subselect t :sql-scopes (name literal name)
                 :arity (3 . 3))
    (min-joined  :elisp tabularium-compute--lookup-joined
                 :sql "(SELECT MIN(%1$s.%6$s) FROM %1$s WHERE %2$s)"
                 :sql-subselect t :sql-scopes (name literal name)
                 :arity (3 . 3))
    (max-joined  :elisp tabularium-compute--lookup-joined
                 :sql "(SELECT MAX(%1$s.%6$s) FROM %1$s WHERE %2$s)"
                 :sql-subselect t :sql-scopes (name literal name)
                 :arity (3 . 3))

    ;; The same over a column the child table computes, what `children'
    ;; becomes for one: its expression, in place of the column, read in
    ;; the child rows, where the names it uses are the child's own.
    (sum-expr    :elisp tabularium-compute--sum-in
                 :sql "(SELECT COALESCE(SUM(%6$s), 0) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer literal)
                 :arity (4 . 4))
    (min-expr    :elisp tabularium-compute--min-in
                 :sql "(SELECT MIN(%6$s) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer literal)
                 :arity (4 . 4))
    (max-expr    :elisp tabularium-compute--max-in
                 :sql "(SELECT MAX(%6$s) FROM %1$s WHERE %1$s.%2$s = %5$s)"
                 :sql-subselect t :sql-scopes (name name outer literal)
                 :arity (4 . 4))
    (sum-joined-expr :elisp tabularium-compute--lookup-joined
                     :sql "(SELECT COALESCE(SUM(%6$s), 0) FROM %1$s WHERE %2$s)"
                     :sql-subselect t :sql-scopes (name literal literal)
                     :arity (3 . 3))
    (min-joined-expr :elisp tabularium-compute--lookup-joined
                     :sql "(SELECT MIN(%6$s) FROM %1$s WHERE %2$s)"
                     :sql-subselect t :sql-scopes (name literal literal)
                     :arity (3 . 3))
    (max-joined-expr :elisp tabularium-compute--lookup-joined
                     :sql "(SELECT MAX(%6$s) FROM %1$s WHERE %2$s)"
                     :sql-subselect t :sql-scopes (name literal literal)
                     :arity (3 . 3))

    ;; A column of the rows pointing at this one, listed: what
    ;; `(children TABLE :list COLUMN)' becomes.  The inner sub-select
    ;; reads the values in the child's order, the seventh slot.
    (list-in     :elisp tabularium-compute--list-in
                 :sql "(SELECT GROUP_CONCAT(\"tabularium_item\", ', ') FROM (SELECT %1$s.%6$s AS \"tabularium_item\" FROM %1$s WHERE %1$s.%2$s = %5$s ORDER BY %7$s))"
                 :sql-subselect t :sql-scopes (name name outer name literal)
                 :arity (5 . 5))
    (list-joined :elisp tabularium-compute--lookup-joined
                 :sql "(SELECT GROUP_CONCAT(\"tabularium_item\", ', ') FROM (SELECT %1$s.%6$s AS \"tabularium_item\" FROM %1$s WHERE %2$s ORDER BY %7$s))"
                 :sql-subselect t :sql-scopes (name literal name literal)
                 :arity (4 . 4))
    (list-expr   :elisp tabularium-compute--list-in
                 :sql "(SELECT GROUP_CONCAT(\"tabularium_item\", ', ') FROM (SELECT %6$s AS \"tabularium_item\" FROM %1$s WHERE %1$s.%2$s = %5$s ORDER BY %7$s))"
                 :sql-subselect t :sql-scopes (name name outer literal literal)
                 :arity (5 . 5))
    (list-joined-expr :elisp tabularium-compute--lookup-joined
                      :sql "(SELECT GROUP_CONCAT(\"tabularium_item\", ', ') FROM (SELECT %6$s AS \"tabularium_item\" FROM %1$s WHERE %2$s ORDER BY %7$s))"
                      :sql-subselect t :sql-scopes (name literal literal literal)
                      :arity (4 . 4)))
  "Every operator a formula may use.

Each element is (NAME . PLIST) with these properties:

  `:elisp\'         the function that computes it after a fetch.
  `:sql\'           a `format\' template taking one argument per
                  operand; nil, or absent, means the operator has no
                  SQL form and forces the formula post-fetch.
  `:sql-infix\'     an alternative to `:sql\' for operators written
                  between their operands, joined pairwise.
  `:sql-short\'     the template for the call with the optional final
                  operand omitted, i.e. at the operator's minimum arity.
  `:sql-variadic\'  the template takes one comma-joined argument
                  rather than one per operand.
  `:sql-subselect\' the operator aggregates over the whole table.  Its
                  template selects from a fixed argument vector by
                  number: %1$s and %2$s the inner columns, %3$s the
                  table, %4$s its alias, %5$s the outer value.
  `:sql-scopes\'    for a sub-select, one symbol per operand: `inner\'
                  names a column of the rows being aggregated, `outer\'
                  is an expression read from the current row, `name\'
                  is a table or column named as it is, and `literal\'
                  is SQL already rendered, such as a join condition.
  `:arity\'         (MIN . MAX), MAX nil for unlimited.

Adding an operator is one row.  Adding a SQL form to an existing one
is one property---and one differential test proving the two halves
agree before the property may be added.")

(defun tabularium--compute-op (name)
  "Return the operator table row for NAME, or nil."
  (cdr (assq name tabularium-compute-operators)))

;;; ** 1.6 Compiling Formulae

;;; *** 1.6.1 Validation

(defun tabularium-compute--subselect-p (form)
  "Return non-nil when a table-wide aggregate occurs anywhere in FORM.
Nesting one sub-select inside another would need a stack of scopes
rather than the single inner/outer split, so it is refused instead."
  (and (consp form)
       (or (plist-get (tabularium--compute-op (car form)) :sql-subselect)
           (cl-some #'tabularium-compute--subselect-p (cdr form)))))

(defun tabularium-compute--check-arity (name spec count)
  "Signal unless COUNT operands satisfy SPEC for operator NAME."
  (let ((min (car spec))
        (max (cdr spec)))
    (when (< count min)
      (user-error "Formula: `%s' needs at least %d argument%s, given %d"
                  name min (if (= min 1) "" "s") count))
    (when (and max (> count max))
      (user-error "Formula: `%s' takes at most %d argument%s, given %d"
                  name max (if (= max 1) "" "s") count))))

(defconst tabularium-compute--result-types
  '((+ . number) (- . number) (* . number) (/ . number) (mod . number)
    (abs . number) (round . number) (max . number) (min . number)
    (length . integer) (days-between . integer)
    (count-where . integer) (sum-where . number)
    (sum-in . number) (sum-joined . number)
    (sum-expr . number) (sum-joined-expr . number)
    (list-in . text) (list-joined . text)
    (list-expr . text) (list-joined-expr . text)
    (concat . text) (upper . text) (lower . text) (trim . text)
    (substr . text) (letter . text) (count-before . integer)
    (= . boolean) (/= . boolean) (< . boolean) (> . boolean)
    (<= . boolean) (>= . boolean)
    (and . boolean) (or . boolean) (not . boolean) (empty-p . boolean)
    (today . date) (days-add . date) (now . datetime)
    (datetime-combine . datetime) (datetime-date . date)
    (datetime-time . time)
    ;; `datetime-add' and `datetime-subtract' return the shape they were
    ;; given---a date stays a date---so their type is read from the
    ;; operand rather than fixed here.
    (age . integer))
  "The kind of value each operator produces.
Operators absent from this table return whatever their operands do---
`if', `coalesce', and `lookup'---so nothing can be said about them
without inspecting the branches, and nothing is.")

(defun tabularium-compute-result-type (form)
  "Return the type FORM produces, or nil when it cannot be said.
Nil for a bare column reference, a literal, or an operator that just
passes its operands through: the answer would depend on the data, and
a guess is worse than silence here."
  (cond
   ((and (consp form) (eq (car form) 'quote)) nil)
   ;; These return whatever shape their first operand had, so the answer
   ;; is that operand's type, not a fixed one.
   ((and (consp form) (memq (car form) '(datetime-add datetime-subtract)))
    (tabularium-compute-result-type (cadr form)))
   ((consp form) (cdr (assq (car form) tabularium-compute--result-types)))
   ;; A bare symbol is a column with a declared type, so that a formula
   ;; built on a computed column is checked too.
   ((and form (symbolp form) (not (memq form '(t nil))))
    (let ((column (ignore-errors (tabularium--column-by-name form))))
      (when column
        (let ((type (plist-get column :type)))
          (pcase type
            ('integer 'integer) ('number 'number)
            ('date 'date) ('time 'time) ('datetime 'datetime)
            ('boolean 'boolean)
            (_ nil))))))
   (t nil)))

(defun tabularium--compute-type-mismatch (form declared)
  "Return a warning string when FORM cannot produce a DECLARED value.
Nil when they agree, or when either is unknown.

A declared type is not decoration: it drives alignment, sorting, and
validation, so a numeric formula declared `time' sorts as text and
displays wrongly.  Numeric kinds are interchangeable---an integer
formula in a `number' column is fine---and a `text' column accepts
anything, since everything has a printed form."
  (let ((produced (tabularium-compute-result-type form)))
    (when (and produced declared (not (eq declared 'text)))
      (let ((ok (pcase declared
                  ('number '(number integer))
                  ('integer '(number integer))
                  ('date '(date))
                  ('datetime '(datetime date))
                  ('time '(time))
                  ('boolean '(boolean))
                  ('choice '(text))
                  (_ nil))))
        (when (and ok (not (memq produced ok)))
          (format "Formula produces %s, but the column is declared %s"
                  produced declared))))))

(defconst tabularium-compute--numeric-operators
  '(+ - * / mod abs round max min)
  "Operators whose operands must be numbers to mean anything.
SQLite coerces a text value to zero rather than complaining, and the
Lisp side matches it---so \(* qty price region) quietly yields 0.0 on
every row instead of failing.  The two backends agree; the formula is
simply not what anyone meant.")

(defun tabularium--compute-text-operands (form columns)
  "Return the text columns that FORM names where a number is wanted.
COLUMNS is the schema column list.  Only direct operands are examined:
a nested expression has its own result type, and a column whose type
is unknown is left alone."
  (when (and (consp form) (memq (car form) tabularium-compute--numeric-operators))
    (delq nil
          (mapcar (lambda (a)
                    (when (and a (symbolp a) (not (memq a '(t nil))))
                      (let ((type (plist-get
                                   (cl-find-if
                                    (lambda (f) (eq (plist-get f :name) a))
                                    columns)
                                   :type)))
                        (when (memq type '(text date time datetime choice))
                          a))))
                  (cdr form)))))

(defun tabularium--compute-validate (form)
  "Walk FORM, signaling on anything a formula may not contain.
Checked at macro-expansion time, so a bad formula is an error where it
is written rather than a blank column at render."
  (cond
   ((or (numberp form) (stringp form) (memq form '(t nil))) t)
   ((symbolp form) t)                   ; a column reference
   ;; A quoted symbol is a literal, not a call: `'days' reads as
   ;; (quote days), and `quote' is no operator.
   ((and (consp form) (eq (car form) 'quote)) t)
   ((consp form)
    (let* ((name (car form))
           (args (cdr form))
           (row (tabularium--compute-op name)))
      (unless (symbolp name)
        (user-error "Formula: %S is not an operator" name))
      (unless row
        (user-error "Formula: unknown operator `%s'.  See `%s'"
                    name 'tabularium-compute-operators))
      (tabularium-compute--check-arity name (plist-get row :arity)
                                       (length args))
      (when-let* ((scopes (plist-get row :sql-scopes)))
        (cl-loop for a in args
                 for scope in scopes
                 when (and (eq scope 'inner)
                           (not (and (symbolp a) a (not (eq a t)))))
                 do (user-error
                     "Formula: `%s' needs a column name here, not %S"
                     name a)))
      (when (and (plist-get row :sql-subselect)
                 (cl-some #'tabularium-compute--subselect-p args))
        (user-error
         "Formula: `%s' cannot contain another table-wide aggregate" name))
      (mapc #'tabularium--compute-validate args)
      t))
   (t (user-error "Formula: %S cannot appear in a formula" form))))

;;; *** 1.6.2 Capability Analysis

(defun tabularium-compute--sql-template (row nargs)
  "Return the SQL template of operator ROW for NARGS operands, or nil.
An operator with an optional final operand carries a second template
for the short form.  Which call is short depends on the operator, not
on a fixed count: `round' is short at one argument and `substr' at
two, so the test is against the operator's own minimum."
  (let ((min (car (plist-get row :arity))))
    (or (plist-get row :sql-infix)
        (and (= nargs min) (plist-get row :sql-short))
        (plist-get row :sql))))

(defun tabularium-compute-sql-capable-p (form)
  "Return non-nil when FORM can be compiled to SQL in full.
Conservative by construction: one operator without a SQL form anywhere
in the tree sends the whole formula to the post-fetch path, because a
formula computed half in each place would be neither."
  (cond
   ;; A quotation is a literal, so it never blocks compilation.
   ((and (consp form) (eq (car form) 'quote)) t)
   ((consp form)
    (let ((row (tabularium--compute-op (car form))))
      (and row
           (tabularium-compute--sql-template row (length (cdr form)))
           (cl-every #'tabularium-compute-sql-capable-p (cdr form)))))
   ;; A column computed by a lambda or raw SQL has no column in SQL, only
   ;; a value after the fetch.
   ((tabularium-compute--computed-reference form) nil)
   (t t)))

;;; *** 1.6.3 SQL Emission

(defun tabularium-compute--sql-literal (form &optional qualifier)
  "Return the SQL text for literal FORM, qualifying columns with QUALIFIER."
  (cond
   ((numberp form) (number-to-string form))
   ((stringp form) (tabularium-db-sql-quote form))
   ((eq form t) "1")
   ((null form) "NULL")
   ;; A bare symbol is a column reference, its name quoted, so that a
   ;; column named `order' is not read as the keyword.
   (qualifier (format "%s.%s" (tabularium-db-sql-name qualifier)
                      (tabularium-db-sql-name form)))
   (t (tabularium-db-sql-name form))))

(defun tabularium-compute-to-sql (form &optional qualifier)
  "Compile FORM to a SQL expression string.
QUALIFIER, when given, is a table name to prefix bare column
references with.  It is nil at the top level, where the column name
alone is unambiguous, and set inside a sub-select, where the same name
exists on both sides of the comparison.

Callers should check `tabularium-compute-sql-capable-p' first; this
signals rather than guessing if an operator has no SQL form."
  (if (or (not (consp form)) (eq (car form) 'quote))
      (tabularium-compute--sql-literal
       (if (consp form) (cadr form) form) qualifier)
    (let* ((name (car form))
           (args (cdr form))
           (row (tabularium--compute-op name))
           (template (tabularium-compute--sql-template row (length args))))
      (unless template
        (user-error "Formula: `%s' has no SQL form" name))
      (if (plist-get row :sql-subselect)
          (tabularium-compute--sql-subselect row template args qualifier)
        (let ((parts (mapcar (lambda (a) (tabularium-compute-to-sql a qualifier))
                             args)))
          (cond
           ((plist-get row :sql-infix)
            (format "(%s)"
                    (string-join parts
                                 (format " %s " (plist-get row :sql-infix)))))
           ((plist-get row :sql-variadic)
            (format template (string-join parts ", ")))
           (t (apply #'format template parts))))))))

(defun tabularium-compute--sql-subselect (row template args qualifier)
  "Emit a sub-select for operator ROW using TEMPLATE over ARGS.
QUALIFIER, when given, names the outer table in place of its own.
Operands marked `inner' in `:sql-scopes' name columns of the rows being
aggregated and are qualified with the sub-select alias; those marked
`outer' are expressions read from the current row and are qualified
with the outer table.  Without the split, the group-total idiom
\\(sum-where amount region region) would compare the inner row against
itself and sum the entire table for every row.

TEMPLATE selects its arguments by number: %1$s, %2$s, %6$s, and %7$s
are the first four inner columns, %3$s the table, %4$s its alias, and
%5$s the outer value.  The second inner column defaults to the first."
  (let* ((table (tabularium-compute--table))
         (alias tabularium-compute--sub-alias)
         (outer (or qualifier table))
         (scopes (plist-get row :sql-scopes))
         (inners '())
         (outers '()))
    (cl-loop for arg in args
             for scope in scopes
             do (pcase scope
                  ('inner (push (format "%s.%s" (tabularium-db-sql-name alias)
                                        (tabularium-db-sql-name (format "%s" arg)))
                                inners))
                  ;; A `name' operand is a table or column resolved
                  ;; before emission, as the child table and column
                  ;; `children' carries, so it is quoted as a name.
                  ('name (push (tabularium-db-sql-name (format "%s" arg)) inners))
                  ;; A `literal' operand is SQL already rendered, a
                  ;; join condition or a computed column's expression,
                  ;; and goes in as written.
                  ('literal (push (format "%s" arg) inners))
                  (_ (push (tabularium-compute-to-sql arg outer) outers))))
    (setq inners (nreverse inners) outers (nreverse outers))
    ;; Each template names its own slots, which this function's
    ;; documentation lists.
    (format template
            (nth 0 inners)
            (or (nth 1 inners) (nth 0 inners))
            (tabularium-db-sql-name table) (tabularium-db-sql-name alias)
            (or (car outers) "NULL")
            (or (nth 2 inners) "")
            (or (nth 3 inners) ""))))

;;; *** 1.6.4 Emacs Lisp Emission

(defun tabularium-compute--to-elisp (form row-var)
  "Rewrite FORM into Lisp reading columns from ROW-VAR.
Head symbols become their `:elisp' implementations; other bare
symbols become lookups in the row alist.  Literals pass through."
  (cond
   ((or (numberp form) (stringp form) (memq form '(t nil))) form)
   ((symbolp form) `(alist-get ',form ,row-var))
   ;; A quotation is a literal: it stands for itself rather than naming
   ;; a column or a call.
   ((and (consp form) (eq (car form) 'quote)) form)
   ((consp form)
    (let* ((row (tabularium--compute-op (car form)))
           (fn (plist-get row :elisp))
           (scopes (plist-get row :sql-scopes)))
      ;; An `inner' operand names a column rather than reading one, so
      ;; it is passed as the name, which the aggregate helper takes as
      ;; a string.
      `(,fn ,@(cl-loop for a in (cdr form)
                       for i from 0
                       collect (if (eq (nth i scopes) 'inner)
                                   (symbol-name a)
                                 (tabularium-compute--to-elisp a row-var))))))
   (t form)))

;;; *** 1.6.5 The Entry Point

(defvar tabularium-compute--expanding nil
  "The computed columns a formula is being written out of, innermost first.
Each is (SCHEMA . NAME).  Bound while one column's formula stands in
for its name in another's, and while a parent table's column is read,
so that a column computed from itself is reported rather than written
out without end.")

(defun tabularium-compute--computed-reference (symbol)
  "Return the column of the open table SYMBOL names, when it is computed."
  (and symbol (symbolp symbol) (not (memq symbol '(t nil)))
       (let ((column (ignore-errors (tabularium--column-by-name symbol))))
         (and column (tabularium--computed-column-p column) column))))

(defun tabularium-compute--enter (schema name)
  "Return `tabularium-compute--expanding' with column NAME of SCHEMA in it.
Signals when the column is there already: it is computed from itself,
which no order of evaluation can satisfy."
  (let ((key (cons schema name)))
    (when (member key tabularium-compute--expanding)
      (user-error "Formula: `%s' is computed from itself" name))
    (cons key tabularium-compute--expanding)))

(defun tabularium-compute--expand-reference (symbol)
  "Return what SYMBOL stands for in a formula of the open table.

A column computed by a formula stands for its formula.  A computed
column has nothing stored under its name, so a formula naming one sent
SQLite a column it did not have, and the whole query failed with it:
\(+ total 1) beside a computed `total' left the table unopenable.
Written out, one computed column can be built on another.  Any other
symbol, a stored column among them, stands for itself."
  (let* ((column (tabularium-compute--computed-reference symbol))
         (formula (and column (tabularium--computed-formula-of column))))
    (if (null formula)
        symbol
      (let ((tabularium-compute--expanding
             (tabularium-compute--enter (tabularium--current-table) symbol)))
        (tabularium--compute-expand-fks formula)))))

(defun tabularium--compute-expand-fks (form)
  "Rewrite every `parent', `children', and `sequence' form inside FORM.
A column of the open table computed by a formula is rewritten into its
formula as well.  An operand that names a column rather than reading
one, an `inner' or a `name' operand, or that is SQL already rendered,
a `literal' one, is left as it is."
  (if (and form (symbolp form) (not (memq form '(t nil))))
      (tabularium-compute--expand-reference form)
    (let ((expanded (tabularium-compute--expand-fk form)))
      (if (and (consp expanded) (not (eq (car expanded) 'quote)))
          (let ((scopes (plist-get (tabularium--compute-op (car expanded))
                                   :sql-scopes)))
            (cons (car expanded)
                  (cl-loop for arg in (cdr expanded)
                           for i from 0
                           collect (if (memq (nth i scopes) '(inner name literal))
                                       arg
                                     (tabularium--compute-expand-fks arg)))))
        expanded))))

(defmacro tabularium-compute (form)
  "Compile FORM into a `:computed' definition for a schema column.

FORM is an ordinary Lisp form.  A symbol in head position names an
operator from `tabularium-compute-operators'; any other bare symbol is
a column reference.  A column the table computes by a formula is read
as that formula, so one computed column may be built on another.
Numbers, strings, t, and nil are literals.

  (:name total    :computed (tabularium-compute (* qty price)))
  (:name status   :computed (tabularium-compute
                            (if (and (= region \"EU\") (> qty 100))
                                \"bulk-eu\" \"standard\")))
  (:name age-days :computed (tabularium-compute (days-between created (today))))

Expands to (:sql \"...\") when every operator in FORM has a SQL form,
so the column filters and sorts in the database like a stored one; to
\(:elisp FN) otherwise, which still filters and sorts but through the
post-fetch path, so the column must be visible and the row count is
bounded by `tabularium-post-fetch-row-cap'.

Unknown operators and wrong argument counts are errors here, at
expansion, rather than blank cells at render."
  (declare (indent 0) (debug (form)))
  ;; Rewritten first, so that nothing after needs to know foreign keys.
  (setq form (tabularium--compute-expand-fks form))
  (tabularium--compute-validate form)
  (if (tabularium-compute-sql-capable-p form)
      ;; A formula whose result is a truth value is rendered as words,
      ;; as a boolean column reads elsewhere, whichever backend
      ;; computed it.
      `(list :sql ,(if (eq (tabularium-compute-result-type form) 'boolean)
                       (format "CASE WHEN %s THEN 'TRUE' ELSE 'FALSE' END"
                               (tabularium-compute-to-sql form))
                     (tabularium-compute-to-sql form)))
    (let ((row (make-symbol "row")))
      (if (eq (tabularium-compute-result-type form) 'boolean)
          `(list :elisp (lambda (,row)
                          (ignore ,row)
                          (if ,(tabularium-compute--to-elisp form row)
                              "TRUE" "FALSE")))
        `(list :elisp (lambda (,row)
                        (ignore ,row)
                        ,(tabularium-compute--to-elisp form row)))))))

;;; *** 1.6.6 Describing a Formula

;;;###autoload (autoload 'tabularium-table-describe-sql "tabularium" nil t)
(defun tabularium-table-describe-sql (form)
  "Show the SQL a formula compiles to, or why it has none.
FORM is the formula.  A computed column whose formula compiles to SQL
sorts and filters in the database; when FORM does not compile, the
operator responsible is named."
  (interactive
   (list (read-from-minibuffer
          (tabularium--prompt "Formula: ")
          ;; The column at point, when it has one, since the question
          ;; is almost always about the column being looked at.
          (let* ((name (ignore-errors (tabularium--column-name-at-point)))
                 (column (and name
                              (cl-find-if
                               (lambda (c) (eq (plist-get c :name) name))
                               (ignore-errors (tabularium--schema-columns)))))
                 (formula (and column
                               (tabularium--computed-formula-of column))))
            (and formula (prin1-to-string formula)))
          nil t nil nil t)))
  ;; Expanded first, as the macro does: `parent' and `children' are
  ;; rewritten into lookups, and are not in the operator table.
  (setq form (tabularium--compute-expand-fks form))
  (tabularium--compute-validate form)
  (if (tabularium-compute-sql-capable-p form)
      (message "SQL: %s" (tabularium-compute-to-sql form))
    (message "Post-fetch (no SQL form for %s)"
             (mapconcat #'symbol-name
                        (tabularium-compute--blocking-operators form) ", "))))

(defun tabularium-compute--blocking-operators (form)
  "Return the operators in FORM that have no SQL form."
  (when (consp form)
    (let ((row (tabularium--compute-op (car form))))
      (append
       (unless (and row
                    (tabularium-compute--sql-template row (length (cdr form))))
         (list (car form)))
       (mapcan #'tabularium-compute--blocking-operators (cdr form))))))

;;; ** 1.7 Operator Equivalents

;; Every formula operator has a function of the same behavior here, so a
;; lambda can do whatever a formula can.  They are thin: the operator
;; implementations already exist, and these give them names a lambda can
;; call.  The pairing is what makes the escape hatch complete rather
;; than merely available---reaching for a lambda to get one thing the
;; language lacks should not mean losing everything it has.
;;
;; Each helper is named for its operator, so knowing one is knowing the
;; other.  The exception is punctuation, which cannot be a function
;; name: `+' is `tabularium-fn-add', `=' is `tabularium-fn-equal', `and'
;; is `tabularium-fn-all', `not' is `tabularium-fn-invert'.

(defalias 'tabularium-fn-add #'tabularium-compute--add
  "Sum the arguments with SQL coercion; nil when any is null.")
(defalias 'tabularium-fn-subtract #'tabularium-compute--sub
  "Subtract the arguments; nil when any is null.")
(defalias 'tabularium-fn-multiply #'tabularium-compute--mul
  "Multiply the arguments; nil when any is null.")
(defalias 'tabularium-fn-divide #'tabularium-compute--div
  "Divide the first argument by the second; nil on null or zero.")
(defalias 'tabularium-fn-modulo #'tabularium-compute--mod
  "Remainder, truncating toward zero as SQLite does.")
(defalias 'tabularium-fn-equal #'tabularium-compute--equal
  "Compare across types: numbers as numbers, anything else as text.")
(defalias 'tabularium-fn-not-equal #'tabularium-compute--not-equal
  "The negation of `tabularium-fn-equal'.")
(defalias 'tabularium-fn-less #'tabularium-compute--lt
  "Return non-nil when the first argument orders before the second.")
(defalias 'tabularium-fn-greater #'tabularium-compute--gt
  "Return non-nil when the first argument orders after the second.")
(defalias 'tabularium-fn-at-most #'tabularium-compute--le
  "Return non-nil when the first argument does not order after the second.")
(defalias 'tabularium-fn-at-least #'tabularium-compute--ge
  "Return non-nil when the first argument does not order before the second.")
(defalias 'tabularium-fn-all #'tabularium-compute--and
  "Return non-nil when every argument is truthy by SQL's rules.")
(defalias 'tabularium-fn-any #'tabularium-compute--or
  "Return non-nil when any argument is truthy by SQL's rules.")
(defalias 'tabularium-fn-invert #'tabularium-compute--not
  "Return non-nil when the argument is not truthy.")
(defalias 'tabularium-fn-concat #'tabularium-compute--concat
  "Join the arguments as text; nil when any is null, as SQL's || is.")
(defalias 'tabularium-fn-length #'tabularium-compute--length
  "Return the length of the argument as text.")
(defalias 'tabularium-fn-letter #'tabularium-compute--letter
  "Return a number from 1 to 702 as letters, as a spreadsheet's columns are.
The formula operator of the same name.")
(defalias 'tabularium-fn-count-before 'tabularium-compute--lookup-joined
  "Public name for the `count-before' operator, which `sequence' becomes.
It is SQL-only, as the joins are.")
(defalias 'tabularium-fn-lookup-expr 'tabularium-compute--lookup-joined
  "Public name for the `lookup-expr' operator, which is SQL-only.
A `parent' form reading a column its parent computes in SQL becomes it.")

(defalias 'tabularium-fn-count-joined 'tabularium-compute--lookup-joined
  "Public name for the `count-joined' operator, as every operator has.
It shares an implementation with `lookup-joined': both are SQL-only,
and both say so rather than guessing.")

(defalias 'tabularium-fn-lookup-joined 'tabularium-compute--lookup-joined
  "Public name for the `lookup-joined' operator, as every operator has.")
(defalias 'tabularium-fn-sum-joined 'tabularium-compute--lookup-joined
  "Public name for the `sum-joined' operator, which is SQL-only.")
(defalias 'tabularium-fn-min-joined 'tabularium-compute--lookup-joined
  "Public name for the `min-joined' operator, which is SQL-only.")
(defalias 'tabularium-fn-max-joined 'tabularium-compute--lookup-joined
  "Public name for the `max-joined' operator, which is SQL-only.")
(defalias 'tabularium-fn-sum-expr #'tabularium-compute--sum-in
  "Public name for the `sum-expr' operator.
`children' becomes it over a column the child table computes: the sum
of an expression rather than of a column.")
(defalias 'tabularium-fn-min-expr #'tabularium-compute--min-in
  "Public name for the `min-expr' operator, `min-in' over an expression.")
(defalias 'tabularium-fn-max-expr #'tabularium-compute--max-in
  "Public name for the `max-expr' operator, `max-in' over an expression.")
(defalias 'tabularium-fn-sum-joined-expr 'tabularium-compute--lookup-joined
  "Public name for the `sum-joined-expr' operator, which is SQL-only.")
(defalias 'tabularium-fn-min-joined-expr 'tabularium-compute--lookup-joined
  "Public name for the `min-joined-expr' operator, which is SQL-only.")
(defalias 'tabularium-fn-max-joined-expr 'tabularium-compute--lookup-joined
  "Public name for the `max-joined-expr' operator, which is SQL-only.")
(defalias 'tabularium-fn-list-joined 'tabularium-compute--lookup-joined
  "Public name for the `list-joined' operator, which is SQL-only.")
(defalias 'tabularium-fn-list-expr #'tabularium-compute--list-in
  "Public name for the `list-expr' operator, `list-in' over an expression.")
(defalias 'tabularium-fn-list-joined-expr 'tabularium-compute--lookup-joined
  "Public name for the `list-joined-expr' operator, which is SQL-only.")
(defalias 'tabularium-fn-upper #'tabularium-compute--upper
  "Upcase the argument.")
(defalias 'tabularium-fn-lower #'tabularium-compute--lower
  "Downcase the argument.")
(defalias 'tabularium-fn-trim #'tabularium-compute--trim
  "Trim whitespace from both ends of the argument.")
(defalias 'tabularium-fn-substr #'tabularium-compute--substr
  "Return a substring, counting from 1 as SQL does.")
(defalias 'tabularium-fn-abs #'tabularium-compute--abs
  "Return the absolute value of the argument.")
(defalias 'tabularium-fn-round #'tabularium-compute--round
  "Round half away from zero, as SQLite does and Emacs does not.")
(defalias 'tabularium-fn-max #'tabularium-compute--max
  "Return the largest argument, ignoring nulls.")
(defalias 'tabularium-fn-min #'tabularium-compute--min
  "Return the smallest argument, ignoring nulls.")
(defalias 'tabularium-fn-coalesce #'tabularium-compute--coalesce
  "Return the first argument that is neither null nor empty.")
(defalias 'tabularium-fn-empty-p #'tabularium-compute--empty-p
  "Return non-nil when the argument is null or the empty string.")
(defalias 'tabularium-fn-now #'tabularium-compute--now
  "Return the current datetime as an ISO string.")
(defalias 'tabularium-fn-days-between #'tabularium-compute--days-between
  "Return the whole days between two ISO dates or datetimes.")
(defalias 'tabularium-fn-days-add #'tabularium-compute--days-add
  "Return an ISO date advanced by a number of days.")
(defalias 'tabularium-fn-if #'tabularium-compute--if
  "Return THEN when CONDITION is truthy by SQL's rules, else ELSE.
Zero and the empty string are false, which is where this differs from
Lisp `if'---and is why the helper is the operator rather than a
lookalike.")
(defalias 'tabularium-fn-today #'tabularium-compute--today
  "Return today's date as an ISO string.")
(defalias 'tabularium-fn-age #'tabularium-compute--age
  "Return whole years from a date to today.")
(defalias 'tabularium-fn-case #'tabularium-compute--match-clauses
  "Match a value against alternating test/result clauses.")
(defalias 'tabularium-fn-datetime-combine #'tabularium-compute--join-date-time
  "Join a date and a clock time into one ISO datetime.")
(defalias 'tabularium-fn-datetime-date #'tabularium-compute--date-part
  "Return the date half of an ISO datetime.")
(defalias 'tabularium-fn-datetime-time #'tabularium-compute--time-part
  "Return the clock half of an ISO datetime.")
(defalias 'tabularium-fn-sum-where #'tabularium-compute--sum-where
  "Sum a column over rows whose filter column equals a value.")
(defalias 'tabularium-fn-lookup-in #'tabularium-compute--lookup-in
  "Return a column from the row of a named table whose key matches.")
(defalias 'tabularium-fn-count-in #'tabularium-compute--count-in
  "Count rows of a named table whose column equals a value.")
(defalias 'tabularium-fn-sum-in #'tabularium-compute--sum-in
  "Sum a column over the rows of a named table whose column equals a value.")
(defalias 'tabularium-fn-min-in #'tabularium-compute--min-in
  "Return a column's least value among matching rows of a named table.")
(defalias 'tabularium-fn-max-in #'tabularium-compute--max-in
  "Return a column's greatest value among matching rows of a named table.")
(defalias 'tabularium-fn-list-in #'tabularium-compute--list-in
  "Return a column's values among matching rows of a named table, listed.")
(defalias 'tabularium-fn-count-where #'tabularium-compute--count-where
  "Count rows whose column equals a value.")
(defalias 'tabularium-fn-lookup #'tabularium-compute--lookup
  "Return a column from the first row whose key column matches.")
(defalias 'tabularium-fn-datetime-diff #'tabularium-compute--datetime-diff
  "Return the difference between two dates, times, or datetimes.
With no third argument, a compound string such as \"2Y 3M 6d\"; with a
unit symbol---`years', `months', `weeks', `days', `hours',
`minutes', `seconds'---that count as a whole number.

The formula operator of the same name.  For seconds as a number,
`tabularium-fn-seconds-between' and `tabularium-fn-time-diff' need no
unit.")
(defalias 'tabularium-fn-datetime-add #'tabularium-compute--datetime-add
  "Return a date, time, or datetime advanced by a duration string.
The formula operator of the same name.  To add seconds held as a
number, use `tabularium-fn-seconds-add' or `tabularium-fn-time-add'.")
(defalias 'tabularium-fn-datetime-subtract #'tabularium-compute--datetime-subtract
  "Return a date, time, or datetime moved back by a duration string.
The formula operator of the same name.")

;;; * 2 Provide

(provide 'tabularium-compute)

;;; tabularium-compute.el ends here
