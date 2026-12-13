;;; tabularium-join.el --- Joins for Tabularium  -*- lexical-binding: t; -*-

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

;; Joins: read-only tables built from a SQL view over two or more
;; tables of one database.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'subr-x)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-registry)
(require 'tabularium-import)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--read-table-label "tabularium-pivot")
(declare-function tabularium-view "tabularium-view")

;;; * 1 Joins

;;; ** 1.1 Suggested Names

(defcustom tabularium-join-symbols
  '((inner . "⋈") (left . "⟕"))
  "Symbols naming each join type in a suggested label.

Relational algebra's own: `⋈' is the natural join and `⟕' the left
outer join, so the label says which of the two it is in the notation
the operation already has---the same reasoning as the rule lists,
which write their connectives rather than spelling them.

`⟕' is thinner on the ground than `⋈' in older fonts.  Set this to
the alist ((inner . \"|X|\") (left . \"=X|\")) for the ASCII rendering DBAs
have used for the same pair since long before Unicode had them."
  :type '(alist :key-type symbol :value-type string)
  :group 'tabularium)

(defcustom tabularium-join-symbols-ascii
  '((inner . "|X|") (left . "=X|"))
  "Symbols used when the frame cannot display the ones above.
The rendering DBAs used for the same pair long before Unicode had
them."
  :type '(alist :key-type symbol :value-type string)
  :group 'tabularium)

(defun tabularium-join--symbol (type)
  "Return the symbol for join TYPE the frame can actually show.

Checked rather than assumed: `⋈' and `⟕' are relational algebra's own
notation and worth using where they render, but a label full of boxes
is worse than one in ASCII.  Nerd Font patches add icons and Powerline
glyphs, not general mathematical operators, so patching a font that
lacks these will not add them."
  (let ((glyph (cdr (assq type tabularium-join-symbols))))
    (if (and glyph (cl-every #'char-displayable-p (string-to-list glyph)))
        glyph
      (or (cdr (assq type tabularium-join-symbols-ascii)) "&"))))

(defun tabularium-join--suggested-label (spec)
  "Return the label to offer for the join SPEC describes."
  (let ((parts '()))
    (dolist (entry spec)
      (let ((shown (tabularium-table-label (plist-get entry :table))))
        (if (null parts)
            (push shown parts)
          (push (format "%s %s"
                        (tabularium-join--symbol
                         (or (plist-get entry :join-type) 'inner))
                        shown)
                parts))))
    (format "[J] %s" (string-join (nreverse parts) " "))))

(defun tabularium-join--suggested-name (spec)
  "Return the schema key to offer for the join SPEC describes.
The symbols do not survive slugging and would only become underscores,
so the key is built from the table names alone."
  ;; `join_l_' or `join_i_', so that the keys sort together and still
  ;; say which kind each is, since a left and an inner join differ.
  (format "join_%s_%s"
          (if (cl-find-if (lambda (e) (eq (plist-get e :join-type) 'left))
                          spec)
              "l" "i")
          (string-join (mapcar (lambda (e)
                                 (tabularium--slugify (plist-get e :table)))
                               spec)
                       "_")))

;;; ** 1.2 Join Specs

(defun tabularium-join-p (&optional schema)
  "Return non-nil when SCHEMA is a join."
  (let ((plist (cond ((stringp schema) (tabularium--get-schema schema))
                     (schema schema)
                     (t (ignore-errors (tabularium--current-schema))))))
    (and plist (plist-get plist :join) t)))
;;
;; A join is a schema like any other, with a `:join' spec instead of rows
;; of its own.  The spec is compiled to a SQLite view, and from then on
;; everything downstream---sorting, filtering, highlighting, counting,
;; export---runs against a relation like any other, because that is what
;; a view is.  Nothing in the query builder had to learn about joins.
;;
;; The shape:
;;
;;   :join ((:table "cases"      :columns (case_id primary_dx))
;;          (:table "patients"   :columns (surname given_name)
;;           :on (patient_id patient_id) :join-type left)
;;          (:table "procedures" :columns (proc_name)
;;           :on (case_id case_id)))
;;
;; The first entry is the base and takes no `:on'.  Each later entry says
;; which of its columns to show, which pair of columns to join on---its
;; own first, then the base's---and whether the join is `inner' (the
;; default) or `left'.

(defconst tabularium-join-types '(inner left)
  "The join types a `:join' entry may name.
`inner' keeps only rows with a match on both sides; `left' keeps every
base row and leaves the other side empty where there is none.  Right
and full joins are deliberately absent: SQLite gained them in 3.39,
which is newer than the version many Emacs builds are compiled
against, and a right join is a left join with the tables written the
other way round.")

(defun tabularium-join--entry-table (entry)
  "Return the relation ENTRY names, resolved through its schema."
  (let* ((name (plist-get entry :table))
         (plist (tabularium--get-schema name)))
    (or (and plist (tabularium-schema-table plist)) name)))

(defun tabularium-join--column-name (entry column)
  "Return the id a joined COLUMN from ENTRY is known by.

Qualified with the table it came from, because two tables in one join
routinely have a `name' or an `id' and the display machinery keys
everything by column name.  The *label* is only qualified where it has
to be---see `tabularium--join-columns'."
  (intern (format "%s_%s" (plist-get entry :table) column)))

(defun tabularium--computed-sql-of (column)
  "Return the SQL a COLUMN's `:computed' form compiles to, or nil."
  (let ((form (tabularium--computed-formula-of column)))
    (when form
      (let ((expanded (tabularium--compute-expand-fks form)))
        (when (tabularium-compute-sql-capable-p expanded)
          (tabularium-compute-to-sql expanded))))))

(defun tabularium-join--column-sql (entry column)
  "Return the SELECT fragment for COLUMN of ENTRY, or nil to skip it.

A computed column has no physical column behind it---that is what
computed means---so naming it in the SELECT made SQLite refuse the
whole CREATE VIEW, and the join came up blank.  One that compiles to
SQL is inlined here instead, so it still computes, sorts, and filters.
One that does not has no SQL form to inline and is left out."
  (let* ((name (plist-get entry :table))
         (table (tabularium-join--entry-table entry))
         (plist (tabularium--get-schema name))
         (from (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                           (plist-get plist :columns)))
         (alias (tabularium-join--column-name entry column)))
    (cond
     ((null from) nil)
     ((plist-get from :computed)
      ;; Resolved against its own table: `parent' and `children' read
      ;; the foreign keys of the table the formula was written in.
      (let* ((tabularium--open-table name)
             (tabularium--buffer-table nil)
             (sql (ignore-errors
                    (tabularium--computed-sql-of from))))
        (and sql (format "(%s) AS %s" sql (tabularium-db-sql-name alias)))))
     (t (format "%s.%s AS %s"
                (tabularium-db-sql-name table) (tabularium-db-sql-name column)
                (tabularium-db-sql-name alias))))))

(defun tabularium-join--validate (spec)
  "Signal unless SPEC is a usable join.
Checked here rather than at query time, where a mistake would surface
as a SQLite syntax error naming none of the things the user wrote."
  (unless (consp spec)
    (user-error "`:join' must be a list of tables"))
  (when (< (length spec) 2)
    (user-error "A join needs at least two tables"))
  (let ((first t))
    (dolist (entry spec)
      (let ((name (plist-get entry :table)))
        (unless name
          (user-error "Every `:join' entry needs a `:table'"))
        (unless (tabularium--get-schema name)
          (user-error "`%s' is not a table in this database" name))
        (unless (plist-get entry :columns)
          (user-error "`%s' contributes no columns" name))
        (if first
            (when (plist-get entry :on)
              (user-error "The first table is the base; it takes no `:on'"))
          (let ((on (plist-get entry :on))
                (type (or (plist-get entry :join-type) 'inner)))
            (unless (and (consp on) (= 2 (length on)))
              (user-error "`%s' needs `:on (ITS-COLUMN BASE-COLUMN)'" name))
            (unless (memq type tabularium-join-types)
              (user-error "`%s' names join type `%s'; expected inner or left"
                          name type))))
        (setq first nil)))))

(defun tabularium--join-columns (spec)
  "Return the column plists a join SPEC produces.

Each carries the type and label of the column it came from, so a
joined date sorts as a date and a joined boolean renders as one.  What
it does not carry is anything about writing: a join is read-only, so
`:required', `:default', and `:complete' would describe entry that
cannot happen.

Labels are prefixed with the table only where two tables contribute
the same one.  `cases.ASA' beside `patients.Surname' is noise when
neither name is ambiguous, and the prefix is what makes a joined view
unreadable at ordinary column widths."
  (let ((out '())
        (seen (make-hash-table :test 'equal))
        (dupes (make-hash-table :test 'equal)))
    (dolist (entry spec)
      (let ((plist (tabularium--get-schema (plist-get entry :table))))
        (dolist (column (plist-get entry :columns))
          (let* ((from (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                                   (plist-get plist :columns)))
                 (label (or (and from (plist-get from :label))
                            (symbol-name column))))
            (if (gethash label seen)
                (puthash label t dupes)
              (puthash label t seen))))))
    ;; A number of the row's own, not the base table's key, since one
    ;; base row joined to three others is three rows here.  It only
    ;; identifies rows, so the view hides it, as it hides other keys.
    (push (list :name 'join_row :label "#" :type 'integer :width 5 :pk t :aux t)
          out)
    (dolist (entry spec)
      (let* ((name (plist-get entry :table))
             (plist (tabularium--get-schema name))
             (source (and plist (plist-get plist :columns))))
        (dolist (column (plist-get entry :columns))
          (let* ((from (cl-find-if (lambda (c) (eq (plist-get c :name) column))
                                   source))
                 (id (tabularium-join--column-name entry column))
                 (label (or (and from (plist-get from :label))
                            (symbol-name column))))
            ;; A computed column with no SQL form has nothing behind it
            ;; in the view, so listing it would show an empty column.
            (when (and from
                       (or (not (plist-get from :computed))
                           (tabularium-join--column-sql entry column))
                       (not (cl-find-if (lambda (c) (eq (plist-get c :name) id))
                                        out)))
              (push (list :name id
                          :label (if (gethash label dupes)
                                     (format "%s.%s" name label)
                                   label)
                          :type (or (plist-get from :type) 'text)
                          :width (plist-get from :width))
                    out))))))
    (nreverse out)))

(defun tabularium-join--sql (spec)
  "Return the SELECT a join SPEC describes."
  (tabularium-join--validate spec)
  (let* ((base (car spec))
         (base-table (tabularium-join--entry-table base))
         (selects '())
         (froms (list (tabularium-db-sql-name (format "%s" base-table)))))
    ;; A number per result row, matching the `join_row' column above.
    ;; Ordered rather than bare, so the same query numbers the same
    ;; rows the same way each time it runs.
    (let* ((plist (tabularium--get-schema (plist-get base :table)))
           (pk (cl-find-if (lambda (c) (plist-get c :pk))
                           (plist-get plist :columns)))
           (order (delq nil
                        (cons (and pk (format "%s.%s" (tabularium-db-sql-name base-table)
                                              (tabularium-db-sql-name (plist-get pk :name))))
                              (mapcar (lambda (e)
                                        (let ((on (plist-get e :on)))
                                          (and on
                                               (format "%s.%s"
                                                       (tabularium-db-sql-name
                                                        (tabularium-join--entry-table e))
                                                       (tabularium-db-sql-name (nth 0 on))))))
                                      (cdr spec))))))
      (push (format "ROW_NUMBER() OVER (ORDER BY %s) AS join_row"
                    (if order (string-join order ", ") "1"))
            selects))
    (dolist (entry spec)
      (dolist (column (plist-get entry :columns))
        (let ((frag (tabularium-join--column-sql entry column))
              (alias (format " AS %s" (tabularium-db-sql-name
                                       (tabularium-join--column-name entry column)))))
          (when (and frag
                     (not (cl-find-if (lambda (x) (string-suffix-p alias x))
                                      selects)))
            (push frag selects)))))
    (dolist (entry (cdr spec))
      (let* ((table (tabularium-join--entry-table entry))
             (on (plist-get entry :on))
             (type (or (plist-get entry :join-type) 'inner)))
        (push (format "%s JOIN %s ON %s.%s = %s.%s"
                      (upcase (symbol-name type)) (tabularium-db-sql-name table)
                      (tabularium-db-sql-name table)
                      (tabularium-db-sql-name (nth 0 on))
                      (tabularium-db-sql-name base-table)
                      (tabularium-db-sql-name (nth 1 on)))
              froms)))
    (format "SELECT %s FROM %s"
            (string-join (nreverse selects) ", ")
            (string-join (nreverse froms) " "))))

;;; ** 1.3 The View

(defun tabularium--join-view-name (name)
  "Return the SQL view name backing the join schema NAME."
  (tabularium--import-sanitize-column-name name 0))

(defun tabularium--join-ensure-view (name)
  "Create or refresh the SQLite view backing the join schema NAME.

Dropped and recreated rather than left in place: the spec lives in the
schema file, which the user edits, and a view that quietly disagreed
with it would be the worst of both."
  (let* ((plist (tabularium--get-schema name))
         (spec (plist-get plist :join))
         (view (tabularium--join-view-name name)))
    (when spec
      (tabularium-db-execute tabularium--db (format "DROP VIEW IF EXISTS %s"
                                                    (tabularium-db-sql-name view)))
      (tabularium-db-execute
       tabularium--db
       (format "CREATE VIEW %s AS %s"
               (tabularium-db-sql-name view) (tabularium-join--sql spec)))
      view)))

;;;###autoload (autoload 'tabularium-join-define "tabularium")
(defun tabularium-join-define (name spec &optional db-file)
  "Define NAME as a join over SPEC, in DB-FILE or the open database.

Read-only, because a join has no rows of its own: writing to one would
have to decide which underlying table each column belongs to, and for
a computed or duplicated column there is no answer."
  (tabularium-join--validate spec)
  (let ((file (or db-file (tabularium--database-file))))
    (tabularium-define-schema
        name :file file
        :table (tabularium--join-view-name name)
        :join spec
        :read-only t
        :columns (tabularium--join-columns spec))
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open name))
    (tabularium--join-ensure-view name)
    (tabularium--registry-add
     (list :name name :file file
           :schema-file (tabularium--import-schema-file-default file)
           :last-used (float-time)))
    name))

;;; ** 1.4 Building One

(defun tabularium-join--read-columns (name)
  "Read which of NAME's columns the join should show.

`<<ALL>>' or an empty answer takes every column, as the sentinel does
everywhere else in the package."
  (let* ((plist (tabularium--get-schema name))
         (ids (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                      (plist-get plist :columns)))
         (picked (let ((tabularium--candidate-columns (plist-get plist :columns)))
                   (tabularium--complete-columns
                    (tabularium--prompt
                     "Columns from `%s' [<<ALL>>, or comma-separated]: "
                     (tabularium-table-label name))
                    (cons "<<ALL>>" ids) nil nil nil nil "<<ALL>>"))))
    (if (or (null picked)
            (member "<<ALL>>" picked)
            (cl-every (lambda (p) (string-empty-p (string-trim p))) picked))
        (mapcar #'intern ids)
      (mapcar #'intern (cl-remove-if
                        (lambda (p) (string-empty-p (string-trim p)))
                        picked)))))

(defun tabularium-join--compatible-p (a b)
  "Return non-nil when columns A and B can sensibly be matched.

Text against text and number against number; a date matches a date or
text, because dates are stored as text and a schema may not have said
so.  Anything else is a pairing that will silently return no rows---
SQLite compares across types without complaint and simply matches
nothing."
  (let* ((ta (or (plist-get a :type) 'text))
         (tb (or (plist-get b :type) 'text))
         (class (lambda (x) (cond ((memq x '(integer number)) 'number)
                                  ((memq x '(date datetime)) 'date)
                                  ((eq x 'boolean) 'boolean)
                                  (t 'text)))))
    (let ((ca (funcall class ta)) (cb (funcall class tb)))
      (or (eq ca cb)
          (and (eq ca 'date) (eq cb 'text))
          (and (eq ca 'text) (eq cb 'date))))))

(defun tabularium-join--read-on (name base)
  "Read the pair of columns matching NAME to BASE.

Offers the declared foreign key first: the foreign key is usually already
written, and naming it twice leaves two places to disagree.  A pairing
whose types cannot match is refused rather than accepted into a join
that would return no rows and say nothing about why."
  (let* ((plist (tabularium--get-schema name))
         (base-plist (tabularium--get-schema base))
         (refers-to (lambda (c target)
                      (let ((f (tabularium-column-fk c)))
                        (and f (equal (plist-get f :schema) target)))))
         ;; This table's foreign key to the base, or the base's foreign key to it.
         (fk (cl-find-if (lambda (c) (funcall refers-to c base))
                         (plist-get plist :columns)))
         (back (cl-find-if (lambda (c) (funcall refers-to c name))
                           (plist-get base-plist :columns)))
         (mine nil) (theirs nil))
    (while (null theirs)
      (let ((guess (cond (fk (plist-get fk :name))
                         (back (tabularium--fk-target (tabularium-column-fk back))))))
        ;; A default, not text typed into the prompt: every column is
        ;; offered, and a wrong guess costs nothing to pass over.
        (setq mine (intern
                    (let ((tabularium--candidate-columns (plist-get plist :columns)))
                      (tabularium--complete-column
                       (if guess
                           (tabularium--prompt "Key column in `%s' [%s]: "
                                               (tabularium-table-label name) guess)
                         (tabularium--prompt "Key column in `%s': "
                                             (tabularium-table-label name)))
                       (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                               (plist-get plist :columns))
                       nil t nil nil (and guess (symbol-name guess)))))))
      (let* ((guess (cond ((and fk (eq mine (plist-get fk :name)))
                           (tabularium--fk-target (tabularium-column-fk fk)))
                          ((and back (eq mine (tabularium--fk-target
                                               (tabularium-column-fk back))))
                           (plist-get back :name))
                          ((cl-find-if (lambda (c) (eq (plist-get c :name) mine))
                                       (plist-get base-plist :columns))
                           mine)))
             (pick (intern
                    (let ((tabularium--candidate-columns (plist-get base-plist :columns)))
                      (tabularium--complete-column
                       (if guess
                           (tabularium--prompt "Matching key column in `%s' [%s]: "
                                               (tabularium-table-label base) guess)
                         (tabularium--prompt "Matching key column in `%s': "
                                             (tabularium-table-label base)))
                       (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                               (plist-get base-plist :columns))
                       nil t nil nil (and guess (symbol-name guess))))))
             (a (cl-find-if (lambda (c) (eq (plist-get c :name) mine))
                            (plist-get plist :columns)))
             (b (cl-find-if (lambda (c) (eq (plist-get c :name) pick))
                            (plist-get base-plist :columns))))
        (if (tabularium-join--compatible-p a b)
            (setq theirs pick)
          (message "`%s' is %s and `%s' is %s; no row can match"
                   mine (or (plist-get a :type) 'text)
                   pick (or (plist-get b :type) 'text))
          (sit-for 2))))
    (list mine theirs)))

;;;###autoload (autoload 'tabularium-join-new "tabularium" nil t)
(defun tabularium-join-new ()
  "Build a join from the tables in this database, one at a time.

The base first, then each table to attach: which of its columns to
show, which pair of keys to match on, and whether base rows without a
match should be kept.

`<<DONE>>' is the first candidate on the table prompt and its default,
so finishing is a keystroke rather than a scroll back past every table
in the database."
  (interactive)
  (tabularium--ensure-db)
  (let* ((tables (tabularium-sibling-tables t))
         (spec '())
         (base nil))
    (when (< (length tables) 2)
      (user-error "A join needs at least two tables in the database"))
    (setq base (tabularium--complete-table (tabularium--prompt "Base table: ")
                                           tables nil t))
    (push (list :table base
                :columns (tabularium-join--read-columns base))
          spec)
    (let ((more t))
      (while more
        (let* ((left (cl-remove-if
                      (lambda (n)
                        (cl-find-if (lambda (e) (equal (plist-get e :table) n))
                                    spec))
                      tables))
               (pick (and left
                          (tabularium--complete-table
                           (tabularium--prompt "Join which table? ")
                           (cons "<<DONE>>" left)
                           nil t nil nil "<<DONE>>"))))
          (if (or (null pick) (equal pick "<<DONE>>")
                  (string-empty-p (string-trim pick)))
              (setq more nil)
            (let* ((key pick)
                   (columns (tabularium-join--read-columns key))
                   (on (tabularium-join--read-on key base))
                   (type (if (equal (tabularium--read-action
                                     "Join type"
                                     '((?i "Inner" "Keep only the rows that match in both tables.")
                                       (?l "Left" "Keep every row of the first table, matched or not.")))
                                    "Left")
                             'left 'inner)))
              (push (list :table key :columns columns
                          :on on :join-type type)
                    spec))))))
    (setq spec (nreverse spec))
    (when (< (length spec) 2)
      (user-error "A join needs at least two tables"))
    (let* ((label (tabularium--read-table-label
                   "Name for the join table: "
                   (tabularium-join--suggested-label spec)
                   (tabularium--database-file)))
           ;; Free across every table, this database's included: the
           ;; same join built twice is two tables, not one written over.
           (key (tabularium--next-free-name
                 (tabularium-join--suggested-name spec)
                 (lambda (c) (assoc c tabularium-schemata)))))
      (tabularium-join-define key spec)
      (let ((plist (tabularium--get-schema key)))
        (setcdr (assoc key tabularium-schemata)
                (plist-put (copy-sequence plist) :label label)))
      (tabularium--save-schema-to-file key)
      (tabularium-view)
      (message "Displaying `%s'" label))))

;;; ** 1.5 Describing One

(defun tabularium--join-describe (name)
  "Describe join NAME and the SQL it becomes.  Return the buffer."
  (tabularium--show-details
   "*Tabularium Join Details*"
   (lambda () (tabularium--in-schema name (tabularium-join--draw name)))))

(defun tabularium-join--draw (name)
  "Draw the description of join NAME and the SQL it becomes, here."
  (let* ((spec (plist-get (tabularium--get-schema name) :join))
         (base (plist-get (car spec) :table)))
    (tabularium--details-begin (format "Join: %s" (tabularium-table-label name)))
    (tabularium--details-section "Tables")
    (dolist (entry spec)
      (let ((on (plist-get entry :on)))
        (tabularium--details-field
         (plist-get entry :table)
         (append (mapcar #'string-trim-left
                         (tabularium--details-wrap
                          (string-join (mapcar #'symbol-name (plist-get entry :columns))
                                       ", ")
                          16 0))
                 (and on (list (format "%s JOIN on %s = %s.%s"
                                       (upcase (symbol-name
                                                (or (plist-get entry :join-type) 'inner)))
                                       (nth 0 on) base (nth 1 on))))))))
    (tabularium--details-section "SQL")
    (dolist (line (tabularium--details-sql-lines (tabularium-join--sql spec)))
      (insert line "\n"))
    (tabularium--details-end)))

;;; * 2 Provide

(provide 'tabularium-join)

;;; tabularium-join.el ends here
