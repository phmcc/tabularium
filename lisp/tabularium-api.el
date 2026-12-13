;;; tabularium-api.el --- The interface of Tabularium for other packages  -*- lexical-binding: t; -*-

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

;; The functions and macros through which other packages build on
;; Tabularium: reading schemata and the files that declare them,
;; opening tables, reading and writing rows, working in the form of a
;; row, drawing details buffers, and naming keys in hint lines.
;;
;; Every name this file defines without two hyphens is public.  The
;; manual documents it, under "Extending Tabularium", and it changes
;; only after a release in which it is declared obsolete.  A name with
;; two hyphens after its prefix, wherever it is defined, is internal,
;; and may change in any release.  The functions here are written over
;; such names, so that the internals may change while this interface
;; holds: a change to an internal that breaks a function here is
;; reported when this file is compiled, rather than in a package that
;; reached for the internal itself.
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
(require 'tabularium-complete)
(require 'tabularium-wizard)
(require 'tabularium-undo)
(require 'tabularium-registry)
(require 'tabularium-entry)
(require 'tabularium-edit)
(require 'tabularium-view)

;;; * 1 Schemata

(defun tabularium-api--name (schema)
  "Return the name of SCHEMA, or nil when SCHEMA is nil.
SCHEMA is a schema name, or a plist as `tabularium-get-schema' returns
it.  A name that no loaded schema has is refused."
  (cond ((null schema) nil)
        ((stringp schema)
         (unless (tabularium--get-schema schema)
           (user-error "No table `%s' is loaded" schema))
         schema)
        ((car (rassq schema tabularium-schemata)))
        (t (error "Not the plist of a loaded schema: %S" schema))))

(defun tabularium-api--plist (schema)
  "Return the plist of SCHEMA, the schema of the current buffer for nil.
SCHEMA is a schema name or plist."
  (cond ((stringp schema)
         (or (tabularium--get-schema schema)
             (user-error "No table `%s' is loaded" schema)))
        (schema schema)
        (t (tabularium--current-schema))))

(defun tabularium-get-schema (name)
  "Return the plist of the schema NAME, or nil when none is loaded.
The plist holds the properties `tabularium-define-schema' was given,
the columns under `:columns'.  It belongs to Tabularium, and is to be
read, not changed."
  (tabularium--get-schema name))

(defun tabularium-current-table ()
  "Return the name of the table the current buffer works on, or nil.
A view or a form works on its own table, and any other buffer on the
open one, when one is open."
  (tabularium--current-table))

(defun tabularium-schema-columns (&optional schema)
  "Return the column plists of SCHEMA, in their declared order.
SCHEMA is a schema name or plist, the table of the current buffer by
default.  The plists belong to Tabularium, and are to be read, not
changed."
  (plist-get (tabularium-api--plist schema) :columns))

(defun tabularium-schema-column (column &optional schema)
  "Return the plist of the column COLUMN of SCHEMA, or nil when it has none.
COLUMN is a symbol, and SCHEMA as for `tabularium-schema-columns'."
  (cl-find column (tabularium-schema-columns schema)
           :key (lambda (c) (plist-get c :name))))

(defun tabularium-schema-key (&optional schema)
  "Return the name of the column that identifies a row of SCHEMA.
That is its key column, or `rowid' for a key of several columns, as a
symbol.  SCHEMA is as for `tabularium-schema-columns'."
  (tabularium--in-schema (tabularium-api--name schema)
    (tabularium--primary-key-name)))

(defun tabularium-schema-database (&optional schema)
  "Return the database file of SCHEMA, expanded, or nil when it names none.
SCHEMA is as for `tabularium-schema-columns'."
  (let ((file (plist-get (tabularium-api--plist schema) :file)))
    (and file (expand-file-name file))))

(defun tabularium-database-tables (db-file)
  "Return the names of the loaded schemata that are tables of DB-FILE.
The files are compared as files, so that an abbreviated name and a
symbolic link name the database as its full name does."
  (tabularium--registry-schemata-for-file db-file))

(defun tabularium-column-computed-p (column)
  "Return non-nil when COLUMN, a column plist, is computed rather than stored."
  (and (tabularium--computed-column-p column) t))

;;; * 2 Schema Files and the Registry

(defun tabularium-schema-file (db-file)
  "Return the schema file of the database DB-FILE.
That is the file beside the database that declares its tables, as
`mydata.schema.el' is for `mydata.db'; see `tabularium-schema-file-suffix'."
  (tabularium--registry-schema-file-for-db db-file))

(defun tabularium-schema-file-loaded-p (file)
  "Return non-nil when the schema file FILE has been loaded this session.
A file whose schemata have since been forgotten, as closing their
database forgets them, counts as not loaded.  A file written by
`tabularium-save-schema-file' counts as loaded, since it declares what
the session holds."
  (let ((file (expand-file-name file)))
    (and (cl-find-if (lambda (f) (tabularium--same-file-p f file))
                     tabularium--registry-loaded-schemata)
         t)))

(defun tabularium-load-schema-file (file)
  "Load the schema file FILE, and return the name of a table it declares.
FILE is loaded whether or not it was loaded before.  A file that does
not exist, that fails to load, or that declares no table signals
`tabularium-schema-error', whose data are FILE and the reason, a
string."
  (unless (file-exists-p file)
    (signal 'tabularium-schema-error (list file "no such file")))
  (let ((tabularium--registry-last-schema-error nil))
    (or (tabularium--registry-load-schema-file file)
        (signal 'tabularium-schema-error
                (list file (or (cdr tabularium--registry-last-schema-error)
                               "it declares no table"))))))

(defun tabularium-ensure-schema-loaded (db-file &optional table)
  "Load the schema file of the database DB-FILE, unless it is loaded.
Return TABLE, the name of a table, when a loaded schema has it, and
otherwise the name of a table of DB-FILE, or nil when none is known.
A schema file that fails to load signals `tabularium-schema-error', as
`tabularium-load-schema-file' does."
  (let ((file (tabularium-schema-file db-file)))
    (when (and (file-exists-p file) (not (tabularium-schema-file-loaded-p file)))
      (tabularium-load-schema-file file))
    (tabularium--registry-ensure-schema-loaded db-file table)))

(defun tabularium-save-schema-file (schema)
  "Write the schema file of the database that the table SCHEMA belongs to.
Every table declared on that database is written, and the order of the
tables declared for it; the file's directory is made when it does not
exist.  The file counts as loaded afterward, since it declares what the
session holds, and as the file that declares those tables, which
`tabularium-schema-edit' visits.  SCHEMA is a schema name or plist.
Return the file written."
  (let* ((name (tabularium-api--name schema))
         (db-file (or (tabularium-schema-database name)
                      (user-error "`%s' names no database file" name)))
         (file (tabularium-schema-file db-file)))
    (make-directory (file-name-directory file) t)
    (tabularium--save-schema-to-file name)
    (cl-pushnew file tabularium--registry-loaded-schemata :test #'equal)
    ;; A program that declares tables as it is loaded has them recorded
    ;; as declared in its own file; this file declares them now.
    (dolist (n (tabularium-database-tables db-file))
      (puthash n (list file) tabularium--schema-source-files))
    file))

(defun tabularium-table-order-for (db-file)
  "Return the names of the tables of DB-FILE in the order declared for them.
That is the order `tabularium-define-table-order' declared, or nil
when none was."
  (tabularium--table-order-for (expand-file-name db-file)))

(defun tabularium-registry-add-database (db-file &optional table)
  "List the database DB-FILE in the registry, unless it is listed already.
The registry records it with TABLE, the name of one of its tables: the
table that opening it from the registry opens, unless a default table
is configured for it, and the name it is listed by until
`tabularium-set-database-label' gives it a label.  TABLE defaults to the
first table of the order declared for DB-FILE, or else to the first
table declared on it.  Return non-nil when the database was added."
  (tabularium--registry-ensure-loaded)
  (let ((db-file (expand-file-name db-file)))
    (unless (tabularium--registry-find-database db-file)
      (tabularium--registry-add
       (list :name (or table
                       (car (tabularium-table-order-for db-file))
                       (car (tabularium-database-tables db-file))
                       (user-error "No table is declared on %s"
                                   (abbreviate-file-name db-file)))
             :file (abbreviate-file-name db-file)
             :schema-file (abbreviate-file-name (tabularium-schema-file db-file))
             :last-used (float-time)))
      (tabularium--registry-refresh-if-visible)
      t)))

(defun tabularium-set-database-label (db-file label)
  "Give the database DB-FILE the label LABEL, and return LABEL.
That is the label `tabularium-database-label' returns for it, and the
one the registry lists it by.  The registry keeps it across sessions,
when DB-FILE is listed there; see `tabularium-registry-add-database'.
A blank LABEL is refused."
  (unless (and (stringp label) (not (string-blank-p label)))
    (user-error "The label of a database cannot be blank"))
  (tabularium--record-database-label (expand-file-name db-file) label)
  (tabularium--registry-refresh-if-visible)
  label)

;;; * 3 Tables

(defun tabularium-api--same-database-p (a b)
  "Return non-nil when the schemata named A and B are tables of one database."
  (tabularium--same-file-p (plist-get (tabularium--get-schema a) :file)
                           (plist-get (tabularium--get-schema b) :file)))

(defun tabularium-open-table (name &optional create)
  "Make the table NAME the open one, as stepping to it does; return NAME.
NAME is a loaded schema.  A table of the database already open is
reached without a question, as stepping between its tables is; a table
of another database is opened as `tabularium-database-open' opens it, which
first asks whether to close the open one.  With CREATE non-nil, a
database whose file does not exist yet is created without asking, as
for schemata a program has just declared and saved with
`tabularium-save-schema-file'."
  (tabularium-api--name name)
  (unless (equal name tabularium--open-table)
    (let ((tabularium--switch-confirmed
           (or tabularium--switch-confirmed
               (and tabularium--open-table
                    (tabularium-api--same-database-p
                     tabularium--open-table name))))
          (tabularium--creating-database
           (or tabularium--creating-database create)))
      (tabularium-database-open name)))
  name)

(defun tabularium-close-database (db-file)
  "Close the database DB-FILE, and forget its schemata.
The database need not be the open one: its connection is released,
the views of its tables are discarded, and its schemata and their
histories of undo are forgotten, as `tabularium-database-close' forgets those of
the open database.  They are read again from its schema file when a
table of it is next reached, and until then their names are free for
another database.  The database file and its schema file are left as
they are.  Return the names of the tables forgotten."
  (prog1 (tabularium--unload-database (expand-file-name db-file))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-call-with-table (schema function)
  "Call FUNCTION with the table SCHEMA open, and return its value.
FUNCTION takes no arguments.  It is called as `tabularium-with-table'
runs its body, which is described there."
  (let ((name (tabularium-api--name schema))
        (tabularium--db tabularium--db))
    (tabularium--in-schema name
      (tabularium--ensure-db)
      (funcall function))))

(defmacro tabularium-with-table (schema &rest body)
  "Run BODY with the table SCHEMA open, as though it were the open table.
SCHEMA is a schema name or plist, or nil for the table of the current
buffer.  The connection to its database is made ready, and the
connection held before is restored afterward; the open table, the one
that views and `tabularium-database-open' work on, is left as it was.  Within
BODY, `tabularium-connection' returns the connection, for
`tabularium-db-query' and the other functions of the backend.

BODY runs in the current buffer.  In another buffer, as one it makes
current, the table of that buffer is the one worked on, when it has one.
Return the value of the last form of BODY."
  (declare (indent 1) (debug t))
  `(tabularium-call-with-table ,schema (lambda () ,@body)))

(defun tabularium-connection ()
  "Return the connection to the database of the table worked on, or nil.
Within `tabularium-with-table', that of its table; elsewhere, that of
the open table, or nil when none is open.  The connection is the first
argument of `tabularium-db-query' and the other functions of the
backend."
  tabularium--db)

;;; * 4 Rows

(defun tabularium-api--same-value-p (a b)
  "Return non-nil when A and B are the same value, two numbers by number."
  (if (and (numberp a) (numberp b)) (= a b) (equal a b)))

(cl-defun tabularium-select-rows (schema &key columns where params order limit)
  "Return the rows of SCHEMA, each as an alist of column names and values.
SCHEMA is a schema name or plist.  COLUMNS lists the names of the
columns to return, every column by default.  A computed column is
computed, whether its formula is evaluated in SQL or in Emacs Lisp.
WHERE is an SQL condition, without the keyword, whose placeholders the
list PARAMS fills; ORDER is an SQL ordering, without the keywords, the
table's key by default; and LIMIT is the largest number of rows.
WHERE and ORDER may name the stored columns, and the computed columns
that are returned."
  (tabularium-with-table schema
    (let* ((all (tabularium--schema-columns))
           (wanted (mapcar (lambda (name)
                             (or (cl-find name all :key (lambda (c) (plist-get c :name)))
                                 (user-error "No column `%s' in `%s'"
                                             name (tabularium--current-table))))
                           columns))
           (in-lisp (cl-remove-if-not
                     (lambda (c)
                       (and (tabularium--computed-column-p c)
                            (not (tabularium--computed-sql-expression c))))
                     all))
           ;; Only the columns asked for are read, since a computed
           ;; one may cost a query per row, unless one is computed in
           ;; Lisp and may read any column.
           (selected (if (and wanted (not (cl-intersection wanted in-lisp)))
                         wanted
                       all))
           (sql (format "SELECT %s FROM %s%s ORDER BY %s%s"
                        (string-join (tabularium--build-select-with-computed selected) ", ")
                        (tabularium-db-sql-name (tabularium-schema-table))
                        (if (and where (not (string-empty-p where)))
                            (concat " WHERE " where)
                          "")
                        (or order (tabularium-db-sql-name (tabularium--primary-key-name)))
                        (if limit (format " LIMIT %d" limit) "")))
           (rows (tabularium-db-query tabularium--db sql params)))
      ;; One item was selected for each column read, in order, so the
      ;; rows line up with SELECTED; a column computed in Lisp was
      ;; selected as NULL, and is filled now.
      (when (and in-lisp (eq selected all))
        (setq rows (tabularium--apply-elisp-computed rows all in-lisp 0)))
      (mapcar (lambda (row)
                (let ((alist (cl-mapcar (lambda (c v) (cons (plist-get c :name) v))
                                        selected row)))
                  (if (and wanted (eq selected all))
                      (mapcar (lambda (c) (assq (plist-get c :name) alist)) wanted)
                    alist)))
              rows))))

(defun tabularium-get-row (schema id &optional computed)
  "Return the row ID of SCHEMA as an alist of column names and values.
ID is the value of the column `tabularium-schema-key' names.  The
stored columns are returned, or, with COMPUTED non-nil, the computed
columns as well, as `tabularium-select-rows' computes them.  Return nil
when no row has ID."
  (if computed
      (car (tabularium-select-rows
            schema
            :where (format "%s = ?" (tabularium-db-sql-name
                                     (tabularium-schema-key schema)))
            :params (list id)))
    (tabularium-with-table schema
      (tabularium--get-row-by-id id))))

(defun tabularium-ensure-writable (&optional schema operation)
  "Signal `tabularium-read-only' unless the table SCHEMA may be written to.
SCHEMA is a schema name or plist, the table of the current buffer by
default.  OPERATION is the operation refused, a verb phrase completing
the message \"cannot ...\", as \"add a row\"; \"modify it\" by default.
A table that declares `:read-only', and a join or a pivot, may not be
written to."
  (tabularium-with-table schema
    (tabularium--ensure-writable operation)))

(defun tabularium-insert-row (schema values)
  "Add a row to SCHEMA with the column VALUES, and return its identifier.
VALUES is an alist of column names and values, written as a form
writes them: an empty foreign key or unique column as NULL, a missing key
that the table assigns assigned to it, and a row of a table ordered by
hand without an order value placed after the last of its group.  The
defaults of the schema, which a form proposes, are not applied.  The
row is recorded for `tabularium-table-undo'.

The values are held to the checks of their columns, and a required
column to a value, as a form holds them; a refused value, and a failed
constraint, are signaled by a condition under `tabularium-error', as
the chapter \"Extending Tabularium\" of the manual describes."
  (tabularium-with-table schema
    (tabularium--ensure-writable "add a row")
    (tabularium--check-required-values values)
    (tabularium--check-row-values values)
    (pcase-let ((`(,id . ,written)
                 (tabularium--reporting-constraints
                   (tabularium--insert-row values))))
      (tabularium--undo-push (list :type 'insert :row id :data written))
      (tabularium--invalidate-data-cache)
      id)))

(defun tabularium-update-row (schema id values)
  "Set the columns VALUES names in the row ID of SCHEMA.
VALUES is an alist of column names and values.  A value the row holds
already is passed over, and the others are written as a form writes
them: an empty foreign key or unique column as NULL, and a row moved to
another group of a table ordered within groups after the last row of
that group.  A change that takes the row out of the scope of one of its
foreign keys asks whether to clear the foreign key.  The change is
recorded for `tabularium-table-undo' as one step.  A key that the table
assigns does not change, and a change to one is refused.  Return the
number of columns changed.

The values changed are held to the checks of their columns, as a form
holds them; a refused value, and a failed constraint, are signaled as
by `tabularium-insert-row'."
  (tabularium-with-table schema
    (tabularium--ensure-writable "change a row")
    (let* ((key (tabularium--primary-key-name))
           (old (or (tabularium--get-row-by-id id)
                    (tabularium--refuse 'tabularium-error
                                        (list :table (tabularium--current-table)
                                              :row id)
                                        "No row %s in `%s'"
                                        id (tabularium--current-table))))
           (unchanged (lambda (cell)
                        (tabularium-api--same-value-p (cdr cell)
                                                      (alist-get (car cell) old))))
           (edit (cl-remove-if unchanged values)))
      (when (and (assq key edit) (tabularium--fixed-key-p key))
        (tabularium--refuse 'tabularium-invalid-value
                            (list :table (tabularium--current-table) :column key
                                  :value (alist-get key edit) :reason 'key :row id)
                            "`%s' is the row's key, which does not change" key))
      (tabularium--check-row-values edit old id)
      (let ((changes (cl-remove-if
                      unchanged
                      (tabularium--order-regrouped
                       old
                       (tabularium--write-ready
                        (tabularium--confirm-clearing-fks old edit))))))
        (when changes
          (tabularium--check-scoped-fks (append changes old) (mapcar #'car changes))
          (tabularium--reporting-constraints
            (tabularium-db-update tabularium--db (tabularium-schema-table)
                                  changes key id))
          (tabularium--undo-push
           (tabularium--as-one-operation
            (mapcar (lambda (c)
                      (list :type 'update :row id :column (car c)
                            :old (alist-get (car c) old) :new (cdr c)))
                    changes)))
          (tabularium--invalidate-data-cache))
        (length changes)))))

(defun tabularium-delete-rows (schema ids)
  "Delete the rows IDS of SCHEMA, with the rows their foreign keys cascade to.
IDS is a list of row identifiers.  A deletion that a `restrict' foreign key
forbids is refused before anything is deleted, with the condition
`tabularium-row-has-children'.  The deletion is recorded for
`tabularium-table-undo' as one step, in every table it reached.  Return
non-nil when a row was deleted."
  (tabularium-with-table schema
    (tabularium--ensure-writable "delete rows")
    (let ((children (tabularium--child-rows-deep ids)))
      (tabularium--check-delete-policy ids children)
      (prog1 (and (tabularium--delete-rows ids children) t)
        (tabularium--invalidate-data-cache)))))

(defun tabularium-invalidate-caches ()
  "Discard what Tabularium has cached of the values of its tables.
For a program that writes to a table otherwise than by
`tabularium-insert-row', `tabularium-update-row', and
`tabularium-delete-rows', so that completion reads the table as it now
is.  Compiled formulae are kept: they are drawn from schemata, not from
values, and `tabularium-define-schema' discards them when a schema is
declared again."
  (tabularium--invalidate-data-cache))

;;; * 5 Foreign Keys

(defun tabularium-fk-parent (fk)
  "Return the schema plist of the table FK names, or nil.
FK is a foreign key, as `tabularium-column-fk' returns it.  The value is nil
while the parent's schema is not loaded."
  (tabularium--fk-parent fk))

(defun tabularium-fk-target (fk)
  "Return the column of the parent table that FK refers to.
That is the foreign key's `:column', or else the parent's key column, as a
symbol, or nil while the parent's schema is not loaded."
  (tabularium--fk-target fk))

(defun tabularium-fk-display-text (fk value)
  "Return the text by which FK holding VALUE displays its parent row.
The text joins the values of the columns the foreign key's `:display' names,
computed ones included, in the row of the parent that VALUE refers to,
with `tabularium-fk-display-separator', the empty values left out.  It
is nil when VALUE is empty, when the foreign key names no display column, when
the parent's schema is not loaded, or when no row has VALUE."
  (let* ((parent (tabularium--fk-parent fk))
         (target (and parent (tabularium--fk-target fk)))
         (display (plist-get fk :display))
         (shown (if (listp display) display (list display))))
    (when (and parent target shown (not (tabularium--blank-p value)))
      ;; Read as the rows of a table are read, so that a display column
      ;; the parent computes shows its value, as completion shows it.
      (let ((row (car (ignore-errors
                        (tabularium-select-rows (plist-get fk :schema)
                                                :columns shown
                                                :where (format "%s = ?"
                                                               (tabularium-db-sql-name target))
                                                :params (list value)
                                                :limit 1)))))
        (when row
          (let ((parts (seq-remove #'tabularium--blank-p
                                   (mapcar (lambda (cell) (format "%s" (or (cdr cell) "")))
                                           row))))
            (and parts (string-join parts tabularium-fk-display-separator))))))))

;;; * 6 The Form of a Row

(defun tabularium-api--check-form ()
  "Signal unless the current buffer is the form of a row."
  (unless (derived-mode-p 'tabularium-form-mode)
    (error "Not in the form of a row")))

(defun tabularium-form-buffer ()
  "Return the buffer of the form of a row, or nil when there is none.
It is the buffer `tabularium-entry-form' fills, so that a program may work
in the form that command has opened."
  (tabularium--form-buffer))

(defun tabularium-form-open (schema &optional id)
  "Open the form of the row ID of SCHEMA, or of a new row; return its buffer.
SCHEMA is a schema name or plist, or nil for the table of the current
buffer.  It is made the open table first, as `tabularium-open-table'
makes it, and the form is opened as `tabularium-entry-form' opens it,
whatever buffer is current.  Saved, the form returns to the view it was
opened from when that is a view of SCHEMA, and otherwise to the view of
SCHEMA, unless `tabularium-form-set-return-buffer' names another
buffer.  For a new row, the functions of `tabularium-form-new-hook'
have run by the time the buffer is returned."
  (let ((name (tabularium-open-table
               (or (tabularium-api--name schema)
                   (tabularium-current-table)
                   (user-error "No table is open")))))
    ;; As the table of the current buffer, which a view of another
    ;; table would otherwise be.  Not bound in the form buffer itself:
    ;; its mode kills the binding there, and the default is left set.
    (if (derived-mode-p 'tabularium-form-mode)
        (with-temp-buffer
          (tabularium--in-schema name
            (tabularium-entry-form id)))
      (tabularium--in-schema name
        (tabularium-entry-form id)))
    (let ((buffer (tabularium-form-buffer)))
      (with-current-buffer buffer
        ;; Opened from a view of another table, the form would return
        ;; there, and look in it for a row of its own.
        (let ((source tabularium--form-source-buffer))
          (when (and source
                     (not (equal (buffer-local-value 'tabularium--buffer-table
                                                     source)
                                 name)))
            (setq tabularium--form-source-buffer nil
                  tabularium--form-source-column nil
                  tabularium--form-source-top-line nil))))
      buffer)))

(defun tabularium-form-value (column)
  "Return the value of COLUMN, a symbol, in the form of the current buffer.
A `setf' of it sets the value, as `tabularium-form-set-value' does."
  (tabularium-api--check-form)
  (alist-get column tabularium--form-values))

(defun tabularium-form-set-value (column value)
  "Set COLUMN, a symbol, to VALUE in the form of the current buffer.
Nothing else is done: the functions run by a change, the columns filled
from COLUMN, and the drawing of the form are left out, as a function of
`tabularium-form-new-hook' or `tabularium-form-pre-submit-hook' wants;
`tabularium-form-change-value' sets a value as an edit does.  Return
VALUE."
  (tabularium-api--check-form)
  (setf (alist-get column tabularium--form-values) value))

(gv-define-simple-setter tabularium-form-value tabularium-form-set-value)

(defun tabularium-form-change-value (column value)
  "Set COLUMN, a symbol, to VALUE in the form, as an edit of it does.
The functions of `tabularium-form-field-changed-functions' are run,
and the empty columns that are filled from COLUMN are filled.  The form
is drawn again only by `tabularium-form-render'.  Return VALUE."
  (tabularium-api--check-form)
  (tabularium--form-set-field-value column value))

(defun tabularium-form-values ()
  "Return the values of the form of the current buffer, as a fresh alist.
The alist maps column names to values; changing it changes nothing in
the form."
  (tabularium-api--check-form)
  (copy-alist tabularium--form-values))

(defun tabularium-form-original-value (column)
  "Return the value COLUMN had when the form was opened or last saved.
COLUMN is a symbol."
  (tabularium-api--check-form)
  (alist-get column tabularium--form-original-values))

(defun tabularium-form-set-initial-value (column value)
  "Set COLUMN, a symbol, to VALUE as a value the form begins with.
The value is set as `tabularium-form-set-value' sets it, and taken as
the one the form was opened with, so that it is no unsaved change: a
form that holds nothing else is closed without a question.  Return
VALUE."
  (tabularium-api--check-form)
  (setf (alist-get column tabularium--form-original-values) value)
  (setf (alist-get column tabularium--form-values) value))

(defun tabularium-form-fields ()
  "Return the column plists of the form of the current buffer, in its order.
Within `tabularium-form-pre-render-hook', a `setf' of it replaces
them, as `tabularium-form-set-fields' does."
  (tabularium-api--check-form)
  tabularium--form-fields)

(defun tabularium-form-set-fields (fields)
  "Make FIELDS the columns displayed by the form of this buffer, in order.
FIELDS is a list of column plists, those `tabularium-form-fields'
returns, in another order or with other labels; it is set within
`tabularium-form-pre-render-hook', before the form is laid out.  A
column left out is not shown, and its value is still saved.  Return
FIELDS."
  (tabularium-api--check-form)
  (setq tabularium--form-fields fields))

(gv-define-simple-setter tabularium-form-fields tabularium-form-set-fields)

(defun tabularium-form-field-overlay (column)
  "Return the overlay over the value of COLUMN in the form, or nil.
COLUMN is a symbol.  The overlay exists once the form is drawn, as
within `tabularium-form-render-hook', where text may be placed after
it."
  (tabularium-api--check-form)
  (alist-get column tabularium--form-field-overlays))

(defun tabularium-form-set-return-buffer (buffer)
  "Make BUFFER the buffer displayed once the row of the form is saved.
BUFFER is shown again and reverted, in place of the view of the form's
table, so that its `revert-buffer' should draw it anew.  Return
BUFFER."
  (tabularium-api--check-form)
  ;; The line recorded at the top of the view the form came from is
  ;; that view's, and no guide to BUFFER.
  (setq tabularium--form-source-top-line nil)
  (setq tabularium--form-source-buffer buffer))

;;; * 7 Details Buffers

(defun tabularium-details-set-renderer (function)
  "Make FUNCTION the one that draws the details buffer that is current.
FUNCTION takes no arguments and draws the whole buffer, from
`tabularium-details-begin' on; `tabularium-details-refresh' calls it
again, with `inhibit-read-only' bound to t.  It is set after the mode
is turned on, in a mode derived from `tabularium-details-mode', and
before the buffer is first drawn.  Return FUNCTION."
  (setq tabularium--details-render function))

(defun tabularium-details-display (buffer)
  "Display BUFFER as Tabularium displays its details, and select its window.
The buffer is displayed by `display-buffer', and its window given the
columns `tabularium-popup-width' asks for.  Return the window, or nil
when the buffer could not be displayed."
  (let ((window (tabularium--fit-popup-width (display-buffer buffer))))
    (when (window-live-p window)
      (select-window window))
    window))

(defun tabularium-details-begin (title)
  "Begin drawing the current details buffer, in a box titled TITLE.
The buffer is erased first."
  (tabularium--details-begin title))

(defun tabularium-details-section (name)
  "Insert the heading of the section NAME of a details buffer."
  (tabularium--details-section name))

(defun tabularium-details-field (label value)
  "Insert LABEL and VALUE as a line of a details buffer.
VALUE may be a list, one item to a line; a long value wraps under
itself.  A colon ends LABEL, added where it is missing."
  (tabularium--details-field label value))

(defun tabularium-details-end (&optional map &rest items)
  "Close the box of the current details buffer, and name its keys under it.
The keys that quit and refresh the buffer are named first, then those of
ITEMS, read as `tabularium-hint-line' reads them, all in one line.  MAP
holds the keys, the local map of the buffer by default."
  (apply #'tabularium--details-end map items))

(defun tabularium-details-fit (text &optional width)
  "Return TEXT cut to WIDTH columns with an ellipsis, or whole if it fits.
WIDTH defaults to the width of a details box less its margin."
  (tabularium--details-fit text width))

(defun tabularium-details-wrap (text indent &optional hang)
  "Return TEXT broken at spaces into lines that fit a details box.
The first line is indented INDENT columns, and the others INDENT and
HANG more, 4 by default."
  (tabularium--details-wrap text indent hang))

(defun tabularium-details-footer ()
  "Return the line that closes the box of a details buffer, without a newline."
  (tabularium--make-box-footer tabularium-details-width 'double))

;;; * 8 Key Hints

(defun tabularium-hint-line (map &rest items)
  "Return a line naming the keys MAP binds to the commands of ITEMS.
Each item is (LABEL SLOT...), and each SLOT (COMMAND KEY [SHOWN]).  KEY,
in `kbd' syntax, is named while MAP still binds it to COMMAND, written
as SHOWN when that is given; otherwise the keys COMMAND has been moved
to are named.  The keys the user has bound to COMMAND besides follow.
An item none of whose commands is bound is left out.  The line is
indented two columns and ends with a newline, and is empty when every
item is left out."
  (apply #'tabularium--hint-line map items))

(defun tabularium-record-hint-keymap (map)
  "Record MAP, as defined by its package, for the hints read from it.
A key MAP binds later, which the record lacks, is named in a hint as a
key the user added.  A package records each keymap its hints read once,
as it is loaded, before the user can have changed it.  Return MAP."
  (setf (alist-get map tabularium--shipped-keymaps nil nil #'eq)
        (copy-keymap map))
  map)

;;; * 9 Views and Formulae

(defun tabularium-row-id-at-point ()
  "Return the identifier of the row at point in a view, or nil.
The identifier is the value of the column `tabularium-schema-key' names."
  (tabularium--id-at-point))

(defun tabularium-compute-operator-p (name)
  "Return non-nil when formulae have the operator NAME, a symbol.
The formulae are those of `tabularium-compute'.  NAME is as `sum-expr',
which `children' becomes over a column its table computes; a package
may ask before it declares a formula that needs one."
  (and (tabularium--compute-op name) t))

;;; * 10 Errors

;; The conditions are defined with the rest of the package's foundations,
;; in `tabularium-core', since every module signals them; the one that
;; only this interface signals is defined here.

(define-error 'tabularium-schema-error "Schema file not loaded")

(defun tabularium-error-get (err key)
  "Return the property KEY of ERR, an error Tabularium signaled.
ERR is the error a handler of `condition-case' receives.  KEY is one of
`:message', `:table', `:column', `:value', `:reason', `:row', and
`:children', as the chapter \"Extending Tabularium\" of the manual
describes them.  The value is nil for a property ERR does not carry,
and for an error Tabularium did not signal."
  (and (symbolp (car-safe err))
       (plist-get (get (car err) 'tabularium-properties) key)))

(defun tabularium-error-condition (err)
  "Return the condition ERR was signaled as, as `tabularium-missing-value'.
ERR is the error a handler of `condition-case' receives.  The value is
the most specific condition under `tabularium-error' that applies, or
nil for an error Tabularium did not signal.  It is compared in place of
the car of ERR, which is made for each signal so that the message of
the error is shown as it is written."
  (and (symbolp (car-safe err))
       (get (car err) 'tabularium-condition)))

;;; * 11 Provide

(provide 'tabularium-api)

;;; tabularium-api.el ends here
