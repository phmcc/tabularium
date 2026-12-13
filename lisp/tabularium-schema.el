;;; tabularium-schema.el --- Schemata and parent and child tables for Tabularium  -*- lexical-binding: t; -*-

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

;; Defining schemata, reading and writing schema files and the drafts
;; in which a definition is reviewed, the commands that create, copy,
;; and change tables and their schemata, the order of the tables, and
;; the foreign keys between them.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--read-database-to-reload "tabularium")
(declare-function tabularium--reload-database-schema "tabularium")
(declare-function tabularium--as-one-operation "tabularium-undo")
(declare-function tabularium--blank-p "tabularium-complete")
(declare-function tabularium--build-filter-clause "tabularium-filter")
(declare-function tabularium--check-delete-policy "tabularium-edit")
(declare-function tabularium--child-rows-deep "tabularium-edit")
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--columns-to-shorthand "tabularium-wizard")
(declare-function tabularium--confirm-overwrite "tabularium-import")
(declare-function tabularium--declared-table-order "tabularium-wizard")
(declare-function tabularium--delete-prompt "tabularium-edit")
(declare-function tabularium--delete-rows "tabularium-edit")
(declare-function tabularium--export-compute-rows "tabularium-import")
(declare-function tabularium--filter-push-undo "tabularium-undo")
(declare-function tabularium--post-fetch-p "tabularium-filter")
(declare-function tabularium--update-mode-name "tabularium-filter")
(declare-function tabularium--get-row-by-id "tabularium-entry")
(declare-function tabularium--invalidate-cache "tabularium-complete")
(declare-function tabularium--parse-shorthand "tabularium-wizard")
(declare-function tabularium--same-file-p "tabularium-wizard")
(declare-function tabularium--undo-push "tabularium-undo")
(declare-function tabularium--unique-label "tabularium-pivot")
(declare-function tabularium--view-buffer "tabularium-view")
(declare-function tabularium--wizard-insert-pending "tabularium-wizard")
(declare-function tabularium-derived-p "tabularium-pivot")
(declare-function tabularium--import-insert-rows "tabularium-import")
(declare-function tabularium--import-sanitize-column-name "tabularium-import")
(declare-function tabularium--join-columns "tabularium-join")
(declare-function tabularium--join-ensure-view "tabularium-join")
(declare-function tabularium-join-p "tabularium-join")
(declare-function tabularium-database-open "tabularium-registry")
(declare-function tabularium--pivot-columns "tabularium-pivot")
(declare-function tabularium--pivot-ensure-view "tabularium-pivot")
(declare-function tabularium--pivot-read-columns "tabularium-pivot")
(declare-function tabularium-pivot-p "tabularium-pivot")
(declare-function tabularium--registry-add "tabularium-registry")
(declare-function tabularium--registry-find-database "tabularium-registry")
(declare-function tabularium--registry-load-schema-file "tabularium-registry")
(declare-function tabularium--registry-refresh-if-visible "tabularium-registry")
(declare-function tabularium--registry-remove "tabularium-registry")
(declare-function tabularium--registry-schema-file-for-db "tabularium-registry")
(declare-function tabularium--registry-schemata-for-file "tabularium-registry")
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium-summary-mode "tabularium-aggregate")
(declare-function tabularium-view "tabularium-view")
(declare-function tabularium--view-goto-position "tabularium-view")
(declare-function tabularium-view-column-edit "tabularium-edit")
(declare-function tabularium-view-mode "tabularium-view")
(declare-function tabularium--wizard-format-column "tabularium-wizard")
(declare-function tabularium--wizard-generate-schema-file "tabularium-wizard")
(declare-function tabularium--wizard-read-columns "tabularium-wizard")
(declare-function tabularium-select-rows "tabularium-api" (schema &rest keys))
(defvar tabularium--form-source-buffer)
(defvar tabularium--wizard-table-label)

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium--fk-followed-from)
(defvar tabularium-schema--reorder-file)

;;; * 1 Schema Definition

;;; ** 1.1 Checking a Schema

(defun tabularium-schema--declared-column (args name)
  "Return the column NAME of the schema ARGS declares, or nil."
  (cl-find-if (lambda (c) (eq (plist-get c :name) name))
              (plist-get args :columns)))

(defun tabularium--as-list (value)
  "Return VALUE as a list: a symbol other than nil as a list of itself."
  (if (and value (symbolp value)) (list value) value))

(defun tabularium-schema--declared-type (column)
  "Return COLUMN's type, text when it declares none."
  (or (plist-get column :type) 'text))

(defun tabularium-schema--fk-reads-column-p (fk column)
  "Return non-nil when foreign key FK refers to COLUMN of its parent.
As the column it points at, or as a column of its scope."
  (let ((target (or (plist-get fk :column) (plist-get fk :target))))
    (or (eq target column)
        (and (consp target) (memq column target))
        (cl-some (lambda (e) (eq (if (consp e) (cdr e) e) column))
                 (let ((scope (plist-get fk :scope)))
                   (if (and scope (symbolp scope)) (list scope) scope))))))

(defun tabularium-schema--check-display-column (name args)
  "Check the `:display-column' schema NAME's ARGS declare.
Signals a `user-error' unless it is absent or names a declared column."
  (when-let* ((display (plist-get args :display-column)))
    (unless (and (symbolp display) (tabularium-schema--declared-column args display))
      (user-error "`:display-column' of `%s' names no column `%s'" name display))))

(defun tabularium-schema--check-highlight-keys (name args)
  "Refuse a highlight rule of schema NAME, declared by ARGS, keyed `:builtin'.
The keyword that names a built-in test is `:built-in'; a rule written
before it was so named would otherwise match nothing, unremarked."
  (dolist (rule (plist-get args :highlight))
    (when (and (consp rule) (plist-member rule :builtin))
      (user-error "A highlight rule of `%s' says `:builtin'; the keyword is `:built-in'"
                  name))))

(defun tabularium-schema--check-indices (name args)
  "Check the indices schema NAME's ARGS declare.
Signals a `user-error' for a column that says `:index t' and is
computed, and for an entry of `:indices' that is not a list of stored
columns: a computed column has no values in the table to index."
  (unless (or (plist-get args :join) (plist-get args :pivot))
    (dolist (column (plist-get args :columns))
      (when (and (plist-get column :index) (tabularium--computed-column-p column))
        (user-error "`%s' of `%s' is a computed column, which has no stored values to index"
                    (plist-get column :name) name)))
    (let ((indices (plist-get args :indices)))
      (unless (listp indices)
        (user-error "`:indices' of `%s' is a list of lists of columns, as `((eaten_on meal))'"
                    name))
      (dolist (entry indices)
        (let ((columns (tabularium--as-list entry)))
          (unless (and columns (cl-every #'symbolp columns))
            (user-error "`:indices' of `%s' holds `%S', which is not a list of columns"
                        name entry))
          (dolist (c columns)
            (let ((column (tabularium-schema--declared-column args c)))
              (cond
               ((null column)
                (user-error "`:indices' of `%s' names no column `%s'" name c))
               ((tabularium--computed-column-p column)
                (user-error "`:indices' of `%s' names `%s', a computed column, which has no stored values"
                            name c))))))))))

(defun tabularium-schema--check-ordering (name args)
  "Check the sort, the ordinal, and the order column schema NAME's ARGS declare.
Signals a `user-error' naming what is wrong.  An order column is
renumbered when rows are placed between neighbors with no gap left,
so a foreign key to one, from another schema or from this one, is refused."
  (let ((sort (plist-get args :default-sort))
        (ordinal (plist-get args :ordinal))
        (order (plist-get args :order-column)))
    (cond
     ((memq sort '(nil asc desc)))
     ((proper-list-p sort)
      (dolist (key sort)
        (unless (and (consp key) (symbolp (car key)) (memq (cdr key) '(asc desc)))
          (user-error "`:default-sort' of `%s' takes (COLUMN . asc) or (COLUMN . desc), not %S"
                      name key))
        (unless (tabularium-schema--declared-column args (car key))
          (user-error "`:default-sort' of `%s' names no column `%s'" name (car key)))))
     (t
      (user-error "`:default-sort' of `%s' is asc, desc, (COLUMN . DIRECTION), or a list of such pairs"
                  name)))
    (unless (or (null ordinal) (eq ordinal t) (stringp ordinal))
      (user-error "`:ordinal' of `%s' is the label of the ordinal, a string" name))
    (when (and (plist-get args :order-within) (not order))
      (user-error "`:order-within' of `%s' orders rows by hand within groups; it needs an `:order-column'"
                  name))
    (when order
      (let ((column (and (symbolp order) (tabularium-schema--declared-column args order))))
        (cond
         ((or (plist-get args :join) (plist-get args :pivot))
          (user-error "`%s' is derived from other tables and cannot be ordered by hand" name))
         ((null column)
          (user-error "`:order-column' of `%s' names no column `%s'" name order))
         ((plist-get column :pk)
          (user-error "`%s', the order column of `%s', is its key; a key does not change"
                      order name))
         ((tabularium--computed-column-p column)
          (user-error "`%s', the order column of `%s', is computed" order name))
         ((not (eq (plist-get column :type) 'integer))
          (user-error "`%s', the order column of `%s', is not an integer column"
                      order name)))
        ;; The columns it orders within, each a stored column of the
        ;; table other than the order column itself.
        (dolist (g (tabularium--as-list (plist-get args :order-within)))
          (let ((c (and (symbolp g) (tabularium-schema--declared-column args g))))
            (cond
             ((or (null c) (tabularium--computed-column-p c))
              (user-error "`:order-within' of `%s' names `%s', which is no stored column of it"
                          name g))
             ((eq g order)
              (user-error "`:order-within' of `%s' names `%s', its order column" name g)))))
        ;; A foreign key to it from a schema already loaded.
        (dolist (row tabularium-schemata)
          (unless (equal (car row) name)
            (dolist (pair (tabularium-schema-fks (cdr row)))
              (when (and (equal (plist-get (cdr pair) :schema) name)
                         (tabularium-schema--fk-reads-column-p (cdr pair) order))
                (user-error "`%s' of `%s' refers to `%s', the order column of `%s'; an order column is renumbered, and cannot be referred to"
                            (car pair) (car row) order name)))))))
    ;; And a foreign key of this schema to an order column, its own included.
    (dolist (column (plist-get args :columns))
      (let* ((fk (tabularium-column-fk column))
             (parent (and fk (if (equal (plist-get fk :schema) name)
                                 args
                               (tabularium--fk-parent fk))))
             (theirs (and parent (plist-get parent :order-column))))
        (when (and theirs (tabularium-schema--fk-reads-column-p fk theirs))
          (user-error "`%s' of `%s' refers to `%s', the order column of `%s'; an order column is renumbered, and cannot be referred to"
                      (plist-get column :name) name theirs (plist-get fk :schema)))))))

(defconst tabularium-column-keywords
  '(:name :type :label :pk :auto-primary :required :unique :default
    :choice :boolean-pair :width :decimals :aux :long :long-mode
    :pattern :pattern-help :validate :complete :autofill :computed :fk
    :index)
  "The properties a column of a schema may declare.")

(defun tabularium--autofill-source (column)
  "Return what fills COLUMN when another column is entered, or nil.
As (SOURCE . PARENT-COLUMN), from COLUMN's `:autofill'.  SOURCE is the
column whose entry fills COLUMN.  PARENT-COLUMN is nil when COLUMN
takes a value stored beside SOURCE's value, from `:autofill SOURCE',
`:autofill (recent SOURCE)', or `:autofill (frequent SOURCE)'; it is a
column of the row SOURCE refers to when COLUMN takes that row's value,
from `:autofill (parent SOURCE COLUMN)'."
  (pcase (plist-get column :autofill)
    ((and (pred symbolp) source (guard (and source (not (eq source t)))))
     (cons source nil))
    (`(,(or 'recent 'frequent) ,(and (pred symbolp) source))
     (and source (not (eq source t)) (cons source nil)))
    (`(parent ,(and (pred symbolp) child-key) ,(and (pred symbolp) parent-column))
     (cons child-key parent-column))))

(defun tabularium--autofill-method (column)
  "Return which value stored beside its source fills COLUMN.
`recent' or `frequent', as COLUMN's `:autofill' declares with
`(recent SOURCE)' or `(frequent SOURCE)', and otherwise as
`tabularium-autofill-method' gives it."
  (pcase (plist-get column :autofill)
    (`(,(and (or 'recent 'frequent) method) ,_) method)
    (_ tabularium-autofill-method)))

(defun tabularium-schema--autofill-problem (column columns)
  "Return why COLUMN's `:autofill' cannot work among COLUMNS, or nil.
COLUMNS are the columns of its table.  Checked when the schema is
loaded.  The column of a parent row is checked when it is read, since
the parent's schema may load later."
  (let ((spec (plist-get column :autofill))
        (name (plist-get column :name)))
    (when spec
      (let* ((source (tabularium--autofill-source column))
             (from (and source (cl-find (car source) columns
                                        :key (lambda (c) (plist-get c :name))))))
        (cond
         ((null source)
          (format-message "`:autofill' of `%s' is `%S'; it names the column it is filled from, as `:autofill COLUMN', `:autofill (recent COLUMN)', or `:autofill (frequent COLUMN)', or a column of the row a foreign key names, as `:autofill (parent FK COLUMN)'"
                          name spec))
         ((tabularium--computed-column-p column)
          (format-message "`:autofill' of `%s' fills a computed column, which is never entered"
                          name))
         ((eq (car source) name)
          (format-message "`:autofill' of `%s' names the column itself" name))
         ((null from)
          (format-message "`:autofill' of `%s' names no column `%s'" name (car source)))
         ((and (cdr source) (not (plist-get from :fk)))
          (format-message "`:autofill' of `%s' reads a parent row through `%s', which is not a foreign key"
                          name (car source))))))))

(defun tabularium-schema--check-columns (name args)
  "Check the properties of the columns schema NAME's ARGS declare.
An `:autofill' that cannot work is refused with a `user-error'.  A
property the package does not know is named in a warning and
otherwise ignored: it is most often one written in the wrong place,
which would else do nothing, and say nothing.  The columns of a join
or a pivot are derived, and are not checked."
  (unless (or (plist-get args :join) (plist-get args :pivot))
    (let ((columns (plist-get args :columns))
          (unknown '()))
      (dolist (column columns)
        (unless (and (consp column) (keywordp (car column)) (proper-list-p column))
          (user-error "Schema `%s': %s is not a column" name
                      (truncate-string-to-width (format "%S" column) 40 nil nil "…")))
        (let ((id (plist-get column :name)))
          (unless (and id (symbolp id)
                       (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" (symbol-name id)))
            (if id
                (user-error "Schema `%s': %s is not a column name (letters, digits, _)"
                            name (truncate-string-to-width (format "%S" id) 40 nil nil "…"))
              (user-error "Schema `%s': a column has no `:name'" name))))
        (when-let* ((why (tabularium-schema--autofill-problem column columns)))
          (user-error "%s" why))
        (let ((complete (plist-get column :complete)))
          (when (and (consp complete) (plist-get complete :autofill))
            (user-error "`:autofill' of `%s' is a property of the column, not of its `:complete'; declare `:autofill %s' beside `:complete'"
                        (plist-get column :name)
                        (or (plist-get complete :column) "COLUMN"))))
        (cl-loop for (key _value) on column by #'cddr
                 unless (memq key tabularium-column-keywords)
                 do (push (format-message "`%s' of `%s'" key (plist-get column :name))
                          unknown)))
      (when unknown
        (display-warning
         'tabularium
         (format-message "`%s' declares %s, which Tabularium does not know; %s ignored"
                         name (tabularium--and-list (nreverse unknown))
                         (if (cdr unknown) "they are" "it is"))
         :warning)))))

(defun tabularium-schema--check-scope-pair (child-name column fk pair child-args parent-args)
  "Check one PAIR of the scope of foreign key FK on COLUMN of schema CHILD-NAME.
CHILD-ARGS and PARENT-ARGS are the two schemata's declarations; the
parent's checks are made only when PARENT-ARGS is known."
  (let* ((local (car pair))
         (remote (cdr pair))
         (mine (tabularium-schema--declared-column child-args local))
         (theirs (and parent-args (tabularium-schema--declared-column parent-args remote))))
    (unless (and (symbolp local) (symbolp remote))
      (user-error "`:scope' of `%s' in `%s' takes column names, not %S"
                  (plist-get column :name) child-name pair))
    (when (eq local (plist-get column :name))
      (user-error "`:scope' of `%s' in `%s' names the foreign key itself"
                  (plist-get column :name) child-name))
    (unless (and mine (not (tabularium--computed-column-p mine)))
      (user-error "`:scope' of `%s' names `%s', which is no stored column of `%s'"
                  (plist-get column :name) local child-name))
    (when parent-args
      (unless (and theirs (not (tabularium--computed-column-p theirs)))
        (user-error "`:scope' of `%s' names `%s', which is no stored column of `%s'"
                    (plist-get column :name) remote (plist-get fk :schema)))
      (unless (eq (tabularium-schema--declared-type mine) (tabularium-schema--declared-type theirs))
        (user-error "`:scope' of `%s' pairs `%s' (%s) with `%s' of `%s' (%s); their types differ"
                    (plist-get column :name) local (tabularium-schema--declared-type mine)
                    remote (plist-get fk :schema) (tabularium-schema--declared-type theirs))))))

(defun tabularium-schema--check-fk-target (child-name column fk parent-args)
  "Check that FK on COLUMN of CHILD-NAME refers to a column of its parent.
PARENT-ARGS is the parent's declaration.  The column it points at must
be one the parent stores: a computed column, or the ordinal, which is
no column at all, numbers nothing a foreign key could keep."
  (let* ((target (plist-get fk :column))
         (theirs (and target (symbolp target)
                      (tabularium-schema--declared-column parent-args target))))
    (when (and target (symbolp target)
               (or (null theirs) (tabularium--computed-column-p theirs)))
      (user-error "`%s' of `%s' points at `%s', which is no stored column of `%s'"
                  (plist-get column :name) child-name target (plist-get fk :schema)))))

(defun tabularium-schema--check-scopes (name args)
  "Check the foreign keys schema NAME's ARGS declares, and the refers to it.
Each points at a column its parent stores.  A scope pairs a column of
the row with a column of its parent row; each must be a stored column
of its schema, and the two of one type.  A parent not loaded yet is
checked when it is."
  (dolist (column (plist-get args :columns))
    (let* ((fk (tabularium-column-fk column))
           (parent (and fk (if (equal (plist-get fk :schema) name)
                               args
                             (tabularium--fk-parent fk)))))
      (when parent
        (tabularium-schema--check-fk-target name column fk parent))))
  (dolist (row tabularium-schemata)
    (unless (equal (car row) name)
      (dolist (column (plist-get (cdr row) :columns))
        (let ((fk (tabularium-column-fk column)))
          (when (and fk (equal (plist-get fk :schema) name))
            (tabularium-schema--check-fk-target (car row) column fk args))))))
  (dolist (column (plist-get args :columns))
    (let* ((fk (tabularium-column-fk column))
           (scope (and fk (plist-get fk :scope))))
      (when scope
        (unless (or (symbolp scope) (proper-list-p scope))
          (user-error "`:scope' of `%s' in `%s' is a list of columns"
                      (plist-get column :name) name))
        (let ((parent (if (equal (plist-get fk :schema) name)
                          args
                        (tabularium--fk-parent fk))))
          (dolist (pair (tabularium--fk-scope fk))
            (tabularium-schema--check-scope-pair name column fk pair args parent))))))
  ;; Foreign keys to this schema from schemata loaded before it.
  (dolist (row tabularium-schemata)
    (unless (equal (car row) name)
      (dolist (column (plist-get (cdr row) :columns))
        (let ((fk (tabularium-column-fk column)))
          (when (and fk (plist-get fk :scope)
                     (equal (plist-get fk :schema) name))
            (dolist (pair (tabularium--fk-scope fk))
              (tabularium-schema--check-scope-pair (car row) column fk pair
                                                   (cdr row) args))))))))

(defun tabularium-schema--check-fks-later (args)
  "Check ARGS's multi-column foreign keys, as far as the loaded schemata allow.
A foreign key whose parent is not loaded yet is checked when the table is
created, so a schema file may define a child before its parent."
  (let ((plist (list :columns (plist-get args :columns))))
    (dolist (column (plist-get args :columns))
      (let* ((fk (tabularium-column-fk column))
             (cols (and fk (plist-get fk :columns)))
             (target (and fk (plist-get fk :target))))
        (when (and (consp cols) (consp target) (> (length cols) 1))
          (unless (= (length cols) (length target))
            (user-error
             "`:fk' on `%s' names %d column%s and points at %d"
             (plist-get column :name) (length cols)
             (if (= 1 (length cols)) "" "s") (length target)))
          (let ((parent (tabularium--fk-parent fk)))
            (when parent
              (tabularium--check-composite-fk plist cols parent target))))))))

;;; ** 1.2 Defining a Schema

(defvar tabularium--schema-source-files (make-hash-table :test 'equal)
  "Files each schema was defined in, keyed by schema name.
Recorded as a schema is defined, so a schema evaluated out of a buffer
can still be edited---the conventional path beside the database does
not exist for one, and is the only thing the registry knows.")

(defvar tabularium--declared-by-file nil
  "Names declared while a schema file is being loaded, or nil.
Bound to a list by whatever loads the file; `tabularium-define-schema'
pushes onto it.  A list, rather than a before-and-after diff of
`tabularium-schemata', because a file that redefines what is already
loaded declares those names just as much as a file seen for the first
time.")

;;;###autoload (autoload 'tabularium-define-schema "tabularium")
(defun tabularium-define-schema (name &rest args)
  "Define the schema NAME with the properties ARGS, and register it.
The schema is recorded in `tabularium-schemata', where it replaces
any schema of the same name.

ARGS is a property list.  A schema of stored rows declares:

  :file          The database file.
  :columns       The columns of the table, each a property list; at
                 least one of them declares `:pk t'.

It may also declare:

  :table         The SQL name of the table, where it differs from NAME.
  :label         The label under which the table is displayed.
  :default-sort  The default order of the rows: `asc' or `desc' by the
                 key, a pair (COLUMN . DIRECTION), or a list of such
                 pairs.
  :order-column  The integer column by which the rows are ordered by
                 hand.
  :order-within  The columns within whose values the rows are ordered
                 by hand, each group apart.
  :ordinal       The label of a leading column that numbers the rows
                 as the view shows them.
  :display-column
                 The column by which a row is shown in place of its
                 key: in the title of its form, in messages, and in
                 the rows that limit a rule.
  :indices       Indices of several columns, each a list of columns,
                 for the rows looked up by them together.  A column
                 of its own is indexed by saying `:index t'.
  :quick-entry-columns
                 The columns for which quick entry prompts.
  :views         The saved views, each a property list of `:label',
                 `:default', `:filter', `:columns', `:sort', and
                 `:rows'.
  :highlight     The highlight rules, each a property list of `:scope'
                 (`row', `cell', or `column'), `:column', `:face', and
                 one of `:test', `:value', and `:built-in'.  Every rule
                 that matches contributes its face.
  :read-only     Non-nil when the table refuses modification.
  :export-file   The default destination of an export.
  :header-function
                 A function of no arguments whose string result heads
                 the form of a row.
  :backend       The database backend, `sqlite' by default.
  :connection    The connection parameters of a server backend.

A schema that declares `:join' or `:pivot' in place of `:columns'
derives its columns from that specification and is read-only.

The properties of a column are those of `tabularium-column-keywords'.
Every property is described in full in the manual; see Info node
`(tabularium) Schema Properties'."
  (declare (indent 1))
  ;; A sort by one column may be written as its one pair, as a view's
  ;; `:sort' may; it is kept as the list it stands for.
  (let ((sort (plist-get args :default-sort)))
    (when (and (consp sort) (car sort) (symbolp (car sort))
               (memq (cdr sort) '(asc desc)))
      (setq args (plist-put (copy-sequence args) :default-sort (list sort)))))
  ;; A foreign key over several columns is checked here, where it is
  ;; declared, so that reloading an edited schema reaches it.
  (tabularium-schema--check-fks-later args)
  ;; A join describes its columns in its `:join' spec.  Derived here,
  ;; so that the checks below see a schema with columns and a primary
  ;; key.
  (when (and (plist-get args :join) (not (plist-get args :columns)))
    (setq args (plist-put (copy-sequence args) :columns
                          (tabularium--join-columns (plist-get args :join)))))
  ;; A pivot derives its columns as a join does, and always: the spec
  ;; decides which exist, and written columns keep only how they look.
  (when (plist-get args :pivot)
    (setq args (plist-put (copy-sequence args) :columns
                          (tabularium--pivot-columns (plist-get args :pivot)
                                                     (plist-get args :columns)))))
  ;; Checked where they are declared, and against the columns a join or a
  ;; pivot derives.
  (tabularium-schema--check-ordering name args)
  (tabularium-schema--check-display-column name args)
  (tabularium-schema--check-indices name args)
  (tabularium-schema--check-highlight-keys name args)
  (tabularium-schema--check-scopes name args)
  (tabularium-schema--check-columns name args)
  ;; A formula is compiled with the formulae of the columns it reads,
  ;; which a schema declared again may change.
  (clrhash tabularium--computed-cache)
  ;; Recorded when a file is loaded on purpose, since a file that
  ;; redefines schemata already loaded adds none to the list.
  (when (listp tabularium--declared-by-file)
    (cl-pushnew name tabularium--declared-by-file :test #'equal))
  (let* ((columns (plist-get args :columns))
         (has-primary (cl-find-if (lambda (f) (plist-get f :pk)) columns))
         (ids (mapcar (lambda (f) (plist-get f :name)) columns))
         (dupes (let (seen out)
                  (dolist (id ids)
                    (if (memq id seen) (cl-pushnew id out) (push id seen)))
                  (nreverse out))))
    ;; No two columns may share a :name, which SQLite would refuse.
    ;; Said here, so that the error names the file and the columns.
    (when dupes
      (error "Schema `%s': duplicate column name%s %s.  \
Each column needs a distinct :name; rename the later ones (dose, dose_2, ...) \
in the schema file and in the database, or delete both and re-import"
             name (if (= 1 (length dupes)) "" "s")
             (mapconcat #'symbol-name dupes ", ")))
    (unless has-primary
      (error "Schema `%s' needs a column marked `:pk t'" name))
    (let ((existing (assoc name tabularium-schemata)))
      (if existing
          (setcdr existing args)
        ;; Appended, not pushed: `tabularium-schemata' is read in
        ;; order wherever tables are listed or stepped through.
        (setq tabularium-schemata
              (append tabularium-schemata (list (cons name args))))))
    ;; Compared with its database the next time that is open: a schema
    ;; edited by hand declares what the table may not have yet.
    (cl-pushnew name tabularium--unreconciled-schemata :test #'equal)
    ;; Remember where this came from, so that `tabularium-schema-edit'
    ;; finds it: `load-file-name' covers a load, `buffer-file-name'
    ;; `eval-buffer'.
    (when-let* ((src (or load-file-name buffer-file-name)))
      (puthash name (cons (expand-file-name src)
                          (gethash name tabularium--schema-source-files))
               tabularium--schema-source-files))
    name))

;;;###autoload (autoload 'tabularium-define-table-order "tabularium")
(defun tabularium-define-table-order (&rest names)
  "Set the order in which the tables NAMES are offered.

NAMES are tables of one database, in the order in which they should be
stepped through with `tabularium-table-next' and offered by
`tabularium-table-switch'.  The first is also the
table the database opens on.  A table not named keeps its declared
place, after those that are.

Written in a schema file, below the schemata it names:

  (tabularium-define-table-order \"cases\" \"procedures\" \"catalog\")

The database is read from those schemata rather than named again, so
moving it, which rewrites every `:file', moves this with it.  What it
writes is `tabularium-table-order', which can also be set directly."
  (let ((missing (seq-remove #'tabularium--get-schema names)))
    ;; Refused, unless some are known and a schema file is being
    ;; loaded: then it is a table deleted from the file and not from
    ;; its order.
    (when (and missing
               (not (and load-file-name
                         (seq-filter #'tabularium--get-schema names))))
      (user-error "No schema named %s.  Order the tables below the schemata that declare them"
                  (mapconcat (lambda (n) (format-message "`%s'" n)) missing ", ")))
    (when missing
      (message "Table order: %s %s not declared; left out"
               (tabularium-schema--quoted-names missing)
               (if (cdr missing) "are" "is"))
      (setq names (seq-filter #'tabularium--get-schema names)))
    (let ((files (delete-dups
                  (delq nil (mapcar (lambda (n)
                                      (plist-get (tabularium--get-schema n) :file))
                                    names)))))
      (cond
       ((null files)
        (user-error "`%s' names no database file" (car names)))
       ((cdr files)
        (user-error "An order belongs to one database; these name %d"
                    (length files))))
      (let ((file (car files)))
        (setq tabularium-table-order
              (cons (cons file names)
                    ;; Whatever row this database had goes, however its
                    ;; path was spelled: reloading a schema file should
                    ;; leave one row for it, not one per spelling.
                    (cl-remove-if
                     (lambda (e)
                       (equal (file-truename (expand-file-name (car e)))
                              (file-truename file)))
                     tabularium-table-order)))
        names))))

;;; ** 1.3 Schema Properties

(defun tabularium--get-schema (name)
  "Get schema plist for NAME."
  (cdr (assoc name tabularium-schemata)))

(defun tabularium--current-schema ()
  "Get the current schema plist."
  (or (and tabularium--buffer-table
           (tabularium--get-schema tabularium--buffer-table))
      (and tabularium--open-table
           (tabularium--get-schema tabularium--open-table))
      (user-error "No schema selected.  Use `tabularium-database-open' first")))

(defun tabularium--next-free-name (base takenp)
  "Return BASE, or the first BASE_2, BASE_3 ... for which TAKENP is nil.

One convention for every duplicate: tables, columns, databases, and
schema names all suffix `_2' upward.  The package used four---`_1',
`_copy', `_copy1', `-copy'---so a name's history was legible
only to someone who knew which command had made it, and
`foo_copy_copy' was a real outcome.  Numbers say how many without
saying anything else.

TAKENP is called with a candidate string and returns non-nil when it
is already in use.

A BASE that is itself a numbered name, BASE_2 of a BASE that is taken,
is numbered on from the family rather than suffixed again: a copy of
a copy is BASE_3, not BASE_2_2.  A name that merely ends in a number,
with no such family, keeps it."
  (let* ((numbered (string-match "\\`\\(.+\\)_\\([0-9]+\\)\\'" base))
         (stem (and numbered (match-string 1 base)))
         (n (and numbered (string-to-number (match-string 2 base)))))
    (when (and stem (>= n 2) (funcall takenp stem))
      (setq base stem)))
  (if (not (funcall takenp base))
      base
    (let ((n 2))
      (while (funcall takenp (format "%s_%d" base n))
        (setq n (1+ n)))
      (format "%s_%d" base n))))

(defun tabularium--scoped-schema-name (name file)
  "Return NAME, suffixed only if FILE already has a table called that.
The user-facing scope is one database; the internal key is the whole
package, and `tabularium--unique-schema-name' makes that one."
  (let ((taken (delq nil
                     (mapcar #'tabularium-table-label
                             (tabularium--registry-schemata-for-file file)))))
    (tabularium--next-free-name name (lambda (c) (member c taken)))))

(defun tabularium--slugify (name)
  "Return NAME as a filename stem: lowercase, words joined by hyphens."
  (let ((s (downcase (string-trim (format "%s" name)))))
    (setq s (replace-regexp-in-string "[^a-z0-9]+" "-" s))
    (replace-regexp-in-string "\\`-\\|-\\'" "" s)))

(defun tabularium-schema-table (&optional schema)
  "Return the SQL relation name backing SCHEMA, the current one by default.
`:table' is optional.  Without it the schema's own name is used,
slugged---a relation and the schema describing it are usually called
the same thing, and writing both was saying it twice.  The property
still matters when they differ, which they do whenever a key had to be
uniquified: two databases cannot both hold a schema called `patients',
so the second is keyed `patients_2' while its relation is still
`patients'.

`tabularium-table-name' remains the last fallback, for a schema written
before a file could hold more than one table.  A database whose rows
are in a relation of that name and not of the schema's is adopted at
connect rather than left looking empty.

SCHEMA is a schema plist or a schema name."
  (let* ((plist (cond
                 ((stringp schema) (tabularium--get-schema schema))
                 (schema schema)
                 (t (ignore-errors (tabularium--current-schema)))))
         ;; The name behind that plist, since callers pass either and
         ;; a plist does not carry its own name.
         (name (cond ((stringp schema) schema)
                     (schema (car (rassq plist tabularium-schemata)))
                     (t (ignore-errors (tabularium--current-table))))))
    (or (and plist (plist-get plist :table))
        ;; Then the schema's own name, made safe for SQL, not slugified:
        ;; hyphens suit a label, not an identifier.
        (and name (let ((slug (tabularium--import-sanitize-column-name name 0)))
                    (and slug (not (string-empty-p slug)) slug)))
        ;; And only then the old default, for a schema written before
        ;; there was more than one table in a file.
        tabularium-table-name)))

(defun tabularium--current-table ()
  "Return the internal name of the current table, or nil.
That of the table of a view or form in its buffer, and otherwise that
of the open table."
  (or tabularium--buffer-table
      tabularium--open-table))

(defun tabularium--database-file ()
  "Get the database file path from current schema."
  (when-let* ((file (plist-get (tabularium--current-schema) :file)))
    (expand-file-name file)))

(defun tabularium--schema-columns ()
  "Get the column definitions from current schema."
  (plist-get (tabularium--current-schema) :columns))

(defun tabularium--schema-views ()
  "Get the saved views from current schema."
  (plist-get (tabularium--current-schema) :views))

(defun tabularium--schema-default-view ()
  "Get the default view from current schema, if any."
  (cl-find-if (lambda (v) (plist-get v :default))
              (tabularium--schema-views)))

(defun tabularium--schema-default-sort ()
  "Get the default sort from current schema.
Returns `asc' (the default), `desc', or a list of (COLUMN . DIRECTION)
pairs."
  (or (plist-get (tabularium--current-schema) :default-sort)
      'asc))

(defun tabularium-schema--plist (&optional schema)
  "Return SCHEMA as a plist.
SCHEMA is a plist, returned as it is, or the name of a schema; nil
means the current schema."
  (cond ((stringp schema) (tabularium--get-schema schema))
        (schema schema)
        (t (ignore-errors (tabularium--current-schema)))))

(defun tabularium--schema-order-column (&optional schema)
  "Return the column by which SCHEMA's rows are ordered by hand, or nil.
SCHEMA is a schema name or plist, the current schema by default."
  (plist-get (tabularium-schema--plist schema) :order-column))

(defun tabularium--order-group-columns (&optional schema)
  "Return the columns within whose values SCHEMA's rows are ordered by hand.
Those `:order-within' names, as a list; nil when the rows are ordered
by hand as a whole, or not by hand.  SCHEMA is a schema name or plist,
the current schema by default."
  (let ((plist (tabularium-schema--plist schema)))
    (and (plist-get plist :order-column)
         (tabularium--as-list (plist-get plist :order-within)))))

(defun tabularium-schema--made-key-p (column)
  "Return non-nil when COLUMN is a key Tabularium made for its table.
One marked `:auto-primary', as the wizard, an import, and shorthand
mark the key they add to a table that declares none."
  (and (plist-get column :pk) (plist-get column :auto-primary)))

(defun tabularium--auxiliary-column-p (column &optional schema)
  "Return non-nil when COLUMN is an auxiliary column of SCHEMA.
An auxiliary column serves the others, as a key, an order column, or
a foreign key shown through its parent's columns do, and a view of
SCHEMA hides it until it is shown.  A column declared `:aux' is
one.  So is a key Tabularium made, which declares nothing either way:
it identifies rows and counts nothing, so its gaps would read as
missing rows.  It is not one when another table refers to this one,
since the rows of that table show its numbers.  So is the order
column of a table ordered by hand, which declares nothing either way:
its numbers only place the rows, which the view shows in their order.
SCHEMA is a schema name, the current schema by default."
  (if (plist-member column :aux)
      (plist-get column :aux)
    (or (and (tabularium-schema--made-key-p column)
             (not (tabularium-child-tables
                   (or schema (tabularium--current-table)))))
        (let ((order (ignore-errors (tabularium--schema-order-column schema))))
          (and order (eq (plist-get column :name) order))))))

(defun tabularium--schema-ordinal (&optional schema)
  "Return the label of SCHEMA's display ordinal, or nil when it has none.
SCHEMA is a schema name or plist, the current schema by default.  A
table whose key Tabularium made has the ordinal `#' unless it declares
`:ordinal', nil included: a number that counts the rows shown, where
the key counts nothing."
  (let* ((plist (tabularium-schema--plist schema))
         (ordinal (plist-get plist :ordinal)))
    (cond ((stringp ordinal) ordinal)
          (ordinal "#")
          ((plist-member plist :ordinal) nil)
          ((cl-some #'tabularium-schema--made-key-p (plist-get plist :columns)) "#"))))

(defun tabularium--default-sort-keys ()
  "Return the current schema's default sort, as (COLUMN . DIRECTION) pairs.
A list in `:default-sort' is the sort.  The symbol forms sort by the
primary key alone, in the direction `tabularium--sort-ascending' holds;
so does a schema that declares no sort, unless it is ordered by hand,
when it sorts by the columns it orders within, then by its order
column."
  (let ((declared (plist-get (tabularium--current-schema) :default-sort))
        (order (tabularium--schema-order-column)))
    (cond ((consp declared) (copy-sequence declared))
          ((and order (null declared))
           (append (mapcar (lambda (g) (cons g 'asc)) (tabularium--order-group-columns))
                   (list (cons order 'asc))))
          (t (list (cons (tabularium--primary-key-name)
                         (if tabularium--sort-ascending 'asc 'desc)))))))

(defun tabularium--effective-sort-keys ()
  "Return the sort in force, as (COLUMN . DIRECTION) pairs.
The interactive sort when there is one, the schema's default otherwise.
The primary key comes last when neither names it: rows that tie on every
other key then keep one order from one refresh to the next."
  (let ((keys (or tabularium--sort-columns (tabularium--default-sort-keys)))
        (key (tabularium--primary-key-name)))
    (if (assq key keys)
        keys
      (append keys (list (cons key 'asc))))))

(defun tabularium--schema-quick-columns ()
  "Get the quick entry columns, or all columns if not specified."
  (or (plist-get (tabularium--current-schema) :quick-entry-columns)
      (mapcar (lambda (f) (plist-get f :name)) (tabularium--schema-columns))))

(defun tabularium-schema-read-only-p (&optional schema)
  "Return non-nil when SCHEMA's relation cannot be written to.
True when the schema declares `:read-only t', which is useful for an
archived database, and true when the relation it names is a view
rather than a table.

A view reads like a table through every query this package builds---
sort, filter, highlight, aggregate, export all work on it unchanged---
and refuses every insert.  Naming that up front turns a backend error
into a command that is simply not offered."
  (let ((plist (cond
                ((stringp schema) (tabularium--get-schema schema))
                (schema schema)
                (t (ignore-errors (tabularium--current-schema))))))
    (or (and plist (plist-get plist :read-only))
        (and tabularium--db
             (not (tabularium-db-relation-writable-p
                   tabularium--db
                   (oref tabularium--db connection)
                   (tabularium-schema-table plist)))))))

;;; ** 1.4 Columns

(defun tabularium--column-by-name (name)
  "Get column definition for NAME."
  (cl-find-if (lambda (f) (eq (plist-get f :name) name))
              (tabularium--schema-columns)))

(defun tabularium--column-label (column)
  "Return the name by which a message refers to COLUMN, a string.
COLUMN is a column of the open table, as its name, a symbol or a
string, or as its property list.  The name is the column's label, or
its internal name when it declares none, as the form shows it, or when
no table is open to look it up in."
  (let* ((name (if (consp column) (plist-get column :name) column))
         (plist (if (consp column)
                    column
                  (ignore-errors
                    (tabularium--column-by-name
                     (if (stringp name) (intern name) name))))))
    (or (plist-get plist :label) (format "%s" name))))

(defun tabularium--column-label-in (schema-name column)
  "Return the label of COLUMN, a symbol, in the table SCHEMA-NAME.
As `tabularium--column-label', for a table that need not be open."
  (let ((plist (cl-find column (plist-get (tabularium--get-schema schema-name) :columns)
                        :key (lambda (c) (plist-get c :name)))))
    (or (plist-get plist :label) (format "%s" column))))

(defun tabularium--stored-column-names ()
  "Return name strings for all non-computed columns."
  (mapcar (lambda (f) (symbol-name (plist-get f :name)))
          (cl-remove-if #'tabularium--computed-column-p
                        (tabularium--schema-columns))))

(defun tabularium--stored-column-names-as-symbols ()
  "Return symbols for all non-computed columns.
The symbol form is what a row alist is keyed by, so it is what a
cross-database paste has to match against."
  (mapcar (lambda (f) (plist-get f :name))
          (cl-remove-if #'tabularium--computed-column-p
                        (tabularium--schema-columns))))

(defun tabularium--filterable-column-names ()
  "Return name strings for columns usable in a SQL clause.
Stored columns plus computed columns whose `:computed' is a SQL
expression---those can be filtered and sorted by substituting the
expression.  Columns computed in Emacs Lisp have no SQL form and are
omitted."
  (mapcar (lambda (f) (symbol-name (plist-get f :name)))
          (cl-remove-if
           (lambda (f)
             (and (tabularium--computed-column-p f)
                  (not (tabularium--computed-sql-expression f))))
           (tabularium--schema-columns))))

(defun tabularium--numeric-column-p (column)
  "Return non-nil when the values of COLUMN, a column plist, are numbers.
A computed column counts too.  Its `:type' is often left undeclared,
since the value comes from an expression rather than a column
definition, so an undeclared computed column is offered rather than
hidden---statistics over it drop whatever turns out not to be a
number, which is the same thing they do for a mixed stored column."
  (let ((type (plist-get column :type)))
    (or (memq type '(integer number))
        (and (tabularium--computed-column-p column)
             (not (memq type '(text date time datetime choice boolean)))))))

(defun tabularium--table-column-names ()
  "Return the column names the open table actually has.
Nil when no database is open.  Asked of SQLite rather than read from
the schema, since the two disagree exactly when it matters: after a
column is renamed or deleted, the schema forgets the old name while a
formula written against it does not."
  (when (and (bound-and-true-p tabularium--db) (tabularium-schema-table))
    (ignore-errors
      (mapcar (lambda (row) (format "%s" (nth 1 row)))
              (tabularium-db-query
               tabularium--db
               (format "PRAGMA table_info(%s)"
                       (tabularium-db-sql-name (tabularium-schema-table))))))))

(defun tabularium--column-sql-ref (column)
  "Return the SQL reference for COLUMN, a column-name string or symbol.
A stored column resolves to its name quoted and a SQL-expression
computed column to that expression in parentheses, so both can be used
in WHERE and ORDER BY clauses.  Returns nil for a column computed in
Emacs Lisp, which exists only as a NULL placeholder in the query and
therefore cannot be filtered or sorted by the database."
  (let* ((sym (if (stringp column) (intern column) column))
         ;; SQL-building callers may run without a current schema, so the
         ;; column is then taken as a plain name.
         (plist (ignore-errors (tabularium--column-by-name sym))))
    (cond
     ((null plist) (tabularium-db-sql-name (format "%s" column)))
     ((not (tabularium--computed-column-p plist))
      ;; A stored column the table does not have cannot be sorted or
      ;; filtered by, so the clause is dropped rather than the query
      ;; refused.
      (let ((known (tabularium--table-column-names)))
        (if (and known (not (member (symbol-name sym) known)))
            nil
          (tabularium-db-sql-name sym))))
     ((tabularium--computed-sql-expression plist)
      (format "(%s)" (tabularium--computed-sql-expression plist)))
     (t nil))))

(defun tabularium--relation-column-names (table)
  "Return the column names TABLE actually has, as strings."
  (or (ignore-errors
        (mapcar (lambda (r) (format "%s" (nth 1 r)))
                (tabularium-db-query
                 tabularium--db
                 (format "PRAGMA table_info(%s)" (tabularium-db-sql-name table)))))
      '()))

(defun tabularium--column-accepts-value-p (column-name value)
  "Return non-nil if COLUMN-NAME's schema permits VALUE.
Choice columns with a `:choice' list reject values not in that list
\(empty values are always allowed).  An assigned key accepts none: it
does not change.  Other types accept any value."
  (let* ((columns (tabularium--schema-columns))
         (column (cl-find-if
                  (lambda (f) (string= (symbol-name (plist-get f :name))
                                       (if (symbolp column-name)
                                           (symbol-name column-name)
                                         column-name)))
                  columns))
         (choices (and column (plist-get column :choice)))
         (val (format "%s" (or value ""))))
    (and (not (tabularium--fixed-key-p (plist-get column :name)))
         (or (null choices)
             (string-empty-p val)
             (member val choices)))))

(defun tabularium--columns-accepting-value (column-names value)
  "Filter COLUMN-NAMES to those whose schema permits VALUE.
Returns a cons (ACCEPTED . REJECTED) where ACCEPTED is the filtered
list of column names safe to operate on, and REJECTED is the list of
column names rejected because VALUE is not a valid choice."
  (let ((accepted nil)
        (rejected nil))
    (dolist (name column-names)
      (if (tabularium--column-accepts-value-p name value)
          (push name accepted)
        (push name rejected)))
    (cons (nreverse accepted) (nreverse rejected))))

(defun tabularium--column-choices (column-name)
  "Return the `:choice' list for COLUMN-NAME, or nil if unconstrained."
  (let* ((columns (tabularium--schema-columns))
         (column (cl-find-if
                  (lambda (f) (string= (symbol-name (plist-get f :name))
                                       (if (symbolp column-name)
                                           (symbol-name column-name)
                                         column-name)))
                  columns)))
    (and column (plist-get column :choice))))

(defun tabularium--hidden-made-key-p (name)
  "Return non-nil when the column NAME is a key Tabularium made, hidden.
A prompt that offered such a key would name a column the view does not
show and the user never declared; once it is shown, as the auxiliary
columns are by \\[tabularium-view-toggle-auxiliary-columns], it is offered."
  (and (memq (intern name) tabularium--hidden-columns)
       (tabularium-schema--made-key-p
        (tabularium--column-by-name (intern name)))))

(defun tabularium--column-crm (&optional include-computed prompt)
  "Prompt for column selection using `completing-read-multiple'.
Returns a list of column name strings, or nil meaning all columns.
The `<<ALL>>' sentinel (or an empty answer) means every column;
double angle brackets mark it as a sentinel distinct from any real
column name.

With INCLUDE-COMPUTED non-nil the candidate list also offers
computed columns (highlight rules can target computed columns;
filters and marks cannot, since there is no stored column to
query).  PROMPT overrides the default minibuffer prompt."
  (let* ((all-columns
          (cl-remove-if
           #'tabularium--hidden-made-key-p
           (cond
            ;; `sql': every column usable in a filter.  Elisp-computed
            ;; columns qualify too---they are filtered in Emacs after the
            ;; fetch.
            ((eq include-computed 'sql)
             (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                     (tabularium--schema-columns)))
            (include-computed
             (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                     (tabularium--schema-columns)))
            (t (tabularium--stored-column-names)))))
         (candidates (cons "<<ALL>>" all-columns))
         (selected (tabularium--complete-columns
                    (or prompt "Columns [<<ALL>>, or comma-separated]: ")
                    candidates nil t nil nil "<<ALL>>")))
    (if (or (null selected)
            (member "<<ALL>>" selected))
        nil
      selected)))

;;; ** 1.5 Dependents of a Column

(defun tabularium-schema--derived-sources (schema)
  "Return the schemata on which the join or pivot SCHEMA draws, by name."
  (let ((plist (if (stringp schema) (tabularium--get-schema schema) schema)))
    (cond ((plist-get plist :join)
           (delq nil (mapcar (lambda (e) (and (consp e) (plist-get e :table)))
                             (plist-get plist :join))))
          ((plist-get plist :pivot)
           (let ((source (plist-get (plist-get plist :pivot) :source)))
             (and (stringp source) (list source)))))))

(defun tabularium-schema--derived-reads (schema source)
  "Return the columns of SOURCE on which the join or pivot SCHEMA draws."
  (let ((plist (if (stringp schema) (tabularium--get-schema schema) schema)))
    (cond
     ((plist-get plist :join)
      (let* ((spec (plist-get plist :join))
             (base (plist-get (car spec) :table))
             (out '()))
        (dolist (entry spec)
          (let ((on (plist-get entry :on)))
            (when (equal (plist-get entry :table) source)
              (setq out (append (plist-get entry :columns)
                                (and (consp on) (list (car on)))
                                out)))
            ;; The base's own side of every later entry's pairing.
            (when (and (equal base source) (consp on))
              (push (cadr on) out))))
        (delete-dups out)))
     ((plist-get plist :pivot)
      (let ((spec (plist-get plist :pivot)))
        (and (equal (plist-get spec :source) source)
             (tabularium--pivot-read-columns spec)))))))

(defun tabularium--derived-dependents (name &optional column)
  "Return the joins and pivots reading NAME, or only those reading its COLUMN."
  (let ((out '()))
    (dolist (row tabularium-schemata)
      (when (and (not (equal (car row) name))
                 (tabularium-derived-p (cdr row))
                 (member name (tabularium-schema--derived-sources (cdr row)))
                 (or (null column)
                     (memq column (tabularium-schema--derived-reads (cdr row) name))))
        (push (car row) out)))
    (nreverse out)))

(defun tabularium--derived-closure (name)
  "Return NAME and every schema on which it draws, through joins and pivots."
  (let ((seen '())
        (todo (list name)))
    (while todo
      (let ((n (pop todo)))
        (unless (member n seen)
          (push n seen)
          (setq todo (append (tabularium-schema--derived-sources n) todo)))))
    seen))

(defun tabularium-schema--derived-depth (name)
  "Return how many joins and pivots deep NAME is built on its tables.
A pivot over a join is two deep, and is rebuilt after the join it reads."
  (let ((depth 0)
        (seen '())
        (level (list name)))
    (while (setq level (cl-remove-if
                        (lambda (n) (member n seen))
                        (cl-mapcan (lambda (n)
                                     (copy-sequence (tabularium-schema--derived-sources n)))
                                   level)))
      (setq seen (append level seen))
      (cl-incf depth))
    depth))

(defun tabularium-schema--quoted-names (names)
  "Return the schemata NAMES as a series of quoted display names.
Three at most, then a count of the rest, as everywhere else."
  (tabularium--and-list
   (tabularium--first-three
    (mapcar (lambda (n) (format-message "`%s'" (tabularium-table-label n)))
            names))))

(defun tabularium--refuse-derived-reads (columns)
  "Signal when a join or pivot draws on any of COLUMNS of the open table.

A view reading a column that is gone fails when it is next read, and
names the view rather than the column.  Refused rather than asked:
what mends it is editing or deleting the join or pivot, and which of
those is not something to decide on its behalf."
  (let* ((me (tabularium--current-table))
         (read (cl-remove-if-not (lambda (c) (tabularium--derived-dependents me c))
                                 columns))
         (readers (delete-dups
                   (cl-mapcan (lambda (c)
                                (copy-sequence (tabularium--derived-dependents me c)))
                              read))))
    (when readers
      (user-error "%s %s read by %s; edit or delete %s first"
                  (tabularium--and-list
                   (mapcar (lambda (c) (format-message "`%s'" c)) read))
                  (if (cdr read) "are" "is")
                  (tabularium-schema--quoted-names readers)
                  (if (cdr readers) "them" "it")))))

(defun tabularium-schema--fk-readers (schema-name column)
  "Return the foreign keys that read COLUMN of schema SCHEMA-NAME, described.
A foreign key to SCHEMA-NAME reads the column it points at, the columns it
displays, and the parent side of its scope; a scoped foreign key of
SCHEMA-NAME itself reads the row's side of its scope."
  (let ((out '()))
    (dolist (row tabularium-schemata)
      (dolist (pair (tabularium-schema-fks (cdr row)))
        (let* ((fk (cdr pair))
               (display (plist-get fk :display))
               (shown (if (listp display) display (list display))))
          (when (or (and (equal (plist-get fk :schema) schema-name)
                         (or (tabularium-schema--fk-reads-column-p fk column)
                             (memq column shown)))
                    (and (equal (car row) schema-name)
                         (assq column (tabularium--fk-scope fk))))
            (push (format-message "the foreign key `%s' of `%s'"
                                  (tabularium--column-label-in (car row) (car pair))
                                  (tabularium-table-label (car row)))
                  out)))))
    (nreverse out)))

(defun tabularium--refuse-fk-reads (columns)
  "Signal when a foreign key refers to any of COLUMNS of the open table.
Refused rather than mended: what the foreign key should read instead is not
something to decide on its behalf."
  (let ((me (tabularium--current-table)))
    (dolist (c columns)
      (when-let* ((readers (tabularium-schema--fk-readers me c)))
        (user-error "`%s' is read by %s; change %s first"
                    (tabularium--column-label c) (tabularium--and-list readers)
                    (if (cdr readers) "them" "it"))))))

;;; ** 1.6 Renaming Columns

(defun tabularium-schema--rename-in-scope (scope old new side)
  "Return SCOPE with column OLD named NEW on its SIDE, `local' or `parent'.
A pair whose two sides come to share a name is written as that name."
  (mapcar (lambda (e)
            (let* ((pair (if (consp e) e (cons e e)))
                   (local (if (and (eq side 'local) (eq (car pair) old)) new (car pair)))
                   (parent (if (and (eq side 'parent) (eq (cdr pair) old)) new (cdr pair))))
              (if (eq local parent) local (cons local parent))))
          (if (and scope (symbolp scope)) (list scope) scope)))

(defun tabularium--rename-column-references (schema-name old new)
  "Make what names column OLD of schema SCHEMA-NAME name NEW instead.
The schema's default sort, its order column and the columns it orders
within, its display column, its indices of several columns, and the
row's side of the scopes of its foreign keys; and, in every foreign key
that refers to it, the column pointed at, the columns displayed, and the
parent's side of the scope.
Return the other schemata changed, whose files are then to be saved."
  (let* ((cell (assoc schema-name tabularium-schemata))
         (plist (copy-sequence (cdr cell)))
         (sort (plist-get plist :default-sort))
         (touched '()))
    (when (consp sort)
      (setq plist (plist-put plist :default-sort
                             (mapcar (lambda (k) (cons (if (eq (car k) old) new (car k))
                                                       (cdr k)))
                                     sort))))
    (when (eq (plist-get plist :order-column) old)
      (setq plist (plist-put plist :order-column new)))
    (when (eq (plist-get plist :display-column) old)
      (setq plist (plist-put plist :display-column new)))
    (when (plist-get plist :indices)
      (setq plist (plist-put plist :indices
                             (mapcar (lambda (entry)
                                       (mapcar (lambda (c) (if (eq c old) new c))
                                               (tabularium--as-list entry)))
                                     (plist-get plist :indices)))))
    (when (memq old (tabularium--as-list (plist-get plist :order-within)))
      (setq plist (plist-put plist :order-within
                             (mapcar (lambda (g) (if (eq g old) new g))
                                     (tabularium--as-list (plist-get plist :order-within))))))
    (setq plist
          (plist-put plist :columns
                     (mapcar (lambda (col)
                               (let ((fk (tabularium-column-fk col)))
                                 (if (and fk (plist-get fk :scope))
                                     (plist-put (copy-sequence col) :fk
                                                (plist-put (copy-sequence fk) :scope
                                                           (tabularium-schema--rename-in-scope
                                                            (plist-get fk :scope) old new 'local)))
                                   col)))
                             (plist-get plist :columns))))
    (setcdr cell plist)
    (dolist (row tabularium-schemata)
      (let ((changed nil))
        (setcdr row
                (plist-put
                 (copy-sequence (cdr row)) :columns
                 (mapcar
                  (lambda (col)
                    (let ((fk (tabularium-column-fk col)))
                      (if (not (and fk (equal (plist-get fk :schema) schema-name)))
                          col
                        (let* ((new-fk (copy-sequence fk))
                               (display (plist-get fk :display)))
                          (when (eq (plist-get fk :column) old)
                            (setq new-fk (plist-put new-fk :column new)))
                          (when display
                            (setq new-fk (plist-put new-fk :display
                                                    (if (listp display)
                                                        (mapcar (lambda (d) (if (eq d old) new d))
                                                                display)
                                                      (if (eq display old) new display)))))
                          (when (plist-get fk :scope)
                            (setq new-fk (plist-put new-fk :scope
                                                    (tabularium-schema--rename-in-scope
                                                     (plist-get fk :scope) old new 'parent))))
                          (unless (equal new-fk fk)
                            (setq changed t))
                          (plist-put (copy-sequence col) :fk new-fk)))))
                  (plist-get (cdr row) :columns))))
        (when (and changed (not (equal (car row) schema-name)))
          (push (car row) touched))))
    (nreverse touched)))

(defun tabularium-schema--sql-names-p (sql name)
  "Return non-nil when SQL names NAME as a whole identifier."
  (let ((case-fold-search t))
    (string-match-p (format "\\(?:\\`\\|[^[:alnum:]_]\\)%s\\(?:[^[:alnum:]_]\\|\\'\\)"
                            (regexp-quote name))
                    sql)))

;;;###autoload (autoload 'tabularium-view-column-rename "tabularium" nil t)
(defun tabularium-view-column-rename (old-name new-name)
  "Rename column OLD-NAME to NEW-NAME in the current schema.
Updates both the database column and the schema file.  Refuses to
rename the primary-key column (use `tabularium-database-create' to
restructure if needed).  Undoable.

This is a focused single-property variant of
`tabularium-view-column-edit'."
  (interactive
   (progn
     (tabularium--ensure-writable "rename a column")
     (let* ((columns (tabularium--schema-columns))
            (primary (tabularium--primary-key-name))
            (renamable (cl-remove-if
                        (lambda (f) (eq (plist-get f :name) primary))
                        columns))
            (choices (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                             renamable))
            (old (intern (tabularium--complete-column "Rename column: " choices nil t)))
            (_ (tabularium--refuse-derived-reads (list old)))
            (new (intern (read-string (tabularium--prompt "Rename `%s' to: "
                                                          (symbol-name old))))))
       (list old new))))
  (tabularium--ensure-writable "rename a column")
  (unless tabularium--open-table
    (user-error "No database open"))
  (when (eq old-name new-name)
    (user-error "Old and new names are identical"))
  (when (eq old-name (tabularium--primary-key-name))
    (user-error "Cannot rename the primary-key column"))
  (tabularium--refuse-derived-reads (list old-name))
  (when (tabularium--column-by-name new-name)
    (user-error "A column named `%s' already exists" new-name))
  ;; A copy of the column under the new name, since a rename touches only
  ;; :name.
  (let ((column (tabularium--column-by-name old-name)))
    (tabularium-view-column-edit
     (list (list :old-name old-name
                 :new-column (plist-put (copy-sequence column) :name new-name))))))

;;; * 2 Rebuilding Tables

(defun tabularium-schema--delete-dependent-views (table)
  "Delete every view that draws on TABLE, directly or through another view.

SQLite refuses the rename that ends a rebuild while any view names the
table being replaced, and the error named the view rather than saying
a rebuild had been blocked by one.  The views a view reads matter as
much: once a join over TABLE is gone, a pivot over the join names a
relation that no longer exists, and the rename is refused on its
account instead.

Return what was deleted, as (NAME . SQL) pairs in the order of
deletion, so a view written by hand can be put back as it was written."
  (let ((views (ignore-errors
                 (tabularium-db-query
                  tabularium--db
                  "SELECT name, sql FROM sqlite_master WHERE type = 'view'")))
        (names (list (format "%s" table)))
        (dropped '())
        (more t))
    (while more
      (setq more nil)
      (dolist (row views)
        (let ((view (format "%s" (nth 0 row)))
              (sql (nth 1 row)))
          (when (and sql
                     (not (assoc view dropped))
                     (cl-some (lambda (n) (tabularium-schema--sql-names-p (format "%s" sql) n))
                              names))
            (ignore-errors
              (tabularium-db-execute
               tabularium--db (format "DROP VIEW IF EXISTS %s" (tabularium-db-sql-name view))))
            (push (cons view (format "%s" sql)) dropped)
            (push view names)
            (setq more t)))))
    (nreverse dropped)))

(defun tabularium-schema--rebuild-dependent-views (&optional dropped)
  "Recreate the views of every join and pivot in this database.

In the order they are built on one another, since a pivot over a join
reads the columns of the join to check itself.  A view in DROPPED that
no join or pivot declares was written by hand, and goes back as it was
written: it has no spec to be rebuilt from, and taking it down for a
rebuild must not amount to deleting it."
  (let* ((derived (cl-remove-if-not #'tabularium-derived-p
                                    (ignore-errors (tabularium-sibling-tables t))))
         (ordered (sort (copy-sequence derived)
                        (lambda (a b) (< (tabularium-schema--derived-depth a)
                                         (tabularium-schema--derived-depth b)))))
         (backed (mapcar #'tabularium-schema-table derived)))
    (dolist (n ordered)
      (ignore-errors
        (if (tabularium-join-p n)
            (tabularium--join-ensure-view n)
          (tabularium--pivot-ensure-view n))))
    (dolist (d dropped)
      (unless (member (car d) backed)
        (ignore-errors (tabularium-db-execute tabularium--db (cdr d)))))))

(defun tabularium-schema--rebuild-advice (message)
  "Return a line saying what to do about a rebuild MESSAGE, or nothing.

A constraint the existing rows already break is the common case, and
`UNIQUE constraint failed: cases_tabularium_rebuild.attending' names a
table the user never made and gives no hint that the rows are the
problem rather than the rebuild."
  (cond
   ((string-match-p "UNIQUE constraint" message)
    "Rows already share that value; the table cannot take the constraint until they differ")
   ((string-match-p "NOT NULL constraint" message)
    "Rows already leave that column empty; fill them or remove the requirement")
   ((string-match-p "FOREIGN KEY constraint" message)
    "Rows refer to a parent that is not there; `tabularium-table-check-integrity' finds them and `tabularium-table-repair-orphans' repairs them")
   (t "Nothing was changed")))

(defun tabularium-schema--rebuild-table-from-schema (&optional schema-name)
  "Rebuild SCHEMA-NAME's table so the file matches its schema.

SQLite adds constraints only at `CREATE TABLE'.  Adding a `:fk', a
`:required', or a `:unique' to a schema that already has a table did
nothing at all---the declaration was true in Emacs and absent from
the file, which made the whole foreign key feature usable on new databases
only.

The copy-and-swap that column deletion already used, generalized: a
new table is created from the *current* schema, the rows are copied
into whichever of its columns still exist, and the old one is
dropped.  Foreign keys are suspended for the swap, or the drop would
be refused by the children it is about to be replaced for.

Columns the schema no longer declares are dropped with their data;
columns it has gained arrive empty.  Returns the number of rows
carried over."
  (let* ((name (or schema-name (tabularium--current-table)))
         (plist (tabularium--get-schema name)))
    (unless plist
      (user-error "`%s' is not a table in this database" name))
    (when (tabularium-join-p plist)
      (user-error "`%s' is a join; its view is rebuilt on every connect"
                  (tabularium-table-label name)))
    (when (tabularium-pivot-p plist)
      (user-error "`%s' is a pivot; its view is rebuilt on every connect"
                  (tabularium-table-label name)))
    (tabularium--rebuild-relation name plist)))

(defun tabularium--rebuild-relation (name plist)
  "Rebuild the table of schema NAME to the columns and constraints of PLIST.

The copy and swap SQLite gives for any change `ALTER TABLE' cannot
make: a new table created from PLIST, the rows copied into whichever
of its columns the old one has, the old one dropped, and the new one
renamed into its place.  Its key, its foreign keys, and its constraints are
declared again rather than lost.

Foreign keys are suspended for the swap and put back as they were.  Left on,
the drop deletes every row of every table that cascades from this
one: SQLite empties a table before dropping it, and the cascade
follows.  Inside an open transaction the pragma that suspends them
does nothing, so a rebuild there is refused rather than risked.

Returns the number of rows carried over."
  (let* ((table (or (plist-get plist :table)
                    ;; By name: PLIST may be a changed copy of the schema,
                    ;; which the schema list does not hold, and a plist
                    ;; it does not hold names no relation of its own.
                    (tabularium-schema-table name)))
         (temp (format "%s_tabularium_rebuild" table))
         (wanted (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                         (cl-remove-if #'tabularium--computed-column-p
                                       (plist-get plist :columns))))
         (present (tabularium--relation-column-names table))
         (carried (cl-remove-if-not (lambda (c) (member c present)) wanted))
         (n 0))
    (unless carried
      (user-error "No column of `%s' survives the rebuild" name))
    (setq n (or (ignore-errors
                  (caar (tabularium-db-query
                         tabularium--db
                         (format "SELECT COUNT(*) FROM %s" (tabularium-db-sql-name table)))))
                0))
    (tabularium--with-deferred-fks
      (when (eql 1 (ignore-errors
                     (caar (tabularium-db-query tabularium--db
                                                "PRAGMA foreign_keys"))))
        (user-error "Cannot rebuild `%s' inside an open transaction; its foreign keys would cascade"
                    (tabularium-table-label name)))
      ;; A view naming this table refuses the rename that ends the swap.
      ;; Joins and pivots are rebuilt from their specs after it, and a
      ;; view written by hand goes back as it was written.
      (let ((dropped (tabularium-schema--delete-dependent-views table))
            (lost '()))
        (unwind-protect
            (condition-case err
                (tabularium-db-with-transaction tabularium--db
                  (let ((sequence (tabularium-schema--table-sequence table))
                        (objects (tabularium-schema--table-objects table)))
                    (tabularium-db-execute
                     tabularium--db (format "DROP TABLE IF EXISTS %s"
                                            (tabularium-db-sql-name temp)))
                    ;; Its choice columns admit what the rows hold, or
                    ;; the copy is refused for a choice since renamed.
                    (let ((tabularium--choices-kept
                           (tabularium-schema--choices-held-beyond table plist carried)))
                      (tabularium--create-table-named plist temp))
                    ;; `rowid' carried across explicitly: with a
                    ;; composite key it identifies rows, in the undo
                    ;; ring, the marks, and saved views.
                    (tabularium-db-execute
                     tabularium--db
                     (format "INSERT INTO %s (rowid, %s) SELECT rowid, %s FROM %s"
                             (tabularium-db-sql-name temp) (tabularium-db-sql-names carried)
                             (tabularium-db-sql-names carried) (tabularium-db-sql-name table)))
                    ;; And the keys given out, which the rows left do not
                    ;; show: the key of a deleted last row stays spent.
                    (tabularium-schema--set-table-sequence temp sequence)
                    (tabularium-db-execute
                     tabularium--db (format "DROP TABLE %s" (tabularium-db-sql-name table)))
                    (tabularium-db-execute
                     tabularium--db
                     (format "ALTER TABLE %s RENAME TO %s"
                             (tabularium-db-sql-name temp)
                             (tabularium-db-sql-name table)))
                    ;; The indices and triggers went with the table.  One
                    ;; on a column the rebuild drops cannot come back.
                    (setq lost (tabularium-schema--restore-table-objects objects))
                    ;; Those Tabularium makes are made again from the
                    ;; schema, at once.
                    (clrhash tabularium--indexed-tables)
                    (tabularium--ensure-indices)))
              (error
               ;; The half-built table goes, or the next attempt meets it
               ;; still there and blames itself.
               (ignore-errors
                 (tabularium-db-execute
                  tabularium--db (format "DROP TABLE IF EXISTS %s"
                                         (tabularium-db-sql-name temp))))
               (user-error
                "Rebuild refused.  %s  %s"
                (error-message-string err)
                (tabularium-schema--rebuild-advice (error-message-string err)))))
          (tabularium-schema--rebuild-dependent-views dropped))
        (when lost
          (message "Not restored after rebuilding `%s': %s"
                   (tabularium-table-label name)
                   (mapconcat #'car lost ", ")))))
    (tabularium--invalidate-cache)
    n))

(defun tabularium-schema--choices-held-beyond (table plist carried)
  "Return the values of TABLE in PLIST's choice columns beyond their choices.
As the alist `tabularium--choices-kept' takes.  CARRIED names, as
strings, the columns of TABLE the rebuild copies; a column it does not
copy holds nothing to keep."
  (delq nil
        (mapcar
         (lambda (column)
           (let ((name (symbol-name (plist-get column :name)))
                 (check (let ((tabularium--choices-kept nil))
                          (tabularium--choice-check column))))
             (when (and check (member name carried))
               (let ((values (mapcar #'car
                                     (tabularium-db-query
                                      tabularium--db
                                      (format "SELECT DISTINCT %s FROM %s WHERE %s IS NOT NULL AND NOT (%s)"
                                              (tabularium-db-sql-name name)
                                              (tabularium-db-sql-name table)
                                              (tabularium-db-sql-name name) check)))))
                 (and values (cons (plist-get column :name) values))))))
         (plist-get plist :columns))))

(defun tabularium--sync-choice-checks (name)
  "Rebuild table NAME when it refuses choices its schema declares.
A choice added to the schema of a table already made, or a column that
is no longer a `choice' column, is refused by the check the table was
made with, which SQLite cannot change in place: the form offers the
value, and the database refuses it.  Rebuilt from the schema, the
table takes the new check with every row, since nothing it holds is
lost.  A table that also holds columns its schema no longer declares
would lose them, so it is left as it is, and
`tabularium-table-rebuild' named to rebuild it.  Return non-nil when
NAME was rebuilt."
  (when-let* ((stale (tabularium--stale-choice-columns name)))
    (let* ((plist (tabularium--get-schema name))
           (named (mapconcat (lambda (c) (format-message "`%s'" (plist-get c :name)))
                             stale ", "))
           (undeclared (cl-set-difference
                        (tabularium--relation-columns (tabularium-schema-table name))
                        (tabularium--stored-names plist)
                        :test #'equal)))
      (if undeclared
          (progn
            (message "`%s' refuses the new choices of %s; `tabularium-table-rebuild' admits them, deleting %s, which the schema no longer declares"
                     (tabularium-table-label name) named
                     (mapconcat (lambda (c) (format-message "`%s'" c)) undeclared ", "))
            nil)
        (tabularium--rebuild-relation name plist)
        (message "Rebuilt `%s' for the choices of %s"
                 (tabularium-table-label name) named)
        t))))

(defun tabularium-schema--table-sequence (table)
  "Return the largest key TABLE has given out, as `AUTOINCREMENT' records it.
Nil when TABLE keeps no such record."
  (ignore-errors
    (tabularium-db-query-scalar
     tabularium--db "SELECT seq FROM sqlite_sequence WHERE name = ?" (list table))))

(defun tabularium-schema--set-table-sequence (table sequence)
  "Record that TABLE gave out keys up to SEQUENCE, unless it has given more.
For a table rebuilt by copying its rows, which records only the largest
key it copied: the key of a deleted last row would be given out again."
  (when (numberp sequence)
    (ignore-errors
      (if (tabularium-db-query
           tabularium--db "SELECT 1 FROM sqlite_sequence WHERE name = ?" (list table))
          (tabularium-db-execute
           tabularium--db
           "UPDATE sqlite_sequence SET seq = MAX(seq, ?) WHERE name = ?"
           (list sequence table))
        (tabularium-db-execute
         tabularium--db "INSERT INTO sqlite_sequence (name, seq) VALUES (?, ?)"
         (list table sequence))))))

(defun tabularium-schema--table-objects (table)
  "Return TABLE's indices and triggers, as (NAME . SQL) pairs.
Those written with `CREATE INDEX' or `CREATE TRIGGER'; the indices
SQLite makes for a key or a `UNIQUE' column come back with the table.
The indices Tabularium makes are left out, and made again from the
schema; see `tabularium--ensure-indices'."
  (mapcar (lambda (r) (cons (format "%s" (nth 0 r)) (nth 1 r)))
          (tabularium-db-query
           tabularium--db
           "SELECT name, sql FROM sqlite_master
            WHERE tbl_name = ? AND type IN ('index', 'trigger') AND sql IS NOT NULL
              AND name NOT LIKE 'tabularium\\_fk\\_%' ESCAPE '\\'
              AND name NOT LIKE 'tabularium\\_ix\\_%' ESCAPE '\\'"
           (list table))))

(defun tabularium-schema--restore-table-objects (objects &optional strict)
  "Create OBJECTS again, the (NAME . SQL) pairs of a table's objects.
OBJECTS are as `tabularium-schema--table-objects' returns them.
Returns those that could not be made, as (NAME . MESSAGE) pairs.  With
STRICT, the first that cannot be made signals instead."
  (let ((lost '()))
    (dolist (object objects)
      (condition-case err
          (tabularium-db-execute tabularium--db (cdr object))
        (error
         (if strict
             (signal (car err) (cdr err))
           (push (cons (car object) (error-message-string err)) lost)))))
    (nreverse lost)))

;;;###autoload (autoload 'tabularium-table-rebuild "tabularium" nil t)
(defun tabularium-table-rebuild ()
  "Rebuild this table so the database matches its schema.

Constraints---`:fk', `:required', `:unique', the delete and update
policies---are added by SQLite only at `CREATE TABLE', so one
declared on an existing table takes effect here.  The cost is stated
first: a column the schema no longer declares loses its data, and a
rebuild cannot be undone."
  (interactive)
  (tabularium--ensure-db)
  (tabularium--ensure-writable "rebuild")
  (let* ((name (tabularium--current-table))
         (plist (tabularium--get-schema name))
         (table (tabularium-schema-table plist))
         (wanted (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                         (cl-remove-if #'tabularium--computed-column-p
                                       (plist-get plist :columns))))
         (present (tabularium--relation-column-names table))
         (losing (cl-remove-if (lambda (c) (member c wanted)) present))
         (gaining (cl-remove-if (lambda (c) (member c present)) wanted)))
    (unless (yes-or-no-p
             (tabularium--prompt
              "Rebuilding `%s' from its schema cannot be undone.%s%s  Proceed? "
              (tabularium-table-label name)
              (tabularium-schema--name-or-count losing "Deleting %s with %s data."
                                                "their" "its")
              (tabularium-schema--name-or-count gaining "Adding %s, empty." nil nil)))
      (user-error "Canceled"))
    (let ((n (tabularium-schema--rebuild-table-from-schema name)))
      (when (derived-mode-p 'tabularium-view-mode)
        (revert-buffer))
      (message "Rebuilt `%s'; %d row%s carried over"
               (tabularium-table-label name)
               n (if (= 1 n) "" "s")))))

(defun tabularium-schema--rebuild-table-deleting (col)
  "Rebuild the current table without its stored column COL.
COL is a symbol.  Reads the current schema, so call before removing
COL from it; computed columns have no place in the table and are left
out of the copy.

Rebuilt as `tabularium-table-rebuild' rebuilds, from the schema, so the
key, the foreign keys, and every constraint survive.  It was a `CREATE TABLE
... AS SELECT', which keeps none of them: the key went, so every foreign key to
the table failed from then on, and the drop that ended the swap ran with
foreign keys on and emptied every table that cascades from this one."
  (let ((plist (tabularium--current-schema)))
    (tabularium--rebuild-relation
     (tabularium--current-table)
     (plist-put (copy-sequence plist) :columns
                (cl-remove-if (lambda (c) (eq (plist-get c :name) col))
                              (plist-get plist :columns))))))

(defun tabularium--delete-column (name)
  "Delete column NAME of the open table, and return the operation to undo it.
A stored column leaves the table together with its values, which the
operation retains; a computed column occupies no place in the table,
which is then left untouched.  With the column, the schema loses every
reference to it: its key in the default sort, the order column, the
display column, its place among the columns within which the rows are
ordered, and each index of several columns that names it.  The schema
file is written.

The caller is responsible for the refusals and the confirmations that
precede a deletion, and for recording the operation returned.  A
deletion, a cut, and the undoing of an addition all pass through this
function, so that none leaves the schema naming a column that no longer
exists."
  (let* ((schema-name (tabularium--current-table))
         (columns (tabularium--schema-columns))
         (name-str (symbol-name name))
         (column-plist (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns))
         (position (cl-position column-plist columns :test #'equal))
         (computed-p (tabularium--computed-column-p column-plist))
         (primary-str (symbol-name (tabularium--primary-key-name)))
         (rows (unless computed-p
                 (tabularium-db-query
                  tabularium--db
                  (format "SELECT %s, %s FROM %s WHERE %s IS NOT NULL AND %s != ''"
                          (tabularium-db-sql-name primary-str)
                          (tabularium-db-sql-name name-str)
                          (tabularium-db-sql-name (tabularium-schema-table))
                          (tabularium-db-sql-name name-str)
                          (tabularium-db-sql-name name-str))
                  nil)))
         (col-data (mapcar (lambda (row) (cons (car row) (cadr row))) rows)))
    (unless computed-p
      (tabularium-schema--rebuild-table-deleting name))
    ;; The column goes, and with it any sort key, order or display column,
    ;; and grouping naming it.
    (let* ((schema (assoc schema-name tabularium-schemata))
           (plist (cdr schema))
           (props (list :default-sort (plist-get plist :default-sort)
                        :order-column (plist-get plist :order-column)
                        :order-within (plist-get plist :order-within)
                        :display-column (plist-get plist :display-column)
                        :indices (plist-get plist :indices)))
           (new-columns (cl-remove-if (lambda (f) (eq (plist-get f :name) name))
                                      (plist-get plist :columns)))
           (sort (plist-get plist :default-sort)))
      (setq plist (plist-put plist :columns new-columns))
      (when (consp sort)
        (setq plist (plist-put plist :default-sort
                               (cl-remove-if (lambda (k) (eq (car k) name)) sort))))
      (when (eq (plist-get plist :order-column) name)
        (setq plist (plist-put plist :order-column nil)))
      (when (eq (plist-get plist :display-column) name)
        (setq plist (plist-put plist :display-column nil)))
      ;; An index of several columns was declared for the rows looked
      ;; up by all of them, so one that loses a column goes whole.
      (when (plist-get plist :indices)
        (setq plist (plist-put plist :indices
                               (cl-remove-if (lambda (entry)
                                               (memq name (tabularium--as-list entry)))
                                             (plist-get plist :indices)))))
      (when (and (plist-get plist :order-within)
                 (or (null (plist-get plist :order-column))
                     (memq name (tabularium--as-list
                                 (plist-get plist :order-within)))))
        (setq plist (plist-put plist :order-within
                               (and (plist-get plist :order-column)
                                    (remq name (tabularium--as-list
                                                (plist-get plist :order-within)))))))
      (setf (cdr schema) plist)
      (tabularium--save-schema-to-file schema-name)
      (list :type 'delete-column :column name
            :column-plist column-plist :position position
            :data col-data :schema-props props))))

;;; ** 2.1 Keys That Never Repeat

(defvar tabularium-schema--keys-checked '()
  "Databases checked for tables that may give a deleted key to a new row.
By connection identifier, so each is checked once in a session.")

(defun tabularium-schema--tables-reusing-keys ()
  "Return the schemata of the open database whose tables may reuse a key.
Tables with an assigned key created before keys were kept from
repeating: SQLite gives the key of a deleted last row to the next row
inserted, unless the key is declared `AUTOINCREMENT'."
  (cl-remove-if-not
   (lambda (n)
     (let ((plist (tabularium--get-schema n)))
       (and plist
            (tabularium--assigned-key-p plist)
            (not (plist-get plist :read-only))
            (let ((table (tabularium-schema-table plist)))
              (and (tabularium-db-table-exists-p tabularium--db table)
                   (tabularium-db-reuses-keys-p tabularium--db table))))))
   (ignore-errors (tabularium-sibling-tables t))))

(defun tabularium--offer-key-rebuild ()
  "Offer, once a session, to rebuild the tables whose keys may repeat.
Asked of the open database the first time it is connected to, naming
the tables, and recommending a backup.  Declined, the tables are left
as they are, and the question is asked again in a later session.  A
table that cannot be rebuilt is left as it was and named in a warning,
and the others are rebuilt."
  (when (and tabularium--db
             (not tabularium--in-transaction)
             (not (member (tabularium-db-identifier tabularium--db)
                          tabularium-schema--keys-checked)))
    (push (tabularium-db-identifier tabularium--db) tabularium-schema--keys-checked)
    (when-let* ((stale (tabularium-schema--tables-reusing-keys)))
      (let ((file (ignore-errors (tabularium--database-file))))
        (if (yes-or-no-p
             (format-message
              "%s may give a deleted row's key to a new row.  Rebuild %s so that keys are never reused (back up %s first)? "
              (tabularium-schema--name-or-count-plain stale)
              (if (cdr stale) "them" "it")
              (if file (abbreviate-file-name file) "the database")))
            (let ((done 0)
                  (failed '()))
              (dolist (n stale)
                (condition-case err
                    (when (tabularium-schema--rebuild-keeping-keys n)
                      (cl-incf done))
                  (user-error (push (error-message-string err) failed))))
              ;; A warning rather than a message: the view opens over a
              ;; message, and a table left behind should not go unseen.
              (when failed
                (display-warning 'tabularium
                                 (mapconcat #'identity (nreverse failed) "\n")
                                 :warning))
              (if failed
                  (message "Rebuilt %d of %d tables; the rest are left as they were"
                           done (length stale))
                (message "Rebuilt %d table%s; keys are no longer reused"
                         done (if (= 1 done) "" "s"))))
          (message "Tables not rebuilt; the question is asked again in a later session"))))))

(defun tabularium-schema--name-or-count-plain (names)
  "Name the schemata NAMES by their labels, or count them past three."
  (if (> (length names) 3)
      (format "%d tables" (length names))
    (mapconcat (lambda (n) (format-message "`%s'" (tabularium-table-label n)))
               names ", ")))

(defun tabularium-schema--autoincrement-definition (sql table key)
  "Rewrite SQL, the `CREATE TABLE' of TABLE, for a copy that never reuses KEY.
The copy is named TABLE's rebuild name, and its KEY column is declared
`AUTOINCREMENT'; everything else is as it was written.  Nil when the
statement does not declare KEY an `INTEGER PRIMARY KEY' of its own."
  (let ((case-fold-search t)
        (name "\\(?:\"[^\"]+\"\\|`[^`]+`\\|\\[[^]]+]\\|[^ \t\n(]+\\)")
        (ws "[ \t\n]+"))
    (when (string-match (concat "\\`[ \t\n]*CREATE" ws "TABLE" ws
                                "\\(?:IF" ws "NOT" ws "EXISTS" ws "\\)?"
                                name)
                        sql)
      (let ((renamed (concat (format "CREATE TABLE %s"
                                     (tabularium-db-sql-name (format "%s_tabularium_rebuild"
                                                                     table)))
                             (substring sql (match-end 0)))))
        (when (string-match (concat "\\([(,][ \t\n]*\"?" (regexp-quote key) "\"?" ws
                                    "INTEGER" ws "PRIMARY" ws "KEY\\)\\_>")
                            renamed)
          (let ((rest (substring renamed (match-end 1))))
            (if (string-match-p "\\`[ \t\n]+AUTOINCREMENT" rest)
                renamed
              (concat (substring renamed 0 (match-end 1)) " AUTOINCREMENT" rest))))))))

(defun tabularium-schema--foreign-key-violations ()
  "Return how many rows of the open database break a foreign key."
  (length (ignore-errors
            (tabularium-db-query tabularium--db "PRAGMA foreign_key_check"))))

(defun tabularium-schema--rebuild-keeping-keys (name)
  "Rebuild schema NAME's table so that its key is never given out twice.
In one transaction: a copy of the table declared as it was, but with
its key `AUTOINCREMENT', the rows copied with their keys unchanged, the
original deleted, the copy renamed into its place, and its indices and
triggers restored.  Foreign keys are suspended for it and checked before the
commit; a rebuild that would break one is rolled back.  Every key stays
what it was, so no foreign key is touched.  Returns non-nil when rebuilt."
  (let* ((plist (tabularium--get-schema name))
         (table (tabularium-schema-table plist))
         (temp (format "%s_tabularium_rebuild" table))
         (key (symbol-name (plist-get (car (tabularium--primary-key-columns plist)) :name)))
         (sql (tabularium-db-query-scalar
               tabularium--db
               "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = ?"
               (list table)))
         (definition (and (stringp sql)
                          (tabularium-schema--autoincrement-definition sql table key))))
    (if (null definition)
        (progn
          (message "`%s' left as it was: its key is not declared as one column"
                   (tabularium-table-label name))
          nil)
      (tabularium--with-deferred-fks
        (let ((dropped (tabularium-schema--delete-dependent-views table))
              (broken (tabularium-schema--foreign-key-violations)))
          (unwind-protect
              (condition-case err
                  (progn
                    (tabularium-db-with-transaction tabularium--db
                      (let ((objects (tabularium-schema--table-objects table)))
                        (tabularium-db-execute
                         tabularium--db (format "DROP TABLE IF EXISTS %s"
                                                (tabularium-db-sql-name temp)))
                        (tabularium-db-execute tabularium--db definition)
                        (tabularium-db-execute
                         tabularium--db
                         (format "INSERT INTO %s SELECT * FROM %s"
                                 (tabularium-db-sql-name temp)
                                 (tabularium-db-sql-name table)))
                        (tabularium-db-execute
                         tabularium--db (format "DROP TABLE %s"
                                                (tabularium-db-sql-name table)))
                        (tabularium-db-execute
                         tabularium--db
                         (format "ALTER TABLE %s RENAME TO %s"
                                 (tabularium-db-sql-name temp)
                                 (tabularium-db-sql-name table)))
                        (tabularium-schema--restore-table-objects objects 'strict)
                        (clrhash tabularium--indexed-tables)
                        (tabularium--ensure-indices)
                        (when (> (tabularium-schema--foreign-key-violations) broken)
                          (error "The rebuild would break a foreign key"))))
                    t)
                (error
                 (user-error "`%s' not rebuilt, and left as it was: %s"
                             (tabularium-table-label name)
                             (error-message-string err))))
            (tabularium-schema--rebuild-dependent-views dropped)))))))

(defun tabularium-schema--name-or-count (names template &optional plural singular)
  "Render NAMES into TEMPLATE, or a count past three of them.

A prompt naming twenty columns is a prompt nobody reads to the end,
and the number is the part that decides the answer.  Three is where
the rest of the package draws the same line.  PLURAL and SINGULAR,
when given, fill a second slot in TEMPLATE."
  (cond
   ((null names) "")
   ;; Three is the package's threshold everywhere else.
   ((> (length names) 3)
    (format "  %s"
            (apply #'format template
                   (format "%d columns" (length names))
                   (when plural (list plural)))))
   (t (format "  %s"
              (apply #'format template
                     ;; Curled here rather than by the prompt, since
                     ;; `tabularium--prompt' formats its arguments in
                     ;; after substituting the template.
                     (mapconcat (lambda (n)
                                  (format-message "`%s'" n))
                                names ", ")
                     (when plural
                       (list (if (cdr names) plural singular))))))))

;;; * 3 Schema File Operations

;;;###autoload (autoload 'tabularium-table-check "tabularium" nil t)
(defun tabularium-table-check ()
  "Report tables and schemata in this database that do not match.

Two ways they drift, and they are not symmetric:

A *ghost table* is a relation in the database that no loaded schema
names.  It is usually a schema written by hand, evaluated so the table
was created, and then not saved---so the next session has the table
and no way to reach it.  The data are intact; what is missing is the
schema, and this says which table to write one for.

A *ghost schema* is the reverse: a schema naming a relation the
database does not have.  Harmless until something reads it, and fixed
by opening it, which creates the table.

Reported rather than repaired.  Deleting an unrecognized table would
destroy data on the strength of a schema file that might simply not
have been loaded yet."
  (interactive)
  (tabularium--ensure-db)
  (let* ((file (tabularium--database-file))
         (declared (tabularium--registry-schemata-for-file file))
         (relations (mapcar (lambda (n) (tabularium-schema-table n)) declared))
         (actual (tabularium-schema--database-tables))
         (ghost-tables (cl-remove-if
                        (lambda (tbl) (or (member tbl relations)
                                          (string-prefix-p "sqlite_" tbl)))
                        actual))
         (ghost-schemata (cl-remove-if (lambda (n)
                                         (member (tabularium-schema-table n) actual))
                                       declared)))
    (cond
     ((and (null ghost-tables) (null ghost-schemata))
      (message "%d table%s, all with schemata"
               (length declared) (if (= 1 (length declared)) "" "s")))
     (t
      (message
       "%s%s%s"
       (if ghost-tables
           (format "No schema for: %s.  " (string-join ghost-tables ", "))
         "")
       (if ghost-schemata
           (format "No table for: %s (open it to create).  "
                   (string-join ghost-schemata ", "))
         "")
       (if ghost-tables
           "Write a schema, or the data stays unreachable."
         ""))))))

(defun tabularium-schema--database-tables ()
  "Return the relation names the open database actually has."
  (when tabularium--db
    (ignore-errors
      (mapcar #'car
              (tabularium-db-query
               tabularium--db
               "SELECT name FROM sqlite_master WHERE type IN ('table', 'view')")))))

(defun tabularium-schema--value-string (key value)
  "Return VALUE of the table property KEY as the schema file writes it.
A list or a symbol is quoted.  A list of rules, the highlight rules or
the saved views among them, that would run past the 80th column is
written one rule to a line, each under the first, so that a table with
many rules can be read and edited by hand."
  (let ((one-line (if (or (listp value) (symbolp value))
                      (format "'%S" value)
                    (prin1-to-string value))))
    (if (and (proper-list-p value)
             (cdr value)
             (cl-every #'consp value)
             (> (+ 3 (length (symbol-name key)) (length one-line)) 80))
        ;; Under the first rule: the two spaces before KEY, KEY, the
        ;; space after it, and the quote and paren that open the list.
        (let ((indent (make-string (+ 5 (length (symbol-name key))) ?\s)))
          (concat "'(" (mapconcat (lambda (rule) (format "%S" rule))
                                  value (concat "\n" indent))
                  ")"))
      one-line)))

(defun tabularium--schema-definition-string (schema-name)
  "Return the `tabularium-define-schema' form for SCHEMA-NAME as text."
  (let* ((schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (db-file (plist-get plist :file))
         (columns (plist-get plist :columns))
         (extra-keys '())
         (plist-copy (copy-sequence plist)))
    (cl-remf plist-copy :file)
    (cl-remf plist-copy :columns)
    (cl-remf plist-copy :table)
    (cl-remf plist-copy :label)
    (cl-remf plist-copy :read-only)
    (while plist-copy
      (push (car plist-copy) extra-keys)
      (push (cadr plist-copy) extra-keys)
      (setq plist-copy (cddr plist-copy)))
    (setq extra-keys (nreverse extra-keys))
    (with-temp-buffer
      (insert "(tabularium-define-schema \"" schema-name "\"\n")
      (insert "  :file \"" (abbreviate-file-name db-file) "\"\n")
      ;; The relation and its writability come before the columns,
      ;; since both describe what is defined rather than what is in
      ;; it.
      (when (plist-get plist :table)
        (insert "  :table \"" (plist-get plist :table) "\"\n"))
      ;; The label right under the relation it names, where the two can
      ;; be read together.
      (when (plist-get plist :label)
        (insert "  :label \"" (plist-get plist :label) "\"\n"))
      (when (plist-get plist :read-only)
        (insert "  :read-only t\n"))
      (insert "  :columns\n  '(")
      (let ((first t))
        (dolist (column columns)
          (if first (setq first nil) (insert "\n    "))
          ;; Rendered rather than printed, so that a `:computed' formula
          ;; gets its own line.
          (insert (tabularium--wizard-format-column column))))
      (insert ")")
      (while extra-keys
        (let ((key (pop extra-keys))
              (val (pop extra-keys)))
          ;; `:ordinal nil' says something: the ordinal a table keyed by
          ;; a made key would have is not wanted.
          (cond
           (val
            (insert (format "\n  %s %s" key
                            (tabularium-schema--value-string key val))))
           ((eq key :ordinal)
            (insert "\n  :ordinal nil")))))
      (insert ")\n")
      (buffer-string))))

(defun tabularium--save-schema-to-file (schema-name)
  "Write the schema file for SCHEMA-NAME.

Writes *every* schema declared on that database file, not only this
one.  A database may hold several tables now, and rewriting the file
with a single definition would delete the others---silently, since
the tables would still be in the database with nothing naming them."
  (let* ((plist (cdr (assoc schema-name tabularium-schemata)))
         (db-file (plist-get plist :file))
         (schema-file (tabularium--registry-schema-file-for-db db-file))
         (all (tabularium--registry-schemata-for-file db-file)))
    (with-temp-file schema-file
      (insert (format ";;; %s --- Schema for %s  -*- lexical-binding: t; -*-\n\n"
                      (file-name-nondirectory schema-file)
                      (file-name-base db-file)))
      (insert "(require 'tabularium)\n\n")
      (insert ";; Schema definitions (auto-generated)\n")
      (insert ";; Last modified: " (format-time-string "%Y-%m-%d %H:%M:%S") "\n\n")
      (dolist (n (or all (list schema-name)))
        (insert (tabularium--schema-definition-string n) "\n"))
      ;; Below the schemata it names, where it has to be, so that a save
      ;; keeps the order the file declared.
      (let ((order (tabularium--declared-table-order db-file)))
        (when order
          (insert (format "(tabularium-define-table-order %s)\n\n"
                          (mapconcat (lambda (n) (format "%S" n)) order " ")))))
      (insert ";;; " (file-name-nondirectory schema-file) " ends here\n"))
    (message "Schema saved to %s (%d table%s)"
             schema-file (length (or all (list schema-name)))
             (if (= 1 (length (or all (list schema-name)))) "" "s"))))

(defun tabularium-schema--write-whole-schema-file (schema-file text)
  "Write TEXT to SCHEMA-FILE as a complete schema file."
  (with-temp-file schema-file
    (insert (format ";;; %s --- Schema  -*- lexical-binding: t; -*-\n\n"
                    (file-name-nondirectory schema-file)))
    (insert "(require 'tabularium)\n\n")
    (insert text)
    (insert (format "\n;;; %s ends here\n"
                    (file-name-nondirectory schema-file)))))

(defun tabularium-schema--append-to-schema-file (schema-file text)
  "Add TEXT to SCHEMA-FILE, before its footer, leaving the rest alone.

The file may carry computed columns, foreign keys, and labels that were typed
by hand.  Rewriting it would put those back the way the package would
have written them, which is to say lose them."
  (make-directory (file-name-directory schema-file) t)
  (with-temp-file schema-file
    (when (file-exists-p schema-file)
      (insert-file-contents schema-file))
    (if (zerop (buffer-size))
        (progn
          (insert (format ";;; %s --- Schema  -*- lexical-binding: t; -*-\n\n"
                          (file-name-nondirectory schema-file)))
          (insert "(require 'tabularium)\n\n")
          (insert text)
          (insert (format "\n;;; %s ends here\n"
                          (file-name-nondirectory schema-file))))
      (goto-char (point-max))
      (if (re-search-backward "^;;;[^\n]*ends here" nil t)
          (goto-char (match-beginning 0))
        (goto-char (point-max))
        (unless (bolp) (insert "\n")))
      (insert text "\n"))))

(defun tabularium--schema-definition-of (name db-file columns &optional label)
  "Return the `tabularium-define-schema' form for NAME in DB-FILE as text.
Takes COLUMNS directly rather than reading the schema list, so a
schema that has not been defined yet can still be written out.  LABEL,
when given and other than NAME, is written as the table's label."
  (let ((tabularium-schemata
         (cons (cons name (append (list :file db-file)
                                  (and label (not (equal label name))
                                       (list :label label))
                                  (list :columns columns)))
               tabularium-schemata)))
    (tabularium--schema-definition-string name)))

;;; ** 3.1 Schema Drafts

(defvar tabularium-schema-capture-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'tabularium-schema-capture-finish)
    (define-key map (kbd "C-c C-k") #'tabularium-schema-capture-abort)
    map)
  "Keymap for `tabularium-schema-capture-mode'.")

(defvar-local tabularium-schema--capture-target nil
  "Where the captured schema is to be written, as (SCHEMA-FILE . DB-FILE).")

(define-minor-mode tabularium-schema-capture-mode
  "Minor mode for writing a schema before it is saved.

`tabularium-schema-capture-finish' checks the schema and
writes it; `tabularium-schema-capture-abort' abandons it.
Modeled on `org-capture': the buffer is a draft, and nothing reaches
the schema file until it is confirmed---so a half-written schema
cannot be loaded, and abandoning one leaves no file behind to be found
and puzzled over later."
  :lighter " Schema"
  :keymap tabularium-schema-capture-mode-map)

(defcustom tabularium-schema-draft-side 'right
  "Where the schema draft buffer opens: `right' or `below'.
Modeled on the form, which opens to the side."
  :type '(choice (const :tag "To the right" right)
                 (const :tag "Below" below))
  :group 'tabularium)

(defun tabularium-schema--draft-hint ()
  "Return the header line of a schema draft, naming its keys as bound."
  (let ((map tabularium-schema-capture-mode-map))
    (concat "Edit, then "
            (or (tabularium--hint-keys
                 map '((tabularium-schema-capture-finish "C-c C-c")))
                "M-x tabularium-schema-capture-finish")
            " to save, "
            (or (tabularium--hint-keys
                 map '((tabularium-schema-capture-abort "C-c C-k")))
                "M-x tabularium-schema-capture-abort")
            " to abandon")))

(defun tabularium--schema-draft-buffer (text schema-file db-file &optional append)
  "Show TEXT in the schema draft buffer, for SCHEMA-FILE of DB-FILE.
With APPEND, the confirmed draft is added to SCHEMA-FILE rather than
written over it.

The table keeps the window it is in and the draft opens beside it, so
the columns being described stay visible while they are described."
  (let ((buf (tabularium--kept-buffer "*Tabularium Schema Draft*"
                                      'emacs-lisp-mode t)))
    (with-current-buffer buf
      (erase-buffer)
      (emacs-lisp-mode)
      (insert text)
      (setq tabularium-schema--capture-target
            (list schema-file db-file append))
      ;; Read from the mode's own map, since `substitute-command-keys'
      ;; reports the global binding.
      (setq header-line-format '(:eval (tabularium-schema--draft-hint)))
      (tabularium-schema-capture-mode 1)
      (goto-char (point-min)))
    (select-window
     (if (eq tabularium-schema-draft-side 'below)
         (display-buffer-below-selected buf '((window-height . 0.5)))
       (tabularium--fit-popup-width
        (display-buffer-in-side-window buf '((side . right)
                                             (window-width . 0.5))))))
    buf))

(defun tabularium-schema-capture-finish ()
  "Check the schema in this buffer, then write and load it."
  (interactive)
  (unless tabularium-schema--capture-target
    (user-error "Not a schema draft"))
  (let* ((schema-file (car tabularium-schema--capture-target))
         (text (buffer-substring-no-properties (point-min) (point-max))))
    ;; Read before writing: a draft that will not parse is a draft, and
    ;; writing it would leave a schema file that breaks every later
    ;; attempt to open the database.
    (condition-case err
        (let ((pos 0) (forms 0))
          (while (< pos (length text))
            (condition-case nil
                (let ((r (read-from-string text pos)))
                  (setq pos (cdr r))
                  (when (eq (car-safe (car r)) 'tabularium-define-schema)
                    (cl-incf forms)))
              (end-of-file (setq pos (length text)))))
          (when (zerop forms)
            (user-error "No `tabularium-define-schema' form here")))
      (error (user-error "Will not save: %s" (error-message-string err))))
    ;; Appending, the file is the database's own; writing whole, where is
    ;; asked, as on every other path.
    (if (nth 2 tabularium-schema--capture-target)
        (tabularium-schema--append-to-schema-file schema-file text)
      (setq schema-file
            (tabularium--confirm-overwrite
             (expand-file-name
              (read-file-name "Save the schema as: "
                              (file-name-directory schema-file)
                              schema-file nil
                              (file-name-nondirectory schema-file)))
             "A file of that name"))
      (make-directory (file-name-directory schema-file) t)
      (tabularium-schema--write-whole-schema-file schema-file text))
    (let ((buf (current-buffer)))
      (quit-window)
      (kill-buffer buf))
    (if (tabularium--registry-load-schema-file schema-file)
        (message "Schema saved to %s" (abbreviate-file-name schema-file))
      (user-error "Saved, but it did not load.  Edit %s"
                  (abbreviate-file-name schema-file)))))

(defun tabularium-schema-capture-abort ()
  "Abandon the schema draft, writing nothing."
  (interactive)
  (setq tabularium-schema--capture-target nil)
  (let ((buf (current-buffer)))
    (quit-window)
    (kill-buffer buf))
  (message "Abandoned"))

;;; * 4 Editing and Reloading a Schema

(defun tabularium-schema--source-file (name)
  "Return the file SCHEMA NAME was defined in, or nil.

Looked for in three places, in order: the `:schema-file' the registry
recorded, whichever loaded file defined it, and the conventional path
beside the database.  A schema evaluated straight out of a buffer---
`eval-buffer' on a file the user wrote by hand---is recorded by the
second, which is the case the conventional path alone could not find."
  (let* ((row (tabularium--registry-find-database name))
         (recorded (plist-get row :schema-file))
         (db-file (plist-get (cdr (assoc name tabularium-schemata)) :file))
         (beside (and db-file
                      (tabularium--registry-schema-file-for-db db-file))))
    (or (and recorded (file-exists-p recorded) recorded)
        (cl-find-if #'file-exists-p
                    (gethash name tabularium--schema-source-files))
        (and beside (file-exists-p beside) beside))))

;;;###autoload (autoload 'tabularium-schema-edit "tabularium" nil t)
(defun tabularium-schema-edit ()
  "Edit the schema file for the current database."
  (interactive)
  (unless tabularium--open-table
    (user-error "No database open.  Use `tabularium-database-open' first"))
  (let ((file (tabularium-schema--source-file tabularium--open-table))
        (want (tabularium--current-table)))
    (if file
        (progn
          (find-file file)
          ;; On the definition for the table being viewed, which is the
          ;; first thing anyone looks for.
          (goto-char (point-min))
          (if (re-search-forward
               (format "(tabularium-define-schema[ \t\n]+\"%s\""
                       (regexp-quote want))
               nil t)
              (goto-char (match-beginning 0))
            (goto-char (point-min))))
      (user-error
       "No schema file found for `%s'.  It may have been defined in a buffer that was not saved"
       tabularium--open-table))))

;;;###autoload (autoload 'tabularium-schema-view "tabularium" nil t)
(defun tabularium-schema-view ()
  "Display the current database schema in a read-only buffer."
  (interactive)
  (unless tabularium--open-table
    (user-error "No database open.  Use `tabularium-database-open' first"))
  (let* ((schema (assoc tabularium--open-table tabularium-schemata))
         (db-file (plist-get (cdr schema) :file))
         (schema-file (tabularium--registry-schema-file-for-db db-file)))
    ;; A buffer of its own: the schema draft buffer's draft would be
    ;; lost to it.
    (with-current-buffer (tabularium--kept-buffer "*Tabularium Schema*"
                                                  'emacs-lisp-mode t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (file-exists-p schema-file)
            (insert-file-contents schema-file)
          (insert (format ";; Schema: %s (in memory, no file)\n\n" (car schema))
                  (tabularium--wizard-generate-schema-file
                   (car schema) db-file (plist-get (cdr schema) :columns) nil))))
      (emacs-lisp-mode)
      (setq buffer-read-only t)
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

;;;###autoload (autoload 'tabularium-schema-reload "tabularium" nil t)
(defun tabularium-schema-reload (&optional name)
  "Load the schema file of the open database again.
With a prefix argument, or with no database open, load that of the
database NAME instead, asked for among those of the registry, and open
it: the way to a database whose schema file failed to load, which
cannot be opened to be reloaded.  Useful after editing a schema file
by hand."
  (interactive
   (list (when (or current-prefix-arg (not tabularium--open-table))
           (tabularium--read-database-to-reload))))
  (if name
      (tabularium--reload-database-schema name)
    (tabularium-schema--reload-open-schema)))

(defun tabularium-schema--reload-open-schema ()
  "Load the schema file of the open database again, and show it."
  (unless tabularium--open-table
    (user-error "No database open.  Use `tabularium-database-open' first"))
  (let* ((schema-name tabularium--open-table)
         (row (tabularium--registry-find-database schema-name))
         ;; The schema knows its file; the registry may have no row for a
         ;; schema opened without registering.
         (db-file (or (plist-get row :file)
                      (plist-get (tabularium--get-schema schema-name) :file)))
         (schema-file (or (tabularium-schema--source-file schema-name)
                          (and db-file
                               (tabularium--registry-schema-file-for-db db-file))))
         ;; The relation in view, by the name it has before the file is
         ;; read again: the file may rename it.
         (relation (ignore-errors (tabularium-schema-table schema-name))))
    (unless (and schema-file (file-exists-p schema-file))
      (user-error "Schema file not found for `%s'" (tabularium-table-label schema-name)))
    ;; The old definitions of every table of the database are kept
    ;; until the new ones have loaded, so that an error in the file
    ;; leaves them in place.
    (let ((previous (cl-remove-if-not
                     (lambda (e)
                       (let ((f (plist-get (cdr e) :file)))
                         (and f db-file (tabularium--same-file-p f db-file))))
                     tabularium-schemata)))
      (setq tabularium-schemata
            (cl-set-difference tabularium-schemata previous :test #'eq))
      (condition-case err
          (load schema-file nil t)
        (error
         (setq tabularium-schemata
               (append (cl-remove-if (lambda (e) (assoc (car e) previous))
                                     tabularium-schemata)
                       previous))
         (user-error "Schema file has an error (%s); keeping the previous definition"
                     (error-message-string err)))))
    ;; The database is brought to the file before anything is offered
    ;; for deletion.  Connected from a buffer of its own, so that a
    ;; view renames with its table.
    (setq tabularium--renamed-relations nil
          tabularium--columns-added nil)
    (let ((any (cl-find-if (lambda (n) (not (tabularium-derived-p
                                             (tabularium--get-schema n))))
                           (tabularium--registry-schemata-for-file db-file))))
      (when any
        ;; Reported rather than raised: the file has loaded, and what
        ;; follows still has to see what it declares.
        (condition-case err
            (with-temp-buffer
              (tabularium--in-schema any
                (tabularium--ensure-db)))
          (error (message "%s" (error-message-string err))))))
    (let ((moved (cdr (assoc relation tabularium--renamed-relations))))
      (when (and moved (not (tabularium--get-schema schema-name)))
        (setq tabularium--open-table moved
              schema-name moved)))
    ;; First, while the connection is still the one that was open: it
    ;; counts rows in that database.
    (tabularium-schema--delete-undeclared-tables db-file schema-file)
    ;; The reloaded file may no longer declare the table being viewed;
    ;; then another table of the database is offered.
    (unless (tabularium--get-schema schema-name)
      ;; Asked of the schema list, not the registry, which still has a row
      ;; for the name the file stopped declaring.
      (let* ((want (and db-file
                        (ignore-errors
                          (file-truename (expand-file-name db-file)))))
             (first (car (cl-remove-if-not
                          (lambda (n)
                            (let* ((p (tabularium--get-schema n))
                                   (f (and p (plist-get p :file))))
                              (and f want
                                   (equal (ignore-errors
                                            (file-truename
                                             (expand-file-name f)))
                                          want))))
                          (mapcar #'car tabularium-schemata)))))
        (if first
            ;; Asked, not done, since the table being gone is the
            ;; news.  Generic, since the table it lands on is the
            ;; package's choice.
            (if (y-or-n-p
                 (tabularium--prompt
                  "`%s' is no longer in the schema file.  Revert database view? "
                  (tabularium-table-label schema-name)))
                (progn
                  (let ((tabularium--switch-confirmed t))
                    (tabularium-database-open first))
                  (tabularium-view))
              (message "`%s' is no longer declared; nothing was changed"
                       (tabularium-table-label schema-name)))
          (setq tabularium--open-table nil
                tabularium--db nil)
          (message "`%s' was the last table in %s; the database is now empty"
                   (tabularium-table-label schema-name)
                   (abbreviate-file-name (or db-file "?"))))))
    (tabularium--invalidate-cache)
    (when-let* ((view-buf (tabularium--view-buffer schema-name)))
      (with-current-buffer view-buf
        (revert-buffer)))
    (message "Reloaded %s%s" (file-name-nondirectory schema-file)
             (if tabularium--columns-added
                 (format "; added %s" tabularium--columns-added)
               ""))))

(defun tabularium-schema--relation-is-view-p (relation)
  "Return non-nil when RELATION is a view in the open database.
Asked of the database rather than the schema: a join declares itself,
but a view someone made by hand does not, and both refuse `DROP
TABLE'."
  (ignore-errors
    (equal "view"
           (caar (tabularium-db-query
                  tabularium--db
                  "SELECT type FROM sqlite_master WHERE name = ?"
                  (list relation))))))

(defun tabularium-schema--delete-undeclared-tables (db-file schema-file)
  "Offer to delete tables in DB-FILE that SCHEMA-FILE no longer declares.

Counted first, and named with their row counts in the prompt: deleting
a table nobody remembers writing is one thing, and deleting one with
four hundred rows in it is another, and the difference should be on
screen before the answer is given."
  (unless (and tabularium--db
               (ignore-errors (tabularium-db-query tabularium--db "SELECT 1")))
    ;; Without a connection, every query below returns nil, which looks
    ;; like no orphans.
    (ignore-errors (tabularium--ensure-db)))
  (when (and db-file schema-file tabularium--db
             (file-exists-p (expand-file-name db-file)))
    ;; What the file declares now, from the schema list: the registry
    ;; still carries a row for a schema the file dropped.
    (let* ((declared (delq nil
                           (mapcar (lambda (n)
                                     (let ((p (tabularium--get-schema n)))
                                       (and p (tabularium-schema-table p))))
                                   (mapcar #'car tabularium-schemata))))
           ;; Tables only: a view that is no longer declared is dropped
           ;; and recreated on the next connect anyway, and holds no
           ;; rows of its own to lose.
           (present (mapcar #'car
                            (ignore-errors
                              (tabularium-db-query
                               tabularium--db
                               "SELECT name FROM sqlite_master WHERE type='table'"))))
           (orphans (cl-remove-if
                     (lambda (rel)
                       (or (member rel declared)
                           (string-prefix-p "sqlite_" rel)))
                     present)))
      (when orphans
        (let ((described
               (mapcar (lambda (rel)
                         (let ((n (ignore-errors
                                    (caar (tabularium-db-query
                                           tabularium--db
                                           (format "SELECT COUNT(*) FROM %s"
                                                   (tabularium-db-sql-name rel)))))))
                           (cons rel (or n 0))))
                       orphans)))
          (when (yes-or-no-p
                 (format "%s no longer declared: %s.  This cannot be undone.  Delete %s? "
                         (if (= 1 (length described)) "One table is" "Tables are")
                         (mapconcat (lambda (d)
                                      (format-message "`%s' (%d row%s)"
                                                      (car d) (cdr d)
                                                      (if (= 1 (cdr d)) "" "s")))
                                    described ", ")
                         (if (= 1 (length described)) "it" "them")))
            ;; With foreign keys suspended: SQLite empties a table
            ;; before dropping it, and a declared table that cascades
            ;; from an undeclared one would lose its rows with it.
            (tabularium--with-deferred-fks
              (dolist (d described)
                (condition-case err
                    (tabularium-db-execute tabularium--db
                                           (format "DROP %s IF EXISTS %s"
                                                   (if (tabularium-schema--relation-is-view-p (car d))
                                                       "VIEW" "TABLE")
                                                   (tabularium-db-sql-name (car d))))
                  (error (message "`%s': %s" (car d) (error-message-string err))))))
            (message "Deleted %d table%s" (length described)
                     (if (= 1 (length described)) "" "s"))))))))

;;; * 5 Tables of a Database

;;; ** 5.1 Adding, Deleting, and Copying Tables

(defun tabularium--read-columns-by-method (&optional seeds)
  "Ask how the columns should be given, then read them that way.
SEEDS are column names to start from.  Returns the columns, or
`manual' when they are to be written by hand.

The same three the import ladder offers, minus the two that only make
sense there: `Auto-generate' needs a file to read and `Locate' needs
one to load.  What is left is how the user wants to type."
  (pcase (tabularium--read-action
          "Columns"
          '((?w "Wizard" "Build the columns by questions, one property at a time.")
            (?s "Shorthand" "Write the columns on one line, as name:type:flag, comma-separated.")
            (?m "Manual" "Write the columns in the schema file, from a draft.")))
    ("Wizard" (tabularium--wizard-read-columns seeds))
    ("Shorthand"
     (let ((line (read-string
                  "Columns [name:type:flags, comma-separated]: "
                  (and seeds (tabularium--columns-to-shorthand seeds)))))
       (if (string-empty-p (string-trim line))
           nil
         (tabularium--parse-shorthand line))))
    ;; Written by hand where it is easiest to see: the caller opens what
    ;; is to be written, a draft or the schema file.
    ("Manual" 'manual)))

(defun tabularium-schema--table-new-by-hand (name db-file)
  "Open a draft defining table NAME of DB-FILE, to be written by hand.
Confirmed, it is added to the database's schema file and loaded, and
the table is made the next time the database is opened or switched in."
  (tabularium--schema-draft-buffer
   (concat (format "(tabularium-define-schema %S\n" name)
           (format "  :file %S\n" (abbreviate-file-name db-file))
           (format "  :table %S\n" (tabularium--import-sanitize-column-name name 0))
           "  :columns\n"
           "  '((:name row_id :label \"<id>\" :type integer :pk t :auto-primary t :width 5)\n"
           "    ;; (:name example :type text :label \"Example\")\n"
           "    ))\n")
   (tabularium--registry-schema-file-for-db db-file)
   db-file t))

;;;###autoload (autoload 'tabularium-table-new "tabularium" nil t)
(defun tabularium-table-new (name)
  "Add an empty table NAME to the open database.
The columns are read the same way `tabularium-database-create' reads
them, so a new table is built the way a new database is."
  (interactive
   (progn
     (tabularium--ensure-db)
     (list (read-string "New table name: "))))
  (tabularium--ensure-db)
  (when (string-empty-p (string-trim name))
    (user-error "A table needs a name"))
  (when (assoc name tabularium-schemata)
    (user-error "`%s' is already a table in this database" name))
  (let* ((db-file (tabularium--database-file))
         (columns (let ((tabularium--wizard-table-label name))
                    (tabularium--read-columns-by-method))))
    (cond
     ;; By hand: a draft to write the columns in, the table made from it.
     ((eq columns 'manual)
      (tabularium-schema--table-new-by-hand name db-file)
      (message "Write the columns of `%s' in the draft, then confirm it" name))
     ((null columns)
      (user-error "A table needs at least one column"))
     (t
      (tabularium-define-schema name :file db-file
                                :table (tabularium--import-sanitize-column-name name 0)
                                :columns columns)
      (tabularium--registry-add
       (list :name name :file db-file
             :schema-file (tabularium--registry-schema-file-for-db db-file)
             :last-used (float-time)))
      ;; The schema is written before the table is created, so that a
      ;; failure leaves a schema in memory and no table, which is
      ;; recoverable.
      (condition-case err
          (tabularium--save-schema-to-file name)
        (error
         (setq tabularium-schemata (assoc-delete-all name tabularium-schemata))
         (tabularium--registry-remove name)
         (user-error "Could not write the schema (%s); table not created"
                     (error-message-string err))))
      (let ((tabularium--switch-confirmed t))
        (tabularium-database-open name))
      (tabularium--wizard-insert-pending)
      (tabularium-view)
      (message "Added table `%s'" name)))))

;;;###autoload (autoload 'tabularium-table-delete "tabularium" nil t)
(defun tabularium-table-delete (name)
  "Delete table NAME from the open database, data and all.

Refuses while another table still refers to it: deleting a parent
from under its children leaves foreign keys naming a table that is gone,
which no referential action covers because the policy is about rows."
  (interactive
   (let ((others (tabularium-sibling-tables t)))
     (unless (cdr others)
       (user-error "This database has only one table"))
     (list (tabularium--complete-table "Delete table: " others nil t
                                       nil nil (tabularium--current-table)))))
  ;; No `tabularium--ensure-writable' here: read-only describes the
  ;; rows, not the table, and a join has to stay deletable.
  (let ((deps (tabularium-child-tables name)))
    (when deps
      (user-error "%s is referenced by %s; delete %s first"
                  (tabularium--candidate (tabularium-table-label name) name)
                  (tabularium-schema--quoted-names (delete-dups (mapcar #'car deps)))
                  (if (cdr (delete-dups (mapcar #'car deps))) "those" "it"))))
  ;; Nor while a join or pivot reads it.  A view over a table that is
  ;; gone fails only when it is next read, and names the view.
  (let ((readers (tabularium--derived-dependents name)))
    (when readers
      (user-error "`%s' is read by %s; delete %s first"
                  (tabularium-table-label name)
                  (tabularium-schema--quoted-names readers)
                  (if (cdr readers) "those" "it"))))
  (let* ((schema (tabularium--get-schema name))
         (table (tabularium-schema-table schema))
         (label (tabularium-table-label name))
         ;; Before the schema goes, after which nothing can say which file
         ;; it belonged to.
         (db-file (plist-get schema :file))
         (current (equal (tabularium--current-table) name))
         (rows (or (ignore-errors
                     (caar (tabularium-db-query
                            tabularium--db
                            (format "SELECT COUNT(*) FROM %s"
                                    (tabularium-db-sql-name table)))))
                   0)))
    (unless (yes-or-no-p
             (if (tabularium-derived-p schema)
                 (tabularium--prompt "The rows that the %s `%s' reads are kept.  Delete it? "
                                     (if (tabularium-join-p schema) "join" "pivot")
                                     (tabularium-table-label name))
               (tabularium--prompt "This cannot be undone.  Delete `%s' and its %d row%s? "
                                   name rows (if (= 1 rows) "" "s"))))
      (user-error "Canceled"))
    ;; A view is dropped with `DROP VIEW', since SQLite refuses `DROP
    ;; TABLE' on one.
    (tabularium-db-execute
     tabularium--db
     (format "DROP %s IF EXISTS %s"
             (if (tabularium-schema--relation-is-view-p table) "VIEW" "TABLE")
             (tabularium-db-sql-name table))
     nil)
    (setq tabularium-schemata (assoc-delete-all name tabularium-schemata))
    (tabularium--registry-remove name)
    ;; And the source map, or the name comes back on the next reload.
    (remhash name tabularium--schema-source-files)
    (tabularium--invalidate-cache)
    ;; Another table of the same database, which is still open.
    (when current
      (let ((rest (cl-remove name (tabularium--registry-schemata-for-file db-file)
                             :test #'equal)))
        (if rest
            (let ((tabularium--switch-confirmed t))
              (tabularium-database-open (car rest))
              (tabularium-view))
          (setq tabularium--open-table nil))))
    (message "Deleted table `%s'" label)))

;;;###autoload (autoload 'tabularium-table-duplicate "tabularium" nil t)
(defun tabularium-table-duplicate (name new-name copy-rows)
  "Copy table NAME to NEW-NAME in the same database.
With COPY-ROWS non-nil, the rows come too; otherwise the new table is
empty.  Foreign keys are *not* copied: a duplicate pointing at the same
parent as its original is rarely what is meant, and is one edit away
when it is."
  (interactive
   (let* ((others (tabularium-sibling-tables t))
          (from (tabularium--complete-table "Duplicate table: " others nil t
                                            nil nil (tabularium--current-table)))
          (to (read-string (tabularium--prompt "Copy `%s' to: "
                                               (tabularium-table-label from))
                           (tabularium--next-free-name
                            ;; A copy of a join or pivot is a table: its key
                            ;; loses the prefix that says otherwise.
                            (if (tabularium-derived-p from)
                                (replace-regexp-in-string
                                 "\\`\\(?:pivot\\|join_[il]\\)_" "" from)
                              from)
                            (lambda (c) (assoc c tabularium-schemata))))))
     (list from to (y-or-n-p "Copy the rows as well? "))))
  (when (assoc new-name tabularium-schemata)
    (user-error "`%s' already exists" new-name))
  (let* ((schema (tabularium--get-schema name))
         ;; Foreign keys kept: a copy draws on the same parents as its original,
         ;; so the formulae that read them still have something to read.
         (columns (mapcar #'copy-sequence (plist-get schema :columns)))
         (db-file (plist-get schema :file))
         (table (tabularium--import-sanitize-column-name new-name 0))
         ;; Named as its original is, without the mark of a join or
         ;; pivot, and numbered only where another table shows that
         ;; name.
         (label (and (plist-get schema :label)
                     (tabularium--unique-label
                      (replace-regexp-in-string
                       "\\`\\[[JP]] " "" (plist-get schema :label))
                      db-file))))
    (tabularium-define-schema new-name :file db-file :table table :columns columns
                              ;; Tables that refer to the original do not refer
                              ;; to the copy; its `children' formulae count
                              ;; through the original's key.
                              :copy-of (and (not (tabularium-derived-p schema)) name))
    (when label
      (setcdr (assoc new-name tabularium-schemata)
              (plist-put (copy-sequence (tabularium--get-schema new-name))
                         :label label)))
    (tabularium--registry-add
     (list :name new-name :file db-file
           :schema-file (tabularium--registry-schema-file-for-db db-file)
           :last-used (float-time)))
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open new-name))
    (when copy-rows
      ;; Only the columns the source table has, since a schema can
      ;; name one it lacks, which SQLite would refuse.
      (let* ((present (let ((tabularium--buffer-table name))
                        (tabularium--table-column-names)))
             (usable (cl-remove-if
                      (lambda (f)
                        (or (tabularium--computed-column-p f)
                            (and present
                                 (not (member (symbol-name (plist-get f :name))
                                              present)))))
                      columns))
             (cols (tabularium-db-sql-names
                    (mapcar (lambda (f) (plist-get f :name)) usable))))
        ;; With foreign keys kept, a row of the original that refers to nothing
        ;; is refused; said so, rather than as a bare constraint.
        (condition-case err
            (tabularium-db-execute
             tabularium--db
             (format "INSERT INTO %s (%s) SELECT %s FROM %s"
                     (tabularium-db-sql-name table) cols cols
                     (tabularium-db-sql-name (tabularium-schema-table schema)))
             nil)
          (error
           (user-error "The copy is made, but its rows were refused: %s  %s"
                       (error-message-string err)
                       (tabularium-schema--rebuild-advice (error-message-string err)))))))
    (tabularium--save-schema-to-file new-name)
    (tabularium-table-switch new-name)
    (message "Duplicated `%s' as `%s'%s"
             (tabularium-table-label name) (tabularium-table-label new-name)
             (if copy-rows " with its rows" " (empty)"))))

(defun tabularium--text-copy (name)
  "Return table NAME's columns and rows as text, as (COLUMNS . ROWS).
Every column NAME shows, computed ones included, becomes a text column
under its own name and label, holding what NAME shows.  COLUMNS lead
with a key of the copy's own, which ROWS leave out."
  (tabularium--in-schema name
    (tabularium--ensure-db)
    (let* ((columns (tabularium--schema-columns))
           (ids (mapcar (lambda (c) (symbol-name (plist-get c :name))) columns))
           (key (tabularium--next-free-name "row_id" (lambda (c) (member c ids))))
           (rows (tabularium--export-compute-rows columns "" "")))
      (cons (cons (list :name (intern key) :label "<id>" :type 'integer
                        :pk t :auto-primary t :width 5)
                  (mapcar (lambda (c)
                            (list :name (plist-get c :name) :type 'text
                                  :label (or (plist-get c :label)
                                             (symbol-name (plist-get c :name)))))
                          columns))
            (mapcar (lambda (row)
                      (mapcar (lambda (v) (if v (format "%s" v) "")) row))
                    rows)))))

(defun tabularium--make-text-table (key label copy db-file)
  "Make table KEY of DB-FILE, labeled LABEL, from COPY.
COPY is (COLUMNS . ROWS), as `tabularium--text-copy' returns it."
  (tabularium-define-schema key :file db-file :table key :label label
                            :columns (car copy))
  (tabularium--in-schema key
    (tabularium--ensure-db)
    (tabularium--import-insert-rows (cdr copy) (car copy))))

(defun tabularium-table-duplicate-data (name new-name)
  "Copy the rows of table NAME into a new table NEW-NAME, as text.
Every column, computed ones included, becomes a text column holding
what NAME shows; the copy has no foreign keys, formulae, types, or
constraints, and a key of its own.  A join or pivot copies as the
table it shows."
  (interactive
   (let* ((others (tabularium-sibling-tables t))
          (from (tabularium--complete-table "Copy the data of table: " others nil t
                                            nil nil (tabularium--current-table)))
          (to (string-trim
               (read-string (tabularium--prompt "Copy `%s' to: "
                                                (tabularium-table-label from))
                            (tabularium--next-free-name
                             (replace-regexp-in-string
                              "\\`\\(?:pivot\\|join_[il]\\)_" "" from)
                             (lambda (c) (assoc c tabularium-schemata)))))))
     (list from to)))
  (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" new-name)
    (user-error "`%s' is not a table name; use letters, digits, and underscores"
                new-name))
  (when (assoc new-name tabularium-schemata)
    (user-error "`%s' already names a table" new-name))
  (let* ((schema (or (tabularium--get-schema name)
                     (user-error "No table named `%s'" name)))
         (db-file (plist-get schema :file))
         (copy (tabularium--text-copy name))
         ;; A plain table, so shown without the mark of a join or pivot.
         (label (tabularium--unique-label
                 (replace-regexp-in-string
                  "\\`\\[[JP]] " "" (tabularium-table-label name))
                 db-file)))
    (tabularium--in-schema name
      (tabularium--ensure-db)
      (when (tabularium-db-table-exists-p tabularium--db new-name)
        (user-error "The database already holds a relation named `%s'" new-name)))
    (tabularium--make-text-table new-name label copy db-file)
    (tabularium--save-schema-to-file new-name)
    (tabularium--registry-refresh-if-visible)
    (tabularium-table-switch new-name)
    (message "Copied the data of `%s' to `%s', as text"
             (tabularium-table-label name) label)))

;;; ** 5.2 Table Order

(defvar tabularium-table-order-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'tabularium-table-reorder-apply)
    (define-key map (kbd "C-c C-k") #'quit-window)
    map)
  "Keymap for `tabularium-table-order-mode'.")

(define-minor-mode tabularium-table-order-mode
  "Minor mode for the buffer a table order is edited in.
Its keys apply the order or cancel, over Emacs Lisp mode's, without
changing that mode's map.

\\{tabularium-table-order-mode-map}"
  :lighter " Order"
  :keymap tabularium-table-order-mode-map)

(defun tabularium-table-reorder ()
  "Set the order this database's tables are offered and stepped through.

Reads the order in a buffer rather than through a prompt: an order is
a whole list, and answering for one table at a time makes a sequence
hard to see.  Writes `tabularium-table-order', so it survives without
editing the schema file."
  (interactive)
  (let* ((file (tabularium--database-file))
         (current (tabularium-sibling-tables t))
         (buf (tabularium--kept-buffer "*Tabularium Table Order*"
                                       'emacs-lisp-mode t)))
    (unless (cdr current)
      (user-error "This database has only one table"))
    (with-current-buffer buf
      (erase-buffer)
      (insert ";; One table per line, in the order they are to be offered.\n"
              (let ((map tabularium-table-order-mode-map))
                (substring-no-properties
                 (format ";; %s applies the order, and %s cancels.\n"
                         (or (tabularium--hint-keys
                              map '((tabularium-table-reorder-apply "C-c C-c")))
                             "M-x tabularium-table-reorder-apply")
                         (or (tabularium--hint-keys
                              map '((quit-window "C-c C-k")))
                             "M-x quit-window"))))
              ";; A table left out keeps its place after the listed ones.\n\n")
      (dolist (n current) (insert n "\n"))
      (emacs-lisp-mode)
      (setq-local tabularium-schema--reorder-file file)
      (tabularium-table-order-mode 1)
      (goto-char (point-min))
      (forward-line 4))
    (tabularium--pop-to-buffer buf)
    (message "%s" (substitute-command-keys
                   "\\<tabularium-table-order-mode-map>Reorder the tables; \\[tabularium-table-reorder-apply] saves the order"))))

(defvar-local tabularium-schema--reorder-file nil
  "The database file the reorder buffer is editing the order of.")

(defun tabularium-table-reorder-apply ()
  "Apply the order in the reorder buffer."
  (interactive)
  (let* ((file tabularium-schema--reorder-file)
         (names (delq nil
                      (mapcar (lambda (l)
                                (let ((n (string-trim l)))
                                  (unless (or (string-empty-p n)
                                              (string-prefix-p ";" n))
                                    n)))
                              (split-string (buffer-string) "\n"))))
         (known (tabularium-sibling-tables t))
         (unknown (cl-remove-if (lambda (n) (member n known)) names)))
    (when unknown
      (user-error "Not tables in this database: %s"
                  (string-join unknown ", ")))
    (setq tabularium-table-order
          (cons (cons file names)
                (cl-remove-if (lambda (e)
                                (equal (file-truename (expand-file-name (car e)))
                                       (file-truename file)))
                              tabularium-table-order)))
    (quit-window)
    (message "Table order: %s" (string-join names " → "))))

;;; ** 5.3 Switching Tables

;;;###autoload (autoload 'tabularium-table-switch "tabularium" nil t)
(defun tabularium-table-switch (name)
  "Switch to table NAME in the same database file.
Offers the schemata sharing this file, annotated with the relation
each names.  With one table there is nothing to switch to, and the
command says so rather than opening an empty prompt."
  (interactive
   (let ((others (tabularium-sibling-tables)))
     (unless others
       (user-error "No other tables in %s"
                   (abbreviate-file-name (or (tabularium--database-file) "?"))))
     (list (tabularium--complete-table "Table: " others nil t))))
  (let ((tabularium--switch-confirmed t))
    (tabularium-database-open name))
  (tabularium-view))

(defun tabularium-schema--table-step (n)
  "Move N places through the tables of this file, wrapping."
  (let* ((all (tabularium-sibling-tables t))
         (me (tabularium--current-table))
         (pos (cl-position me all :test #'equal)))
    (unless (cdr all)
      (user-error "Only one table in this database"))
    (tabularium-table-switch (nth (mod (+ (or pos 0) n) (length all)) all))))

;;;###autoload (autoload 'tabularium-table-next "tabularium" nil t)
(defun tabularium-table-next ()
  "Switch to the next table in this database file, wrapping."
  (interactive)
  (tabularium-schema--table-step 1))

;;;###autoload (autoload 'tabularium-table-previous "tabularium" nil t)
(defun tabularium-table-previous ()
  "Switch to the previous table in this database file, wrapping."
  (interactive)
  (tabularium-schema--table-step -1))

;;;###autoload (autoload 'tabularium-table-first "tabularium" nil t)
(defun tabularium-table-first ()
  "Switch to the first table in this database file, in its table order."
  (interactive)
  (tabularium-schema--table-end #'car "first"))

;;;###autoload (autoload 'tabularium-table-last "tabularium" nil t)
(defun tabularium-table-last ()
  "Switch to the last table in this database file, in its table order."
  (interactive)
  (tabularium-schema--table-end (lambda (tables) (car (last tables))) "last"))

(defun tabularium-schema--table-end (pick which)
  "Switch to the table PICK chooses from this file's tables, in order.
WHICH names that table, first or last, for the message when it is the
open one already."
  (let* ((all (tabularium-sibling-tables t))
         (target (funcall pick all)))
    (unless target
      (user-error "No table in this database"))
    (if (equal target (tabularium--current-table))
        (message "Already at the %s table, `%s'"
                 which (tabularium-table-label target))
      (tabularium-table-switch target))))

;;;###autoload (autoload 'tabularium-table-list "tabularium" nil t)
(defun tabularium-table-list ()
  "Show the tables in this database file, and their foreign keys."
  (interactive)
  ;; Called for its error, which says that no database is open.
  (tabularium--database-file)
  (let* ((names (tabularium-sibling-tables t))
         (buf (tabularium--kept-buffer "*Tabularium Tables*"
                                       'tabularium-summary-mode t)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (tabularium--make-box-header
                 "Table List"
                 72)
                "\n\n")
        (dolist (n names)
          (let* ((plist (tabularium--get-schema n))
                 (fks (tabularium-schema-fks plist))
                 (deps (tabularium-child-tables n)))
            (insert (format " %s %s\n"
                            (if (equal n (tabularium--current-table))
                                (propertize "+" 'face
                                            'tabularium-open-indicator)
                              " ")
                            (let ((shown (tabularium-table-label n))
                                  (rel (tabularium-schema-table plist)))
                              (if (equal shown rel)
                                  shown
                                (format "%s [%s]" shown
                                        (propertize rel 'face 'shadow))))))
            (dolist (l fks)
              (insert (format "     %s %s.%s\n"
                              (propertize "→" 'face 'tabularium-fk-arrow-forward)
                              (plist-get (cdr l) :schema) (car l))))
            (dolist (d deps)
              (insert (format "     %s %s.%s\n"
                              (propertize "←" 'face 'tabularium-fk-arrow-backward)
                              (car d) (cadr d))))))
        (insert "\n" (tabularium--make-box-footer 72) "\n")
        (insert "  " (propertize "+" 'face 'tabularium-open-indicator)
                " Active table   "
                (propertize "→" 'face 'tabularium-fk-arrow-forward)
                " references   "
                (propertize "←" 'face 'tabularium-fk-arrow-backward)
                " referenced by\n"))
      (tabularium-summary-mode)
      (goto-char (point-min)))
    ;; Selected, not merely displayed: the buffer is read and then
    ;; dismissed, and `q' needs the cursor in it to do that.
    (tabularium--pop-to-buffer buf)))

;;; ** 5.4 Follow Key

(defcustom tabularium-follow-key nil
  "Per-database column that identifies a row across tables.

An alist of (DATABASE-FILE . COLUMN).  The column a database is
organized around---a patient id, a case number---which is what
`tabularium-table-follow-key-next' follows and what the foreign key of
a new table in the set should refer to.

Nil for a database means the primary key of whichever table is open,
which is right for a single-table database and for one whose tables
share no natural key."
  :type '(alist :key-type (file :tag "Database")
                :value-type (symbol :tag "Column"))
  :group 'tabularium-database)

(defun tabularium-follow-key-for (&optional file)
  "Return the follow key for FILE, or the current primary key."
  (let ((f (or file (ignore-errors (tabularium--database-file)))))
    (or (and f
             (cdr (cl-find-if
                   (lambda (e)
                     (equal (file-truename (expand-file-name (car e)))
                            (file-truename f)))
                   tabularium-follow-key)))
        (ignore-errors (tabularium--primary-key-name)))))

;;;###autoload (autoload 'tabularium-table-set-follow-key "tabularium" nil t)
(defun tabularium-table-set-follow-key (column)
  "Set COLUMN as the one this database is organized around.

Offers the columns shared by every table, since a key that only some
tables have cannot be followed between them---and lists the rest
separately rather than hiding them, because a key can be added to the
tables missing it."
  (interactive
   (let* ((tables (tabularium-sibling-tables t))
          (per-table
           (mapcar (lambda (n)
                     (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                             (plist-get (tabularium--get-schema n) :columns)))
                   tables))
          (shared (when per-table
                    (cl-reduce (lambda (a b) (cl-intersection a b :test #'equal))
                               per-table)))
          (others (cl-remove-if (lambda (c) (member c shared))
                                (delete-dups (apply #'append per-table)))))
     ;; Labeled as the first table holding each column labels it.
     (let ((tabularium--candidate-columns
            (apply #'append (mapcar (lambda (n)
                                      (plist-get (tabularium--get-schema n) :columns))
                                    tables))))
       (list (tabularium--complete-column
              (format "Follow key (%d table%s): "
                      (length tables) (if (= 1 (length tables)) "" "s"))
              (append shared
                      (mapcar (lambda (c)
                                (concat (tabularium--column-candidate c)
                                        "  (not in every table)"))
                              others))
              nil t nil nil
              (let ((key (tabularium-follow-key-for)))
                (and key (symbol-name key))))))))
  (let* ((clean (car (split-string column "  (")))
         (file (tabularium--database-file)))
    (setq tabularium-follow-key
          (cons (cons file (intern clean))
                (cl-remove-if (lambda (e)
                                (equal (file-truename (expand-file-name (car e)))
                                       (file-truename file)))
                              tabularium-follow-key)))
    (message "Following on `%s'" (tabularium--column-label clean))))

(defun tabularium-schema--follow-key-to (name)
  "Open table NAME and put point on the first row matching the key at point.

The key is the value of the column point is in, so following works
from whichever column identifies the row---a patient id in `cases' or
in `procedures' reaches the same patient.  Lands on the top row when
the other table has no such value, rather than refusing: the absence
is the answer to the question."
  (let* ((col (or (tabularium--column-name-at-point)
                  ;; Point outside a column still has an obvious answer
                  ;; when the database names a follow key.
                  (tabularium-follow-key-for)))
         (id (tabulated-list-get-id))
         (row (and id (tabularium--get-row-by-id id)))
         (value (and col row (alist-get col row))))
    (unless col
      (user-error "Point is not in a column"))
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open name))
    (tabularium-view)
    (if (null value)
        (message "In `%s' (no value to follow)" (tabularium-table-label name))
      (let* ((target (tabularium-schema--first-row-with col value))
             (buf (tabularium--view-buffer name)))
        (if target
            (progn
              (with-current-buffer buf
                (tabularium--view-goto-position target col))
              (message "`%s' = %s in `%s'" (tabularium--column-label col) value
                       (tabularium-table-label name)))
          (message "`%s' has no row with %s = %s" (tabularium-table-label name)
                   (tabularium--column-label col) value))))))

(defun tabularium-schema--first-row-with (column value)
  "Return the primary key of the first row whose COLUMN equals VALUE."
  (when (and tabularium--db column value)
    (caar (ignore-errors
            (tabularium-db-query
             tabularium--db
             (format "SELECT %s FROM %s WHERE %s = %s ORDER BY %s LIMIT 1"
                     (tabularium-db-sql-name (tabularium--primary-key-name))
                     (tabularium-db-sql-name (tabularium-schema-table))
                     (tabularium-db-sql-name column)
                     (tabularium-db-sql-quote (format "%s" value))
                     (tabularium-db-sql-name (tabularium--primary-key-name))))))))

;;;###autoload (autoload 'tabularium-table-follow-key-next "tabularium" nil t)
(defun tabularium-table-follow-key-next ()
  "Go to the next table, landing on the first row sharing this key."
  (interactive)
  (let* ((all (tabularium-sibling-tables t))
         (pos (cl-position (tabularium--current-table) all :test #'equal)))
    (unless (cdr all)
      (user-error "Only one table in this database"))
    (tabularium-schema--follow-key-to (nth (mod (1+ (or pos 0)) (length all)) all))))

;;;###autoload (autoload 'tabularium-table-follow-key-previous "tabularium" nil t)
(defun tabularium-table-follow-key-previous ()
  "Go to the previous table, landing on the first row sharing this key."
  (interactive)
  (let* ((all (tabularium-sibling-tables t))
         (pos (cl-position (tabularium--current-table) all :test #'equal)))
    (unless (cdr all)
      (user-error "Only one table in this database"))
    (tabularium-schema--follow-key-to (nth (mod (1- (or pos 0)) (length all)) all))))

;;; ** 5.5 Parent and Child Rows

;;;###autoload (autoload 'tabularium-view-children "tabularium" nil t)
(defun tabularium-view-children (schema)
  "Show the rows of SCHEMA that point at the row at point.

The child view is filtered to that parent by a foreign key rule, which takes
the place of any foreign key rule it had and narrows whatever else its filter
holds: its own rules stay as they were left.  The foreign key rule is removed
as any filter rule is, which shows the whole child table again."
  (interactive
   (let* ((me (tabularium--current-table))
          (deps (tabularium-child-tables me)))
     (unless deps
       (user-error "No table refers to `%s'" (tabularium-table-label me)))
     (list (if (= 1 (length deps))
               (caar deps)
             (tabularium--complete-table "Show rows of: "
                                         (delete-dups (mapcar #'car deps)) nil t)))))
  (let* ((id (or (tabulated-list-get-id)
                 (user-error "No row at point")))
         (me (tabularium--current-table))
         (dep (cl-find-if (lambda (d)
                            (and (equal (car d) schema)
                                 (equal (plist-get (cddr d) :schema) me)))
                          (tabularium-child-tables me)))
         (column (cadr dep)))
    (unless dep
      (user-error "`%s' does not point at `%s'" schema me))
    ;; The values the child rows hold, read from this row before
    ;; leaving it: one rule per column of the foreign key, since its
    ;; key may be `rowid'.
    (let* ((row (or (tabularium--get-row-by-id id)
                    (user-error "No row at point")))
           (pairs (tabularium--fk-column-pairs (cddr dep) column))
           ;; The parent row as the parent table names it, by its display
           ;; column or the first column the foreign key displays, so that
           ;; the rule reads Case = 62 rather than the key it stores.
           (shown (unless (cdr pairs)
                    (when-let* ((display
                                 (or (plist-get (tabularium--current-schema)
                                                :display-column)
                                     (car (ensure-list (plist-get (cddr dep) :display)))))
                                (value
                                 (alist-get
                                  display
                                  (car (ignore-errors
                                         (tabularium-select-rows
                                          me :columns (list display)
                                          :where (format "%s = ?"
                                                         (tabularium-db-sql-name
                                                          (tabularium--primary-key-name)))
                                          :params (list id)))))))
                      (unless (tabularium--blank-p value)
                        (format "%s" value)))))
           (rules (mapcar (lambda (pair)
                            (append
                             (list :type 'column :columns (list (car pair))
                                   :op '= :value (format "%s" (alist-get (cdr pair) row))
                                   ;; Marked, not locked: the rule list shows
                                   ;; where it came from, and removing it
                                   ;; shows the whole table.
                                   :from-fk me)
                             (and shown (list :shown shown))))
                          pairs))
           (others nil)
           (described nil))
      (let ((tabularium--switch-confirmed t))
        (tabularium-database-open schema))
      (tabularium-view)
      (with-current-buffer (tabularium--view-buffer schema)
        (setq-local tabularium--fk-followed-from (cons me id))
        ;; First, and in place of the foreign key rule of a parent visited
        ;; before: the rules the view had of its own are kept.
        (setq others (cl-remove-if #'tabularium--fk-rule-p tabularium--filter-rules))
        (tabularium--filter-push-undo)
        (setq tabularium--filter-rules (append rules others))
        (setq-local tabularium--filter-fk-latest t)
        (tabularium--update-mode-name)
        (revert-buffer)
        (setq described
              (mapconcat (lambda (r)
                           (format "%s = %s"
                                   (tabularium--column-label
                                    (car (plist-get r :columns)))
                                   (or (plist-get r :shown) (plist-get r :value))))
                         rules " and ")))
      (message "`%s' where %s%s  (%s to return)"
               (tabularium-table-label schema)
               described
               (if others
                   (format ", and %d rule%s of its own"
                           (length others) (if (cdr others) "s" ""))
                 "")
               (substitute-command-keys "\\[tabularium-view-parent]")))))

(defvar-local tabularium--fk-followed-from nil
  "The (SCHEMA . ROW-ID) this detail view was reached from, if any.
Set when a child view is opened from a parent row, so the way back is
the row that was left rather than the top of the parent table.")

(defun tabularium--with-scope-seeds (seeds)
  "Return SEEDS with the scopes of the foreign keys among them filled in.
SEEDS are (COLUMN . VALUE) pairs a new row starts with.  A scoped foreign key
among them names a parent row, with which the new row must agree on
the scope; so its scope columns are taken from that row, unless SEEDS
give them already.  A specimen entered from a procedure's rows starts
with the procedure's case."
  (let ((out (copy-sequence seeds)))
    (dolist (s seeds)
      (let* ((column (ignore-errors (tabularium--column-by-name (car s))))
             (fk (and column (tabularium-column-fk column)))
             (scope (and fk (tabularium--fk-scope fk)))
             (parent (and scope (tabularium--fk-parent fk)))
             (target (and parent (tabularium--fk-target fk)))
             (row (and target tabularium--db
                       (not (tabularium--blank-p (cdr s)))
                       (car (ignore-errors
                              (tabularium-db-query
                               tabularium--db
                               (format "SELECT %s FROM %s WHERE %s = ? LIMIT 1"
                                       (tabularium-db-sql-names (mapcar #'cdr scope))
                                       (tabularium-db-sql-name
                                        (tabularium-schema-table parent))
                                       (tabularium-db-sql-name target))
                               (list (cdr s))))))))
        (cl-loop for p in scope
                 for v in row
                 unless (assq (car p) out)
                 do (setq out (append out (list (cons (car p) v)))))))
    out))

(defun tabularium--fk-seeds ()
  "Return (COLUMN . VALUE) for each column of the foreign key of this view.

A row added where one parent's rows are shown belongs to that parent,
and the view's own filter already says which: its `:from-fk' rules.
Read from the filter rather than from the parent, so a view whose foreign key
rule was removed seeds nothing---it is showing the whole table again.
From a form, the answer is the view the form was opened from.  A
scoped foreign key among them brings its scope, from the parent row it names."
  (cond
   ((derived-mode-p 'tabularium-view-mode)
    (tabularium--with-scope-seeds
     (delq nil
           (mapcar (lambda (r)
                     (when (and (plist-get r :from-fk)
                                (eq (plist-get r :op) '=))
                       (cons (car (plist-get r :columns))
                             (plist-get r :value))))
                   tabularium--filter-rules))))
   ((and (boundp 'tabularium--form-source-buffer)
         (buffer-live-p tabularium--form-source-buffer))
    (with-current-buffer tabularium--form-source-buffer
      (tabularium--fk-seeds)))))

;;;###autoload (autoload 'tabularium-view-parent "tabularium" nil t)
(defun tabularium-view-parent (&optional shown)
  "Go back to the parent row this view was opened from.
With no such row, follows this schema's own foreign key outward instead---
so it means
\"up\" whether or not the view was opened from a parent row.

With SHOWN, interactively a prefix argument, shows instead the parent
rows of all the rows this view's filter keeps, by a foreign key rule on the
parent table: the cases of the procedures shown.  See
`tabularium-view-parents-of-shown'."
  (interactive "P")
  (cond
   (shown
    (tabularium-view-parents-of-shown))
   (tabularium--fk-followed-from
    (let ((schema (car tabularium--fk-followed-from))
          (id (cdr tabularium--fk-followed-from)))
      ;; A table that refers to itself is its own parent, and the row to
      ;; go back to may be one its own filter hides.
      (when (equal schema (tabularium--current-table))
        (setq tabularium--filter-rules
              (cl-remove-if (lambda (r) (plist-get r :from-fk))
                            tabularium--filter-rules))
        (setq-local tabularium--fk-followed-from nil))
      (let ((tabularium--switch-confirmed t))
        (tabularium-database-open schema))
      (tabularium-view)
      (tabularium--view-goto-position id nil)
      (message "Back in `%s'" (tabularium-table-label schema))))
   (t
    ;; The row first, then the question, so that no prompt leads nowhere.
    (let* ((row (tabularium--get-row-by-id
                 (or (tabulated-list-get-id)
                     (user-error "No row at point"))))
           (pair (tabularium-schema--outward-fk))
           (pairs (tabularium--fk-column-pairs (cdr pair) (car pair)))
           (empty (cl-find-if (lambda (p)
                                (let ((v (alist-get (car p) row)))
                                  (or (null v) (string-empty-p (format "%s" v)))))
                              pairs)))
      (when empty
        (user-error "`%s' is empty on this row" (car empty)))
      (let* ((parent (plist-get (cdr pair) :schema))
             (target (or (tabularium--parent-row-id parent pairs row)
                         (user-error "No row in `%s' matches the foreign key of this row"
                                     parent)))
             (tabularium--switch-confirmed t))
        (tabularium-database-open parent)
        (tabularium-view)
        (tabularium--view-goto-position target nil)
        ;; The parent's view keeps its filter, which may hide the row.
        (if (equal (tabulated-list-get-id) target)
            (message "In `%s'" (tabularium-table-label parent))
          (message "Row %s of `%s' is outside its filter"
                   target (tabularium-table-label parent))))))))

(defun tabularium-schema--outward-fk ()
  "Return the foreign key of this table to follow outward, as (COLUMN . FK).
Asked for when the table has several."
  (let ((fks (or (tabularium-schema-fks)
                 (user-error "This table refers to no other table"))))
    (if (= 1 (length fks))
        (car fks)
      (let ((n (tabularium--complete-column
                "Follow: "
                (mapcar (lambda (l) (format "%s" (car l))) fks)
                nil t)))
        (assq (intern n) fks)))))

;;;###autoload (autoload 'tabularium-view-parents-of-shown "tabularium" nil t)
(defun tabularium-view-parents-of-shown ()
  "Show the parent rows of every row that the filter of this view retains.
The parent table is narrowed by a foreign key rule naming the parents of
those rows, as following a foreign key to children narrows the child table:
filtered to robotic procedures, the cases that had one.  The rows
counted are all those the filter keeps, not only those on the page;
with a filter on a column computed in Emacs Lisp, the rows fetched.
The rule takes the place of a foreign key rule the parent's view had, and is
removed as any filter rule is.  A foreign key of several columns is not
followed this way."
  (interactive)
  (let* ((pair (tabularium-schema--outward-fk))
         (fk (cdr pair))
         (pairs (tabularium--fk-column-pairs fk (car pair)))
         (me (tabularium--current-table))
         (parent (plist-get fk :schema)))
    (when (cdr pairs)
      (user-error "`%s' is a foreign key of several columns; its parents of the rows shown cannot be named one column at a time"
                  (car pair)))
    (let* ((local (car (car pairs)))
           (target (cdr (car pairs)))
           (values
            (delete-dups
             (delq nil
                   (mapcar (lambda (v) (and (not (tabularium--blank-p v)) v))
                           (if (tabularium--post-fetch-p)
                               (mapcar (lambda (e)
                                         (alist-get local (tabularium--get-row-by-id (car e))))
                                       tabulated-list-entries)
                             (let ((where (delq nil
                                                (list (tabularium--build-filter-clause)
                                                      (tabularium--view-id-range-clause
                                                       (symbol-name (tabularium--primary-key-name)))))))
                               (mapcar #'car
                                       (tabularium-db-query
                                        tabularium--db
                                        (format "SELECT DISTINCT %s FROM %s%s"
                                                (tabularium-db-sql-name local)
                                                (tabularium-db-sql-name
                                                 (tabularium-schema-table))
                                                (if where
                                                    (concat " WHERE " (string-join where " AND "))
                                                  ""))))))))))
           (rule (list :type 'column :columns (list target) :op 'in
                       :value values :from-fk me)))
      (unless values
        (user-error "No row shown refers to `%s'" (tabularium-table-label parent)))
      (let ((tabularium--switch-confirmed t))
        (tabularium-database-open parent))
      (tabularium-view)
      (with-current-buffer (tabularium--view-buffer parent)
        (tabularium--filter-push-undo)
        (setq tabularium--filter-rules
              (cons rule (cl-remove-if #'tabularium--fk-rule-p tabularium--filter-rules)))
        (setq-local tabularium--filter-fk-latest t)
        (tabularium--update-mode-name)
        (revert-buffer))
      (message "%d row%s of `%s', the parents of the rows shown in `%s'  (%s to widen)"
               (length values) (if (cdr values) "s" "")
               (tabularium-table-label parent)
               (tabularium-table-label me)
               (substitute-command-keys "\\[tabularium-view-widen]")))))

;;; ** 5.6 Referential Integrity

(defun tabularium-schema--repair-set (id values)
  "Set the columns of row ID to VALUES, and return the means of undoing it.
VALUES is an alist of (COLUMN . VALUE), every column of one foreign key.
They are written by one statement: a foreign key over several columns
holds on each statement, and setting one column of it at a time passed
through a pair that names no parent row, which the database refused.

Returned rather than recorded: a repair sets every column of a foreign key on
every row it names, and one answer to one question should be one undo
rather than one per row and column."
  (let ((row (tabularium--get-row-by-id id)))
    (tabularium-db-update tabularium--db (tabularium-schema-table)
                          values (tabularium--primary-key-name) id)
    (mapcar (lambda (pair)
              (list :type 'update :row id :column (car pair)
                    :old (cdr (assq (car pair) row)) :new (cdr pair)
                    :schema (tabularium--current-table)))
            values)))

(defun tabularium-schema--orphan-rows (column fk)
  "Return the row ids whose COLUMN names no row through FK, with the value."
  (let* ((parent (tabularium--fk-parent fk))
         (target (and parent (tabularium--fk-target fk)))
         (ptable (and parent (tabularium-schema-table parent)))
         (primary (tabularium-db-sql-name (tabularium--primary-key-name))))
    (when (and ptable target)
      (ignore-errors
        (tabularium-db-query
         tabularium--db
         (let ((cols (plist-get fk :columns))
               (targets (plist-get fk :target)))
           (if (and (consp cols) (consp targets) (> (length cols) 1)
                    (= (length cols) (length targets)))
               ;; A row value against a row value, since another parent
               ;; may share one value of it.
               (format (concat "SELECT %s, %s FROM %s WHERE (%s) NOT IN "
                               "(SELECT %s FROM %s)")
                       primary
                       (mapconcat #'tabularium-db-sql-name cols " || '/' || ")
                       (tabularium-db-sql-name (tabularium-schema-table))
                       (tabularium-db-sql-names cols)
                       (tabularium-db-sql-names targets)
                       (tabularium-db-sql-name ptable))
             (let ((name (tabularium-db-sql-name column)))
               (format "SELECT %s, %s FROM %s WHERE %s IS NOT NULL \
AND %s != '' AND %s NOT IN (SELECT %s FROM %s)"
                       primary name (tabularium-db-sql-name (tabularium-schema-table))
                       name name name (tabularium-db-sql-name target)
                       (tabularium-db-sql-name ptable))))))))))

;;;###autoload (autoload 'tabularium-table-repair-orphans "tabularium" nil t)
(defun tabularium-table-repair-orphans ()
  "Find rows whose foreign key names no parent, and fix them.

`tabularium-table-check-integrity' reports these and stops there, which
leaves the one thing an existing database is most likely to have and
nothing to do about it---a table created before its foreign key was declared
carries no constraint, so the rows were never refused.

Three answers, per foreign key:

  Reassign   foreign key every orphan to one chosen parent row
  Clear      set the column to nil, which a nullable foreign key allows
  Delete     remove the rows

Undoable, so a wrong answer can be taken back."
  (interactive)
  (tabularium--ensure-db)
  (tabularium--ensure-writable "repair rows")
  (let ((fks (tabularium-schema-fks))
        (fixed 0))
    (unless fks
      (user-error "`%s' declares no foreign keys"
                  (tabularium-table-label (tabularium--current-table))))
    (dolist (pair fks)
      (let* ((column (car pair))
             (fk (cdr pair))
             (rows (tabularium-schema--orphan-rows column fk))
             (parent (tabularium--fk-parent fk)))
        (when rows
          (pcase (tabularium--read-action
                  (tabularium--prompt
                   "%d row%s %s a `%s' naming no row in `%s'.  Repair action"
                   (length rows) (if (= 1 (length rows)) "" "s")
                   (if (= 1 (length rows)) "has" "have")
                   column (tabularium-table-label
                           (plist-get fk :schema)))
                  '((?s "Skip" "Leave the rows as they are.")
                    (?r "Reassign" "Point the rows at a row of the parent, chosen next.")
                    (?c "Clear" "Empty the foreign key of the rows.")
                    (?d "Delete" "Delete the rows.")))
            ("Reassign"
             (let* ((pairs (tabularium--fk-column-pairs fk column))
                    (ptable (tabularium-schema-table parent))
                    ;; The parent rows, each shown as its key.  For a
                    ;; foreign key over several columns that is the whole
                    ;; tuple: picking one half would not name a row.
                    (rowsp (tabularium-db-query
                            tabularium--db
                            (format "SELECT %s FROM %s"
                                    (tabularium-db-sql-names (mapcar #'cdr pairs))
                                    (tabularium-db-sql-name ptable))))
                    (choices (mapcar
                              (lambda (r)
                                (cons (mapconcat (lambda (v) (format "%s" v))
                                                 r " / ")
                                      r))
                              rowsp))
                    (pick (completing-read
                           (tabularium--prompt "Assign to: ")
                           (mapcar #'car choices) nil t))
                    (vals (cdr (assoc pick choices))))
               (let (ops)
                 (dolist (r rows)
                   (setq ops (append (reverse (tabularium-schema--repair-set
                                               (car r)
                                               (cl-mapcar (lambda (p v) (cons (car p) v))
                                                          pairs vals)))
                                     ops))
                   (cl-incf fixed))
                 (tabularium--undo-push
                  (tabularium--as-one-operation (nreverse ops))))))
            ("Clear"
             (let (ops)
               (dolist (r rows)
                 (setq ops (append (reverse (tabularium-schema--repair-set
                                             (car r)
                                             (mapcar (lambda (p) (cons (car p) nil))
                                                     (tabularium--fk-column-pairs fk column))))
                                   ops))
                 (cl-incf fixed))
               (tabularium--undo-push
                (tabularium--as-one-operation (nreverse ops)))))
            ("Delete"
             ;; Through the same path as `D', since these rows may have
             ;; rows of their own.
             (let* ((ids (mapcar #'car rows))
                    (children (tabularium--child-rows-deep ids)))
               (tabularium--check-delete-policy ids children)
               (when (yes-or-no-p (tabularium--delete-prompt ids children))
                 (tabularium--delete-rows ids children)
                 (cl-incf fixed (length ids)))))
            (_ nil)))))
    (when (derived-mode-p 'tabularium-view-mode) (revert-buffer))
    (message "%s" (if (zerop fixed) "Nothing changed"
                    (format "Repaired %d row%s" fixed
                            (if (= 1 fixed) "" "s"))))))

;;;###autoload (autoload 'tabularium-table-check-integrity "tabularium" nil t)
(defun tabularium-table-check-integrity ()
  "Report the referential integrity of this table.

Names the foreign keys that cannot hold, and the rows that already
break them.

Four things go wrong with a foreign key, and they want different
answers: a referenced schema that is not loaded, one in a different
file (which SQLite
cannot enforce at all), a column that does not exist, and rows whose
value names no parent row.  The last is the one an existing database
is most likely to have, since a table created before its foreign key was
declared carries no constraint."
  (interactive)
  (tabularium--ensure-db)
  (let* ((me (tabularium--current-table))
         (file (tabularium--database-file))
         (problems '())
         (checked 0))
    (dolist (pair (tabularium-schema-fks))
      (cl-incf checked)
      (let* ((column (car pair))
             (fk (cdr pair))
             (parent-name (plist-get fk :schema))
             (parent (tabularium--fk-parent fk)))
        (cond
         ((null parent)
          (push (format-message "`%s' points at `%s', which is not loaded"
                                column parent-name)
                problems))
         ((not (equal (file-truename (expand-file-name (plist-get parent :file)))
                      (file-truename file)))
          (push (format-message "`%s' points at `%s' in another file; SQLite cannot enforce that"
                                column parent-name)
                problems))
         (t
          (let* ((target (tabularium--fk-target fk))
                 (ptable (tabularium-schema-table parent))
                 (orphans
                  (ignore-errors
                    (caar (tabularium-db-query
                           tabularium--db
                           (format "SELECT COUNT(*) FROM %s WHERE %s IS NOT NULL \
AND %s != '' AND %s NOT IN (SELECT %s FROM %s)"
                                   (tabularium-db-sql-name (tabularium-schema-table))
                                   (tabularium-db-sql-name column)
                                   (tabularium-db-sql-name column)
                                   (tabularium-db-sql-name column)
                                   (tabularium-db-sql-name target)
                                   (tabularium-db-sql-name ptable)))))))
            (when (and orphans (> orphans 0))
              (push (format-message "%d row%s %s a `%s' naming no row in `%s'"
                                    orphans (if (= 1 orphans) "" "s")
                                    (if (= 1 orphans) "has" "have")
                                    column
                                    (tabularium-table-label parent-name))
                    problems)))))))
    (if problems
        (message "%s" (tabularium--prompt
                       "`%s': %s"
                       (tabularium-table-label me)
                       (string-join (nreverse problems) "; ")))
      (message "%s" (tabularium--prompt
                     "`%s': %d foreign key%s, all satisfied"
                     (tabularium-table-label me)
                     checked (if (= 1 checked) "" "s"))))))

;;; * 6 Provide

(provide 'tabularium-schema)

;;; tabularium-schema.el ends here
