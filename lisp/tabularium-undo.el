;;; tabularium-undo.el --- Undo, redo, and the kill ring for Tabularium  -*- lexical-binding: t; -*-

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

;; Undo and redo for every change a table can take, and the kill
;; ring that cut and copied rows and columns are kept in.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'tabulated-list)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-complete)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--child-rows "tabularium-edit")
(declare-function tabularium--update-mode-name "tabularium-filter")
(declare-function tabularium--highlight-restore-state "tabularium-highlight")
(declare-function tabularium--paste-batch "tabularium-edit")
(declare-function tabularium--paste-column-batch "tabularium-edit")
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium--view-goto-position "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium--kill-ring)
(defvar tabularium-kill-ring-mode-map)

;;; * 1 Undo and Redo

;;; ** 1.1 The Rings

(defvar tabularium--undo-ring (make-hash-table :test 'equal)
  "Hash table mapping schema names to undo lists.
Each value is a list of undo operations, newest first.")

(defvar tabularium--redo-ring (make-hash-table :test 'equal)
  "Hash table mapping schema names to redo lists.
Each value is a list of redo operations, newest first.")

(defun tabularium--key-name-of (&optional schema)
  "Return the column that identifies a row of SCHEMA, as a symbol.

`rowid' for a key of several columns, since neither half names a row;
the key column itself otherwise.  SCHEMA defaults to the open one; undo
asks of the table a row came from, which a cascade may make another."
  (if (null schema)
      (tabularium--primary-key-name)
    (let ((keys (tabularium--primary-key-columns schema)))
      (if (cdr keys) 'rowid (plist-get (car keys) :name)))))

(defun tabularium--as-one-operation (ops)
  "Return OPS as a single operation, or nil when there are none.
One when there is one, a `multi' of them otherwise, so that one answer
to one question is one
`tabularium-table-undo' rather than one per row it touched."
  (cond ((null ops) nil)
        ((null (cdr ops)) (car ops))
        (t (list :type 'multi :ops ops))))

(defun tabularium-undo--keep-via (op inverse)
  "Return INVERSE carrying OP's `:via', when OP has one.
Only then, so an operation that never had one compares as before."
  (if-let* ((via (plist-get op :via)))
      (append inverse (list :via via))
    inverse))

(defun tabularium-undo--with-restored-rowid (data id schema)
  "Return DATA with `rowid' set to ID when SCHEMA is keyed on it.

Only then: for an ordinary key the id is already one of DATA's
columns, and writing a `rowid' beside it would be a second identity
for the same row."
  (if (and id (eq 'rowid (tabularium--key-name-of schema)))
      (cons (cons 'rowid id) data)
    data))

(defvar tabularium--shared-op-counter 0
  "The last token given to an operation that changed several tables.")

(defun tabularium-undo--ring (kind schema)
  "Return SCHEMA's KIND ring, where KIND is `undo' or `redo'."
  (gethash schema (if (eq kind 'undo)
                      tabularium--undo-ring
                    tabularium--redo-ring)))

(defun tabularium-undo--ring-set (kind schema stack)
  "Set SCHEMA's KIND ring to STACK."
  (puthash schema stack (if (eq kind 'undo)
                            tabularium--undo-ring
                          tabularium--redo-ring)))

;; An operation that changed several tables---a delete that reached
;; into its children---is ONE operation, recorded in every table it
;; touched.  The rule that keeps that sound: it is in all their undo
;; rings, or all their redo rings, or none, and every transition moves
;; it in all of them at once.
;;
;; Undoing it from one table can pull it out of the middle of another
;; table's ring.  That is safe because its footprint in each table is
;; exactly the rows it removed or cleared, and nothing done there
;; afterward can have touched rows that did not exist.  The exception
;; is a later row taking a removed row's key, which fails inside the
;; undo's transaction and changes nothing---the same exception plain
;; undo already has.
;;
;; Redo is only safe while no table it touched has changed since the
;; undo.  A new action clears its own table's redo ring, and forgets
;; any shared operation there in the other tables too, which is exactly
;; that condition.

(defun tabularium-undo--shared-forget (kind op &optional except)
  "Remove shared OP from the KIND ring of every table it touched but EXCEPT."
  (let ((token (plist-get op :shared)))
    (when token
      (dolist (schema (plist-get op :tables))
        (unless (equal schema except)
          (tabularium-undo--ring-set
           kind schema
           (cl-remove-if (lambda (o) (eql (plist-get o :shared) token))
                         (tabularium-undo--ring kind schema))))))))

(defun tabularium-undo--shared-push (kind op)
  "Push shared OP onto the KIND ring of every table it touched.
Clears nothing: this moves an existing operation between rings, it is
not a new action."
  (dolist (schema (plist-get op :tables))
    (tabularium-undo--ring-set kind schema (cons op (tabularium-undo--ring kind schema)))))

(defun tabularium-undo--carry-shared (from to)
  "Return TO marked as the same shared operation as FROM."
  (if (plist-get from :shared)
      (append (list :shared (plist-get from :shared)
                    :tables (plist-get from :tables))
              to)
    to))

(defun tabularium--record-shared (op)
  "Record OP, which changed several tables, in each of their histories.

As a new action in every one of them: each table was acted on, even
the ones acted on only because a row elsewhere pointed at them."
  (dolist (schema (plist-get op :tables))
    (tabularium--in-schema schema
      (tabularium--undo-push op))))

(defun tabularium-undo--refresh-tables (tables)
  "Revert every view buffer but this one that displays one of TABLES."
  (let ((here (current-buffer)))
    (dolist (b (buffer-list))
      (unless (eq b here)
        (with-current-buffer b
          (when (and (derived-mode-p 'tabularium-view-mode)
                     (member (tabularium--current-table) tables))
            (revert-buffer)))))))

(defun tabularium--undo-push (operation)
  "Push OPERATION onto the undo stack for current schema."
  (let* ((schema (tabularium--current-table))
         (stack (gethash schema tabularium--undo-ring)))
    (push operation stack)
    ;; A shared operation leaving this history leaves every history it is
    ;; in, or the tables would disagree about it.
    (when (> (length stack) tabularium-undo-limit)
      (dolist (dropped (nthcdr tabularium-undo-limit stack))
        (tabularium-undo--shared-forget 'undo dropped schema))
      (setq stack (seq-take stack tabularium-undo-limit)))
    (puthash schema stack tabularium--undo-ring)
    ;; A new action ends what could be redone, in the other tables too for
    ;; a shared redo.
    (dolist (op (gethash schema tabularium--redo-ring))
      (tabularium-undo--shared-forget 'redo op schema))
    (puthash schema nil tabularium--redo-ring)))

(defun tabularium-undo--pop ()
  "Pop and return the top undo operation, or nil if empty."
  (let* ((schema (tabularium--current-table))
         (stack (gethash schema tabularium--undo-ring)))
    (when stack
      (let ((op (pop stack)))
        (puthash schema stack tabularium--undo-ring)
        op))))

(defun tabularium-undo--redo-push (operation)
  "Push OPERATION onto the redo stack."
  (let* ((schema (tabularium--current-table))
         (stack (gethash schema tabularium--redo-ring)))
    (push operation stack)
    (puthash schema stack tabularium--redo-ring)))

(defun tabularium-undo--redo-pop ()
  "Pop and return the top redo operation, or nil if empty."
  (let* ((schema (tabularium--current-table))
         (stack (gethash schema tabularium--redo-ring)))
    (when stack
      (let ((op (pop stack)))
        (puthash schema stack tabularium--redo-ring)
        op))))

;;; ** 1.2 Changes of the View

(defun tabularium--filter-push-undo ()
  "Record the current filter stack so the next change can be undone.
Call before mutating `tabularium--filter-rules'."
  (tabularium--undo-push
   (list :type 'filter-change
         :old-filter (copy-sequence tabularium--filter-rules))))

(defun tabularium--sort-push-undo ()
  "Record the current sort keys so the next sort change can be undone.
Call before mutating `tabularium--sort-columns'."
  (tabularium--undo-push
   (list :type 'sort-change
         :old-sort (copy-sequence tabularium--sort-columns))))

;;; ** 1.3 Applying Operations

(defvar tabularium-undo--going nil
  "The rows the change being undone deletes, as (SCHEMA . ID) pairs.
Bound by `tabularium-undo--apply-or-restore' around the whole change.  A
row deleted with its children, as redoing a deletion that cascaded
does, has children only until the same change deletes them too.")

(defun tabularium-undo--deletions (op)
  "Return the rows undoing OP deletes, as (SCHEMA . ID) pairs.
The rows its insertions put in, in OP and every change within it."
  (append (and (eq (plist-get op :type) 'insert)
               (list (cons (or (plist-get op :schema) (tabularium--current-table))
                           (plist-get op :row))))
          (cl-mapcan #'tabularium-undo--deletions
                     (cl-remove-if-not #'consp (plist-get op :ops)))))

(defun tabularium-undo--op-edits-column-p (op)
  "Return non-nil when OP, or a change within it, edits a column."
  (or (eq (plist-get op :type) 'edit-column)
      (cl-some #'tabularium-undo--op-edits-column-p
               (cl-remove-if-not #'consp (plist-get op :ops)))))

(defconst tabularium-undo--row-op-types
  '(insert delete update paste unpaste yank unyank highlight
    filter-change sort-change view-reorder view-visibility freeze-change)
  "The kinds of undo operation that change rows or the view, not a schema.")

(defun tabularium-undo--op-rows-only-p (op)
  "Return non-nil when OP, and every change within it, spares the schemata.
Undoing or redoing such an operation keeps the compiled formulae; any
other, a kind not listed in `tabularium-undo--row-op-types' included, clears
them."
  (let ((ops (plist-get op :ops)))
    (and (memq (plist-get op :type) (cons 'multi tabularium-undo--row-op-types))
         (listp ops)
         (cl-every (lambda (o) (or (not (consp o)) (tabularium-undo--op-rows-only-p o)))
                   ops))))

(defun tabularium-undo--invalidate-after-op (op)
  "Invalidate the caches that undoing or redoing OP may have made stale."
  (if (tabularium-undo--op-rows-only-p op)
      (tabularium--invalidate-data-cache)
    (tabularium--invalidate-cache)))

(defun tabularium-undo--apply-undo-op (op)
  "Apply undo operation OP, returning its inverse for redo."
  (pcase (plist-get op :type)
    ('insert
     (let* ((id (plist-get op :row))
            (from (plist-get op :schema))
            (table (if from
                       (tabularium-schema-table from)
                     (tabularium-schema-table)))
            (key (tabularium--key-name-of from))
            ;; Rows entered since in other tables that refer to it,
            ;; deleted with it as one change, since foreign keys are
            ;; suspended.
            (children
             (delq nil
                   (mapcar (lambda (dep)
                             (and (cl-some (lambda (row)
                                             (not (member (cons (car dep) (car row))
                                                          tabularium-undo--going)))
                                           (nth 3 dep))
                                  dep))
                           (tabularium--in-schema from
                             (tabularium--child-rows (list id)))))))
       (when children
         (user-error "Row #%s has rows in %s referring to it, which undoing would orphan; delete the row instead"
                     id (tabularium--and-list
                         (mapcar (lambda (c) (format-message "`%s'" (car c)))
                                 children))))
       (tabularium-db-delete tabularium--db table key id)
       (tabularium-undo--keep-via
        op (list :type 'delete :row id
                 :data (plist-get op :data) :schema from))))
    ('delete
     ;; Into the table the row came from, which a cascade may have
     ;; snapshotted from a child schema.
     (let* ((data (plist-get op :data))
            (from (plist-get op :schema))
            (table (if from
                       (tabularium-schema-table from)
                     (tabularium-schema-table))))
       ;; The row it was, not a new row with the same contents: a
       ;; table keyed on several columns identifies rows by `rowid',
       ;; which `SELECT *' omits.
       (tabularium-db-insert tabularium--db table
                             (tabularium-undo--with-restored-rowid
                              data (plist-get op :row) from))
       (tabularium-undo--keep-via
        op (list :type 'insert :row (plist-get op :row)
                 :data data :schema from))))
    ('update
     ;; In the table the row lives in, which a delete that nulled a
     ;; child's foreign key changed.
     (let ((id (plist-get op :row))
           (column (plist-get op :column))
           (old-val (plist-get op :old))
           (new-val (plist-get op :new))
           (from (plist-get op :schema)))
       (tabularium-db-update tabularium--db
                             (if from
                                 (tabularium-schema-table from)
                               (tabularium-schema-table))
                             (list (cons column old-val))
                             (tabularium--key-name-of from) id)
       (tabularium-undo--keep-via
        op (list :type 'update :row id :column column :old new-val :new old-val
                 :schema from))))
    ('paste
     (let ((batch (plist-get op :batch))
           (inverse-ops '()))
       (dolist (sub-op (reverse (plist-get op :ops)))
         (push (tabularium-undo--apply-undo-op sub-op) inverse-ops))
       (push batch tabularium--kill-ring)
       (list :type 'unpaste :ops (nreverse inverse-ops) :batch batch)))
    ('unpaste
     (let ((batch (plist-get op :batch))
           (inverse-ops '()))
       (dolist (sub-op (reverse (plist-get op :ops)))
         (push (tabularium-undo--apply-undo-op sub-op) inverse-ops))
       (setq tabularium--kill-ring (delq batch tabularium--kill-ring))
       (list :type 'paste :ops (nreverse inverse-ops) :batch batch)))
    ('yank
     (let ((inverse-ops '()))
       (dolist (sub-op (reverse (plist-get op :ops)))
         (push (tabularium-undo--apply-undo-op sub-op) inverse-ops))
       (list :type 'unyank :ops (nreverse inverse-ops))))
    ('unyank
     (let ((inverse-ops '()))
       (dolist (sub-op (reverse (plist-get op :ops)))
         (push (tabularium-undo--apply-undo-op sub-op) inverse-ops))
       (list :type 'yank :ops (nreverse inverse-ops))))
    ('highlight
     ;; The snapshots taken before it are restored, and an op restoring
     ;; those taken after it is given for redo.
     (let ((before-runtime (plist-get op :before-runtime))
           (after-runtime (plist-get op :after-runtime))
           (before-schema (plist-get op :before-schema))
           (after-schema (plist-get op :after-schema))
           (before-suppressed (plist-get op :before-suppressed))
           (after-suppressed (plist-get op :after-suppressed)))
       (tabularium--highlight-restore-state
        before-runtime before-schema before-suppressed)
       (list :type 'highlight
             :before-runtime after-runtime
             :after-runtime before-runtime
             :before-schema after-schema
             :after-schema before-schema
             :before-suppressed after-suppressed
             :after-suppressed before-suppressed)))
    ('multi
     ;; In reverse order, in one transaction, so that undoing a bulk
     ;; operation is one commit.
     (let ((inverse-ops '()))
       (tabularium-db-with-transaction tabularium--db
         (dolist (sub-op (reverse (plist-get op :ops)))
           (push (tabularium-undo--apply-undo-op sub-op) inverse-ops)))
       ;; What it was, so that redoing it is described as doing it was.
       (append (list :type 'multi :ops (nreverse inverse-ops))
               (and (plist-get op :what) (list :what (plist-get op :what))))))
    ('add-column
     ;; Deletes the column with any values entered since; the operation
     ;; returned adds it again as it was.
     (tabularium--delete-column (plist-get op :column)))
    ('delete-column
     (let* ((name (plist-get op :column))
            (column-plist (plist-get op :column-plist))
            (position (plist-get op :position))
            (col-data (plist-get op :data))
            (name-str (symbol-name name))
            (schema-name (tabularium--current-table))
            (sql-type (tabularium-db-sql-type
                       tabularium--db (plist-get column-plist :type)))
            (primary-str (symbol-name (tabularium--primary-key-name)))
            (computed-p (tabularium--computed-column-p column-plist)))
       ;; A computed column has no stored column, so it returns to the
       ;; schema only.
       (unless computed-p
         (tabularium-db-execute tabularium--db
                                (format "ALTER TABLE %s ADD COLUMN %s %s"
                                        (tabularium-db-sql-name (tabularium-schema-table))
                                        (tabularium-db-sql-name name-str) sql-type)
                                nil)
         ;; Batched: one commit for the column.
         (tabularium-db-with-transaction tabularium--db
           (dolist (pair col-data)
             (tabularium-db-execute
              tabularium--db
              (format "UPDATE %s SET %s = ? WHERE %s = ?"
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name name-str)
                      (tabularium-db-sql-name primary-str))
              (list (cdr pair) (car pair))))))
       ;; At its old position, with the sort and order column that named
       ;; it.
       (let* ((schema (assoc schema-name tabularium-schemata))
              (plist (cdr schema))
              (columns (plist-get plist :columns))
              (pos (min (or position (length columns)) (length columns)))
              (new-columns (append (seq-take columns pos)
                                   (list column-plist)
                                   (seq-drop columns pos)))
              (props (plist-get op :schema-props)))
         (setq plist (plist-put plist :columns new-columns))
         (while props
           (setq plist (plist-put plist (pop props) (pop props))))
         (setf (cdr schema) plist)
         (tabularium--save-schema-to-file schema-name))
       (list :type 'add-column :column name
             :column-plist column-plist)))
    ('reorder-columns
     (let* ((old-order (plist-get op :old-order))
            (schema-name (tabularium--current-table))
            (schema (assoc schema-name tabularium-schemata))
            (plist (cdr schema))
            (columns (plist-get plist :columns))
            (current-order (mapcar (lambda (f) (plist-get f :name)) columns))
            (new-columns (mapcar (lambda (name)
                                   (cl-find-if (lambda (f) (eq (plist-get f :name) name))
                                               columns))
                                 old-order)))
       (setf (cdr schema) (plist-put plist :columns new-columns))
       (tabularium--save-schema-to-file schema-name)
       (setq tabularium--column-order nil)
       (list :type 'reorder-columns :old-order current-order)))
    ('filter-change
     (let ((current (copy-sequence tabularium--filter-rules)))
       (setq tabularium--filter-rules (plist-get op :old-filter))
       (tabularium--update-mode-name)
       (list :type 'filter-change :old-filter current)))
    ('sort-change
     (let ((current (copy-sequence tabularium--sort-columns)))
       (setq tabularium--sort-columns (plist-get op :old-sort))
       (list :type 'sort-change :old-sort current)))
    ('view-reorder
     (let ((current tabularium--column-order))
       (setq tabularium--column-order (plist-get op :old-order))
       (list :type 'view-reorder :old-order current)))
    ('formula-change
     ;; Nil included: removing a formula is a change like any other.
     (let* ((name (plist-get op :column))
            (schema-name (tabularium--current-table))
            (schema (assoc schema-name tabularium-schemata))
            (plist (cdr schema))
            (columns (plist-get plist :columns))
            (column (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns))
            (current (plist-get column :computed))
            (restored (plist-put (copy-sequence column)
                                 :computed (plist-get op :old-computed))))
       (setf (cdr schema)
             (plist-put plist :columns
                        (mapcar (lambda (f)
                                  (if (eq (plist-get f :name) name) restored f))
                                columns)))
       (tabularium--save-schema-to-file schema-name)
       (tabularium--invalidate-cache)
       (list :type 'formula-change :column name :old-computed current)))
    ('relabel-column
     (let* ((name (plist-get op :column))
            (schema-name (tabularium--current-table))
            (schema (assoc schema-name tabularium-schemata))
            (plist (cdr schema))
            (columns (plist-get plist :columns))
            (column (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns))
            (current (plist-get column :label))
            (restored (plist-put (copy-sequence column)
                                 :label (plist-get op :old-label))))
       (setf (cdr schema)
             (plist-put plist :columns
                        (mapcar (lambda (f)
                                  (if (eq (plist-get f :name) name) restored f))
                                columns)))
       (tabularium--save-schema-to-file schema-name)
       (list :type 'relabel-column :column name :old-label current)))
    ('freeze-change
     (let ((current (copy-sequence tabularium--frozen-ids)))
       (setq tabularium--frozen-ids (plist-get op :old-frozen))
       (list :type 'freeze-change :old-frozen current)))
    ('view-visibility
     (let ((current (copy-sequence tabularium--hidden-columns)))
       (setq tabularium--hidden-columns (plist-get op :old-hidden))
       (list :type 'view-visibility :old-hidden current)))
    ('edit-column
     (let* ((old-column-plist (plist-get op :old-column-plist))
            (current-name (plist-get op :new-name))
            (original-name (plist-get old-column-plist :name))
            (filled-ids (plist-get op :filled-ids))
            (schema-name (tabularium--current-table)))
       (when filled-ids
         (let* ((col-str (tabularium-db-sql-name current-name))
                (primary-str (tabularium-db-sql-name (tabularium--primary-key-name)))
                (placeholders (mapconcat (lambda (_) "?") filled-ids ", ")))
           (tabularium-db-execute
            tabularium--db
            (format "UPDATE %s SET %s = '' WHERE %s IN (%s)"
                    (tabularium-db-sql-name (tabularium-schema-table)) col-str
                    primary-str placeholders)
            filled-ids)))
       (unless (eq current-name original-name)
         (tabularium-db-execute tabularium--db
                                (format "ALTER TABLE %s RENAME COLUMN %s TO %s"
                                        (tabularium-db-sql-name (tabularium-schema-table))
                                        (tabularium-db-sql-name current-name)
                                        (tabularium-db-sql-name original-name))
                                nil)
         (dolist (other (tabularium--rename-column-references
                         schema-name current-name original-name))
           (tabularium--save-schema-to-file other)))
       (let* ((schema (assoc schema-name tabularium-schemata))
              (plist (cdr schema))
              (cur-columns (plist-get plist :columns))
              (column (cl-find-if (lambda (f) (eq (plist-get f :name) current-name))
                                  cur-columns))
              (current-column-plist (copy-sequence column)))
         (when column
           ;; The whole old plist, since the edit may have changed any
           ;; attribute.
           (setq cur-columns
                 (mapcar (lambda (f)
                           (if (eq (plist-get f :name) current-name)
                               (copy-sequence old-column-plist)
                             f))
                         cur-columns))
           (setf (cdr schema) (plist-put plist :columns cur-columns)))
         (tabularium--save-schema-to-file schema-name)
         ;; With the filled ids, so that redo fills them again.
         (list :type 'edit-column
               :old-column-plist current-column-plist
               :new-name original-name
               :filled-ids filled-ids))))))

(defun tabularium-undo--apply-or-restore (op kind)
  "Apply OP from the KIND ring, or put it back there if it cannot be.

A failed undo changed nothing---a multi-part one runs in a single
transaction---so it should still be there to try again.  Popped and
lost, it took the history with it: the likeliest cause is a later row
having taken a removed row's key, and clearing that is exactly when
the user will want to retry."
  (condition-case err
      (tabularium--with-deferred-fks
        (let ((tabularium-undo--going (tabularium-undo--deletions op)))
          (tabularium-undo--apply-undo-op op)))
    (error
     (let ((schema (tabularium--current-table)))
       (tabularium-undo--ring-set kind schema
                                  (cons op (tabularium-undo--ring kind schema))))
     (let ((said (tabularium--constraint-message err)))
       (if said
           (user-error "Cannot %s: %s" kind said)
         (signal (car err) (cdr err)))))))

;;; ** 1.4 Undoing and Redoing

;;;###autoload (autoload 'tabularium-table-undo "tabularium" nil t)
(defun tabularium-table-undo (&optional history)
  "Undo the last operation on this table.
Covers row operations (insert, delete, update, paste) and
column operations (add, delete, reorder).

Each table keeps its own history.  A delete that reached other tables
through a foreign key---the rows it removed or cleared there---is one
operation in all of them, so it can be undone from any, and undoing
it restores every table it touched.

With a prefix argument HISTORY, undo nothing, and show the history of
the table instead, as `tabularium-table-undo-history' does."
  (interactive "P")
  (tabularium--ensure-db)
  (if history
      (tabularium-table-undo-history)
    (tabularium-undo--undo-last)))

(defun tabularium-undo--undo-last ()
  "Undo the last operation on this table, for `tabularium-table-undo'."
  (if-let* ((op (tabularium-undo--pop)))
      (let ((redo-op (tabularium-undo--carry-shared
                      op (tabularium-undo--apply-or-restore op 'undo))))
        ;; A column's choices put back are taken by the table only
        ;; once rebuilt, which cannot run inside the undo itself.
        (when (tabularium-undo--op-edits-column-p op)
          (tabularium--sync-choice-checks (tabularium--current-table)))
        (if (plist-get op :shared)
            ;; Out of every table's history at once, and into every
            ;; table's redo---so it can be redone from any of them.
            (progn
              (tabularium-undo--shared-forget 'undo op (tabularium--current-table))
              (tabularium-undo--shared-push 'redo redo-op))
          (tabularium-undo--redo-push redo-op))
        (tabularium-undo--invalidate-after-op op)
        (when (derived-mode-p 'tabularium-view-mode)
          (let ((saved-id (tabulated-list-get-id))
                (saved-col (tabularium--column-name-at-point)))
            (revert-buffer)
            (tabularium--view-goto-position saved-id saved-col)))
        (when (plist-get op :shared)
          (tabularium-undo--refresh-tables (plist-get op :tables)))
        (message "Undo: %s" (tabularium-undo--describe-op op)))
    (message "Nothing to undo")))

;;;###autoload (autoload 'tabularium-table-redo "tabularium" nil t)
(defun tabularium-table-redo ()
  "Redo the last operation undone on this table.
Covers row operations (insert, delete, update, paste) and
column operations (add, delete, reorder).

A delete that reached other tables can be redone from any of them,
until one of those tables does something new: then it can be redone
from none, since that table may have built on the undone state."
  (interactive)
  (tabularium--ensure-db)
  (if-let* ((op (tabularium-undo--redo-pop)))
      ;; Marked shared here, once, so that the message describes the
      ;; operation recorded.
      (let ((undo-op (tabularium-undo--carry-shared
                      op (tabularium-undo--apply-or-restore op 'redo))))
        (when (tabularium-undo--op-edits-column-p op)
          (tabularium--sync-choice-checks (tabularium--current-table)))
        (if (plist-get op :shared)
            (progn
              (tabularium-undo--shared-forget 'redo op (tabularium--current-table))
              (tabularium-undo--shared-push 'undo undo-op))
          (let* ((schema (tabularium--current-table))
                 (stack (gethash schema tabularium--undo-ring)))
            (push undo-op stack)
            (puthash schema stack tabularium--undo-ring)))
        (tabularium-undo--invalidate-after-op op)
        (when (derived-mode-p 'tabularium-view-mode)
          (let ((saved-id (tabulated-list-get-id))
                (saved-col (tabularium--column-name-at-point)))
            (revert-buffer)
            (tabularium--view-goto-position saved-id saved-col)))
        (when (plist-get op :shared)
          (tabularium-undo--refresh-tables (plist-get op :tables)))
        ;; The action performed again, not the inverse popped, so that
        ;; redoing reads as its undo did.
        (message "Redo: %s" (tabularium-undo--describe-op undo-op)))
    (message "Nothing to redo")))

;;; ** 1.5 Undo History

(defun tabularium-undo--describe-cascade (op)
  "Describe OP, a delete that also changed rows referring to what it removed.

Each table is named with the action that reached it, as the schema
names it---\"cascade to 2 rows in Labs\", \"set null on 1 row in
Notes\"---since that is the connection between the rows: \"reaching 2
in Labs\" said the rows changed, not why undoing in `Labs' had just
changed `Visits'.  Rows are counted once: a foreign key over two columns
records two changes for each row it sets null."
  (let (own parent groups)
    (dolist (sub (plist-get op :ops))
      (let ((schema (plist-get sub :schema))
            (via (plist-get sub :via))
            (row (plist-get sub :row)))
        (if (null via)
            (progn (setq parent (or parent schema))
                   (cl-pushnew row own :test #'equal))
          (let ((cell (or (assoc (cons via schema) groups)
                          (car (push (list (cons via schema)) groups)))))
            (cl-pushnew row (cdr cell) :test #'equal)))))
    (setq groups (nreverse groups))
    (let ((clauses
           (mapcar
            (lambda (via)
              (concat (pcase via
                        ('cascade "cascade to ")
                        ('set-null "set null on ")
                        (_ "change "))
                      (tabularium--and-list
                       (tabularium--first-three
                        (mapcar (lambda (g)
                                  (let ((k (length (cdr g))))
                                    (format-message "%d row%s in `%s'" k (if (= 1 k) "" "s")
                                                    (tabularium-table-label (cdar g)))))
                                (cl-remove-if-not (lambda (g) (eq (caar g) via))
                                                  groups))))))
            (delete-dups (mapcar #'caar groups)))))
      (format-message "delete %d row%s in `%s'%s"
                      (length own) (if (= 1 (length own)) "" "s")
                      (tabularium-table-label
                       (or parent (car (plist-get op :tables))))
                      (mapconcat (lambda (c) (concat ", " c)) clauses "")))))

(defun tabularium-undo--describe-paste (verb op)
  "Describe OP, a paste or a yank, as VERB and what it put in.
The rows or columns of its batch, or for a yank, which keeps none, the
rows it inserted: its changes count the rows renumbered to make room
as well."
  (let* ((batch (plist-get op :batch))
         (columns (eq (plist-get batch :type) 'columns))
         (n (cond (columns (length (plist-get batch :columns)))
                  (batch (length (plist-get batch :rows)))
                  (t (cl-count-if (lambda (o) (memq (plist-get o :type) '(insert delete)))
                                  (plist-get op :ops))))))
    (format "%s %d %s%s" verb n (if columns "column" "row") (if (= n 1) "" "s"))))

(defun tabularium-undo--describe-op (op)
  "Return human-readable description of OP.
A delete that reached child rows---in other tables, or its own---is
described by those relationships; anything else by what it did."
  (if (or (plist-get op :shared)
          (cl-some (lambda (sub) (and (consp sub) (plist-get sub :via)))
                   (and (listp (plist-get op :ops)) (plist-get op :ops))))
      (tabularium-undo--describe-cascade op)
    (tabularium-undo--describe-local op)))

(defun tabularium-undo--describe-local (op)
  "Describe OP, which changed one table."
  (pcase (plist-get op :type)
    ('insert (format "insert #%s" (plist-get op :row)))
    ('delete (format "delete #%s" (plist-get op :row)))
    ('update (format "update #%s.%s" (plist-get op :row) (plist-get op :column)))
    ((and (or 'paste 'unpaste 'yank 'unyank) type)
     (tabularium-undo--describe-paste (symbol-name type) op))
    ('multi (or (plist-get op :what)
                (format "%d operations" (length (plist-get op :ops)))))
    ('add-column (format "add column %s" (plist-get op :column)))
    ('delete-column (format "delete column %s" (plist-get op :column)))
    ('reorder-columns "reorder columns")
    ('view-reorder "reorder columns")
    ('view-visibility "show/hide columns")
    ('freeze-change "freeze/unfreeze rows")
    ('relabel-column (format "relabel column %s" (plist-get op :column)))
    ('formula-change (format "change formula for %s" (plist-get op :column)))
    ('sort-change "change sort")
    ('filter-change "change filter")
    ('edit-column (format "edit column %s"
                          (plist-get op :new-name)))
    ('highlight
     (let* ((active (lambda (rt sc su)
                      (+ (length rt) (- (length sc) (length su)))))
            (d (- (funcall active (plist-get op :after-runtime)
                           (plist-get op :after-schema)
                           (plist-get op :after-suppressed))
                  (funcall active (plist-get op :before-runtime)
                           (plist-get op :before-schema)
                           (plist-get op :before-suppressed)))))
       (cond ((> d 0) (format "add %d highlight rule%s"
                              d (if (= d 1) "" "s")))
             ((< d 0) (format "remove %d highlight rule%s"
                              (- d) (if (= d -1) "" "s")))
             (t "change highlight rules"))))))

;;;###autoload (autoload 'tabularium-table-undo-history "tabularium" nil t)
(defun tabularium-table-undo-history ()
  "Show the undo and redo history of the current table.
A delete that reached other tables appears in each of their histories."
  (interactive)
  (let* ((schema (tabularium--current-table))
         (undo-stack (gethash schema tabularium--undo-ring))
         (redo-stack (gethash schema tabularium--redo-ring)))
    (with-help-window "*Tabularium History*"
      (princ (format "Operation history for %s\n" schema))
      (princ (make-string 40 ?─))
      (princ "\n\nUndo stack:\n")
      (if undo-stack
          (cl-loop for op in undo-stack
                   for i from 1
                   do (princ (format "  %d. %s\n" i (tabularium-undo--describe-op op))))
        (princ "  (empty)\n"))
      (princ "\nRedo stack:\n")
      (if redo-stack
          (cl-loop for op in redo-stack
                   for i from 1
                   do (princ (format "  %d. %s\n" i (tabularium-undo--describe-op op))))
        (princ "  (empty)\n")))))

;;; * 2 Kill Ring

;;; ** 2.1 The Ring

(defvar tabularium--kill-ring nil
  "Kill ring for copied/cut rows and columns.
Each element is a batch plist with :schema, :type, and :rows or :columns.")

(defcustom tabularium-kill-ring-max 10
  "Maximum number of batches in the tabularium kill ring."
  :type 'integer
  :group 'tabularium-undo)

(defun tabularium-kill-ring-clear ()
  "Clear the Tabularium kill ring."
  (interactive)
  (setq tabularium--kill-ring nil)
  (when (derived-mode-p 'tabularium-kill-ring-mode)
    (tabularium-kill-ring-refresh))
  (message "Kill ring cleared"))

(defun tabularium--add-to-kill-ring (schema rows &optional type)
  "Add ROWS from SCHEMA as a new batch at front of kill ring.
TYPE is `rows' (default) or `columns'.  For rows, ROWS is a list of
alists.  For columns, ROWS is a list of column plists."
  (let ((batch-type (or type 'rows)))
    (push (if (eq batch-type 'columns)
              (list :schema schema :type 'columns :columns rows)
            (list :schema schema :type 'rows :rows rows))
          tabularium--kill-ring)
    (when (> (length tabularium--kill-ring) tabularium-kill-ring-max)
      (setq tabularium--kill-ring
            (seq-take tabularium--kill-ring tabularium-kill-ring-max)))))

(defun tabularium--peek-kill-ring ()
  "Return the first batch from kill ring without removing it."
  (car tabularium--kill-ring))

(defun tabularium--kill-ring-batch-type (batch)
  "Return the type of BATCH: `rows' or `columns'.
Legacy batches without :type are treated as rows."
  (or (plist-get batch :type) 'rows))

;;; ** 2.2 Kill Ring Buffer

(defvar-local tabularium-undo--kill-ring-source-buffer nil
  "Buffer to paste into from kill ring view.")

(defvar-local tabularium-undo--kill-ring-first-line nil
  "Line number of first batch row in kill ring buffer.")

(defvar-local tabularium-undo--kill-ring-last-line nil
  "Line number of last batch row in kill ring buffer.")

(defvar-local tabularium-undo--kill-ring-batch-lines nil
  "Alist of (LINE-NUMBER . BATCH-NUM) for batch header navigation.")

(defun tabularium-kill-ring-view ()
  "Show the contents of the Tabularium kill ring."
  (interactive)
  (let ((source-buf (current-buffer))
        (buf (tabularium--kept-buffer "*Tabularium Kill Ring*"
                                      'tabularium-kill-ring-mode t)))
    (with-current-buffer buf
      (tabularium-undo--kill-ring-render source-buf))
    (tabularium--pop-to-buffer buf)))

(defun tabularium-undo--kill-ring-render (&optional source-buf)
  "Render the kill ring buffer contents.
SOURCE-BUF is the buffer to paste into; preserved across refreshes."
  (let ((inhibit-read-only t)
        (first-line nil)
        (last-line nil)
        (batch-lines '())
        (src (or source-buf tabularium-undo--kill-ring-source-buffer)))
    (erase-buffer)
    (insert (tabularium--make-box-header "Tabularium Kill Ring" 80) "\n")
    (insert "\n")
    (if (null tabularium--kill-ring)
        ;; A blank line under it as well as over, so the one word sits
        ;; between the header and the footer rather than against one.
        (insert "  (empty)\n\n")
      (let ((batch-num 0))
        (dolist (batch tabularium--kill-ring)
          (cl-incf batch-num)
          (let* ((schema (plist-get batch :schema))
                 (columns-of (plist-get (tabularium--get-schema schema) :columns))
                 (label-of (lambda (name)
                             (or (plist-get (cl-find name columns-of
                                                     :key (lambda (c) (plist-get c :name)))
                                            :label)
                                 name)))
                 (batch-type (tabularium--kill-ring-batch-type batch))
                 (start (point))
                 (line-num (line-number-at-pos)))
            (unless first-line (setq first-line line-num))
            (setq last-line line-num)
            (push (cons line-num batch-num) batch-lines)
            (insert (propertize
                     (format "  Batch %d" batch-num)
                     'face 'font-lock-keyword-face
                     'tabularium-batch-num batch-num))
            (if (eq batch-type 'columns)
                (let ((columns (plist-get batch :columns)))
                  (insert (format "  %s: %d %s\n"
                                  (tabularium-table-label schema) (length columns)
                                  (if (= 1 (length columns)) "column" "columns")))
                  (let ((col-num 0))
                    (dolist (col columns)
                      (cl-incf col-num)
                      (when (<= col-num 5)
                        (let* ((name (or (plist-get (plist-get col :column-plist) :label)
                                         (plist-get col :column)))
                               (col-type (plist-get (plist-get col :column-plist) :type))
                               (data-count (length (plist-get col :data))))
                          (insert (format "    %d. %s (%s, %d values)\n"
                                          col-num name col-type data-count))))
                      (when (= col-num 6)
                        (insert (format "    … and %d more\n"
                                        (- (length columns) 5)))))))
              (let ((rows (plist-get batch :rows)))
                (insert (format "  %s: %d %s\n"
                                (tabularium-table-label schema) (length rows)
                                (if (= 1 (length rows)) "row" "rows")))
                (let ((row-num 0))
                  (dolist (row rows)
                    (cl-incf row-num)
                    (when (<= row-num 3)
                      (let ((preview (mapconcat
                                      (lambda (pair)
                                        (format "%s=%s"
                                                (funcall label-of (car pair))
                                                (truncate-string-to-width
                                                 (format "%s" (cdr pair)) 20 nil nil "…")))
                                      (seq-take row 3) ", ")))
                        (insert (format "    %d. %s\n" row-num preview))))
                    (when (= row-num 4)
                      (insert (format "    … and %d more\n" (- (length rows) 3))))))))
            (put-text-property start (point) 'tabularium-batch-num batch-num)
            (insert "\n")))))
    (insert (tabularium--make-box-footer 80) "\n")
    (insert (format "  Total: %d %s\n\n"
                    (length tabularium--kill-ring)
                    (if (= 1 (length tabularium--kill-ring)) "batch" "batches")))
    (insert (tabularium--hint-line
             tabularium-kill-ring-mode-map
             '("Paste" (tabularium-kill-ring-paste-selected "V"))
             '("Clear" (tabularium-kill-ring-clear "X"))
             '("Refresh" (tabularium-kill-ring-refresh "g")
               (tabularium-kill-ring-refresh "="))
             '("Quit" (quit-window "q")))
            (tabularium--hint-line
             tabularium-kill-ring-mode-map
             '("Navigate" (tabularium-kill-ring-next-batch "TAB")
               (tabularium-kill-ring-previous-batch "<backtab>" "S-TAB"))
             '("Next/Prev" (tabularium-kill-ring-next-batch "n")
               (tabularium-kill-ring-previous-batch "p"))))
    (tabularium-kill-ring-mode)
    (setq tabularium-undo--kill-ring-source-buffer src)
    (setq tabularium-undo--kill-ring-first-line (or first-line 3))
    (setq tabularium-undo--kill-ring-last-line (or last-line 3))
    (setq tabularium-undo--kill-ring-batch-lines (nreverse batch-lines))
    (goto-char (point-min))
    (when first-line
      (forward-line (1- first-line)))))

(defun tabularium-kill-ring-refresh ()
  "Draw the kill ring buffer again, as the ring now stands."
  (interactive)
  (when (derived-mode-p 'tabularium-kill-ring-mode)
    (tabularium-undo--kill-ring-render)))

(defun tabularium-kill-ring-next-batch ()
  "Move to the next batch in the kill ring buffer."
  (interactive)
  (let* ((current-line (line-number-at-pos))
         (next (cl-find-if (lambda (bl) (> (car bl) current-line))
                           tabularium-undo--kill-ring-batch-lines)))
    (if next
        (progn (goto-char (point-min)) (forward-line (1- (car next))))
      (message "Last batch"))))

(defun tabularium-kill-ring-previous-batch ()
  "Move to the previous batch in the kill ring buffer."
  (interactive)
  (let* ((current-line (line-number-at-pos))
         (prev (cl-find-if (lambda (bl) (< (car bl) current-line))
                           (reverse tabularium-undo--kill-ring-batch-lines))))
    (if prev
        (progn (goto-char (point-min)) (forward-line (1- (car prev))))
      (message "First batch"))))

(defun tabularium-kill-ring-paste-selected ()
  "Paste the batch at point in the kill ring buffer.
If point is on a batch, paste that batch.  Otherwise paste the top batch.
Automatically detects whether the batch contains rows or columns.
The batch is removed from the kill ring once pasted, as a paste with a
prefix argument removes it, and undoing the paste puts it back."
  (interactive)
  (unless tabularium--kill-ring
    (user-error "Kill ring is empty"))
  (let* ((batch-num (get-text-property (point) 'tabularium-batch-num))
         (batch-idx (1- (or batch-num 1)))
         (batch (nth batch-idx tabularium--kill-ring))
         (batch-type (tabularium--kill-ring-batch-type batch))
         (source-buf tabularium-undo--kill-ring-source-buffer))
    (unless (and (buffer-live-p source-buf)
                 (with-current-buffer source-buf
                   (derived-mode-p 'tabularium-view-mode)))
      (user-error "Source view buffer is no longer available"))
    ;; Asked of the view pasted into, not the open table; the batch stays
    ;; in the ring until pasted.
    (with-current-buffer source-buf
      (tabularium--ensure-writable "paste")
      (if (eq batch-type 'columns)
          (tabularium--paste-column-batch batch t)
        (tabularium--paste-batch batch nil nil t)))
    (tabularium-kill-ring-refresh)))

(defvar tabularium-kill-ring-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "V") #'tabularium-kill-ring-paste-selected)
    (define-key map (kbd "X") #'tabularium-kill-ring-clear)
    (define-key map (kbd "g") #'tabularium-kill-ring-refresh)
    (define-key map (kbd "=") #'tabularium-kill-ring-refresh)
    (define-key map (kbd "TAB") #'tabularium-kill-ring-next-batch)
    (define-key map (kbd "<backtab>") #'tabularium-kill-ring-previous-batch)
    (define-key map (kbd "n") #'tabularium-kill-ring-next-batch)
    (define-key map (kbd "p") #'tabularium-kill-ring-previous-batch)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-kill-ring-mode'.")

(define-derived-mode tabularium-kill-ring-mode special-mode "Tabularium Kill Ring"
  "Mode for viewing the tabularium kill ring.")

;;; * 3 Provide

(provide 'tabularium-undo)

;;; tabularium-undo.el ends here
