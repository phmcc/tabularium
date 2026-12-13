;;; tabularium-entry.el --- The form, prompted entry, and quick entry for Tabularium  -*- lexical-binding: t; -*-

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

;; Entering and editing rows: the form, prompted entry, quick entry,
;; and the buffer in which a long value is edited.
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
(require 'tabularium-undo)
(require 'tabularium-registry)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium-fk-display-text "tabularium-api")
(declare-function tabularium-select-rows "tabularium-api")
(declare-function tabularium--row-selection "tabularium-filter")
(declare-function tabularium--check-delete-policy "tabularium-edit")
(declare-function tabularium--column-name-at-point "tabularium-edit")
(declare-function tabularium--delete-prompt "tabularium-edit")
(declare-function tabularium--delete-rows "tabularium-edit")
(declare-function tabularium--child-rows-deep "tabularium-edit")
(declare-function tabularium--id-at-point "tabularium-view")
(declare-function tabularium--view-buffer "tabularium-view")
(declare-function tabularium-view "tabularium-view")
(declare-function tabularium--view-goto-position "tabularium-view")
(declare-function tabularium-view-goto-id "tabularium-view")
(declare-function tabularium--view-top-line "tabularium-view")
(declare-function tabularium--view-show-from "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;;; * 1 Rows and Their Defaults

(defun tabularium-entry--compute-default (column)
  "Compute the default value for COLUMN.
The symbols `today' and `now' are resolved based on the column's
`:type'.  Resolution rules:

  `today' → today's date in `tabularium-date-format'.
  `now' on a `time' column → current time in `tabularium-time-format'.
  `now' on a `date' column → today's date in `tabularium-date-format'.
  `now' on a `datetime' column → current timestamp in
                                `tabularium-datetime-format'.
  `now' on any other type → current timestamp in
                            `tabularium-datetime-format'.

Other values are returned as-is, with functions called with no
arguments."
  (let ((default (plist-get column :default))
        (type (plist-get column :type)))
    (pcase default
      ('today (format-time-string tabularium-date-format))
      ('now (pcase type
              ('time (format-time-string tabularium-time-format))
              ('date (format-time-string tabularium-date-format))
              ('datetime (format-time-string tabularium-datetime-format))
              (_ (format-time-string tabularium-datetime-format))))
      ((pred functionp) (funcall default))
      (_ default))))

(defun tabularium-entry--next-id ()
  "Return the key the next row of the open table is to be given.
One past the largest key the table has given out, which is not always
one past the largest it holds: the key of a deleted row is not given
out again."
  (tabularium--ensure-db)
  (tabularium-db-next-key tabularium--db (tabularium-schema-table)
                          (symbol-name (tabularium--primary-key-name))))

(defun tabularium-entry--new-key-value ()
  "Return the value with which the key of a new row begins.
One past the largest a number has been, for a key that is one, or the
`rowid' of a key of several columns.  A key of text is entered with its
row, and begins with its default, or empty: one past the largest, it
was 1, for every row."
  (let ((key (tabularium--primary-column)))
    (if (memq (plist-get key :type) '(integer number))
        (tabularium-entry--next-id)
      (or (tabularium-entry--compute-default key) ""))))

(defun tabularium--get-row-by-id (id)
  "Get row with ID as an alist."
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (col-info (tabularium-entry--get-table-columns))
         (col-names (mapcar (lambda (c) (plist-get c :name)) col-info))
         (sql (format "SELECT * FROM %s WHERE %s = ?"
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name primary-name)))
         (row (tabularium-db-query-single tabularium--db sql (list id))))
    (when row
      (cl-mapcar #'cons col-names row))))

(defun tabularium-entry--get-table-columns ()
  "Get column information for current table."
  (tabularium-db-table-columns tabularium--db (tabularium-schema-table)))

(defun tabularium-entry--get-recent-row ()
  "Get the most recent row as an alist."
  (tabularium--ensure-db)
  (let* ((col-info (tabularium-entry--get-table-columns))
         (col-names (mapcar (lambda (c) (plist-get c :name)) col-info))
         (sql (format "SELECT * FROM %s ORDER BY rowid DESC LIMIT 1"
                      (tabularium-db-sql-name (tabularium-schema-table))))
         (row (tabularium-db-query-single tabularium--db sql)))
    (when row
      (cl-mapcar #'cons col-names row))))

;;; * 2 Form Buffer

;;; ** 2.1 Mode and State

(defvar-local tabularium--form-fields nil
  "List of column definitions for current form.")

(defvar-local tabularium--form-values nil
  "Alist of current column values.")

(defvar-local tabularium--form-original-values nil
  "Alist of original column values when form was opened.
Used to determine if changes have been made.")

(defvar-local tabularium-form-editing-id nil
  "ID of row being edited, or nil for new row.")

(defvar-local tabularium-entry--form-insert-before nil
  "Id of the row a new row goes before, in a table ordered by hand.
Nil places it as the table's own order places it: after the last row,
or where its data puts it.")

(defvar-local tabularium-entry--form-order-filled nil
  "The order value the form gave a new row by itself, or nil.
Given again when the row's group changes, while the order column still
holds it; an order value entered by hand is kept.")

(defvar-local tabularium-entry--form-just-filled nil
  "Columns the form filled by itself after the last column entered.
By autofill, or the order value of a new row; passed over when the
form moves on to the next empty column.")

(defvar-local tabularium--form-field-overlays nil
  "Alist of (column-name . overlay) for column value regions.")

(defvar-local tabularium-entry--form-current-field nil
  "Currently selected column name.")

(defvar-local tabularium-entry--form-computed-values nil
  "Alist of the computed columns of the row the form edits, and their values.
Read when the form of a saved row opens, and shown, not edited.")

(defvar-local tabularium-form-table nil
  "The internal name of the table of this form buffer.")

(defvar-local tabularium--form-source-buffer nil
  "Buffer from which the form was opened (e.g., view buffer).")

(defvar-local tabularium--form-source-column nil
  "Column name at point in the source buffer when the form was opened.")

(defvar-local tabularium--form-source-top-line nil
  "The line at the top of the source view's window when the form was opened.
The view is shown from it again once the row is saved, so that the rows
in sight stay where they were.")

(defun tabularium-entry--display-row-buffer (buf)
  "Display form buffer BUF according to `tabularium-form-display'.
Reuses an existing window showing BUF if one is available."
  (if (eq tabularium-form-display 'side)
      (tabularium--pop-to-buffer buf
                                 '((display-buffer-reuse-window
                                    display-buffer-in-direction)
                                   (direction . right)
                                   (window-width . 0.4)))
    (switch-to-buffer buf)))

(defface tabularium-form-current-field
  '((((class color) (background dark))
     :background "#3a3a5a" :extend t)
    (((class color) (background light))
     :background "#dce4f8" :extend t)
    (t :inherit highlight :extend t))
  "Face for the field at point in the form."
  :group 'tabularium-faces)

(defvar tabularium-form-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'tabularium-form-next-field)
    (define-key map (kbd "<backtab>") #'tabularium-form-previous-field)
    (define-key map (kbd "<down>") #'tabularium-form-next-field)
    (define-key map (kbd "<up>") #'tabularium-form-previous-field)
    (define-key map (kbd "M-]") #'tabularium-form-next-field)
    (define-key map (kbd "M-[") #'tabularium-form-previous-field)
    (define-key map (kbd "C-c C-n") #'tabularium-form-next-field)
    (define-key map (kbd "C-c C-p") #'tabularium-form-previous-field)
    (define-key map (kbd "RET") #'tabularium-form-edit-field)
    (define-key map (kbd "C-c C-e") #'tabularium-form-edit-field)
    (define-key map (kbd "C-c C-d") #'tabularium-form-set-default)
    (define-key map (kbd "=") #'tabularium-form-set-default)
    (define-key map (kbd "C-c C-r") #'tabularium-form-clear-field)
    (define-key map (kbd "DEL") #'tabularium-form-clear-field)
    (define-key map (kbd "<delete>") #'tabularium-form-clear-field)
    (define-key map (kbd "<deletechar>") #'tabularium-form-clear-field)
    (define-key map (kbd "x") #'tabularium-form-clear-field)
    (define-key map (kbd "X") #'tabularium-form-clear-and-edit)
    (define-key map (kbd "~") #'tabularium-form-toggle-auxiliary-fields)
    (define-key map (kbd "C-c C-x") #'tabularium-form-clear-and-edit)
    (define-key map (kbd "C-c C-c") #'tabularium-form-submit)
    (define-key map (kbd "C-c C-k") #'tabularium-form-cancel)
    (define-key map (kbd "C-c C-s") #'tabularium-form-submit)
    (define-key map (kbd "C-<return>") #'tabularium-form-submit)
    (define-key map (kbd ".") #'tabularium-form-submit)
    (define-key map (kbd "N") #'tabularium-form-new)
    (define-key map (kbd "I") #'tabularium-form-insert)
    (define-key map (kbd "+") #'tabularium-form-duplicate)
    (define-key map (kbd "D") #'tabularium-form-delete)
    (define-key map (kbd "C-x C-s") #'tabularium-form-submit)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "M-n") #'tabularium-form-next-row)
    (define-key map (kbd "M-p") #'tabularium-form-previous-row)
    (define-key map (kbd "'") #'tabularium-form-goto-row)
    (define-key map (kbd "C-/") #'tabularium-table-undo)
    (define-key map (kbd "C-_") #'tabularium-table-undo)
    (define-key map (kbd "C-?") #'tabularium-table-redo)
    (define-key map (kbd "C-S-/") #'tabularium-table-redo)
    (define-key map (kbd "M-_") #'tabularium-table-redo)
    (define-key map (kbd "q") #'tabularium-form-cancel)
    (define-key map (kbd "v") #'tabularium-form-goto-view)
    map)
  "Keymap for `tabularium-form-mode'.")

(define-derived-mode tabularium-form-mode special-mode "Tabularium Form"
  "Major mode for editing Tabularium rows in a form buffer.
Provides column navigation, completion, and row operations.

\\{tabularium-form-mode-map}"
  (setq buffer-read-only t)
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-form-render)))
  ;; Point may move by a click or a `goto-char' from outside, so the
  ;; highlight follows it.
  (add-hook 'post-command-hook
            #'tabularium-entry--form-update-highlight-at-point nil t)
  (add-hook 'kill-buffer-query-functions
            #'tabularium-entry--form-confirm-kill nil t))

(defun tabularium-entry--form-confirm-kill ()
  "Return non-nil unless the user wants to keep editing.
Used in `kill-buffer-query-functions' to safeguard unsaved form data."
  (or (not (tabularium-form-edited-p))
      (yes-or-no-p
       (tabularium--prompt "Form `%s' has unsaved changes.  Discard them? "
                           (buffer-name)))))

(defun tabularium--form-buffer (&optional create)
  "Return the form buffer, or nil when there is none.
With CREATE, make it when there is none."
  (tabularium--kept-buffer tabularium--form-buffer-name 'tabularium-form-mode
                           create))

(defvar-local tabularium-form-first-field-line nil
  "Line number of first column in form buffer.")

(defvar-local tabularium-form-footer-start nil
  "Position where footer starts in form buffer.")

;;; ** 2.2 Hooks

(defvar tabularium-form-render-hook nil
  "Hook run at the end of form buffer rendering.
Called inside the render function with `inhibit-read-only' bound
to t, after the standard hint lines but before cursor positioning.
Plugins can use this to inject additional content such as
cross-table data or schema-specific hint lines.")

(defvar tabularium-form-pre-render-hook nil
  "Hook run at the start of form buffer rendering, before layout.
Called inside `tabularium-form-render' with the form buffer current
but before the buffer is erased.  Plugins should use this to set
buffer-local variables consulted during render---most notably
`tabularium-form-header-function'---that need to be in place
before the layout pass runs.")

(defvar tabularium-form-new-hook nil
  "Hook run when the form of a new row is rendered.
Called in the form buffer after the initial values have been set
but before `tabularium-form-render' lays out the buffer.  Plugins
can set values with `tabularium-form-set-value', or
`tabularium-form-set-initial-value' for a value that is no unsaved
change, to populate plugin-specific defaults that are not expressible
as simple `:default' values \(e.g., cross-column logic, computed
dates, counters).  Not called when editing an existing row.")

(defvar tabularium-form-pre-submit-hook nil
  "Hook run in the form buffer just before save.
Plugins can set values with `tabularium-form-set-value' to update
columns \(e.g., a Date-modified column set to today on every save)
before the values are written to the database.  Runs for both new and
edited rows; check `tabularium-form-editing-id' to distinguish
\(nil = new row, integer = update).")

(defvar tabularium-form-post-submit-functions nil
  "Abnormal hook run in the form buffer once its row has been saved.
Each function is called with two arguments, ID and ADDED.  ID is the
id of the row as saved, which is its new key when a key of text was
changed in the form; ADDED is non-nil when the row was added rather
than changed.  The functions run after the row is written and
recorded for undo, and before the form closes and the view, or the
buffer named by `tabularium-form-set-return-buffer', is shown again;
a function that signals is reported, and the others run and the form
closes regardless.  Since the form closes after them, a function that
opens another form, or shows another buffer, does so once the command
has finished, as with `run-at-time' and a delay of 0.  Plugins add to
it buffer-locally to act on the row a particular form saves.")

(defvar-local tabularium-form-header-function nil
  "Function returning a header string to insert at the top of the form.
When non-nil, called by `tabularium-form-render' with no arguments;
should return a string (with optional `\\n's) or nil for no header.
The header is inserted before the schema column list.

This variable is buffer-local; for schema-wide configuration, set
the schema's `:header-function' property instead.  When both are
set, the buffer-local value wins.")

(defvar tabularium-form-required-field-functions nil
  "List of functions declaring dynamic required columns.
Each function is called during `tabularium-form-render' with two
arguments---COLUMN-NAME (a symbol) and VALUES (the form's current
values, an alist)---and should return non-nil if COLUMN-NAME is
required given the row's current state.

Used to express type-specific or otherwise contextual required
columns that cannot be captured by static `:required t' in the
schema.  A column marked dynamically required displays a `+'
indicator; statically required columns continue to display `*'
\(static wins when both apply).

Functions in this list compose by short-circuit: the first
non-nil return value marks the column as required.")

(defvar tabularium-form-field-changed-functions nil
  "Abnormal hook run when a column value changes in the form buffer.
Each function is called with three arguments---COLUMN-NAME (symbol),
OLD-VALUE, and NEW-VALUE---after the value has been committed to the
form and before the buffer is re-rendered.

Fires for direct user edits (e.g., `tabularium-form-edit-field'),
default-setting, clearing, autofill cascades, and values set with
`tabularium-form-change-value'---but not for values set with
`tabularium-form-set-value', as the functions of
`tabularium-form-pre-submit-hook' set them.

Plugin functions may change further values in response (e.g.,
clearing dependent columns when a type changes).  Changes made with
`tabularium-form-change-value' will themselves fire this hook, so
plugins should guard against unbounded recursion.")

;;; ** 2.3 Rendering

(defun tabularium-entry--form-insert-computed (column label-width)
  "Insert the line of computed COLUMN in the form, its value read-only.
LABEL-WIDTH is the width of the form's label area.  The value is the
one saved, dimmed, and the line carries `tabularium-form-computed', by
which the commands that edit a field refuse it."
  (let* ((name (plist-get column :name))
         (label (tabularium--column-label column))
         (shown (if (> (string-width label) label-width)
                    (concat (truncate-string-to-width label (max 1 (1- label-width)))
                            "…")
                  label))
         (value (alist-get name tabularium-entry--form-computed-values))
         (text (if (tabularium--blank-p value)
                   "<empty>"
                 (replace-regexp-in-string "[\n\r]" " " (format "%s" value))))
         (room (max 20 (- 74 label-width)))
         (start (point)))
    (insert "  "
            (propertize shown 'face 'font-lock-keyword-face)
            (make-string (max 0 (- label-width (string-width shown))) ?\s)
            ": "
            (propertize (if (> (string-width text) room)
                            (truncate-string-to-width text (1- room) nil nil "…")
                          text)
                        'face 'shadow)
            "\n")
    (put-text-property start (point) 'tabularium-form-computed name)))

(defun tabularium-entry--form-refuse-computed-at-point ()
  "Signal when point is on the line of a computed column of the form."
  (when-let* ((name (get-text-property (point) 'tabularium-form-computed)))
    (user-error "`%s' is computed, and is not edited"
                (tabularium--column-label name))))

(defun tabularium-entry--form-label-width ()
  "Return the width of the form's label area: its longest label, capped.
A label's type marker counts toward it.  One column more keeps a space
after the longest label, and where any field is required one more
holds its marker, so the colons stand in one column either way."
  (min tabularium-form-label-max-width
       (+ (if (cl-some (lambda (c)
                         (or (tabularium--column-required-p c)
                             (run-hook-with-args-until-success
                              'tabularium-form-required-field-functions
                              (plist-get c :name) tabularium--form-values)))
                       (tabularium-entry--form-shown-columns))
              2 1)
          (apply #'max 7
                 (mapcar (lambda (c)
                           (+ (string-width (or (plist-get c :label)
                                                (symbol-name (plist-get c :name))))
                              (let ((m (and tabularium-form-show-type-hints
                                            (not (tabularium--computed-column-p c))
                                            (tabularium-entry--column-type-hint c 'label))))
                                (if m (1+ (length m)) 0))))
                         (tabularium-entry--form-shown-columns))))))

(defun tabularium-entry--form-value-hint (column)
  "Return the hint shown after COLUMN's value in the form, or nil.
A choice column lists its choices, the first four of a longer list;
a boolean column shows its pair.  Other columns have none: their
type marker sits with the label."
  (let ((type (plist-get column :type))
        (choices (plist-get column :choice)))
    (cond
     ((and choices
           (or (eq type 'choice)
               (and (eq type 'text) (eq (plist-get column :complete) 'fixed))))
      (format "[%s]" (if (<= (length choices) 5)
                         (string-join choices ", ")
                       (concat (string-join (seq-take choices 4) ", ") ", …"))))
     ((eq type 'boolean)
      (let ((pair (plist-get column :boolean-pair)))
        (if (and (listp pair) (= (length pair) 2))
            (format "[%s/%s]" (car pair) (cadr pair))
          "[Yes/No]"))))))

(defun tabularium-entry--form-hint-column (value-column)
  "Return the column at which the form's value hints begin.
VALUE-COLUMN is the column at which values begin.  The hints share one
column, two spaces past the widest value shown by a field with a hint,
an empty one shown as `<empty>'.  The column stops twenty short of the
box's right edge, so that a hint has room; a value running past it
takes its hint two spaces after it."
  (let ((widest 0))
    (dolist (column (tabularium-entry--form-shown-fields))
      (when (tabularium-entry--form-value-hint column)
        (let ((value (format "%s" (or (alist-get (plist-get column :name)
                                                 tabularium--form-values)
                                      ""))))
          (setq widest (max widest
                            (if (string-empty-p value)
                                (length "<empty>")
                              (string-width value)))))))
    (min (+ value-column widest 2) 58)))

(defvar tabularium-entry--form-show-auxiliary nil
  "Non-nil when forms show the fields of auxiliary columns.
A form shows its essential fields otherwise, as a view shows its
essential columns; see `tabularium-form-toggle-auxiliary-fields'.
Kept from one form to the next until it is toggled again.")

(defun tabularium-entry--form-needed-p (column)
  "Return non-nil when COLUMN is required and the form began with it empty.
Its field is shown even among the auxiliary fields hidden, since the row
cannot be saved without it, and stays shown once it is filled."
  (let ((name (plist-get column :name)))
    (and (or (tabularium--column-required-p column)
             (run-hook-with-args-until-success
              'tabularium-form-required-field-functions
              name tabularium--form-values))
         (tabularium--blank-p (alist-get name tabularium--form-original-values)))))

(defun tabularium-entry--form-shown-fields ()
  "Return the fields of the form that are displayed.
The fields of auxiliary columns are shown while
`tabularium-entry--form-show-auxiliary' is non-nil, and one that is
required and was empty when the form began is shown regardless.  The
assigned key of a saved row is never shown: the package gives it, and
the title of the form names the row."
  (cl-remove-if (lambda (column)
                  (or (and tabularium-form-editing-id
                           (tabularium--fixed-key-p (plist-get column :name)))
                      (and (not tabularium-entry--form-show-auxiliary)
                           (tabularium--auxiliary-column-p column)
                           (not (tabularium-entry--form-needed-p column)))))
                tabularium--form-fields))

(defun tabularium-entry--form-shown-computed ()
  "Return the computed columns the form displays, in the order declared.
Those of a saved row, whose values are read when its form opens; the
auxiliary ones while `tabularium-entry--form-show-auxiliary' is non-nil.
A new row has no computed values until it is saved."
  (and tabularium-form-editing-id
       (cl-remove-if-not (lambda (column)
                           (and (tabularium--computed-column-p column)
                                (or tabularium-entry--form-show-auxiliary
                                    (not (tabularium--auxiliary-column-p column)))))
                         (tabularium--schema-columns))))

(defun tabularium-entry--form-shown-columns ()
  "Return the columns the form displays: its fields and computed columns.
A computed column follows the field that precedes it in the table's
declaration, or leads the form when no field shown precedes it."
  (let ((fields (tabularium-entry--form-shown-fields))
        (computed (mapcar (lambda (c) (plist-get c :name))
                          (tabularium-entry--form-shown-computed))))
    (if (null computed)
        fields
      (let* ((names (mapcar (lambda (c) (plist-get c :name)) fields))
             (followers (make-hash-table :test #'eq))
             (anchor nil)
             (lead nil))
        (dolist (column (tabularium--schema-columns))
          (let ((name (plist-get column :name)))
            (cond ((memq name computed)
                   (if anchor
                       (push column (gethash anchor followers))
                     (push column lead)))
                  ((memq name names)
                   (setq anchor name)))))
        (append (nreverse lead)
                (mapcan (lambda (field)
                          (cons field (reverse (gethash (plist-get field :name)
                                                        followers))))
                        fields))))))

(defun tabularium-entry--form-computed-row-values (id)
  "Return an alist of the computed columns of row ID and their values."
  (when-let* ((names (delq nil (mapcar (lambda (c)
                                         (and (tabularium--computed-column-p c)
                                              (plist-get c :name)))
                                       (tabularium--schema-columns)))))
    (ignore-errors
      (car (tabularium-select-rows
            (tabularium--current-table)
            :columns names
            :where (format "%s = ?" (tabularium-db-sql-name
                                     (tabularium--primary-key-name)))
            :params (list id))))))

(defun tabularium-entry--form-toggled-columns ()
  "Return the names of the columns that the auxiliary fields bring into view."
  (let ((all (let ((tabularium-entry--form-show-auxiliary t))
               (tabularium-entry--form-shown-columns)))
        (some (let ((tabularium-entry--form-show-auxiliary nil))
                (tabularium-entry--form-shown-columns))))
    (cl-set-difference (mapcar (lambda (c) (plist-get c :name)) all)
                       (mapcar (lambda (c) (plist-get c :name)) some))))

(defun tabularium-entry--form-render-keeping-field ()
  "Render the form again, point on its field, or the first one shown."
  (let ((field tabularium-entry--form-current-field))
    (unless (memq field (mapcar (lambda (c) (plist-get c :name))
                                (tabularium-entry--form-shown-fields)))
      (setq tabularium-entry--form-current-field nil))
    (tabularium-form-render)))

(defun tabularium-form-toggle-auxiliary-fields ()
  "Show the fields of the table's auxiliary columns, or hide them again.
A form shows the essential fields of its row, as a view shows the
essential columns of its table, and on this command every field: those
of the auxiliary columns, the order column among them, and the computed
columns of a saved row, which are shown and not edited.  The choice
holds for the forms that follow until it is toggled again."
  (interactive)
  (unless (tabularium-entry--form-toggled-columns)
    (user-error "This form has no auxiliary fields"))
  (setq tabularium-entry--form-show-auxiliary (not tabularium-entry--form-show-auxiliary))
  (tabularium-entry--form-render-keeping-field)
  (message (if tabularium-entry--form-show-auxiliary
               "Auxiliary fields shown"
             "Auxiliary fields hidden")))

(defun tabularium-entry--form-shown-value (column value)
  "Return VALUE of COLUMN as the form displays it, a string.
A foreign key shows the parent row by its display columns, as its
completion does; the key itself, when the foreign key names none or no
row holds it."
  (or (when-let* ((fk (tabularium-column-fk column)))
        (ignore-errors (tabularium-fk-display-text fk value)))
      (format "%s" value)))

(defun tabularium-entry--form-row-name (id)
  "Return the name by which the form refers to row ID, a string.
With the table's `:display-column', the column's label and the row's
value in it, as \"No. 51\"; otherwise, or while that value is blank,
`#' and the key, as \"#73\"."
  (let* ((display (plist-get (tabularium--current-schema) :display-column))
         (column (and display (tabularium--column-by-name display)))
         (value (and column
                     (ignore-errors
                       (alist-get display
                                  (car (tabularium-select-rows
                                        (tabularium--current-table)
                                        :columns (list display)
                                        :where (format "%s = ?"
                                                       (tabularium-db-sql-name
                                                        (tabularium--primary-key-name)))
                                        :params (list id))))))))
    (if (tabularium--blank-p value)
        (format "#%s" id)
      (format "%s %s" (or (plist-get column :label) display) value))))

(defun tabularium-form-render ()
  "Render the form buffer."
  (run-hooks 'tabularium-form-pre-render-hook)
  (let ((inhibit-read-only t)
        (first-column-line nil)
        (footer-start nil)
        (label-width (tabularium-entry--form-label-width)))
    (erase-buffer)
    (setq tabularium--form-field-overlays nil)
    (let ((title (format "%s: %s"
                         (tabularium-table-label tabularium-form-table)
                         (cond (tabularium-form-editing-id
                                (format "Edit %s" (tabularium-entry--form-row-name
                                                   tabularium-form-editing-id)))
                               (tabularium-entry--form-insert-before
                                (format "New Row before %s"
                                        (tabularium-entry--form-row-name
                                         tabularium-entry--form-insert-before)))
                               (t "New Row")))))
      (insert (tabularium--make-box-header title 80 'double) "\n"))
    (insert "\n")
    (let ((header-fn (or tabularium-form-header-function
                         (plist-get (tabularium--current-schema)
                                    :header-function))))
      (when header-fn
        (let ((header-text (funcall header-fn)))
          (when (and header-text (stringp header-text)
                     (not (string-empty-p header-text)))
            (insert header-text)
            (unless (eq (char-before) ?\n)
              (insert "\n"))
            (insert "\n")))))
    (let ((hint-column (tabularium-entry--form-hint-column (+ label-width 4))))
      (dolist (column (tabularium-entry--form-shown-columns))
        (if (tabularium--computed-column-p column)
            (tabularium-entry--form-insert-computed column label-width)
          (let* ((name (plist-get column :name))
                 (prompt (or (plist-get column :label)
                             (symbol-name (plist-get column :name))))
                 (required (tabularium--column-required-p column))
                 (dyn-required
                  (and (not required)
                       (run-hook-with-args-until-success
                        'tabularium-form-required-field-functions
                        name tabularium--form-values)))
                 (value (or (alist-get name tabularium--form-values) ""))
                 (value-str (tabularium-entry--form-shown-value column value)))
            (unless first-column-line
              (setq first-column-line (line-number-at-pos)))
            ;; The required marker sits in the label's last padding
            ;; character, so that the colons align; a type marker, as
            ;; `[N]', follows.
            (let* ((label-marker (and tabularium-form-show-type-hints
                                      (tabularium-entry--column-type-hint column 'label)))
                   (label-budget (if (or required dyn-required) (1- label-width) label-width))
                   ;; The marker is kept whenever there is one and the
                   ;; label cut short, since the type hint is the more
                   ;; useful.
                   (marker-shown (and label-marker t))
                   (marker-cost (if label-marker
                                    (1+ (length label-marker))
                                  0))
                   (label-room (- label-budget marker-cost))
                   (display-label
                    (if (> (+ (string-width prompt) marker-cost) label-budget)
                        (concat (truncate-string-to-width prompt (max 1 (1- label-room)))
                                "…")
                      prompt))
                   (composed-width (+ (string-width display-label)
                                      (if marker-shown marker-cost 0)))
                   ;; The label faced as a keyword and the marker
                   ;; `shadow', as the choice and boolean hints are, so
                   ;; that it reads as a hint.
                   (label-area
                    (let ((s (if marker-shown
                                 (concat
                                  (propertize display-label
                                              'face 'font-lock-keyword-face)
                                  " "
                                  (propertize label-marker 'face 'shadow))
                               (propertize display-label
                                           'face 'font-lock-keyword-face))))
                      (if (< composed-width label-budget)
                          (concat s (make-string (- label-budget composed-width)
                                                 ?\s))
                        s))))
              (add-text-properties 0 (length label-area)
                                   (list 'tabularium-form-label name)
                                   label-area)
              (cond
               (required
                (insert "  " label-area (propertize "*" 'face 'error)))
               (dyn-required
                (insert "  " label-area (propertize "+" 'face 'warning)))
               (t
                (insert "  " label-area))))
            (insert ": ")
            ;; What the box leaves a value: 80, less the indent, the label
            ;; area and its marker, the colon, and a margin.
            (let* ((max-val-width (max 20 (- 74 label-width)))
                   (start (point))
                   (display-value
                    (if (string-empty-p value-str)
                        (propertize "<empty>" 'face 'shadow)
                      (if (plist-get column :long)
                          (let* ((first-line (car (split-string value-str "\n")))
                                 (total-len (length value-str))
                                 (line-count (1+ (cl-count ?\n value-str)))
                                 (meta (if (or (> line-count 1) (> total-len max-val-width))
                                           (propertize
                                            (format " [%d chars, %d lines]" total-len line-count)
                                            'face 'shadow)
                                         ""))
                                 (avail (- max-val-width (length meta)))
                                 (truncated (if (> (length first-line) avail)
                                                (concat (substring first-line 0 (max 0 (- avail 1))) "…")
                                              first-line)))
                            (concat truncated meta))
                        (let ((clean (replace-regexp-in-string "[\n\r]" " " value-str)))
                          (if (> (length clean) max-val-width)
                              (concat (substring clean 0 (- max-val-width 1)) "…")
                            clean))))))
              (insert display-value)
              (let ((ov (make-overlay start (point))))
                (overlay-put ov 'tabularium-column name)
                (overlay-put ov 'tabularium-value value)
                (push (cons name ov) tabularium--form-field-overlays)))
            ;; The hints share one column, two spaces past the widest
            ;; value with one.
            (when-let* ((hint (tabularium-entry--form-value-hint column)))
              (let* ((pad (max 2 (- hint-column (current-column))))
                     (avail (- 78 (current-column) pad)))
                (when (> (string-width hint) avail)
                  (setq hint (if (> avail 4)
                                 (truncate-string-to-width hint (1- avail) nil nil "…")
                               "")))
                (unless (string-empty-p hint)
                  (insert (make-string pad ?\s) (propertize hint 'face 'shadow)))))
            (insert "\n")))))
    (insert "\n")
    (setq footer-start (point))
    (insert (tabularium--make-box-footer 80 'double) "\n")
    (let ((map tabularium-form-mode-map))
      (insert
       (tabularium--hint-line
        map
        '("Field ↓/↑" (tabularium-form-next-field "TAB")
          (tabularium-form-previous-field "<backtab>" "S-TAB"))
        '("Line ↓/↑" (next-line "n") (previous-line "p"))
        '("Row ↓/↑" (tabularium-form-next-row "M-n")
          (tabularium-form-previous-row "M-p")))
       (tabularium--hint-line
        map
        '("Edit" (tabularium-form-edit-field "RET"))
        '("Clear" (tabularium-form-clear-field "x"))
        '("Clear + Edit" (tabularium-form-clear-and-edit "X"))
        '("Default" (tabularium-form-set-default "=")))
       ;; Jumping and showing: the last only where there are auxiliary
       ;; fields to show.
       (apply
        #'tabularium--hint-line
        map
        '("Goto" (tabularium-form-goto-row "'"))
        '("View" (tabularium-form-goto-view "v"))
        (and (tabularium-entry--form-toggled-columns)
             '(("Auxiliary" (tabularium-form-toggle-auxiliary-fields "~")))))
       (tabularium--hint-line
        map
        '("New" (tabularium-form-new "N"))
        '("Insert" (tabularium-form-insert "I"))
        '("Duplicate" (tabularium-form-duplicate "+"))
        '("Delete" (tabularium-form-delete "D")))
       (string-trim-right
        (tabularium--hint-line
         map
         '("Cancel" (tabularium-form-cancel "q"))
         '("Submit" (tabularium-form-submit ".")
           (tabularium-form-submit "C-c C-c")
           (tabularium-form-submit "C-<return>" "C-RET")))
        "\n")))
    ;; Before the hook, so that plugins can read the bounds.
    (setq tabularium-form-first-field-line (or first-column-line 3))
    (setq tabularium-form-footer-start footer-start)
    (run-hooks 'tabularium-form-render-hook)
    (goto-char (point-min))
    (let* ((columns (tabularium-entry--form-field-list))
           (primary-name (tabularium--primary-key-name))
           (target-column (or tabularium-entry--form-current-field
                              (cl-find-if (lambda (f) (not (eq f primary-name))) columns)
                              (car columns))))
      (tabularium-entry--form-goto-field target-column))))

;;; ** 2.4 Navigation

(defun tabularium-entry--form-goto-field (column-name)
  "Move cursor to COLUMN-NAME and highlight it."
  (when-let* ((ov (alist-get column-name tabularium--form-field-overlays)))
    (dolist (pair tabularium--form-field-overlays)
      (overlay-put (cdr pair) 'face nil))
    (overlay-put ov 'face 'tabularium-form-current-field)
    (goto-char (overlay-start ov))
    (setq tabularium-entry--form-current-field column-name)))

(defun tabularium-entry--form-update-highlight-at-point ()
  "Update column highlighting to follow point.
If point is over a column overlay different from the currently highlighted
one, move the highlight there (without moving point).  If point is not
over any column overlay, leave the highlighting unchanged."
  (let ((column (tabularium-entry--form-field-at-point)))
    (when (and column (not (eq column tabularium-entry--form-current-field)))
      (when-let* ((ov (alist-get column tabularium--form-field-overlays)))
        (dolist (pair tabularium--form-field-overlays)
          (overlay-put (cdr pair) 'face nil))
        (overlay-put ov 'face 'tabularium-form-current-field)
        (setq tabularium-entry--form-current-field column)))))

(defun tabularium-entry--form-field-list ()
  "Get ordered list of column names."
  (reverse (mapcar #'car tabularium--form-field-overlays)))

(defun tabularium-form-all-nav-positions ()
  "Return a sorted list of navigable positions in the form buffer.
Each element is (LINE-NUMBER POSITION . COLUMN-NAME-OR-NIL).
Schema column overlays and lines with the `tabularium-navigable'
text property are both included, enabling plugin content to
participate in column navigation."
  (let ((positions '()))
    (dolist (pair tabularium--form-field-overlays)
      (let ((name (car pair))
            (ov (cdr pair)))
        (when (overlay-buffer ov)
          (let ((pos (overlay-start ov)))
            (push (list (line-number-at-pos pos) pos name) positions)))))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (when (get-text-property (point) 'tabularium-navigable)
          (let* ((pos (line-beginning-position))
                 (lnum (line-number-at-pos pos)))
            (unless (cl-some (lambda (p) (= (car p) lnum)) positions)
              (push (list lnum pos nil) positions))))
        (forward-line 1)))
    (sort positions (lambda (a b) (< (car a) (car b))))))

(defun tabularium-entry--form-clear-field-highlight ()
  "Remove column highlighting from all overlays."
  (dolist (pair tabularium--form-field-overlays)
    (overlay-put (cdr pair) 'face nil)))

(defun tabularium-entry--form-goto-nav (target)
  "Navigate to TARGET, a (LINE-NUMBER POSITION . COLUMN-OR-NIL) row."
  (let ((pos (nth 1 target))
        (column (nth 2 target)))
    (if column
        (tabularium-entry--form-goto-field column)
      (tabularium-entry--form-clear-field-highlight)
      (setq tabularium-entry--form-current-field nil)
      (goto-char pos))))

(defun tabularium-form-next-field ()
  "Move to the next navigable position.
Wraps to the first position when past the last."
  (interactive)
  (let* ((nav (tabularium-form-all-nav-positions))
         (cur-line (line-number-at-pos))
         (next (cl-find-if (lambda (p) (> (car p) cur-line)) nav))
         (target (or next (car nav))))
    (when target
      (tabularium-entry--form-goto-nav target))))

(defun tabularium-form-previous-field ()
  "Move to the previous navigable position.
Wraps to the last position when before the first."
  (interactive)
  (let* ((nav (tabularium-form-all-nav-positions))
         (cur-line (line-number-at-pos))
         (prev (car (last (cl-remove-if-not
                           (lambda (p) (< (car p) cur-line))
                           nav))))
         (target (or prev (car (last nav)))))
    (when target
      (tabularium-entry--form-goto-nav target))))

(defun tabularium-entry--form-filtered-ids ()
  "Return row IDs in the current filtered/sorted order.
Reads filter and sort state from the source view buffer.
Falls back to primary-key order when no source buffer exists."
  (tabularium--ensure-db)
  (let* ((source tabularium--form-source-buffer)
         (primary-name (tabularium-db-sql-name (tabularium--primary-key-name)))
         (selection (when (and source (buffer-live-p source))
                      (with-current-buffer source
                        (tabularium--row-selection))))
         (filter-clause (car selection))
         (order-clause (or (cdr selection) (format "%s DESC" primary-name)))
         (where (if filter-clause
                    (format "WHERE %s" filter-clause)
                  ""))
         (sql (format "SELECT %s FROM %s %s ORDER BY %s"
                      primary-name (tabularium-db-sql-name (tabularium-schema-table))
                      where order-clause)))
    (mapcar #'car (tabularium-db-query tabularium--db sql))))

(defun tabularium-form-next-row ()
  "Save current row and move to the next one in filtered order."
  (interactive)
  (if (not tabularium-form-editing-id)
      (message "Cannot navigate: this is a new row")
    (let* ((ids (tabularium-entry--form-filtered-ids))
           (pos (cl-position tabularium-form-editing-id ids))
           (next-id (when pos (nth (1+ pos) ids)))
           (source tabularium--form-source-buffer))
      (if next-id
          (progn
            (when (tabularium-form-edited-p)
              (tabularium-form-submit))
            (tabularium-entry-form next-id)
            (when (and source (buffer-live-p source))
              (setq tabularium--form-source-buffer source)))
        (message "No next row")))))

(defun tabularium-form-previous-row ()
  "Save current row and move to the previous one in filtered order."
  (interactive)
  (if (not tabularium-form-editing-id)
      (message "Cannot navigate: this is a new row")
    (let* ((ids (tabularium-entry--form-filtered-ids))
           (pos (cl-position tabularium-form-editing-id ids))
           (prev-id (when (and pos (> pos 0)) (nth (1- pos) ids)))
           (source tabularium--form-source-buffer))
      (if prev-id
          (progn
            (when (tabularium-form-edited-p)
              (tabularium-form-submit))
            (tabularium-entry-form prev-id)
            (when (and source (buffer-live-p source))
              (setq tabularium--form-source-buffer source)))
        (message "No previous row")))))

;;; ** 2.5 Column Editing

(defun tabularium-entry--form-get-field-completions (column)
  "Get completion candidates for COLUMN in form context.
Uses current form values for related column completion."
  (let* ((type (plist-get column :type))
         (choices (plist-get column :choice))
         (complete (plist-get column :complete))
         (context (when (boundp 'tabularium--form-values)
                    tabularium--form-values)))
    (cond
     ;; A foreign key column completes over its parent's live rows,
     ;; before anything else, whatever its declared type.
     ((tabularium--fk-candidates column context))
     ((or complete choices)
      (tabularium--get-completion-candidates column context))
     ((eq type 'boolean)
      (let ((pair (tabularium--boolean-pair-for column)))
        (if pair
            (list (car pair) (cadr pair))
          ;; Before the column has a pair, both halves of every pair, so
          ;; that the first value may be false; the one chosen locks its
          ;; pair.
          tabularium--boolean-pair-anchors)))
     (t nil))))

(defun tabularium-entry--form-field-at-point ()
  "Return the column name at point, or nil if not on a column."
  (let ((overlays (overlays-at (point))))
    (cl-some (lambda (ov)
               (overlay-get ov 'tabularium-column))
             overlays)))

(defun tabularium-entry--form-field-empty-p (column-name)
  "Return non-nil if COLUMN-NAME has an empty value."
  (let ((value (alist-get column-name tabularium--form-values)))
    (or (null value)
        (and (stringp value) (string-empty-p value))
        (and (stringp value) (string= value "<empty>")))))

(defvar tabularium-entry--form-goto-previous-field nil
  "When non-nil, signals that the previous column was requested during input.")

(defvar tabularium-entry--form-submit-after-field nil
  "When non-nil, signals that form submission was requested during input.")

(defun tabularium-entry--form-abort-to-previous ()
  "Abort current minibuffer input and signal to go to previous column."
  (interactive)
  (setq tabularium-entry--form-goto-previous-field t)
  (abort-recursive-edit))

(defun tabularium-entry--form-exit-and-submit ()
  "Accept current minibuffer input and signal to submit form after."
  (interactive)
  (setq tabularium-entry--form-submit-after-field t)
  (exit-minibuffer))

(defun tabularium-entry--form-read-with-previous-field (prompt completions initial
                                                               &optional require-match
                                                               column)
  "Read input with PROMPT, COMPLETIONS, and INITIAL value.
When REQUIRE-MATCH is non-nil and COMPLETIONS is non-empty, the
user must select one of the completion candidates (no free text).

COLUMN, when non-nil, is the schema column plist and enables the
full validation chain: type-based validity, `:pattern' regexp, and
custom `:validate' function.  Empty input is always accepted (so
users can clear a column).  The prompt re-loops on invalid input
with a brief inline complaint.

Returns the new value, or nil if aborted to go to the previous column."
  (setq tabularium-entry--form-goto-previous-field nil)
  (setq tabularium-entry--form-submit-after-field nil)
  (let ((setup-fn (lambda ()
                    ;; In the minibuffer's own map, to take precedence
                    ;; over minor modes' maps, as Outline's.
                    (let ((map (current-local-map)))
                      (when map
                        (define-key map (kbd "<backtab>") #'tabularium-entry--form-abort-to-previous)
                        (define-key map (kbd "S-TAB") #'tabularium-entry--form-abort-to-previous)
                        (define-key map (kbd "<S-iso-lefttab>") #'tabularium-entry--form-abort-to-previous)
                        (define-key map (kbd "C-<return>") #'tabularium-entry--form-exit-and-submit)
                        (define-key map (kbd "<C-return>") #'tabularium-entry--form-exit-and-submit)
                        (define-key map (kbd "C-c C-c") #'tabularium-entry--form-exit-and-submit))))))
    (unwind-protect
        (progn
          (add-hook 'minibuffer-setup-hook setup-fn)
          (condition-case nil
              (let ((value nil)
                    (current-initial initial)
                    (done nil))
                (while (not done)
                  (setq value
                        (if completions
                            ;; Mapped back here, before validation,
                            ;; since a foreign key column shows a
                            ;; description and stores a key.
                            (tabularium--fk-candidate-value
                             (completing-read prompt completions nil
                                              require-match current-initial)
                             completions)
                          (read-string prompt current-initial)))
                  (let ((err (and column
                                  (tabularium--validate-column-input value column))))
                    (if (null err)
                        (setq done t)
                      (message "%s" err)
                      (sit-for 1.0)
                      (setq current-initial value))))
                value)
            (quit
             (if tabularium-entry--form-goto-previous-field
                 nil
               (signal 'quit nil)))))
      (remove-hook 'minibuffer-setup-hook setup-fn))))

(defun tabularium--form-set-field-value (column-name new-value)
  "Set COLUMN-NAME's value to NEW-VALUE in the form buffer.
Updates `tabularium--form-values' and runs
`tabularium-form-field-changed-functions' with the column name,
old value, and new value as arguments.  Used by all interactive
column-change paths (edit, clear, default, autofill).

Returns the new value."
  (let ((old-value (alist-get column-name tabularium--form-values)))
    (setf (alist-get column-name tabularium--form-values) new-value)
    (run-hook-with-args 'tabularium-form-field-changed-functions
                        column-name old-value new-value)
    (tabularium-entry--form-fill-dependents column-name)
    new-value))

(defun tabularium-entry--form-fill-dependents (column-name)
  "Fill the columns that follow from COLUMN-NAME, which was just set.
Each empty column whose `:autofill' names COLUMN-NAME takes the value
it finds, and the columns that follow from it are filled in turn.  In
a new row of a table ordered by hand, a change to a column its rows
are ordered within gives the row its order value.  The columns filled
are added to `tabularium-entry--form-just-filled'."
  (dolist (target (and tabularium--form-fields
                       (tabularium--find-autofill-targets column-name
                                                          tabularium--form-fields)))
    (let ((name (plist-get target :name)))
      (when (tabularium-entry--form-field-empty-p name)
        (when-let* ((value (tabularium--autofill-value
                            target tabularium--form-fields tabularium--form-values)))
          (push name tabularium-entry--form-just-filled)
          (tabularium--form-set-field-value name value)
          (message "Auto-filled `%s': %s" (tabularium--column-label target) value)))))
  (when (and tabularium-form-table
             (memq column-name (tabularium--order-group-columns)))
    (tabularium-entry--form-fill-order)))

(defun tabularium-entry--form-fill-order ()
  "Give a new row in this form the order value after the last of its group.
In a table ordered by hand, once the form holds every column its rows
are ordered within; with none, at once.  The value is given again when
the group changes, and taken away when the group is left incomplete,
as long as the order column holds the value given; a value entered by
hand is kept.  A row to be inserted before another is placed when it
is saved, and is left alone here."
  (when-let* ((tabularium-form-table)
              ((null tabularium-form-editing-id))
              ((null tabularium-entry--form-insert-before))
              (order (tabularium--schema-order-column)))
    (let ((current (alist-get order tabularium--form-values)))
      (when (or (tabularium--blank-p current)
                (and tabularium-entry--form-order-filled
                     (equal (format "%s" current)
                            (format "%s" tabularium-entry--form-order-filled))))
        (let* ((group (tabularium--order-group-of tabularium--form-values))
               (value (and (cl-notany (lambda (g) (tabularium--blank-p (cdr g))) group)
                           (tabularium--order-after-last group))))
          (setf (alist-get order tabularium--form-values) (or value ""))
          (setq tabularium-entry--form-order-filled value)
          (when value
            (push order tabularium-entry--form-just-filled)))))))

(defun tabularium-form-edit-field ()
  "Edit the column at point with completion.
Columns with `:long t' open a dedicated editing buffer instead of
the minibuffer."
  (interactive)
  (tabularium-entry--form-refuse-computed-at-point)
  (let ((column-name (or (tabularium-entry--form-field-at-point)
                         tabularium-entry--form-current-field)))
    (when-let* ((column (cl-find-if (lambda (f) (eq (plist-get f :name) column-name))
                                    tabularium--form-fields)))
      (setq tabularium-entry--form-current-field column-name)
      ;; Refused before the prompt, not after the answer.
      (tabularium-entry--form-refuse-key-edit column-name)
      (when-let* ((why (tabularium--scope-refusal column tabularium--form-values)))
        (user-error "%s" why))
      (if (plist-get column :long)
          (let* ((current-value (or (alist-get column-name tabularium--form-values) ""))
                 (initial (if (stringp current-value) current-value
                            (format "%s" current-value)))
                 (row-buf (current-buffer)))
            (tabularium-entry--edit-long-column
             (symbol-name column-name) initial
             (lambda (text)
               (with-current-buffer row-buf
                 (tabularium--form-set-field-value column-name text)
                 (tabularium-form-render)
                 (tabularium-entry--form-goto-field column-name)
                 (message "Saved `%s' (%d characters)"
                          (tabularium--column-label column) (length text))))))
        (let* ((prompt (tabularium-entry--column-prompt column))
               (current-value (or (alist-get column-name tabularium--form-values) ""))
               (was-empty (tabularium-entry--form-field-empty-p column-name))
               (completions (tabularium-entry--form-get-field-completions column))
               (column-type (plist-get column :type))
               (column-complete (plist-get column :complete))
               (strict (or (eq column-type 'choice)
                           (eq column-type 'boolean)
                           (and (eq column-type 'text) (eq column-complete 'fixed))))
               (initial (if (stringp current-value)
                            current-value
                          (format "%s" current-value)))
               ;; The reader maps an answer for a foreign key back to its key
               ;; itself, before validating it.
               (new-value (tabularium-entry--form-read-with-previous-field
                           prompt completions initial strict
                           column)))
          (if (null new-value)
              (progn
                (let* ((columns (tabularium-entry--form-field-list))
                       (idx (cl-position column-name columns))
                       (prev-column (nth (mod (1- (or idx 0)) (length columns)) columns)))
                  (setq tabularium-entry--form-current-field prev-column)
                  (tabularium-form-render)
                  (message "Moved to previous column")))
            ;; Saved, with the columns it fills by autofill and the order
            ;; value of a new row.
            (setq tabularium-entry--form-just-filled nil)
            (tabularium--form-set-field-value column-name new-value)
            (when tabularium-debug
              (message "DEBUG edit-column: edited %s, new-value=`%s', was-empty=%s, filled=%S"
                       column-name new-value was-empty tabularium-entry--form-just-filled))
            (if tabularium-entry--form-submit-after-field
                (progn
                  (tabularium-form-render)
                  (tabularium-form-submit))
              (let* ((columns (tabularium-entry--form-field-list))
                     (idx (cl-position column-name columns))
                     (next-column (nth (mod (1+ (or idx 0)) (length columns)) columns)))
                (while (and (memq next-column tabularium-entry--form-just-filled)
                            (not (eq next-column column-name)))
                  (setq idx (cl-position next-column columns)
                        next-column (nth (mod (1+ idx) (length columns)) columns)))
                (setq tabularium-entry--form-current-field next-column)
                (tabularium-form-render)
                ;; Only while entering data: the current column was empty
                ;; and the next one is.
                (when (and was-empty (tabularium-entry--form-field-empty-p next-column))
                  (run-at-time 0 nil #'tabularium-form-edit-field))))))))))

(defun tabularium-entry--form-refuse-key-edit (column-name)
  "Signal when COLUMN-NAME is the assigned key of the row this form edits.
A saved row's key does not change: it is what foreign keys, exports, and
notes cite the row by.  A new row's key may be given, when no row
holds it."
  (when (and tabularium-form-editing-id (tabularium--fixed-key-p column-name))
    (user-error "`%s' is the row's key, which does not change"
                (tabularium--column-label column-name))))

(defun tabularium-form-set-default ()
  "Set current column to its default value."
  (interactive)
  (tabularium-entry--form-refuse-computed-at-point)
  (when tabularium-entry--form-current-field
    (tabularium-entry--form-refuse-key-edit tabularium-entry--form-current-field))
  (when-let* ((column-name tabularium-entry--form-current-field)
              (column (cl-find-if (lambda (f) (eq (plist-get f :name) column-name))
                                  tabularium--form-fields))
              (default (tabularium-entry--compute-default column)))
    (tabularium--form-set-field-value column-name default)
    (tabularium-form-render)
    (tabularium-entry--form-goto-field column-name)
    (message "Set `%s' to its default, %s" (tabularium--column-label column) default)))

(defun tabularium-form-clear-field ()
  "Clear the value of the current field."
  (interactive)
  (tabularium-entry--form-refuse-computed-at-point)
  (let ((column-name (or (tabularium-entry--form-field-at-point)
                         tabularium-entry--form-current-field)))
    (when column-name
      (tabularium-entry--form-refuse-key-edit column-name)
      (tabularium--form-set-field-value column-name "")
      (setq tabularium-entry--form-current-field column-name)
      (tabularium-form-render)
      (message "Cleared `%s'" (tabularium--column-label column-name)))))

(defun tabularium-form-clear-and-edit ()
  "Clear the current column and immediately prompt for a new value.
Combines `tabularium-form-clear-field' and
`tabularium-form-edit-field'---useful when overwriting an
existing value with something unrelated."
  (interactive)
  (tabularium-entry--form-refuse-computed-at-point)
  (let ((column-name (or (tabularium-entry--form-field-at-point)
                         tabularium-entry--form-current-field)))
    (when column-name
      (tabularium-entry--form-refuse-key-edit column-name)
      (tabularium--form-set-field-value column-name "")
      (setq tabularium-entry--form-current-field column-name)
      (tabularium-form-edit-field))))

;;; ** 2.6 Lifecycle

(defvar tabularium-entry--form-last-inserted-id nil
  "The row id the last insert actually made.

Carried out of the write rather than read back out of the form: with
a key of several columns the form holds no `rowid', so the refresh
had nothing to move point to and the new row was not looked for at
all.")

(defun tabularium-entry--form-saved-id ()
  "Return the id of the row the form has just saved.
For a row added, the id the insert made; for a row changed, the key it
has now, which differs from the one it was opened with when a key of
text was changed in the form."
  (let ((key (tabularium--primary-key-name)))
    (cond ((null tabularium-form-editing-id) tabularium-entry--form-last-inserted-id)
          ((or (eq key 'rowid) (tabularium--fixed-key-p key)) tabularium-form-editing-id)
          (t (let ((value (alist-get key tabularium--form-values)))
               (if (tabularium--blank-p value) tabularium-form-editing-id value))))))

(defun tabularium-form-submit ()
  "Submit the form and save the row."
  (interactive)
  (tabularium--ensure-writable "save this row")
  ;; The connection of the form's own database, which another opened
  ;; since may have replaced.
  (tabularium--ensure-db)
  ;; Before validation, so that plugins may change values, as a
  ;; date-modified column.
  (run-hooks 'tabularium-form-pre-submit-hook)
  (let ((values tabularium--form-values))
    (dolist (column tabularium--form-fields)
      (let* ((name (plist-get column :name))
             (static-req (tabularium--column-required-p column))
             (dyn-req (and (not static-req)
                           (run-hook-with-args-until-success
                            'tabularium-form-required-field-functions
                            name values))))
        (when (or static-req dyn-req)
          (let ((value (alist-get name values)))
            (when (or (null value) (string-empty-p (format "%s" value)))
              (tabularium-entry--form-goto-field name)
              (tabularium--refuse 'tabularium-missing-value
                                  (list :table (tabularium--current-table)
                                        :column name :reason 'required
                                        :row tabularium-form-editing-id)
                                  "%s column `%s' is empty"
                                  (if static-req "Required" "Required for this row type:")
                                  (tabularium--column-label column)))))))
    ;; Computed columns have no stored column, which SQLite would refuse.
    (let* ((schema-columns (tabularium--schema-columns))
           (computed-ids
            (delq nil (mapcar (lambda (f)
                                (and (tabularium--computed-column-p f)
                                     (plist-get f :name)))
                              schema-columns)))
           (values (cl-remove-if (lambda (pair)
                                   (memq (car pair) computed-ids))
                                 values)))
      (if tabularium-form-editing-id
          (let* ((primary-name (tabularium--primary-key-name))
                 (old-data (tabularium--get-row-by-id tabularium-form-editing-id))
                 ;; A key of text is data, and changes when edited, which
                 ;; `:on-update cascade' exists for; an assigned key never
                 ;; changes.
                 (changed-columns
                  (tabularium--order-regrouped
                   old-data
                   (tabularium--write-ready
                    (tabularium--confirm-clearing-fks
                     old-data
                     (cl-remove-if
                      (lambda (x)
                        (and (eq (car x) primary-name)
                             (or (tabularium--fixed-key-p primary-name)
                                 (equal (format "%s" (cdr x))
                                        (format "%s" (alist-get primary-name old-data))))))
                      values)))))
                 (update-ops '()))
            ;; Held to the checks of the columns it changed, as a value
            ;; typed is.
            (tabularium--check-row-values changed-columns old-data
                                          tabularium-form-editing-id)
            ;; Held to the scopes of its foreign keys, whichever columns changed.
            (tabularium--check-scoped-fks (append changed-columns old-data)
                                          (mapcar #'car changed-columns))
            (dolist (pair changed-columns)
              (let ((column (car pair))
                    (new-val (cdr pair)))
                (unless (equal new-val (alist-get column old-data))
                  (push (list :type 'update
                              :row tabularium-form-editing-id
                              :column column
                              :old (alist-get column old-data)
                              :new new-val)
                        update-ops))))
            (tabularium--reporting-constraints (tabularium-db-update tabularium--db (tabularium-schema-table)
                                                                     changed-columns
                                                                     primary-name tabularium-form-editing-id))
            ;; Recorded once written, so that a change the database
            ;; refused is not left to undo.
            (when update-ops
              (tabularium--undo-push
               (if (= 1 (length update-ops))
                   (car update-ops)
                 (list :type 'multi :ops update-ops))))
            (tabularium--invalidate-data-cache)
            (message "Row %s updated"
                     (tabularium-entry--form-row-name tabularium-form-editing-id)))
        ;; The id is asked of the write: with a key of several columns the
        ;; form holds no `rowid'.
        (let* ((order (tabularium--schema-order-column))
               (before tabularium-entry--form-insert-before)
               (ops '())
               (new-id nil))
          (tabularium--check-row-values values)
          ;; An order value the form gave the row itself is worked out
          ;; again as the row is written, after the last of its group as
          ;; it then stands.
          (when (and order tabularium-entry--form-order-filled
                     (equal (format "%s" (alist-get order values))
                            (format "%s" tabularium-entry--form-order-filled)))
            (setq values (cons (cons order nil) (assq-delete-all order (copy-alist values)))))
          (tabularium-db-with-transaction tabularium--db
            ;; Placed before the row it was inserted at, unless an order
            ;; value was given or the row was moved to another group; it
            ;; then goes after the last of its own.
            (let ((slots (and order before
                              (tabularium--blank-p (alist-get order values))
                              (tabularium--order-same-group-p
                               (tabularium--order-group-of-row before)
                               (tabularium--order-group-of values))
                              (tabularium--order-slots 1 before))))
              (pcase-let ((`(,id . ,written)
                           (tabularium--reporting-constraints
                             (tabularium--insert-row values (car (car slots))))))
                (setq new-id id)
                (setq ops (append (cdr slots)
                                  (list (list :type 'insert :row id :data written)))))))
          (setq tabularium-entry--form-last-inserted-id new-id)
          (tabularium--undo-push (tabularium--as-one-operation ops))
          (tabularium--invalidate-data-cache)
          (message "Row %s added" (tabularium-entry--form-row-name new-id)))))
    ;; Clean, so that the kill-buffer hook does not ask about unsaved
    ;; changes.
    (setq tabularium--form-original-values
          (copy-alist tabularium--form-values))
    ;; One that fails is reported and passed over: the row is saved, and
    ;; the form closes either way.
    (run-hook-wrapped 'tabularium-form-post-submit-functions
                      (lambda (function &rest args)
                        (with-demoted-errors "Error after saving the row: %S"
                          (apply function args))
                        nil)
                      (tabularium-entry--form-saved-id)
                      (null tabularium-form-editing-id))
    (let ((source-buf tabularium--form-source-buffer)
          (source-col tabularium--form-source-column)
          (top-line tabularium--form-source-top-line)
          (schema-name tabularium-form-table)
          (edit-id tabularium-form-editing-id)
          ;; What the insert made, not what the form holds, which has
          ;; no `rowid' with a key of several columns.
          (new-id (unless tabularium-form-editing-id
                    (or tabularium-entry--form-last-inserted-id
                        (alist-get (tabularium--primary-key-name) values)))))
      (quit-window t)
      (cond
       ((and source-buf (buffer-live-p source-buf))
        (switch-to-buffer source-buf)
        (revert-buffer)
        (tabularium--view-goto-position (or edit-id new-id) source-col)
        ;; Recentered on the row, at the offset point had, counted in
        ;; lines.
        (tabularium--view-show-from top-line))
       ((when-let* ((view-buf (tabularium--view-buffer schema-name)))
          (switch-to-buffer view-buf)
          (revert-buffer)
          (tabularium--view-goto-position (or edit-id new-id) source-col)
          (tabularium--view-show-from top-line)
          t))
       (t
        (tabularium-view))))))

(defun tabularium-form-edited-p ()
  "Return non-nil if the form buffer has unsaved edits.
Public predicate; safe for plugins to call."
  (not (equal tabularium--form-values tabularium--form-original-values)))

(defun tabularium-entry--form-maybe-discard (buf)
  "Prompt before BUF's form is overwritten if it has unsaved edits.
Return t if the buffer is safe to clobber (no changes, or user
confirmed discard); nil if the user canceled."
  (or (not (buffer-live-p buf))
      (with-current-buffer buf
        (or (not (derived-mode-p 'tabularium-form-mode))
            (not (tabularium-form-edited-p))
            (yes-or-no-p
             (tabularium--prompt "Form `%s' has unsaved changes.  Discard? "
                                 (buffer-name buf)))))))

(defun tabularium-form-cancel ()
  "Cancel the form without saving.
Only prompts for confirmation if changes have been made."
  (interactive)
  (if (not (tabularium-form-edited-p))
      (quit-window t)
    (when (yes-or-no-p "Discard changes? ")
      (let ((kill-buffer-query-functions
             (remq #'tabularium-entry--form-confirm-kill
                   kill-buffer-query-functions)))
        (quit-window t)))))

(defun tabularium-form-new ()
  "Save current row and open a new blank form."
  (interactive)
  (tabularium--ensure-writable "add a row")
  (when (y-or-n-p "Save the current row and create a new one? ")
    (tabularium-form-submit)
    (tabularium-entry-form)))

(defun tabularium-form-duplicate ()
  "Save current row and open a duplicate for editing."
  (interactive)
  (tabularium--ensure-writable "duplicate a row")
  (let* ((values tabularium--form-values)
         (primary-name (tabularium--primary-key-name))
         (new-values (cl-remove-if (lambda (pair) (eq (car pair) primary-name))
                                   values)))
    (when tabularium-form-editing-id
      (tabularium-form-submit))
    (tabularium--ensure-db)
    (let* ((schema-name (tabularium--current-table))
           (columns (tabularium--schema-columns))
           (buf (tabularium--form-buffer t))
           (new-id (tabularium-entry--new-key-value)))
      (push (cons primary-name new-id) new-values)
      (unless (tabularium-entry--form-maybe-discard buf)
        (user-error "Canceled"))
      (with-current-buffer buf
        (tabularium-form-mode)
        (setq tabularium-form-table schema-name)
        ;; Its own table, whichever one is open by the time it is saved.
        (setq-local tabularium--buffer-table schema-name)
        (setq tabularium--form-fields columns)
        (setq tabularium--form-values new-values)
        (setq tabularium--form-original-values (copy-alist new-values))
        (setq tabularium-form-editing-id nil)
        (setq tabularium--form-source-buffer nil)
        (run-hooks 'tabularium-form-new-hook)
        (tabularium-form-render))
      (tabularium-entry--display-row-buffer buf)
      (message "Duplicated the row.  Edit it and submit to save it as a new row"))))

(defun tabularium-form-delete ()
  "Delete the row being edited, and what its foreign keys take with it.

The deletion follows the same path as `tabularium-view-delete': the
rows of other tables that it removes or clears are named in the
confirmation and recorded with it, so that undoing the deletion
restores them as well."
  (interactive)
  (tabularium--ensure-writable "delete rows")
  (if (not tabularium-form-editing-id)
      (message "Cannot delete: this is a new row (not yet saved)")
    (let* ((id tabularium-form-editing-id)
           (schema-name tabularium-form-table)
           (row-name (tabularium-entry--form-row-name id))
           (deleted nil))
      (tabularium--in-schema schema-name
        (tabularium--ensure-db)
        (let ((children (tabularium--child-rows-deep (list id))))
          ;; Refused before it is asked, as in the view.
          (tabularium--check-delete-policy (list id) children)
          (when (yes-or-no-p (tabularium--delete-prompt (list id) children))
            (tabularium-db-with-transaction tabularium--db
              (tabularium--delete-rows (list id) children))
            (tabularium--invalidate-data-cache)
            (setq deleted t))))
      ;; Outside the schema binding: closing the form kills its buffer.
      (when deleted
        (message "Row %s deleted" row-name)
        (quit-window t)
        (when-let* ((view-buf (tabularium--view-buffer schema-name)))
          (with-current-buffer view-buf
            (revert-buffer)))))))

(defun tabularium-form-insert ()
  "Open a form for a new row before the row in this form.
Available in a table ordered by hand, one declaring `:order-column':
the new row is given an order value between the row in this form and
the one above it.  The row in this form is saved first when it has
changed.  Only works when editing an existing row (not a new one)."
  (interactive)
  (if (not tabularium-form-editing-id)
      (message "Cannot insert: this is a new row")
    (let ((before tabularium-form-editing-id))
      (tabularium--require-hand-order "insert a row at a position")
      (when (tabularium-form-edited-p)
        (tabularium-form-submit))
      (tabularium--form-open-new-form before)
      (message "Inserting a new row before #%s" before))))

(defun tabularium--form-open-new-form (before)
  "Open a form for a new row to stand before row BEFORE in the hand order.
BEFORE nil places the new row after the last.  In a table ordered
within groups, the new row starts in BEFORE's group, with the values
of the columns it is ordered within, and the scopes they bring."
  (let ((group (tabularium--order-group-of-row before)))
    (tabularium-entry-form)
    (with-current-buffer (tabularium--form-buffer)
      (dolist (g (tabularium--with-scope-seeds group))
        (setf (alist-get (car g) tabularium--form-values) (cdr g)))
      (setq tabularium-entry--form-insert-before before)
      ;; Placed before BEFORE when it is saved, not after the last.
      (when-let* ((order (tabularium--schema-order-column))
                  ((and before tabularium-entry--form-order-filled)))
        (setf (alist-get order tabularium--form-values) "")
        (setf (alist-get order tabularium--form-original-values) "")
        (setq tabularium-entry--form-order-filled nil))
      (tabularium-form-render))))

(defun tabularium-form-goto-view ()
  "Save and switch to the view buffer, centering on current row."
  (interactive)
  (let ((schema-name tabularium-form-table)
        (editing-id tabularium-form-editing-id))
    (when (and tabularium-form-editing-id
               (tabularium-form-edited-p))
      (tabularium-form-submit))
    (quit-window)
    (if-let* ((view-buf (tabularium--view-buffer schema-name)))
        (progn
          (switch-to-buffer view-buf)
          (revert-buffer)
          (when editing-id
            (goto-char (point-min))
            (tabularium-view-goto-id editing-id)
            (recenter)))
      (tabularium-view))))

(defun tabularium-form-goto-row ()
  "Center the view buffer on the row currently open in this form.
Selects the source view buffer and moves point to the row for the
row being edited, recentering it.  Unlike `tabularium-form-goto-view'
this neither submits nor closes the form.  Signals an error for a new,
unsaved row (which has no row yet)."
  (interactive)
  (let ((editing-id tabularium-form-editing-id)
        (schema-name tabularium-form-table))
    (unless editing-id
      (user-error "No saved row to go to (new, unsaved row)"))
    (if-let* ((view-buf (tabularium--view-buffer schema-name)))
        (progn
          (pop-to-buffer view-buf)
          (goto-char (point-min))
          (tabularium-view-goto-id editing-id)
          (recenter))
      (user-error "No view buffer for `%s'" (tabularium-table-label schema-name)))))

;;;###autoload (autoload 'tabularium-entry-form "tabularium" nil t)
(defun tabularium-entry-form (&optional id)
  "Enter a row in a form: a new row, or the row ID when ID is given.
With a prefix argument, edit the row at point, or a row read by its
identifier."
  (interactive
   ;; The guard before the question.
   (progn
     (tabularium--ensure-writable (if current-prefix-arg "edit a row" "add a row"))
     (list (when current-prefix-arg
             (or (tabularium--id-at-point)
                 (tabularium--read-row-id "Edit row ID: "))))))
  (tabularium--ensure-writable (if id "edit a row" "add a row"))
  (tabularium--ensure-db)
  (let* ((seeds (unless id (tabularium--fk-seeds)))
         (source-buffer (when (derived-mode-p 'tabularium-view-mode)
                          (current-buffer)))
         (source-column (when (derived-mode-p 'tabularium-view-mode)
                          (tabularium--column-name-at-point)))
         (source-top-line (when (derived-mode-p 'tabularium-view-mode)
                            (tabularium--view-top-line)))
         (schema-name (tabularium--current-table))
         (columns (cl-remove-if #'tabularium--computed-column-p
                                (tabularium--schema-columns)))
         (primary-name (tabularium--primary-key-name))
         (buf (tabularium--form-buffer t))
         (initial-values
          (if id
              (tabularium--get-row-by-id id)
            ;; New row: the foreign key a detail view shows, then the defaults.
            (mapcar (lambda (f)
                      (let ((name (plist-get f :name)))
                        (cons name
                              (cond ((eq name primary-name) (tabularium-entry--new-key-value))
                                    ((assq name seeds) (cdr (assq name seeds)))
                                    (t (or (tabularium-entry--compute-default f) ""))))))
                    columns))))
    (unless (tabularium-entry--form-maybe-discard buf)
      (user-error "Canceled"))
    (with-current-buffer buf
      (tabularium-form-mode)
      (setq tabularium-form-table schema-name)
      ;; Its own table, whichever one is open by the time it is saved.
      (setq-local tabularium--buffer-table schema-name)
      (setq tabularium--form-fields columns)
      (setq tabularium--form-values initial-values)
      ;; A new row begins as though its first values had been entered:
      ;; what they autofill, and its place in a table ordered by hand.
      ;; Canceling it asks nothing.
      (unless id
        (dolist (column columns)
          (let ((name (plist-get column :name)))
            (unless (tabularium-entry--form-field-empty-p name)
              (tabularium-entry--form-fill-dependents name))))
        (tabularium-entry--form-fill-order))
      (setq tabularium--form-original-values (copy-alist tabularium--form-values))
      (setq tabularium-form-editing-id id)
      (setq tabularium-entry--form-computed-values
            (and id (tabularium-entry--form-computed-row-values id)))
      (setq tabularium--form-source-buffer source-buffer)
      (setq tabularium--form-source-column source-column)
      (setq tabularium--form-source-top-line source-top-line)
      (unless id
        (run-hooks 'tabularium-form-new-hook))
      (tabularium-form-render))
    (tabularium-entry--display-row-buffer buf)))

;;; ** 2.7 Long Column Editing

(defvar-local tabularium-entry--long-callback nil
  "Function to call with the edited text when the long-column buffer is saved.")

(defvar-local tabularium-entry--long-column-name nil
  "Column name being edited in this long-column buffer.")

(defvar-local tabularium-entry--long-table nil
  "The internal name of the table whose column this long-column buffer edits.")

(defun tabularium-entry--long-column-mode-for (column-name)
  "Return the major mode a long-form COLUMN-NAME should open in.

A column may name its own with `:long-mode', because the columns of
one table often want different ones---an operative note is prose and
an outline of learning points is not, and putting both in whatever
`tabularium-long-column-mode' says makes one of them wrong.  Without
the property that variable is still the answer."
  (let* ((id (if (symbolp column-name) column-name (intern column-name)))
         (column (cl-find-if (lambda (c)
                               (or (eq (plist-get c :name) id)
                                   (equal (plist-get c :label) column-name)))
                             (ignore-errors (tabularium--schema-columns)))))
    (or (and column (plist-get column :long-mode))
        tabularium-long-column-mode)))

(defvar tabularium-long-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'tabularium-long-save)
    (define-key map (kbd "C-c C-k") #'tabularium-long-cancel)
    map)
  "Keymap for `tabularium-long-edit-mode'.")

(defvar tabularium-long-keys-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'tabularium-long-save)
    (define-key map (kbd "C-c C-k") #'tabularium-long-cancel)
    map)
  "Keymap for `tabularium-long-keys-mode'.")

(define-minor-mode tabularium-long-keys-mode
  "Minor mode holding the keys that save or cancel long-form text.
For a long column edited in a major mode other than
`tabularium-long-edit-mode', such as Org or Markdown: its map sits over
the major mode's without changing it.  Written into the major mode's
own map, the keys changed in every buffer of that mode.

\\{tabularium-long-keys-mode-map}"
  :lighter nil
  :keymap tabularium-long-keys-mode-map)

(define-derived-mode tabularium-long-edit-mode text-mode "Tabularium-Long"
  "Major mode for editing long-form Tabularium columns.
Derived from `text-mode' with `visual-line-mode' and outline support.
\\{tabularium-long-edit-mode-map}"
  (visual-line-mode 1)
  (setq-local outline-regexp "[#*]+ ")
  (outline-minor-mode 1))

(defun tabularium-long-save ()
  "Save the long-column buffer contents and close."
  (interactive)
  (let ((text (string-trim (buffer-substring-no-properties
                            (point-min) (point-max))))
        (callback tabularium-entry--long-callback))
    (quit-window t)
    (when callback
      (funcall callback text))))

(defun tabularium-long-cancel ()
  "Cancel long-column editing without saving."
  (interactive)
  (let ((in-recursive (> (recursion-depth) 0)))
    (quit-window t)
    (when in-recursive
      (abort-recursive-edit))))

(defun tabularium-entry--long-edit-hint ()
  "Return the keys that save or cancel long-form text, as bound here."
  (or (tabularium--hint-text
       (if (derived-mode-p 'tabularium-long-edit-mode)
           tabularium-long-edit-mode-map
         tabularium-long-keys-mode-map)
       '("Save" (tabularium-long-save "C-c C-c"))
       '("Cancel" (tabularium-long-cancel "C-c C-k")))
      ""))

(defun tabularium-entry--long-buffer (table column-name)
  "Return the live long text buffer of COLUMN-NAME of TABLE, or nil."
  (cl-find-if
   (lambda (buffer)
     (with-current-buffer buffer
       (and (or (derived-mode-p 'tabularium-long-edit-mode)
                tabularium-long-keys-mode)
            (equal tabularium-entry--long-table table)
            (equal tabularium-entry--long-column-name column-name))))
   (buffer-list)))

(defun tabularium-entry--edit-long-column (column-name initial callback)
  "Open the long text buffer of COLUMN-NAME, holding INITIAL.
CALLBACK is called with the new text when the user saves via
`tabularium-long-save'.  The buffer is named for the labels of the
table and the column, and one already open for them keeps the text
it holds when that text is unsaved."
  (let* ((table (tabularium--current-table))
         (label (tabularium--column-label column-name))
         ;; Read where the editing began, whose table the column is in:
         ;; the editing buffer belongs to no table.
         (mode (tabularium-entry--long-column-mode-for column-name))
         (buf (tabularium-entry--long-buffer table column-name))
         (kept (and buf (buffer-modified-p buf))))
    (unless buf
      (setq buf (generate-new-buffer
                 (format "*%s: %s*"
                         (or (and table (tabularium-table-label table))
                             "Tabularium")
                         label))))
    (with-current-buffer buf
      (unless kept
        (let ((inhibit-read-only t))
          (erase-buffer)
          (if (eq mode 'text-mode)
              (tabularium-long-edit-mode)
            (funcall mode)
            ;; A map of their own over the mode's: `local-set-key' would
            ;; write the keys into the map every buffer of the mode shares.
            (tabularium-long-keys-mode 1))
          (setq tabularium-entry--long-table table)
          (setq tabularium-entry--long-column-name column-name)
          (when (and initial (not (string-empty-p initial)))
            (insert initial))
          (set-buffer-modified-p nil)
          (setq-local header-line-format
                      (list " Editing: " (propertize label 'face 'bold)
                            "  " '(:eval (tabularium-entry--long-edit-hint))))
          (goto-char (point-min))))
      (setq tabularium-entry--long-callback callback))
    (when kept
      (message "Kept the unsaved text of `%s'" label))
    (select-window
     (tabularium--fit-popup-width
      (display-buffer-in-side-window
       buf (if (eq tabularium-long-column-display 'side)
               '((side . right) (window-width . 0.4))
             '((side . bottom) (window-height . 0.4))))))))

;;; * 3 Prompt Row

(defun tabularium-entry--column-type-hint (column &optional style)
  "Return a short bracketed hint for COLUMN's expected input format, or nil.
STYLE controls verbosity and use site:
  `short'  The default: single letters for compact display to the
           right of a column's value in the form buffer: \"[I]\",
           \"[N]\", \"[D]\", \"[T]\", \"[DT]\".  Returns nil for
           text, choice, and boolean, which show their candidates to
           the right instead.
  `label'  As `short', with markers for choice (\"[C]\") and boolean
           (\"[B]\") as well; nil for text, which is the default and
           needs no marker.  Used in the label column of the form buffer.
  `long'   Full type names for use in minibuffer prompts: \"[integer]\",
           \"[number]\", \"[date]\", \"[time]\", \"[datetime]\",
           \"[choice]\", \"[boolean]\".

Boolean columns use the configured `:boolean-pair' (e.g., \"[Yes/No]\",
\"[True/False]\") in `short' style only when the type-marker form
is not returned---otherwise `[B]' (label) or `[boolean]' (long)."
  (let ((style (or style 'short))
        (type (plist-get column :type)))
    (pcase type
      ('integer (pcase style ('long "[integer]") (_ "[I]")))
      ('number (pcase style ('long "[number]") (_ "[N]")))
      ('date (pcase style ('long "[date]") (_ "[D]")))
      ('time (pcase style ('long "[time]") (_ "[T]")))
      ('datetime (pcase style ('long "[datetime]") (_ "[DT]")))
      ('choice (pcase style
                 ('long "[choice]")
                 ('label "[C]")
                 (_ nil)))
      ('boolean
       (pcase style
         ('long "[boolean]")
         ('label "[B]")
         (_ (let ((pair (plist-get column :boolean-pair)))
              (if (and (listp pair) (= (length pair) 2))
                  (format "[%s/%s]" (car pair) (cadr pair))
                "[Yes/No]")))))
      (_ nil))))

(defun tabularium-entry--column-prompt (column &optional default)
  "Build the minibuffer prompt string for COLUMN.
Combines the label, a `*' marker for required columns, and a
bracketed annotation.  The annotation is DEFAULT when non-nil and
non-empty; otherwise a type hint---the long-form word for typed
columns (\"[integer]\", \"[date]\", …) but the boolean pair (\"[Yes/No]\",
\"[True/False]\") for boolean columns, since the pair tells the user
exactly what to type.  Returns a string ending in `: ' suitable
for direct use with `read-string'/`completing-read'."
  (let* ((label (or (plist-get column :label)
                    (symbol-name (plist-get column :name))))
         (required (tabularium--column-required-p column))
         (default-str (and default
                           (not (and (stringp default)
                                     (string-empty-p default)))
                           (format "%s" default)))
         ;; Boolean prompts show the pair, not the word `[boolean]'.
         (type-hint (if (eq (plist-get column :type) 'boolean)
                        (tabularium-entry--column-type-hint column 'short)
                      (tabularium-entry--column-type-hint column 'long)))
         (annotation (cond
                      (default-str (format " [%s]" default-str))
                      (type-hint (format " %s" type-hint))
                      (t ""))))
    (format "%s%s%s: " label (if required "*" "") annotation)))

(defun tabularium-entry--read-column (column &optional initial context)
  "Read a value for COLUMN with appropriate completion.
INITIAL provides pre-filled value for editing.
CONTEXT is an alist of current column values for related completion.
Columns with `:long t' open a dedicated editing buffer."
  (if (plist-get column :long)
      (let ((initial-str (if (and initial
                                  (not (string-empty-p (format "%s" initial))))
                             (format "%s" initial)
                           ""))
            (result nil))
        (tabularium-entry--edit-long-column
         (symbol-name (plist-get column :name)) initial-str
         (lambda (text)
           (setq result text)
           (exit-recursive-edit)))
        (condition-case nil
            (recursive-edit)
          (error nil))
        (or result initial-str))
    (let* ((column-type (plist-get column :type))
           (required (tabularium--column-required-p column))
           (default (or initial (tabularium-entry--compute-default column)))
           (prompt (tabularium-entry--column-prompt column default))
           (choices (plist-get column :choice))
           value)
      ;; A scoped foreign key is chosen among the rows of its scope, and with
      ;; none to choose from it is not asked for at all.
      (when context
        (when-let* ((why (tabularium--scope-refusal column context)))
          (user-error "%s" why)))
      ;; The checks of the form buffer, so that a prompt cannot store a
      ;; malformed date or number.
      (catch 'done
        (while t
          (let* ((fk-candidates (tabularium--fk-candidates column context))
                 (raw
                  (pcase (if fk-candidates 'foreign-key column-type)
                    ;; A foreign key column completes over the keys its parent
                    ;; holds, whatever its type.  Not require-match, since a
                    ;; parent row may be about to be added.
                    ('foreign-key
                     (tabularium--fk-candidate-value
                      (completing-read prompt fk-candidates nil nil nil nil
                                       (or initial default))
                      fk-candidates))
                    ('choice
                     (completing-read prompt
                                      (append (tabularium--get-completion-candidates
                                               column context)
                                              '(""))
                                      nil nil nil nil (or initial default)))
                    ;; Offered as the form offers it: the column's pair,
                    ;; or both halves of every pair before it has one.
                    ('boolean
                     (completing-read prompt
                                      (append (tabularium-entry--form-get-field-completions
                                               column)
                                              '(""))
                                      nil nil nil nil (or initial default)))
                    ('text
                     (if (or (plist-get column :complete) choices)
                         (let ((candidates (tabularium--get-completion-candidates
                                            column context)))
                           (completing-read prompt candidates nil nil nil nil
                                            (or initial default)))
                       (read-string prompt (or initial default))))
                    (_
                     (read-string prompt
                                  (when (or initial default)
                                    (format "%s" (or initial default)))))))
                 (input (if (and (stringp raw) (string-empty-p raw))
                            (and default (format "%s" default))
                          raw))
                 (type-err (and input
                                (tabularium--validate-column-value
                                 input column-type)))
                 (pat-err (and input (not type-err)
                               (tabularium--validate-pattern input column)))
                 (scope-err (and input context (not type-err) (not pat-err)
                                 (tabularium--scope-violation input column context))))
            (cond
             ((or type-err pat-err scope-err)
              (message "%s" (or type-err pat-err scope-err))
              (sit-for 1.5))
             (t
              ;; Numeric types become numbers; an empty answer yields the
              ;; default.
              (setq value
                    (cond
                     ((null input) default)
                     ((memq column-type '(integer number))
                      (string-to-number input))
                     (t input)))
              (throw 'done nil))))))
      (when (and required (or (null value)
                              (and (stringp value) (string-empty-p value))))
        (user-error "Column `%s' is required" (tabularium--column-label column)))
      value)))

;;;###autoload (autoload 'tabularium-entry-prompt "tabularium" nil t)
(defun tabularium-entry-prompt ()
  "Enter a new row by prompting for each of its columns in turn.
`tabularium-entry-form' enters a row in a form instead."
  (interactive)
  (tabularium--ensure-writable "add a row")
  (tabularium--ensure-db)
  (let ((values '())
        (primary-name (tabularium--primary-key-name))
        (seeds (tabularium--fk-seeds)))
    (dolist (column (cl-remove-if #'tabularium--computed-column-p
                                  (tabularium--schema-columns)))
      (let* ((name (plist-get column :name))
             (seed (assq name seeds)))
        (if seed
            ;; The foreign key this detail view shows: already known, so not
            ;; asked for again.
            (push (cons name (cdr seed)) values)
          (let* ((default (if (and (eq name primary-name)
                                   (eq (plist-get column :type) 'integer))
                              (tabularium-entry--next-id)
                            nil))
                 (value (tabularium-entry--read-column-in-row column default values)))
            (push (cons name value) values)))))
    (pcase-let ((`(,id . ,written)
                 (tabularium--reporting-constraints
                   (tabularium--insert-row (nreverse values)))))
      (tabularium--undo-push (list :type 'insert :row id :data written))
      (tabularium--invalidate-data-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (revert-buffer))
      (message "Row %s added" id))))

(defun tabularium-entry--read-column-in-row (column initial row)
  "Read COLUMN's value at a prompt, as one of the values of ROW.
ROW is the values given so far, an alist.  A scoped foreign key is offered
the parent rows of its scope only.  When there are none to offer,
because a column of the scope is empty or no parent row matches, the
foreign key is skipped with a message when it is optional, keeping INITIAL,
and refused when it is required.  An INITIAL outside the scope is not
offered as the default, so an empty answer clears it."
  (let ((why (tabularium--scope-refusal column row)))
    (cond
     ((null why)
      (when (and initial (tabularium--scope-violation initial column row))
        (setq initial nil))
      (let ((tabularium--row-in-progress row))
        (tabularium-entry--read-column column initial row)))
     ((tabularium--column-required-p column)
      (user-error "%s" why))
     (t
      (message "%s" why)
      (sit-for 1)
      initial))))

;;; * 4 Quick Row

;;;###autoload (autoload 'tabularium-entry-quick "tabularium" nil t)
(defun tabularium-entry-quick ()
  "Enter a new row by prompting for its quick-entry columns alone.
The other columns take their defaults."
  (interactive)
  (tabularium--ensure-writable "add a row")
  (tabularium--ensure-db)
  (let ((values '())
        (quick-columns (tabularium--schema-quick-columns))
        (all-columns (cl-remove-if #'tabularium--computed-column-p
                                   (tabularium--schema-columns)))
        (primary-name (tabularium--primary-key-name))
        (recent-alist (tabularium-entry--get-recent-row))
        (seeds (tabularium--fk-seeds)))
    (dolist (column all-columns)
      (let* ((name (plist-get column :name))
             (in-quick (memq name quick-columns))
             (recent-val (alist-get name recent-alist))
             (default-val (tabularium-entry--compute-default column)))
        (cond
         ;; An assigned key, which the table gives.
         ((and (eq name primary-name) (tabularium--assigned-key-p))
          (push (cons name (tabularium-entry--next-id)) values))
         ;; The foreign key this detail view shows.  Ahead of the most recent
         ;; row, which may well belong to another parent.
         ((assq name seeds)
          (push (cons name (cdr (assq name seeds))) values))
         ;; A key of text, which is data: always asked for, and without
         ;; the last row's value, which that row already holds.
         ((eq name primary-name)
          (push (cons name (tabularium-entry--read-column-in-row column default-val values))
                values))
         (in-quick
          (let ((smart-default (or recent-val default-val)))
            (push (cons name (tabularium-entry--read-column-in-row column smart-default values))
                  values)))
         (t
          (push (cons name (or default-val "")) values)))))
    (pcase-let ((`(,id . ,written)
                 (tabularium--reporting-constraints
                   (tabularium--insert-row (nreverse values)))))
      (tabularium--undo-push (list :type 'insert :row id :data written))
      (tabularium--invalidate-data-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (revert-buffer))
      (message "Row %s added" id))))

;;; * 5 Edit Row

(defun tabularium--use-form-p (use-alt-method)
  "Return non-nil if form method should be used.
USE-ALT-METHOD flips the default from `tabularium-data-entry-method'."
  (if use-alt-method
      (eq tabularium-data-entry-method 'prompt)
    (eq tabularium-data-entry-method 'form)))

(defun tabularium--edit-with-method (id &optional use-alt-method)
  "Edit row ID using preferred or alternative method.
With USE-ALT-METHOD non-nil, use the alternative entry method."
  (if (tabularium--use-form-p use-alt-method)
      (tabularium-entry-form id)
    (tabularium-entry--edit id)))

(defun tabularium-entry--edit (id)
  "Edit row ID, prompting for each column."
  (interactive
   (progn
     (tabularium--ensure-writable "edit rows")
     (list (or (tabularium--id-at-point)
               (tabularium--read-row-id "Edit ID: ")))))
  (tabularium--ensure-writable "edit rows")
  (tabularium--ensure-db)
  (let* ((primary-name (tabularium--primary-key-name))
         (row-data (tabularium--get-row-by-id id)))
    (unless row-data
      (user-error "Row %s not found" id))
    (let ((updates '())
          (row (copy-alist row-data)))
      ;; Not for computed columns, nor for an assigned key, which does not
      ;; change.
      (dolist (column (cl-remove-if #'tabularium--computed-column-p
                                    (tabularium--schema-columns)))
        (let ((name (plist-get column :name)))
          (unless (tabularium--fixed-key-p name)
            (let* ((current (alist-get name row-data))
                   (new-value (tabularium-entry--read-column-in-row column current row)))
              (setf (alist-get name row) new-value)
              (unless (equal new-value current)
                (push (cons name new-value) updates))))))
      (when updates
        (let ((changes (tabularium--order-regrouped
                        row-data
                        (tabularium--write-ready
                         (tabularium--confirm-clearing-fks row-data (nreverse updates))))))
          (tabularium--check-scoped-fks (append changes row-data)
                                        (mapcar #'car changes))
          (tabularium--reporting-constraints
            (tabularium-db-update tabularium--db (tabularium-schema-table)
                                  changes primary-name id))
          (tabularium--undo-push
           (tabularium--as-one-operation
            (mapcar (lambda (c)
                      (list :type 'update :row id :column (car c)
                            :old (alist-get (car c) row-data) :new (cdr c)))
                    changes))))
        (tabularium--invalidate-data-cache)
        (message "Row %s updated" id)))))

;;; * 6 Duplicate Row

(defun tabularium--duplicate-with-method (id &optional use-alt-method)
  "Duplicate row ID using preferred or alternative method.
With USE-ALT-METHOD non-nil, use the alternative entry method."
  (if (tabularium--use-form-p use-alt-method)
      (tabularium-entry--duplicate-form id)
    (tabularium-entry--duplicate-prompt id)))

(defun tabularium-entry--duplicate-form (id)
  "Duplicate row ID using form mode."
  (tabularium--ensure-db)
  (let* ((primary-name (tabularium--primary-key-name))
         (row-data (tabularium--get-row-by-id id))
         (schema-name (tabularium--current-table))
         (columns (cl-remove-if #'tabularium--computed-column-p
                                (tabularium--schema-columns)))
         (buf (tabularium--form-buffer t)))
    (unless row-data
      (user-error "Row %s not found" id))
    (setq row-data (cl-remove-if (lambda (x)
                                   (memq (car x) (list primary-name 'created_at 'updated_at)))
                                 row-data))
    (push (cons primary-name (tabularium-entry--new-key-value)) row-data)
    (unless (tabularium-entry--form-maybe-discard buf)
      (user-error "Canceled"))
    (with-current-buffer buf
      (tabularium-form-mode)
      (setq tabularium-form-table schema-name)
      ;; Its own table, whichever one is open by the time it is saved.
      (setq-local tabularium--buffer-table schema-name)
      (setq tabularium--form-fields columns)
      (setq tabularium--form-values row-data)
      (setq tabularium--form-original-values (copy-alist row-data))
      (setq tabularium-form-editing-id nil)
      (setq tabularium--form-source-buffer nil)
      (run-hooks 'tabularium-form-new-hook)
      (tabularium-form-render))
    (tabularium-entry--display-row-buffer buf)
    (message "Duplicated from %s.  Edit and submit to save" id)))

(defun tabularium-entry--duplicate-prompt (id)
  "Duplicate the row ID, prompting for each column in the minibuffer.
Internal helper; users should invoke `tabularium-view-duplicate'
or `tabularium-form-duplicate' instead.  Selected by
`tabularium--duplicate-with-method' when the entry method is
`prompt' (rather than `form')."
  (tabularium--ensure-db)
  (let* ((primary-name (tabularium--primary-key-name))
         (row-data (tabularium--get-row-by-id id)))
    (unless row-data
      (user-error "Row %s not found" id))
    (setq row-data (cl-remove-if (lambda (x)
                                   (memq (car x) '(created_at updated_at)))
                                 row-data))
    (let ((new-values '()))
      (dolist (column (cl-remove-if #'tabularium--computed-column-p
                                    (tabularium--schema-columns)))
        (let* ((name (plist-get column :name))
               (current (alist-get name row-data))
               (initial (if (eq name primary-name)
                            (tabularium-entry--new-key-value)
                          current))
               (value (tabularium-entry--read-column-in-row column initial new-values)))
          (push (cons name value) new-values)))
      (pcase-let ((`(,new-id . ,written)
                   (tabularium--reporting-constraints
                     (tabularium--insert-row (nreverse new-values)))))
        (tabularium--undo-push (list :type 'insert :row new-id :data written))
        (tabularium--invalidate-data-cache)
        (message "Duplicated %s as %s" id new-id)))))

;;; * 7 Provide

(provide 'tabularium-entry)

;;; tabularium-entry.el ends here
