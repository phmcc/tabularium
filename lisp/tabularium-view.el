;;; tabularium-view.el --- The table view of Tabularium  -*- lexical-binding: t; -*-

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

;; The table view: `tabularium-view-mode' and its keymap, the bare
;; command map SPC leads to when no menu is in use, navigation and
;; paging, saved views, marking, and the display of the view.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-complete)
(require 'tabularium-undo)
(require 'tabularium-registry)
(require 'tabularium-import)
(require 'tabularium-entry)
(require 'tabularium-join)
(require 'tabularium-pivot)
(require 'tabularium-edit)
(require 'tabularium-filter)
(require 'tabularium-aggregate)
(require 'tabularium-highlight)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium-database-describe "tabularium")
(declare-function tabularium-view-menu "tabularium")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-column-gap)
(defvar tabularium-highlight-primary-key)
(defvar tabularium-zebra-stripes)

;;; * 1 Drawing a View

;;; ** 1.1 Visible Columns

(defvar-local tabularium-view--column-rule-hidden nil
  "Columns hidden by column-scoped filter rules in this buffer.
Recomputed on every refresh from the fetched rows, unlike
`tabularium--hidden-columns', which the user sets directly.")

(defvar-local tabularium-view--columns-seen nil
  "The columns of the table as the view last accounted for them.
As (NAME . AUXILIARY) pairs, AUXILIARY non-nil for an auxiliary
column.  A column the schema has added since, or whose `:aux' it
has changed, is hidden or shown as a view opened afresh would show it;
the columns hidden or shown by hand are otherwise left as they are.")

(defun tabularium-view--follow-auxiliary ()
  "Hide or show the columns whose declaration changed since the last refresh.
A column added to the schema, or one given or relieved of `:aux',
since the view last accounted for its columns: the schema reloaded
while the view was open, or while it was remembered for another table.
Records the columns as they now are in `tabularium-view--columns-seen'."
  (let ((now (mapcar (lambda (c) (cons (plist-get c :name)
                                       (and (tabularium--auxiliary-column-p c) t)))
                     (ignore-errors (tabularium--schema-columns)))))
    (when tabularium-view--columns-seen
      (dolist (pair now)
        (let ((was (assq (car pair) tabularium-view--columns-seen)))
          (unless (and was (eq (cdr was) (cdr pair)))
            (if (cdr pair)
                (cl-pushnew (car pair) tabularium--hidden-columns)
              (setq tabularium--hidden-columns
                    (delq (car pair) tabularium--hidden-columns)))))))
    (setq tabularium-view--columns-seen now)))

(defun tabularium-view--auxiliary-columns ()
  "Return the names of the current schema's auxiliary columns.
Those a view hides when it opens, until they are shown: the columns
declared `:aux', and a key Tabularium made that no table refers
to; see `tabularium--auxiliary-column-p'."
  (mapcar (lambda (c) (plist-get c :name))
          (cl-remove-if-not #'tabularium--auxiliary-column-p
                            (ignore-errors (tabularium--schema-columns)))))

(defun tabularium--view-column-visible-p (column)
  "Return non-nil if COLUMN should be visible.
A column is hidden when it is hidden in the view, as an auxiliary
column is when the view opens, or when a column-scoped filter rule
rejected it on this refresh."
  (let ((name (plist-get column :name)))
    (and (not (memq name tabularium--hidden-columns))
         (not (memq name tabularium-view--column-rule-hidden)))))

(defun tabularium--view-ordered-visible-columns ()
  "Return visible columns in display order."
  (let* ((schema-columns (tabularium--schema-columns))
         (ordered (if tabularium--column-order
                      (cl-remove-if
                       #'null
                       (mapcar (lambda (name)
                                 (cl-find-if (lambda (f) (eq (plist-get f :name) name))
                                             schema-columns))
                               tabularium--column-order))
                    schema-columns)))
    (cl-remove-if-not #'tabularium--view-column-visible-p ordered)))

(defun tabularium-view--undeclared-in-relation (names)
  "Return those NAMES the open relation does not actually have.

A column added to a schema is not in the table until the table is
rebuilt.  Until then it is a name the query cannot use, and asking for
it costs every other column in the row."
  (let ((have (append (tabularium--relation-column-names
                       (tabularium-schema-table))
                      '("rowid"))))
    (if (null have)
        '()
      (cl-remove-if
       (lambda (c)
         ;; A computed column arrives as an expression, not a name; a
         ;; stored one as its name, quoted or not.
         (let ((name (or (tabularium-db-sql-unquote-name c) c)))
           (or (string-match-p "[ (]" name) (member name have))))
       names))))

;;; ** 1.2 Column Header

(defcustom tabularium-header-persists t
  "Whether the column header keeps its color in an unselected window.

Emacs uses `header-line-inactive' for the header of any window that is
not selected, so a color set on `header-line' alone disappears the
moment focus moves elsewhere, and the header of a join is then no
longer distinguished from that of a table.

Set this to nil to leave the inactive header to whatever the theme
does with it."
  :type 'boolean
  :group 'tabularium)

(defun tabularium-view--faced-header (format face)
  "Return FORMAT with FACE added to every string in it.

`tabulated-list-init-header' leaves `header-line-format' as a *list*
of propertized strings, one per column---each a sort button.  A guard
of `stringp' on the whole thing was therefore false, and the color was
applied to nothing at all, in every window, focused or not.

Prepended rather than appended: each of those strings already carries
`header-line', and a face added behind that one applies only where it
leaves an attribute unset, which for a background is nowhere."
  (cond
   ((stringp format)
    (let ((copy (copy-sequence format)))
      (add-face-text-property 0 (length copy) face nil copy)
      copy))
   ((null format) format)
   ((consp format)
    ;; A keyword head like `:eval' or `:propertize' is a form, not a
    ;; list of parts; leave it be rather than rewriting its arguments.
    (if (keywordp (car format))
        format
      (mapcar (lambda (part) (tabularium-view--faced-header part face)) format)))
   (t format)))

(defun tabularium-view--update-read-only-header ()
  "Color the column header for what this relation is, and say so.

The color goes on the header *string*, not on a face this buffer
remaps.  Emacs swaps `header-line' for `header-line-inactive' the
moment the window stops being the selected one, and a remap of either
one is a merge the theme's own attributes can win---which is why the
color kept vanishing when focus moved away.  A text property is
carried by the text itself and survives the swap.

`tabulated-list-init-header' rebuilds that string on every sort, so
this runs from there rather than once at open.

The columns keep the line.  A banner across it said one word and cost
a row of names, and the mode line already has somewhere to put a
status that short."
  (let ((face (cond ((tabularium-join-p) 'tabularium-join-header)
                    ((tabularium-pivot-p) 'tabularium-pivot-header)
                    (t 'tabularium-column-header))))
    (when (and tabularium-header-persists header-line-format)
      (setq-local
       header-line-format
       ;; A trailing filler carrying the same face, so that the color
       ;; runs to the window edge.
       (append (let ((faced (tabularium-view--faced-header header-line-format face)))
                 (if (listp faced) faced (list faced)))
               (list (propertize " " 'display '(space :align-to right)
                                 'face face))))))
  ;; `RO' goes in the lighter, plain: the color belongs to the header,
  ;; where it says which kind of relation this is.
  (tabularium--update-mode-name))

(defvar-local tabularium-view--ordinal-width nil
  "Width of the ordinal column at the last refresh, or nil before one.")

(defun tabularium--view-arrowed-sort ()
  "Return the sort keys whose columns carry an arrow in the header.
The interactive sort, or else a default sort the schema declares by
column; the default of the key alone, and the key appended to break
ties, are not marked."
  (or tabularium--sort-columns
      (let ((declared (plist-get (tabularium--current-schema) :default-sort)))
        (and (or (consp declared)
                 (and (null declared) (tabularium--schema-order-column)))
             (tabularium--default-sort-keys)))))

(defun tabularium--view-setup-columns ()
  "Set up tabulated list columns from schema.
Active sort columns get a `↑'/`↓' indicator appended to their label,
faced with `tabularium-sort-indicator'.  The freeze indicator,
while rows are frozen, and the ordinal, when the schema asks for one,
lead the data columns."
  (let* ((visible-columns (tabularium--view-ordered-visible-columns))
         (sort-cols (tabularium--view-arrowed-sort))
         (ordinal (tabularium--schema-ordinal))
         (base-columns
          (mapcar (lambda (column)
                    (let* ((id (plist-get column :name))
                           ;; A column need not declare a `:label', and
                           ;; `tabulated-list-init-header' signals on nil.
                           (label (or (plist-get column :label)
                                      (and id (symbol-name id))
                                      ""))
                           (row (assq id sort-cols))
                           (arrow (and row
                                       (if (eq (cdr row) 'asc) "↑" "↓")))
                           (decorated
                            (if arrow
                                (concat label " "
                                        (propertize
                                         arrow 'face
                                         'tabularium-sort-indicator))
                              label))
                           (base-width (or (plist-get column :width) 15))
                           (width (if arrow (+ base-width 2) base-width)))
                      ;; Sorter slot is nil: Tabularium sorts by
                      ;; `tabularium--sort-columns', and tabulated-list would
                      ;; add its own indicator and click handler.
                      (list decorated width nil
                            :pad-right (max 1 tabularium-column-gap))))
                  visible-columns))
         (format-spec
          (vconcat
           (when tabularium--frozen-ids
             (list (list "∙" 1 nil)))
           (when ordinal
             (list (list ordinal
                         (max (string-width ordinal)
                              (or tabularium-view--ordinal-width 1))
                         nil :right-align t
                         :pad-right (max 1 tabularium-column-gap))))
           base-columns)))
    (setq tabulated-list-format format-spec)
    (setq tabulated-list-sort-key nil)
    (setq tabulated-list-padding 1)
    (tabulated-list-init-header)
    ;; Here, so that the colors appear whenever the header is built: on
    ;; the first load and at every sort.
    (tabularium-view--update-read-only-header)))

;;; ** 1.3 Refreshing the View

(defun tabularium-view--cell-descriptor (display face)
  "Return a tabulated-list cell descriptor for DISPLAY carrying FACE.
When FACE is non-nil the text is returned as a *propertized string*,
never a (LABEL . PROPS) list.  `tabulated-list-mode' renders any
non-string column descriptor as a clickable text button (via
`insert-text-button'); such a button carries the button keymap, and
because `tabulated-list-mode-map' inherits `button-buffer-map' the
button's binding for moving backward is `backward-button'---so
backward-cell motion over a highlighted (faced) cell jumps to the
previous button instead of the previous column, and the echo area shows
the button's own help.  A propertized string applies the face without
making the cell a button.  FACE may itself be a list of faces (stacked
highlights); `propertize' handles that directly."
  (if face (propertize display 'face face) display))

(defun tabularium--view-refresh ()
  "Refresh the list from database."
  (tabularium--ensure-db)
  ;; Column rules are judged over the values fetched, so every
  ;; candidate column is queried; clearing the set keeps the last
  ;; refresh out of it.
  (setq tabularium-view--column-rule-hidden nil)
  (tabularium-view--follow-auxiliary)
  (tabularium--view-setup-columns)
  (let* ((visible-columns (tabularium--view-ordered-visible-columns))
         (primary-name (symbol-name (tabularium--primary-key-name)))
         ;; With an elisp-computed column in a rule or sort key, the whole
         ;; filter stack runs after the fetch.
         (post-fetch (tabularium--post-fetch-p))
         (where-parts (delq nil
                            (list
                             (unless post-fetch
                               (tabularium--build-filter-clause))
                             (tabularium--view-id-range-clause primary-name))))
         (where (if where-parts
                    (format "WHERE %s" (string-join where-parts " AND "))
                  ""))
         (order-clause (tabularium--build-order-clause))
         (computed-select (tabularium--build-select-with-computed visible-columns))
         ;; The key first, always, as what identifies the row,
         ;; whatever the order of the visible columns.
         (select-columns (cons (tabularium-db-sql-name primary-name)
                               computed-select))
         ;; A column the schema declares and the table lacks yet,
         ;; which SQLite would refuse in the query.
         (missing (tabularium-view--undeclared-in-relation select-columns))
         (select-columns (cl-remove-if (lambda (c) (member c missing))
                                       select-columns))
         ;; Every elisp-computed column, visible or not, since a
         ;; hidden one may be read by a visible formula.
         (elisp-computed (cl-remove-if-not
                          (lambda (f)
                            (and (tabularium--computed-column-p f)
                                 (not (tabularium--computed-sql-expression f))))
                          (append visible-columns
                                  (cl-remove-if
                                   (lambda (f) (memq f visible-columns))
                                   (tabularium--schema-columns)))))
         ;; Hidden stored columns an elisp-computed column may read,
         ;; fetched after the rest and trimmed off before display.
         ;; SQL-computed columns need none.
         (context-columns
          (when elisp-computed
            (let ((primary (tabularium--primary-key-name))
                  (visible-ids (mapcar (lambda (f) (plist-get f :name))
                                       visible-columns)))
              (cl-remove-if
               (lambda (f)
                 (or (tabularium--computed-column-p f)
                     (memq (plist-get f :name) visible-ids)
                     (eq (plist-get f :name) primary)))
               (tabularium--schema-columns)))))
         (context-names (mapcar (lambda (f) (tabularium-db-sql-name (plist-get f :name)))
                                context-columns))
         (page-limit (or tabularium--view-limit tabularium-view-page-size))
         ;; Post-fetch work must see every candidate row, so the page limit
         ;; is applied afterward and the fetch is bounded by the cap.
         (limit (if post-fetch tabularium-post-fetch-row-cap page-limit))
         (sql (format "SELECT %s FROM %s %s ORDER BY %s LIMIT %d"
                      (string-join (append select-columns context-names) ", ")
                      (tabularium-db-sql-name (tabularium-schema-table))
                      where
                      order-clause
                      limit))
         ;; A query the database refuses reports itself rather than
         ;; failing the redisplay: the view opens empty, and the
         ;; message says what SQLite objected to.
         (rows (condition-case err
                   (tabularium-db-query tabularium--db sql)
                 (error
                  (message "Cannot read `%s': %s"
                           (tabularium-schema-table)
                           (error-message-string err))
                  nil)))
         (display-offset 1)
         (frozen-rows '())
         (regular-rows '())
         (long-indices (let ((idx -1))
                         (delq nil (mapcar (lambda (f)
                                             (cl-incf idx)
                                             (when (plist-get f :long) idx))
                                           visible-columns))))
         ;; Resolved once per refresh, not for every cell.
         (tabularium--highlight-rules-cache (tabularium--compute-highlight-rules))
         (cf-active (and tabularium--highlight-rules-cache t)))
    (setq tabularium--highlight-row-faces
          (if cf-active (make-hash-table :test 'equal) nil))
    (setq tabularium--highlight-row-newest
          (if cf-active (make-hash-table :test 'equal) nil))
    ;; So that a failing computed column says so once rather than once per
    ;; row.
    (setq tabularium--computed-errors-seen nil)
    (when (and post-fetch (>= (length rows) tabularium-post-fetch-row-cap))
      (user-error
       "Filtering or sorting by a computed column needs more than %d rows; raise `tabularium-post-fetch-row-cap'"
       tabularium-post-fetch-row-cap))
    (when elisp-computed
      (setq rows (tabularium--apply-elisp-computed rows visible-columns
                                                   elisp-computed display-offset
                                                   context-columns))
      (when context-columns
        (let ((keep (+ display-offset (length visible-columns))))
          (setq rows (mapcar (lambda (r) (cl-subseq r 0 keep)) rows)))))
    (when post-fetch
      (setq rows (tabularium--post-fetch-process
                  rows visible-columns display-offset page-limit)))
    ;; Column rules are judged over the rows that made it through; the
    ;; columns they reject leave the list, the rows, and the header.
    (when (tabularium--column-filter-rules)
      (let ((drop (tabularium--column-rules-delete
                   rows visible-columns display-offset)))
        (setq tabularium-view--column-rule-hidden drop)
        (when drop
          (let ((keep-idx (cl-loop for f in visible-columns
                                   for i from 0
                                   unless (memq (plist-get f :name) drop)
                                   collect i)))
            (setq visible-columns
                  (cl-remove-if (lambda (f) (memq (plist-get f :name) drop))
                                visible-columns))
            (setq rows
                  (mapcar (lambda (r)
                            (append (seq-take r display-offset)
                                    (mapcar (lambda (i)
                                              (nth (+ display-offset i) r))
                                            keep-idx)))
                          rows))
            (setq long-indices
                  (let ((i -1))
                    (delq nil (mapcar (lambda (f)
                                        (cl-incf i)
                                        (when (plist-get f :long) i))
                                      visible-columns))))
            (tabularium--view-setup-columns)))))
    ;; A rule on values or rows counts in its column, one on columns in
    ;; every column.
    (setq tabularium--highlight-dup-cache
          (let ((dup-columns
                 (delete-dups
                  (cl-mapcan
                   (lambda (r)
                     (when (memq (plist-get r :built-in) '(duplicates unique))
                       (cond
                        ((eq (plist-get r :scope) 'column)
                         (or (copy-sequence (plist-get r :columns))
                             (mapcar (lambda (f) (plist-get f :name))
                                     visible-columns)))
                        ((plist-get r :column)
                         (list (plist-get r :column))))))
                   (and cf-active (tabularium--highlight-rules))))))
            (when dup-columns
              (let ((cache (make-hash-table :test 'eq)))
                (dolist (column dup-columns)
                  (let ((counts (make-hash-table :test 'equal))
                        (col-idx (cl-position
                                  column visible-columns
                                  :key (lambda (f) (plist-get f :name)))))
                    (when col-idx
                      (dolist (row rows)
                        (let* ((v (nth (+ display-offset col-idx) row))
                               (s (if v (format "%s" v) "")))
                          (unless (string-empty-p (string-trim s))
                            (puthash s (1+ (or (gethash s counts) 0))
                                     counts)))))
                    (puthash column counts cache)))
                cache))))
    ;; After the counts above, which a `duplicates' or `unique' rule
    ;; reads.
    (setq tabularium--highlight-column-faces
          (when cf-active
            (tabularium--highlight-column-face-alist
             (tabularium--highlight-rules) rows visible-columns display-offset)))
    ;; Each column's places and format are read once, not once per cell.
    (let ((formats (vconcat
                    (mapcar (lambda (c)
                              (let ((places (plist-get c :decimals)))
                                (and (natnump places) (format "%%.%df" places))))
                            visible-columns))))
      (cl-flet ((format-cells (row)
                  (let* ((values (nthcdr display-offset row))
                         (row-alist (and cf-active
                                         (tabularium--highlight-row-alist
                                          row visible-columns display-offset)))
                         ;; The row rules are judged once for the row, and
                         ;; the result serves each of its cells.
                         (row-pairs (and cf-active
                                         (or (tabularium--highlight-row-pairs row-alist)
                                             'none)))
                         (idx -1)
                         (tabularium--highlight-newest (and cf-active -1))
                         (cells
                          (mapcar (lambda (v)
                                    (cl-incf idx)
                                    (let* ((fmt (and (< idx (length formats)) (aref formats idx)))
                                           ;; Display only: the value keeps every
                                           ;; digit it has.
                                           (s (if (and fmt (numberp v))
                                                  (format fmt v)
                                                (format "%s" (or v ""))))
                                           (display
                                            (if (memq idx long-indices)
                                                (let ((clean (replace-regexp-in-string
                                                              "[\n\r]+" " " s)))
                                                  (truncate-string-to-width
                                                   clean 60 nil nil "…"))
                                              s))
                                           (cell-face
                                            (or
                                             (and cf-active
                                                  (tabularium--highlight-cell-face
                                                   (plist-get (nth idx visible-columns) :name)
                                                   v row-alist row-pairs))
                                             ;; Second, so that a
                                             ;; highlight rule wins,
                                             ;; since it carries meaning.
                                             (and tabularium-highlight-primary-key
                                                  (plist-get (nth idx visible-columns) :pk)
                                                  'tabularium-primary-key))))
                                      (tabularium-view--cell-descriptor display cell-face)))
                                  values)))
                    (when (and cf-active (>= tabularium--highlight-newest 0))
                      (puthash (car row)
                               (nth tabularium--highlight-newest
                                    (tabularium--highlight-rules))
                               tabularium--highlight-row-newest))
                    cells)))
        ;; Frozen rows are pinned above the table, past the filter, sort,
        ;; and row limit, so they are dropped here and fetched below.
        (dolist (row rows)
          (when cf-active
            (let* ((row-alist (tabularium--highlight-row-alist
                               row visible-columns display-offset))
                   (face (tabularium--highlight-row-face row-alist)))
              (when face
                (puthash (car row) face tabularium--highlight-row-faces))))
          (unless (member (car row) tabularium--frozen-ids)
            (push row regular-rows)))
        ;; Kept in freeze order, so that each new freeze joins the bottom
        ;; of the block.
        (dolist (fid tabularium--frozen-ids)
          (let* ((fsql (format "SELECT %s FROM %s WHERE %s = ?"
                               (string-join (append select-columns context-names) ", ")
                               (tabularium-db-sql-name (tabularium-schema-table))
                               (tabularium-db-sql-name primary-name)))
                 (frow (tabularium-db-query-single tabularium--db fsql (list fid))))
            (when frow
              (when elisp-computed
                (setq frow (car (tabularium--apply-elisp-computed
                                 (list frow) visible-columns
                                 elisp-computed display-offset
                                 context-columns)))
                (when context-columns
                  (setq frow (cl-subseq
                              frow 0 (+ display-offset (length visible-columns))))))
              (when cf-active
                (let* ((row-alist (tabularium--highlight-row-alist
                                   frow visible-columns display-offset))
                       (face (tabularium--highlight-row-face row-alist)))
                  (when face
                    (puthash (car frow) face tabularium--highlight-row-faces))))
              (push frow frozen-rows))))
        ;; The ordinal numbers the rows as they are shown, so it is as wide
        ;; as their count; the header is set up again when that changes.
        (let ((ordinal (tabularium--schema-ordinal))
              (n 0))
          (when ordinal
            (let ((width (length (number-to-string (max 1 (length regular-rows))))))
              (unless (eql width tabularium-view--ordinal-width)
                (setq tabularium-view--ordinal-width width)
                (tabularium--view-setup-columns))))
          (setq tabulated-list-entries
                (append
                 ;; Frozen rows with indicator, and no place in the ordinal:
                 ;; they stand outside the sort and the filter.
                 (mapcar (lambda (row)
                           (list (car row)
                                 (vconcat
                                  (list (propertize "∙" 'face 'tabularium-frozen-row))
                                  (when ordinal (list ""))
                                  (format-cells row))))
                         (nreverse frozen-rows))
                 (mapcar (lambda (row)
                           (let ((values (format-cells row)))
                             (list (car row)
                                   (vconcat
                                    (when tabularium--frozen-ids (list ""))
                                    (when ordinal
                                      (list (propertize (number-to-string (cl-incf n))
                                                        'face 'shadow)))
                                    values))))
                         (nreverse regular-rows)))))))))

(defun tabularium-view-refresh ()
  "Refresh the view buffer and reload the schema from disk.
If a named view is active, re-applies it from the freshly-loaded
schema so that changes to view definitions take effect."
  (interactive)
  (let* ((schema-name (or tabularium--buffer-table
                          tabularium--open-table))
         (schema (assoc schema-name tabularium-schemata))
         (db-file (plist-get (cdr schema) :file))
         (schema-file (when db-file
                        (tabularium--registry-schema-file-for-db db-file)))
         (active-view-name tabularium--current-view))
    (when (and schema-file (file-exists-p schema-file))
      (load-file schema-file))
    (tabularium--invalidate-cache)
    (when active-view-name
      (let ((updated-view (cl-find-if
                           (lambda (v) (equal (plist-get v :label) active-view-name))
                           (tabularium--schema-views))))
        (if updated-view
            (let ((columns (plist-get updated-view :columns))
                  (filter (plist-get updated-view :filter))
                  (sort-spec (plist-get updated-view :sort))
                  (rows (plist-get updated-view :rows)))
              (setq tabularium--filter-rules
                    (when filter
                      (list (list :raw t :sql filter :desc active-view-name :connective nil))))
              (when columns
                (let ((all-columns (mapcar (lambda (f) (plist-get f :name))
                                           (tabularium--schema-columns))))
                  (setq tabularium--hidden-columns
                        (cl-remove-if (lambda (col) (memq col columns)) all-columns)))
                (setq tabularium--column-order columns))
              (setq tabularium--view-id-range rows)
              (when rows
                (setq tabularium--view-limit most-positive-fixnum))
              (when sort-spec
                (setq tabularium--sort-columns
                      (if (and (consp (car sort-spec)) (symbolp (caar sort-spec)))
                          sort-spec
                        (list sort-spec)))))
          (setq tabularium--current-view nil))))
    (revert-buffer)
    (message "View refreshed%s"
             (if schema-file
                 (format " (schema reloaded from %s)" (file-name-nondirectory schema-file))
               ""))))

(defun tabularium-view--revert (_ignore-auto _noconfirm)
  "Revert the view buffer and re-apply mark, frozen, and CF overlays."
  (let ((saved-id (tabulated-list-get-id))
        (saved-col (tabularium--column-name-at-point))
        (top (tabularium--view-top-line)))
    (tabularium--view-refresh)
    (tabulated-list-print t)
    (tabularium-view--apply-zebra-stripes)
    (tabularium--view-update-highlight-display)
    (tabularium--view-update-frozen-display)
    (tabularium--view-update-mark-display)
    (tabularium--view-goto-position saved-id saved-col)
    ;; The same line at the top, rather than the same position: the
    ;; rows above may print to another length once refreshed.
    (tabularium--view-show-from top)))

;;; * 2 Opening a View

;;;###autoload (autoload 'tabularium-view "tabularium" nil t)
(defun tabularium-view ()
  "Open the view of the current table of the open database.
If a default view is defined in the schema, it is applied automatically.

Reopening the view while the database is still open keeps the
table's view as it was left---filters, sort, highlights, hidden
columns, frozen rows, marks, and the row at point---whether its
buffer was kept or the table was left for another of the database.
Only a first open, or a reopen after the database has been closed,
applies the schema's default view."
  (interactive)
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (buf (or (tabularium--view-buffer schema-name)
                  (generate-new-buffer (tabularium--view-buffer-name schema-name))))
         (position nil))
    (with-current-buffer buf
      ;; A buffer already in `tabularium-view-mode' carries live view
      ;; state, which the mode's `kill-all-local-variables' would
      ;; wipe.
      (when (not (derived-mode-p 'tabularium-view-mode))
        (tabularium-view-mode)
        (setq position (tabularium-view--recall schema-name))
        (unless position
          (tabularium-view--apply-default-view)))
      ;; Set unconditionally, since a reused buffer's schema may have
      ;; been replaced under the same name.
      (setq-local tabularium--buffer-table schema-name)
      (if (not position)
          (tabularium--view-refresh)
        ;; A remembered view may name a column the table no longer has;
        ;; the default view is shown then.
        (condition-case err
            (tabularium--view-refresh)
          (error
           (tabularium-view-mode)
           (setq-local tabularium--buffer-table schema-name)
           (tabularium-view--apply-default-view)
           (tabularium--view-refresh)
           (setq position nil)
           (message "The view `%s' was left in no longer fits it (%s); its default view is shown"
                    (tabularium-table-label schema-name)
                    (error-message-string err)))))
      (tabulated-list-print)
      (tabularium-view--apply-zebra-stripes)
      (tabularium--view-update-highlight-display)
      (tabularium--view-update-frozen-display)
      (tabularium-view--update-read-only-header)
      (when (consp position)
        (tabularium--view-goto-position (car position) (cdr position))))
    (switch-to-buffer buf)))

(defun tabularium--view-buffer (schema-name)
  "Return the live view buffer of SCHEMA-NAME, or nil.
Found by the table it shows rather than by name: the name is the
table's label, which two databases may share and a rename changes."
  (cl-find-if (lambda (b)
                (and (equal (buffer-local-value 'tabularium--buffer-table b)
                            schema-name)
                     (eq (buffer-local-value 'major-mode b) 'tabularium-view-mode)))
              (buffer-list)))

(defun tabularium--view-buffer-name (schema-name)
  "Return the name a view of SCHEMA-NAME takes: its table's label, starred."
  (format "*%s*" (tabularium-table-label schema-name)))

;;;###autoload (autoload 'tabularium-database-open-and-view "tabularium" nil t)
(defun tabularium-database-open-and-view (name)
  "Open database NAME and immediately show the view buffer.
If called from a view buffer, closes the current buffer first."
  (interactive
   ;; As `tabularium-database-open' reads it: by name, a database opens
   ;; where its order begins.
   (list (tabularium--registry-read-database "Open database")))
  (when (derived-mode-p 'tabularium-view-mode)
    (kill-buffer (current-buffer)))
  (tabularium-database-open name)
  (tabularium-view))

(defun tabularium--id-at-point ()
  "Get row ID at point in list view."
  (when (derived-mode-p 'tabularium-view-mode)
    (tabulated-list-get-id)))

(defun tabularium-view-open-form ()
  "Open the row at point in its form, whatever the method of entry.
The form shows every value in full, one column to a line, and edits
them there.  `tabularium-view-edit' edits the row by the method
`tabularium-data-entry-method' names instead."
  (interactive)
  (when-let* ((id (tabularium--id-at-point)))
    (tabularium-entry-form id)))

(defun tabularium-view-edit (&optional use-alt-method)
  "Edit the row at point by the preferred entry method.
With prefix argument USE-ALT-METHOD, use the alternative entry method.
See `tabularium-data-entry-method' to set the default."
  (interactive "P")
  (when-let* ((id (tabularium--id-at-point)))
    (tabularium--edit-with-method id use-alt-method)
    (unless (tabularium--use-form-p use-alt-method)
      (revert-buffer))))

;;; ** 2.1 View Memory

(defconst tabularium--view-state-variables
  '(tabularium--filter-rules tabularium--sort-ascending tabularium--sort-columns
    tabularium--hidden-columns tabularium-view--columns-seen
    tabularium--column-order tabularium--frozen-ids
    tabularium--marked-rows tabularium--current-view tabularium--view-limit
    tabularium--view-id-range tabularium--highlight-runtime-rules
    tabularium--highlight-suppressed tabularium--fk-followed-from
    tabularium--filter-fk-latest mode-name)
  "The buffer-local variables that make up the view of a table.
What `tabularium--view-remember' keeps when the view's buffer goes,
and `tabularium-view--recall' puts back when the table is shown
again.")

(defun tabularium-view--memory-file (schema-name)
  "Return the true name of SCHEMA-NAME's database file, or nil."
  (when-let* ((file (plist-get (ignore-errors (tabularium--get-schema schema-name))
                               :file)))
    (file-truename (expand-file-name file))))

(defun tabularium--view-remember ()
  "Keep the view of the current buffer's table, for when it is shown again.
Called as the buffer goes because another table of the database is
being opened.  A buffer killed by hand is not kept: that is the way to
start a table's view afresh while its database is open."
  (when-let* ((name tabularium--buffer-table)
              (file (tabularium-view--memory-file name)))
    (puthash name
             (list :file file
                   :state (mapcar (lambda (v) (cons v (symbol-value v)))
                                  tabularium--view-state-variables)
                   :position (ignore-errors
                               (cons (tabulated-list-get-id)
                                     (tabularium--column-name-at-point))))
             tabularium--view-memory)))

(defun tabularium-view--recall (schema-name)
  "Put back the view remembered for SCHEMA-NAME in the current buffer.
Return its position, (ID . COLUMN), or t when it had none; nil, with
nothing changed, when no view is remembered for its database as it is
now."
  (let ((kept (gethash schema-name tabularium--view-memory)))
    (when (and kept (equal (plist-get kept :file)
                           (tabularium-view--memory-file schema-name)))
      (remhash schema-name tabularium--view-memory)
      (dolist (pair (plist-get kept :state))
        (set (make-local-variable (car pair)) (cdr pair)))
      (or (plist-get kept :position) t))))

;;; * 3 View Mode

(defface tabularium-list-header
  '((t :inherit header-line))
  "Face for the column-header line in `tabularium-view-mode'.
Applied via `face-remap-add-relative' on `header-line' when the
mode is entered, so it inherits from `header-line' by default and
can be customized without affecting unrelated buffers."
  :group 'tabularium-faces)

(defvar tabularium-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'tabularium-view-open-form)
    (define-key map (kbd "g") #'tabularium-view-refresh)
    (define-key map (kbd "=") #'tabularium-view-refresh)
    (define-key map (kbd "/") #'tabularium-row-find)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "{") #'tabularium-view-first-row)
    (define-key map (kbd "}") #'tabularium-view-last-row)
    (define-key map (kbd "M-<") #'tabularium-view-first-row)
    (define-key map (kbd "M->") #'tabularium-view-last-row)
    (define-key map (kbd "[") #'tabularium-view-beginning-of-line)
    (define-key map (kbd "]") #'tabularium-view-end-of-line)
    (define-key map (kbd "TAB") #'tabularium-view-forward-cell)
    (define-key map (kbd "<backtab>") #'tabularium-view-backward-cell)
    (define-key map (kbd "M-f") #'tabularium-view-forward-cell)
    (define-key map (kbd "M-b") #'tabularium-view-backward-cell)
    (define-key map (kbd "M-n") #'tabularium-view-cell-jump-down)
    (define-key map (kbd "M-p") #'tabularium-view-cell-jump-up)
    (define-key map (kbd "M-]") #'tabularium-view-cell-jump-forward)
    (define-key map (kbd "M-[") #'tabularium-view-cell-jump-backward)
    (define-key map (kbd "M-}") #'tabularium-view-cell-jump-down)
    (define-key map (kbd "M-{") #'tabularium-view-cell-jump-up)
    (define-key map (kbd "M-<down>") #'tabularium-view-cell-jump-down)
    (define-key map (kbd "M-<up>") #'tabularium-view-cell-jump-up)
    (define-key map (kbd "M-<right>") #'tabularium-view-cell-jump-forward)
    (define-key map (kbd "M-<left>") #'tabularium-view-cell-jump-backward)
    (define-key map (kbd "C-<down>") #'tabularium-view-scroll-row-down)
    (define-key map (kbd "C-<up>") #'tabularium-view-scroll-row-up)
    ;; Shift adds a screenful: the same axis, a page at a time.
    (define-key map (kbd "C-S-<down>") #'tabularium-view-page-down)
    (define-key map (kbd "C-S-<up>") #'tabularium-view-page-up)
    (define-key map (kbd "C-S-<right>") #'tabularium-view-scroll-page-right)
    (define-key map (kbd "C-S-<left>") #'tabularium-view-scroll-page-left)
    (define-key map (kbd "C-<right>") #'tabularium-view-scroll-column-right)
    (define-key map (kbd "C-<left>") #'tabularium-view-scroll-column-left)
    (define-key map (kbd "f a") #'tabularium-view-filter-add)
    (define-key map (kbd "f f") #'tabularium-view-filter-at-point)
    (define-key map (kbd "f s") #'tabularium-view-filter-substring)
    (define-key map (kbd "f e") #'tabularium-view-filter-exact)
    (define-key map (kbd "f n") #'tabularium-view-filter-numeric)
    (define-key map (kbd "f t") #'tabularium-view-filter-datetime)
    (define-key map (kbd "f r") #'tabularium-view-filter-regexp)
    (define-key map (kbd "c /") #'tabularium-view-select-columns)
    (define-key map (kbd "f c") #'tabularium-view-filter-column)
    (define-key map (kbd "f d") #'tabularium-view-filter-duplicates)
    (define-key map (kbd "f u") #'tabularium-view-filter-unique)
    (define-key map (kbd "f l") #'tabularium-view-filter-buffer)
    (define-key map (kbd "f y") #'tabularium-view-filter-cycle-connective)
    (define-key map (kbd "f x") #'tabularium-view-filter-remove)
    (define-key map (kbd "f X") #'tabularium-view-filter-remove-all)
    (define-key map (kbd "F f") #'tabularium-view-fill-forward)
    (define-key map (kbd "F F") #'tabularium-view-fill-backward)
    (define-key map (kbd "F n") #'tabularium-view-fill-down)
    (define-key map (kbd "F p") #'tabularium-view-fill-up)
    (define-key map (kbd "F ,") #'tabularium-view-fill-up-to-point)
    (define-key map (kbd "F .") #'tabularium-view-fill-down-to-point)
    (define-key map (kbd "F s") #'tabularium-view-fill-series)
    (define-key map (kbd "F S") #'tabularium-view-fill-series-up)
    (define-key map (kbd "F d") #'tabularium-view-fill-delete)
    (define-key map (kbd "F D") #'tabularium-view-fill-delete-up)
    (define-key map (kbd "F r") #'tabularium-view-fill-replace)
    (define-key map (kbd "F R") #'tabularium-view-fill-replace-up)
    (define-key map (kbd "F X") #'tabularium-view-fill-clear-to-point)
    (define-key map (kbd "F x") #'tabularium-view-fill-clear)
    ;; Highlight (conditional formatting), under the prefix `h'.
    (define-key map (kbd "h h") #'tabularium-view-highlight-rows)
    (define-key map (kbd "h c") #'tabularium-view-highlight-column)
    (define-key map (kbd "h C") #'tabularium-view-highlight-columns)
    (define-key map (kbd "h a") #'tabularium-view-highlight-add)
    (define-key map (kbd "h n") #'tabularium-view-highlight-numeric)
    (define-key map (kbd "h d") #'tabularium-view-highlight-duplicates)
    (define-key map (kbd "h u") #'tabularium-view-highlight-unique)
    (define-key map (kbd "h r") #'tabularium-view-highlight-regexp)
    (define-key map (kbd "h s") #'tabularium-view-highlight-substring)
    (define-key map (kbd "h e") #'tabularium-view-highlight-exact)
    (define-key map (kbd "h t") #'tabularium-view-highlight-datetime)
    (define-key map (kbd "h l") #'tabularium-view-highlight-buffer)
    (define-key map (kbd "h x") #'tabularium-view-highlight-remove)
    (define-key map (kbd "h X") #'tabularium-view-highlight-expunge)
    (define-key map (kbd "h .") #'tabularium-view-highlight-save)
    (define-key map (kbd "h >") #'tabularium-view-highlight-save-all)
    (define-key map (kbd "v v") #'tabularium-view-load)
    (define-key map (kbd "v .") #'tabularium-view-save)
    (define-key map (kbd "v X") #'tabularium-view-expunge)
    (define-key map (kbd "v 0") #'tabularium-view-default)
    (define-key map (kbd "v x") #'tabularium-view-clear)
    (define-key map (kbd "v 1") #'tabularium-view-1)
    (define-key map (kbd "v 2") #'tabularium-view-2)
    (define-key map (kbd "v 3") #'tabularium-view-3)
    (define-key map (kbd "v 4") #'tabularium-view-4)
    (define-key map (kbd "v 5") #'tabularium-view-5)
    (define-key map (kbd "v 6") #'tabularium-view-6)
    (define-key map (kbd "v 7") #'tabularium-view-7)
    (define-key map (kbd "v 8") #'tabularium-view-8)
    (define-key map (kbd "v 9") #'tabularium-view-9)
    (define-key map (kbd "m") #'tabularium-view-mark)
    (define-key map (kbd "u") #'tabularium-view-unmark)
    (define-key map (kbd "U") #'tabularium-view-unmark-all)
    (define-key map (kbd "* *") #'tabularium-view-toggle-marks)
    (define-key map (kbd "* a") #'tabularium-view-action)
    (define-key map (kbd "t t") #'tabularium-table-switch)
    (define-key map (kbd "t [") #'tabularium-table-previous)
    (define-key map (kbd "t ]") #'tabularium-table-next)
    (define-key map (kbd "t {") #'tabularium-table-first)
    (define-key map (kbd "t }") #'tabularium-table-last)
    (define-key map (kbd "t l") #'tabularium-table-list)
    (define-key map (kbd "t N") #'tabularium-table-new)
    (define-key map (kbd "t D") #'tabularium-table-delete)
    (define-key map (kbd "t +") #'tabularium-table-duplicate)
    (define-key map (kbd "t _") #'tabularium-table-duplicate-data)
    ;; Unadvertised aliases: TAB steps forward as it does everywhere else,
    ;; and n and p as in a list.
    (define-key map (kbd "t n") #'tabularium-table-next)
    (define-key map (kbd "t p") #'tabularium-table-previous)
    (define-key map (kbd "t TAB") #'tabularium-table-next)
    (define-key map (kbd "t <backtab>") #'tabularium-table-previous)
    (define-key map (kbd "t `") #'tabularium-table-reorder)
    (define-key map (kbd "t '") #'tabularium-table-follow-key-next)
    (define-key map (kbd "t \"") #'tabularium-table-follow-key-previous)
    (define-key map (kbd "t o") #'tabularium-table-check-integrity)
    (define-key map (kbd "t S") #'tabularium-table-describe-sql)
    (define-key map (kbd "t J") #'tabularium-join-new)
    (define-key map (kbd "t P") #'tabularium-pivot-new)
    (define-key map (kbd "t ?") #'tabularium-table-describe)
    (define-key map (kbd "t =") #'tabularium-table-check)
    (define-key map (kbd "t k") #'tabularium-table-set-follow-key)
    (define-key map (kbd "t $") #'tabularium-table-relabel)
    (define-key map (kbd "v R") #'tabularium-table-toggle-read-only)
    (define-key map (kbd "r") #'tabularium-registry)
    (define-key map (kbd "v z") #'tabularium-view-toggle-stripes)
    (define-key map (kbd "v k") #'tabularium-view-toggle-key-highlight)
    (define-key map (kbd "t B") #'tabularium-table-rebuild)
    (define-key map (kbd "t O") #'tabularium-table-repair-orphans)
    (define-key map (kbd ". $") #'tabularium-database-relabel)
    (define-key map (kbd "i i") #'tabularium-import)
    (define-key map (kbd "i N") #'tabularium-import-new)
    (define-key map (kbd "i A") #'tabularium-import-active)

    (define-key map (kbd "e T") #'tabularium-export-multiple)
    (define-key map (kbd "e t") #'tabularium-export-table)
    (define-key map (kbd "l") #'tabularium-view-children)
    (define-key map (kbd "L") #'tabularium-view-parent)
    (define-key map (kbd "w") #'tabularium-view-widen)
    (define-key map (kbd "a") #'tabularium-view-action)
    (define-key map (kbd "* s") #'tabularium-view-mark-matching)
    (define-key map (kbd "* e") #'tabularium-view-mark-exact)
    (define-key map (kbd "* p") #'tabularium-view-mark-pattern)
    (define-key map (kbd "* r") #'tabularium-view-mark-regexp)
    (define-key map (kbd "* n") #'tabularium-view-mark-range)
    (define-key map (kbd "* #") #'tabularium-view-count-marked)
    (define-key map (kbd "z z") #'tabularium-view-freeze)
    (define-key map (kbd "z u") #'tabularium-view-unfreeze)
    (define-key map (kbd "z x") #'tabularium-view-unfreeze)
    (define-key map (kbd "z U") #'tabularium-view-unfreeze-all)
    (define-key map (kbd "z X") #'tabularium-view-unfreeze-all)

    (define-key map (kbd "N") #'tabularium-entry-form)
    (define-key map (kbd "P") #'tabularium-entry-prompt)
    (define-key map (kbd "Q") #'tabularium-entry-quick)
    (define-key map (kbd "I") #'tabularium-view-insert)
    (define-key map (kbd "+") #'tabularium-view-duplicate)
    (define-key map (kbd "D") #'tabularium-view-delete)
    (define-key map (kbd "C") #'tabularium-view-copy)
    (define-key map (kbd "V") #'tabularium-view-paste)
    (define-key map (kbd "A") #'tabularium-view-paste-append)
    (define-key map (kbd "X") #'tabularium-view-cut)
    (define-key map (kbd "y") #'tabularium-kill-ring-view)
    (define-key map (kbd "E") #'tabularium-view-edit)
    (define-key map (kbd "M") #'tabularium-view-move)
    (define-key map (kbd "W") #'tabularium-view-swap)
    (define-key map (kbd "R s") #'tabularium-replace-substring)
    (define-key map (kbd "R S") #'tabularium-replace-visible-substring)
    (define-key map (kbd "R e") #'tabularium-replace-exact)
    (define-key map (kbd "R E") #'tabularium-replace-visible-exact)
    (define-key map (kbd "R p") #'tabularium-replace-pattern)
    (define-key map (kbd "R r") #'tabularium-replace-regexp)
    (define-key map (kbd "R R") #'tabularium-replace-visible-regexp)
    (define-key map (kbd "R /") #'tabularium-replace-query)
    (define-key map (kbd "R ?") #'tabularium-replace-visible-query)
    (define-key map (kbd "R c") #'tabularium-view-toggle-case-sensitive)
    (define-key map (kbd "s s") #'tabularium-view-sort-reverse)
    (define-key map (kbd "s `") #'tabularium-view-sort-index)
    (define-key map (kbd "s a") #'tabularium-view-sort-add)
    (define-key map (kbd "s y") #'tabularium-view-sort-cycle)
    (define-key map (kbd "s x") #'tabularium-view-sort-remove)
    (define-key map (kbd "s X") #'tabularium-view-sort-remove-all)
    (define-key map (kbd "s l") #'tabularium-view-sort-buffer)
    (define-key map (kbd "' c") #'tabularium-view-goto-column)
    (define-key map (kbd "' r") #'tabularium-view-goto-row)
    (define-key map (kbd "' '") #'tabularium-view-goto-id)
    (define-key map (kbd "C-/") #'tabularium-table-undo)
    (define-key map (kbd "C-_") #'tabularium-table-undo)
    (define-key map (kbd "C-x u") #'tabularium-table-undo)
    (define-key map (kbd "C-?") #'tabularium-table-redo)
    (define-key map (kbd "C-S-/") #'tabularium-table-redo)
    (define-key map (kbd "M-_") #'tabularium-table-redo)

    (define-key map (kbd "c t") #'tabularium-view-toggle-column)
    (define-key map (kbd "c h") #'tabularium-view-hide-columns)
    (define-key map (kbd "c s") #'tabularium-view-show-columns)
    (define-key map (kbd "c o") #'tabularium-view-show-only-columns)
    (define-key map (kbd "c a") #'tabularium-view-show-all-columns)
    (define-key map (kbd "c ~") #'tabularium-view-toggle-auxiliary-columns)
    (define-key map (kbd "~") #'tabularium-view-toggle-auxiliary-columns)
    (define-key map (kbd "c r") #'tabularium-view-reorder-columns)
    (define-key map (kbd "c <") #'tabularium-view-move-column-left)
    (define-key map (kbd "c >") #'tabularium-view-move-column-right)
    (define-key map (kbd "c =") #'tabularium-view-reset-column-order)
    (define-key map (kbd "c N") #'tabularium-view-column-add)
    (define-key map (kbd "c D") #'tabularium-view-column-delete)
    (define-key map (kbd "c I") #'tabularium-view-column-insert)
    (define-key map (kbd "c E") #'tabularium-view-column-edit)
    (define-key map (kbd "c +") #'tabularium-view-column-duplicate)
    (define-key map (kbd "c _") #'tabularium-view-column-duplicate-data)
    (define-key map (kbd "c $") #'tabularium-view-column-rename)
    (define-key map (kbd "c l") #'tabularium-view-column-relabel-at-point)
    (define-key map (kbd "c L") #'tabularium-view-column-relabel)
    (define-key map (kbd "c .") #'tabularium-view-column-decimals)
    (define-key map (kbd "c F") #'tabularium-view-column-formula)
    (define-key map (kbd "c M") #'tabularium-view-column-move)
    (define-key map (kbd "c W") #'tabularium-view-column-swap)
    (define-key map (kbd "c C") #'tabularium-view-column-copy)
    (define-key map (kbd "c X") #'tabularium-view-column-cut)
    (define-key map (kbd "c V") #'tabularium-view-column-paste)
    (define-key map (kbd "c A") #'tabularium-view-column-paste-append)
    (define-key map (kbd ". .") #'tabularium-schema-edit)
    (define-key map (kbd ". v") #'tabularium-schema-view)
    (define-key map (kbd ". =") #'tabularium-schema-reload)
    (define-key map (kbd ". w") #'tabularium-database-switch)
    (define-key map (kbd ". l") #'tabularium-view-column-relabel-at-point)
    (define-key map (kbd ". L") #'tabularium-view-column-relabel)
    (define-key map (kbd ". +") #'tabularium-view-column-add)
    ;; A count (`#') says how many rows answer a description, an aggregate
    ;; (`%') summarizes a column; lowercase is the table, uppercase the
    ;; view.
    (define-key map (kbd "# s") #'tabularium-count-substring)
    (define-key map (kbd "# S") #'tabularium-count-visible-substring)
    (define-key map (kbd "# e") #'tabularium-count-exact)
    (define-key map (kbd "# E") #'tabularium-count-visible-exact)
    (define-key map (kbd "# r") #'tabularium-count-regexp)
    (define-key map (kbd "# R") #'tabularium-count-visible-regexp)
    (define-key map (kbd "# n") #'tabularium-count-numeric)
    (define-key map (kbd "# N") #'tabularium-count-visible-numeric)
    (define-key map (kbd "# t") #'tabularium-count-datetime)
    (define-key map (kbd "# T") #'tabularium-count-visible-datetime)
    (define-key map (kbd "# u") #'tabularium-count-unique)
    (define-key map (kbd "# U") #'tabularium-count-visible-unique)
    (define-key map (kbd "# d") #'tabularium-count-duplicate)
    (define-key map (kbd "# D") #'tabularium-count-visible-duplicate)
    (define-key map (kbd "# a") #'tabularium-count-tally)
    (define-key map (kbd "# #") #'tabularium-count-visible-tally)
    (define-key map (kbd "# *") #'tabularium-view-count-marked)
    (define-key map (kbd "v #") #'tabularium-count-visible-tally)
    (define-key map (kbd "% s") #'tabularium-aggregate-sum)
    (define-key map (kbd "% S") #'tabularium-aggregate-visible-sum)
    (define-key map (kbd "% m") #'tabularium-aggregate-min-max)
    (define-key map (kbd "% M") #'tabularium-aggregate-visible-min-max)
    (define-key map (kbd "% d") #'tabularium-aggregate-mean-sd)
    (define-key map (kbd "% D") #'tabularium-aggregate-visible-mean-sd)
    (define-key map (kbd "% i") #'tabularium-aggregate-median-iqr)
    (define-key map (kbd "% I") #'tabularium-aggregate-visible-median-iqr)
    (define-key map (kbd "% %") #'tabularium-aggregate-column-summary)
    (define-key map (kbd "v >") #'tabularium-view-show-more)
    (define-key map (kbd "v a") #'tabularium-view-show-all)
    (define-key map (kbd "v +") #'tabularium-view-show-all-in-view)
    (define-key map (kbd "v r") #'tabularium-view-show-range)
    (define-key map (kbd "v =") #'tabularium-view-reset-limit)

    (define-key map (kbd "i a") #'tabularium-import-append)
    (define-key map (kbd "i p") #'tabularium-import-preview-schema)
    (define-key map (kbd "e e") #'tabularium-export)
    (define-key map (kbd "e *") #'tabularium-export-marked)
    (define-key map (kbd "e a") #'tabularium-export-all)
    (define-key map (kbd "e v") #'tabularium-export-visible)
    (define-key map (kbd "e c") #'tabularium-export-to-clipboard)
    (define-key map (kbd "e r") #'tabularium-export-range)
    (define-key map (kbd "$") #'tabularium-database-rename)
    (define-key map (kbd "o") #'tabularium-database-open)
    (define-key map (kbd "O") #'tabularium-database-open-and-view)
    (define-key map (kbd "?") #'tabularium-database-describe)
    ;; SPC opens the menu when one is in use, and is otherwise the prefix
    ;; of `tabularium-view-command-map'; `tabularium-view--menu-key'
    ;; decides which, each time the key is read.
    (define-key map (kbd "SPC") '(menu-item "" nil :filter tabularium-view--menu-key))
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-view-mode'.")

(defvar tabularium-view-command-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabularium-view-mode-map)
    ;; SPC again leaves, rather than entering the map within itself.
    (define-key map (kbd "SPC") #'keyboard-quit)
    map)
  "The view's commands as a bare keymap, the prefix the menu key leads to.
Every key of the view is in it, as `tabularium-view-mode-map' binds
them; it is what the menu key is when no menu is in use, so that the
view's commands can be found from one prefix, by `which-key' among
others.")
(fset 'tabularium-view-command-map tabularium-view-command-map)

(defun tabularium--menu-active-p ()
  "Return non-nil when `tabularium-menu-system' names a menu that is loaded."
  (pcase tabularium-menu-system
    ('hydra (fboundp 'tabularium-view-hydra/body))
    ('transient (fboundp 'tabularium-view-transient))))

(defun tabularium-view--menu-key (_binding)
  "Return what the menu key of the view is: the menu, or the prefix of its keys.
The menu when `tabularium-menu-system' names one whose module is
loaded, and `tabularium-view-command-map' otherwise.  It is the filter
of that key's binding, so it is decided each time the key is read and
follows the setting however it was made."
  (if (tabularium--menu-active-p)
      #'tabularium-view-menu
    'tabularium-view-command-map))

(define-derived-mode tabularium-view-mode tabulated-list-mode "Tabularium"
  "Major mode for browsing rows.

\\{tabularium-view-mode-map}"
  ;; Sort order: the schema's default, else the global option.
  (setq-local tabularium--sort-ascending
              (if tabularium--open-table
                  (not (eq (tabularium--schema-default-sort) 'desc))
                tabularium-view-sort-ascending))
  ;; An auxiliary column starts hidden, as if hidden here: the commands
  ;; that show columns, a saved view, and undo all reach it.
  (setq-local tabularium--hidden-columns (tabularium-view--auxiliary-columns))
  (setq-local tabularium--marked-rows nil)
  (setq-local tabularium--frozen-ids nil)
  (setq-local tabularium--column-order nil)
  (setq-local tabularium--sort-columns nil)
  (face-remap-add-relative 'header-line 'tabularium-list-header)
  (add-hook 'tabulated-list-revert-hook #'tabularium--view-refresh nil t)
  ;; So that mark, frozen, and highlight overlays are applied again after
  ;; `tabulated-list-print'.
  (setq-local revert-buffer-function #'tabularium-view--revert))

;;; * 4 Column Visibility

(defun tabularium-view-toggle-column (column-name)
  "Toggle visibility of COLUMN-NAME in the current view."
  (interactive
   (let* ((all-columns (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                               (tabularium--schema-columns)))
          (column (tabularium--complete-column "Toggle column: " all-columns nil t)))
     (list (intern column))))
  (tabularium--undo-push (list :type 'view-visibility
                               :old-hidden (copy-sequence tabularium--hidden-columns)))
  (if (memq column-name tabularium--hidden-columns)
      (setq tabularium--hidden-columns (delq column-name tabularium--hidden-columns))
    (push column-name tabularium--hidden-columns))
  (revert-buffer)
  (message "Column `%s' %s" (tabularium--column-label column-name)
           (if (memq column-name tabularium--hidden-columns) "hidden" "shown")))

;;;###autoload (autoload 'tabularium-view-select-columns "tabularium" nil t)
(defun tabularium-view-select-columns (pattern &optional match-on invert)
  "Hide the columns whose name or label does not match PATTERN.
PATTERN is literal text, matched case-insensitively against MATCH-ON:
`name', `label', or `both', the default.  With INVERT,
interactively a prefix argument, the matching columns are the ones
hidden.  The key column is never hidden.  Undoable;
`tabularium-view-show-all-columns' shows every column again."
  (interactive
   (let* ((on (intern (completing-read "Match on: "
                                       '("both" "name" "label")
                                       nil t nil nil "both")))
          (pat (read-string
                (format "%s columns whose %s contains: "
                        (if current-prefix-arg "Hide" "Keep")
                        (pcase on
                          ('name "name")
                          ('label "label")
                          (_ "name or label"))))))
     (when (string-empty-p (string-trim pat))
       (user-error "Empty pattern"))
     (list pat on current-prefix-arg)))
  (let* ((columns (tabularium--schema-columns))
         (primary (tabularium--primary-key-name))
         (case-fold-search t)
         (quoted (regexp-quote pattern))
         (match-p
          (lambda (f)
            (let ((name (symbol-name (plist-get f :name)))
                  (label (or (plist-get f :label) "")))
              (pcase (or match-on 'both)
                ('name (string-match-p quoted name))
                ('label (string-match-p quoted label))
                (_ (or (string-match-p quoted name)
                       (string-match-p quoted label)))))))
         ;; Selecting keeps what matches, as a row filter does, so the
         ;; columns hidden are those that do not match.
         (targets (cl-remove-if
                   (lambda (f) (eq (plist-get f :name) primary))
                   (if invert
                       (cl-remove-if-not match-p columns)
                     (cl-remove-if match-p columns)))))
    (unless targets
      (user-error "Every column %s \"%s\"; nothing to hide"
                  (if invert "fails to match" "matches") pattern))
    (tabularium--undo-push (list :type 'view-visibility
                                 :old-hidden (copy-sequence
                                              tabularium--hidden-columns)))
    (dolist (f targets)
      (cl-pushnew (plist-get f :name) tabularium--hidden-columns))
    (revert-buffer)
    ;; The primary key is never a target, so it is not counted among the
    ;; columns kept.
    (let ((n (if invert
                 (length targets)
               (- (length columns) (length targets) 1))))
      (message "%s %d column%s matching \"%s\" (total hidden: %d)"
               (if invert "Hid" "Kept")
               n (if (= 1 n) "" "s")
               pattern
               (length tabularium--hidden-columns)))))

(defun tabularium-view-toggle-auxiliary-columns ()
  "Show the auxiliary columns of the table, or hide them again.
An auxiliary column serves the others, and the view hides it when it
opens: a column declared `:aux', such as a key, an order column,
or a foreign key shown through its parent's columns.  When any of
them is hidden, all are shown; when all are shown, all are hidden.
The columns hidden or shown by hand are left as they are.  Undoable."
  (interactive)
  (let ((auxiliary (tabularium-view--auxiliary-columns)))
    (unless auxiliary
      (user-error "Table `%s' has no auxiliary columns" (tabularium--current-table)))
    (let ((show (cl-some (lambda (name) (memq name tabularium--hidden-columns))
                         auxiliary)))
      (tabularium--undo-push (list :type 'view-visibility
                                   :old-hidden (copy-sequence tabularium--hidden-columns)))
      (setq tabularium--hidden-columns
            (if show
                (cl-set-difference tabularium--hidden-columns auxiliary)
              (cl-union tabularium--hidden-columns auxiliary)))
      (revert-buffer)
      (message "%s %d auxiliary column%s"
               (if show "Showed" "Hid")
               (length auxiliary) (if (= 1 (length auxiliary)) "" "s")))))

(defun tabularium-view-show-all-columns ()
  "Show all columns in the current view.  Undoable."
  (interactive)
  (tabularium--undo-push (list :type 'view-visibility
                               :old-hidden (copy-sequence tabularium--hidden-columns)))
  (setq tabularium--hidden-columns nil)
  (revert-buffer)
  (message "All columns visible"))

(defun tabularium-view-hide-columns (columns)
  "Hide multiple COLUMNS in the current view.
Adds to existing hidden columns rather than replacing."
  (interactive
   (let* ((all-columns (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                               (tabularium--schema-columns)))
          (visible-columns (cl-remove-if
                            (lambda (name)
                              (memq (intern name) tabularium--hidden-columns))
                            all-columns))
          (selected (tabularium--complete-columns "Hide columns [comma-separated]: " visible-columns)))
     (list (mapcar #'intern selected))))
  (tabularium--undo-push (list :type 'view-visibility
                               :old-hidden (copy-sequence tabularium--hidden-columns)))
  (dolist (col columns)
    (cl-pushnew col tabularium--hidden-columns))
  (revert-buffer)
  (message "Hid %d column%s (%d hidden in all)"
           (length columns) (if (= 1 (length columns)) "" "s")
           (length tabularium--hidden-columns)))

(defun tabularium-view-show-columns (columns)
  "Show one or more hidden COLUMNS in the current view.
The direct inverse of `tabularium-view-hide-columns': prompts, with
completion over the currently hidden columns (in schema order), for
which to reveal.  With no hidden columns, says so and does nothing."
  (interactive
   (progn
     (unless tabularium--hidden-columns
       (user-error "No hidden columns to show"))
     (let* ((hidden-names
             (mapcar #'symbol-name
                     (cl-remove-if-not
                      (lambda (id) (memq id tabularium--hidden-columns))
                      (mapcar (lambda (f) (plist-get f :name))
                              (tabularium--schema-columns)))))
            (selected (tabularium--complete-columns "Show columns [comma-separated]: " hidden-names)))
       (list (mapcar #'intern selected)))))
  (tabularium--undo-push (list :type 'view-visibility
                               :old-hidden (copy-sequence tabularium--hidden-columns)))
  (dolist (col columns)
    (setq tabularium--hidden-columns (delq col tabularium--hidden-columns)))
  (revert-buffer)
  (message "Showed %d column%s (%d hidden in all)"
           (length columns) (if (= 1 (length columns)) "" "s")
           (length tabularium--hidden-columns)))

(defun tabularium-view-show-only-columns (columns)
  "Show only the selected COLUMNS, hiding all others."
  (interactive
   (let* ((all-columns (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                               (tabularium--schema-columns)))
          (selected (tabularium--complete-columns "Show only columns [comma-separated]: " all-columns)))
     (list (mapcar #'intern selected))))
  (when (null columns)
    (user-error "No columns selected"))
  (tabularium--undo-push (list :type 'view-visibility
                               :old-hidden (copy-sequence tabularium--hidden-columns)))
  (let ((all-names (mapcar (lambda (f) (plist-get f :name))
                           (tabularium--schema-columns))))
    (setq tabularium--hidden-columns
          (cl-remove-if (lambda (col) (memq col columns)) all-names)))
  (revert-buffer)
  (message "Showing %d column%s" (length columns)
           (if (= 1 (length columns)) "" "s")))

;;; * 5 Row and Column Navigation

(defun tabularium--view-top-line ()
  "Return the line of the view shown at the top of its window, or nil.
The window is the selected one when it shows the current buffer, and
otherwise another window of the selected frame that shows it."
  (when-let* ((window (get-buffer-window (current-buffer))))
    (line-number-at-pos (window-start window))))

(defun tabularium--view-show-from (line)
  "Show the view from its line LINE, with point in sight.
The rows that stay on the lines shown keep their places on the screen.
When point lies outside those lines, the window is scrolled only as far
as shows it, on its first or its last line.  The window is never left
with empty lines below the last row while rows above its first line are
hidden, so that a view that has become shorter than its window, as a
filter leaves it, is shown whole.  LINE nil is the line at the top of
the window now.  Nothing is done when no window of the selected frame
shows the current buffer."
  (when-let* ((window (get-buffer-window (current-buffer)))
              (line (or line (line-number-at-pos (window-start window)))))
    (let* ((height (max 1 (window-body-height window)))
           (here (line-number-at-pos))
           (last (save-excursion
                   (goto-char (point-max))
                   (skip-chars-backward "\n")
                   (line-number-at-pos)))
           (top (min (cond ((< here line) here)
                           ((>= here (+ line height)) (1+ (- here height)))
                           (t line))
                     ;; As far down as fills the window from its last row.
                     (max 1 (1+ (- (max last here) height))))))
      (set-window-start window
                        (save-excursion
                          (goto-char (point-min))
                          (forward-line (1- top))
                          (point))
                        t))))

(defun tabularium--view-goto-position (id column-name)
  "Navigate to the row with ID and the column COLUMN-NAME.
If ID is nil, stay on the current line.  If COLUMN-NAME is nil,
go to the beginning of the row."
  (when id
    (goto-char (point-min))
    (let ((found nil))
      (while (and (not found) (not (eobp)))
        (when (equal (tabulated-list-get-id) id)
          (setq found t))
        (unless found (forward-line 1)))
      (unless found
        (goto-char (point-min)))))
  (when column-name
    (tabularium--view-goto-column column-name)))

(defun tabularium--view-goto-column (column-name)
  "Move point to the beginning of COLUMN-NAME on the current row."
  (let* ((target-idx (cl-position column-name (tabularium--visible-column-names)))
         ;; Past the freeze indicator and the ordinal.
         (actual-idx (when target-idx
                       (+ target-idx (tabularium--leading-columns)))))
    (when actual-idx
      (beginning-of-line)
      ;; +1: `beginning-of-line' is before the padding, which the first
      ;; `tabulated-list-next-column' moves past.
      (dotimes (_ (1+ actual-idx))
        (tabulated-list-next-column 1)))))

(defun tabularium-view-goto-id (id)
  "Go to the row whose primary key is ID.
Distinct from `tabularium-view-goto-row', which counts rows down the
view: a row's key and its position are different things, and the
rename to `row' collapsed the two commands into one name."
  (interactive (list (tabularium--read-row-id "Go to row ID: ")))
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (if (equal (tabulated-list-get-id) id)
          (setq found t)
        (forward-line 1)))
    (if found
        (message "Row %s" id)
      (message "Row %s is not in the current view" id))))

(defun tabularium-view-goto-row (n)
  "Go to row N of those shown, counting from 1.
Distinct from `tabularium-view-goto-id', which finds a row by its
primary key."
  (interactive "nGo to row: ")
  (goto-char (point-min))
  (forward-line (1- n)))

(defun tabularium-view-goto-column (column-name)
  "Go to COLUMN-NAME on the current row, with completion."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (order (or tabularium--column-order
                     (mapcar (lambda (f) (plist-get f :name)) columns)))
          (visible (cl-remove-if
                    (lambda (name) (memq name tabularium--hidden-columns))
                    order))
          (candidates (mapcar #'symbol-name visible))
          (choice (tabularium--complete-column "Go to column: " candidates nil t)))
     (list (intern choice))))
  (tabularium--view-goto-column column-name))

;;;###autoload (autoload 'tabularium-row-find-latest "tabularium" nil t)
(defun tabularium-row-find-latest (column pattern)
  "Find most recent row where COLUMN matches PATTERN."
  (interactive
   (let* ((column-names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                                (cl-remove-if #'tabularium--computed-column-p
                                              (tabularium--schema-columns))))
          (column (tabularium--complete-column "Search column: " column-names nil t))
          (candidates (tabularium--get-historical-values column))
          (pattern (completing-read (format "Find last %s matching: " column) candidates)))
     (list column pattern)))
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (date-column (cl-find-if (lambda (f) (eq (plist-get f :type) 'date))
                                  (tabularium--schema-columns)))
         (order-by (if date-column
                       (symbol-name (plist-get date-column :name))
                     primary-name))
         (op (tabularium-db-like-op tabularium-case-sensitive))
         (wrapped (tabularium-db-like-pattern (format "%s" pattern)
                                              tabularium-case-sensitive))
         ;; The pattern is bound as a value, not written into the SQL.
         (sql (format "SELECT %s, %s FROM %s WHERE %s %s ?%s ORDER BY %s DESC LIMIT 1"
                      (tabularium-db-sql-name primary-name)
                      (tabularium-db-sql-name order-by)
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name column) op
                      (tabularium-db-like-escape-clause tabularium-case-sensitive)
                      (tabularium-db-sql-name order-by)))
         (result (tabularium-db-query-single tabularium--db sql (list wrapped))))
    (if result
        (progn
          (message "Last `%s': ID %s on %s" pattern (car result) (cadr result))
          (when (y-or-n-p "View this row? ")
            (tabularium-entry-form (car result))))
      (message "No rows found matching `%s'" pattern))))

;;; ** 5.1 Page Navigation

(defun tabularium-view-scroll-row-down ()
  "Scroll the view one row down without moving point within the table.
The vertical counterpart of `tabularium-view-scroll-column-right':
it moves the viewport, not the cursor's place in the data."
  (interactive)
  (scroll-up-line 1))

(defun tabularium-view-scroll-row-up ()
  "Scroll the view one row up without moving point within the table.
The vertical counterpart of `tabularium-view-scroll-column-left'."
  (interactive)
  (scroll-down-line 1))

(defun tabularium-view-page-down ()
  "Scroll the view down by a screenful of rows.
A screenful is the window's own height, so paging keeps step with
what is actually visible.  This is unrelated to
`tabularium-view-page-size', which governs how many rows are
fetched from the database."
  (interactive)
  (scroll-up-command))

(defun tabularium-view-page-up ()
  "Scroll the view up by a screenful of rows.
The mirror of `tabularium-view-page-down'."
  (interactive)
  (scroll-down-command))

;;; ** 5.2 Column Scroll

(defcustom tabularium-column-gap 2
  "Spaces between the columns of a view.
Two by default: with one, a heading holding a space, as a pivot's
often do, runs into the heading beside it."
  :type 'integer
  :group 'tabularium-display)

(defun tabularium--view-column-pad (col-idx)
  "Return the spaces after column COL-IDX of the view, as its format has them."
  (or (plist-get (nthcdr 3 (aref tabulated-list-format col-idx)) :pad-right) 1))

(defun tabularium-view--column-width (col-idx)
  "Return display width of column COL-IDX (including separator)."
  (when (< col-idx (length tabulated-list-format))
    (+ (cadr (aref tabulated-list-format col-idx))
       (tabularium--view-column-pad col-idx))))

(defun tabularium-view-scroll-column-right ()
  "Scroll the view one column to the right.
Useful for wide tables where columns overflow the window."
  (interactive)
  (let* ((current (window-hscroll))
         (cumulative 0)
         (target nil))
    (catch 'found
      (dotimes (i (length tabulated-list-format))
        (let ((width (tabularium-view--column-width i)))
          (when (and width (> (+ cumulative width) current))
            (setq target (+ cumulative width))
            (throw 'found nil))
          (setq cumulative (+ cumulative (or width 0))))))
    (if target
        (set-window-hscroll (selected-window) target)
      (message "Already at last column"))))

(defun tabularium-view-scroll-column-left ()
  "Scroll the view one column to the left."
  (interactive)
  (let* ((current (window-hscroll))
         (cumulative 0)
         (prev 0))
    (if (zerop current)
        (message "Already at first column")
      (dotimes (i (length tabulated-list-format))
        (let ((width (tabularium-view--column-width i)))
          (when (and width (< cumulative current))
            (setq prev cumulative)
            (setq cumulative (+ cumulative width)))))
      (set-window-hscroll (selected-window) prev))))

(defun tabularium-view-scroll-page-right ()
  "Scroll the view right by a screenful of columns.
A screenful is the window's own width, so the horizontal paging
keys match the vertical ones in scale."
  (interactive)
  (let* ((width (max 1 (- (window-body-width) 2)))
         (total (apply #'+ (mapcar (lambda (i)
                                     (or (tabularium-view--column-width i) 0))
                                   (number-sequence
                                    0 (1- (length tabulated-list-format))))))
         (target (min (max 0 (- total width))
                      (+ (window-hscroll) width))))
    (if (= target (window-hscroll))
        (message "Already at last column")
      (set-window-hscroll (selected-window) target))))

(defun tabularium-view-scroll-page-left ()
  "Scroll the view left by a screenful of columns.
The mirror of `tabularium-view-scroll-page-right'."
  (interactive)
  (let ((width (max 1 (- (window-body-width) 2))))
    (if (zerop (window-hscroll))
        (message "Already at first column")
      (set-window-hscroll (selected-window)
                          (max 0 (- (window-hscroll) width))))))

;;; * 6 Cell Navigation

;;; ** 6.1 Basic Movement

(defun tabularium-view-forward-cell (&optional n)
  "Move forward N cells in the current row, stopping at the last column.
Uses the package's own column-position logic rather than
`tabulated-list-next-column', so it advances exactly one column per
step even in tables with computed columns."
  (interactive "p")
  (let* ((ncols (length tabulated-list-format))
         (idx (or (tabularium--current-column-index) 0))
         (target (min (1- ncols) (+ idx (or n 1)))))
    (tabularium--view-move-to-column target)))

(defun tabularium-view-backward-cell (&optional n)
  "Move backward N cells in the current row, stopping at the first column.
Uses the package's own column-position logic rather than
`tabulated-list-previous-column', whose text-property scan can skip
two or three columns at a time in tables with computed columns."
  (interactive "p")
  (let* ((idx (or (tabularium--current-column-index) 0))
         (target (max 0 (- idx (or n 1)))))
    (tabularium--view-move-to-column target)))

(defun tabularium-view-beginning-of-line ()
  "Move to the first column of the current row.
If already at the beginning of the line, move to the top-left corner
\(first column of the first row)."
  (interactive)
  (let ((was-at-bol (= (point) (line-beginning-position))))
    (if was-at-bol
        (progn
          (goto-char (point-min))
          (while (and (not (eobp)) (not (tabulated-list-get-id)))
            (forward-line 1))
          (beginning-of-line)
          (message "Top-left"))
      (beginning-of-line))))

(defun tabularium-view-end-of-line ()
  "Move to the end of the current row.
If already at the end of the line, move to the bottom-right corner
\(end of the last row)."
  (interactive)
  (let ((was-at-eol (= (point) (line-end-position))))
    (if was-at-eol
        (progn
          (goto-char (point-max))
          (forward-line -1)
          (while (and (not (bobp)) (not (tabulated-list-get-id)))
            (forward-line -1))
          (end-of-line)
          (message "Bottom-right"))
      (end-of-line))))

(defun tabularium-view-first-row ()
  "Move to the first data row in the view, staying in the same column.
If already at the first row, move to the beginning of the line (upper-left)."
  (interactive)
  (let* ((col-idx (tabularium--current-column-index))
         (current-id (tabulated-list-get-id))
         (first-id nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not (eobp)) (not (tabulated-list-get-id)))
        (forward-line 1))
      (setq first-id (tabulated-list-get-id)))
    (if (equal current-id first-id)
        (progn
          (beginning-of-line)
          (message "Beginning of first row"))
      (goto-char (point-min))
      (while (and (not (eobp)) (not (tabulated-list-get-id)))
        (forward-line 1))
      (tabularium--view-move-to-column col-idx)
      (message "First row"))))

(defun tabularium-view-last-row ()
  "Move to the last data row in the view, staying in the same column.
If already at the last row, move to the end of the line (bottom-right)."
  (interactive)
  (let* ((col-idx (tabularium--current-column-index))
         (current-id (tabulated-list-get-id))
         (last-id nil))
    (save-excursion
      (goto-char (point-max))
      (forward-line -1)
      (while (and (not (bobp)) (not (tabulated-list-get-id)))
        (forward-line -1))
      (setq last-id (tabulated-list-get-id)))
    (if (equal current-id last-id)
        (progn
          (end-of-line)
          (message "End of last row"))
      (goto-char (point-max))
      (forward-line -1)
      (while (and (not (bobp)) (not (tabulated-list-get-id)))
        (forward-line -1))
      (tabularium--view-move-to-column col-idx)
      (message "Last row"))))

;;; ** 6.2 Jump Navigation

(defun tabularium-view--get-cell-value-at-column (col-idx)
  "Get the cell value at column COL-IDX on the current line.
Returns the string value, handling both plain strings and
\(STRING . PROPS) cons cells used by `tabulated-list-mode'."
  (when-let* ((row (tabulated-list-get-entry)))
    (when (< col-idx (length row))
      (let ((val (aref row col-idx)))
        (if (stringp val) val (car val))))))

(defun tabularium--view-column-start-position (col-idx)
  "Return the character position (from BOL) at which column COL-IDX begins.
COL-IDX is 0-based.  Each row begins with `tabulated-list-padding'
padding characters before the first column, so that offset is
included---without it every column would be reported one character
too far left, landing point on the trailing separator (and, for a
truncated neighbor, visually on its ellipsis)."
  (let ((pos (or tabulated-list-padding 0)))
    (dotimes (i col-idx)
      (setq pos (+ pos (cadr (aref tabulated-list-format i))
                   (tabularium--view-column-pad i))))
    pos))

(defun tabularium--view-move-to-column (col-idx)
  "Move point to column COL-IDX on the current line.
COL-IDX is 0-based.  `tabulated-list-mode' trims trailing whitespace, so
a row whose rightmost cells are empty has a line physically shorter than
the full column layout.  Plain `forward-char' would then stop at
end-of-line and leave point in the wrong column; using `move-to-column'
keeps the target column accurate (it reports the column it actually
reached, and the buffer is not padded)."
  (beginning-of-line)
  (move-to-column (tabularium--view-column-start-position col-idx)))

(defun tabularium-view-cell-jump-down (&optional n)
  "Jump down to the next row at which the value of the current column differs.
With prefix N, jump N value transitions."
  (interactive "p")
  (let ((col-idx (tabularium--current-column-index))
        (transitions (or n 1)))
    (cl-block outer
      (dotimes (_ transitions)
        (let ((current-val (tabularium-view--get-cell-value-at-column col-idx))
              (found nil)
              (last-row nil))
          (save-excursion
            (while (not (eobp))
              (forward-line 1)
              (when (tabulated-list-get-id)
                (setq last-row (point))
                (let ((new-val (tabularium-view--get-cell-value-at-column col-idx)))
                  (when (and (not found) (not (string-equal new-val current-val)))
                    (setq found (point)))))))
          (cond
           (found
            (goto-char found)
            (tabularium--view-move-to-column col-idx))
           (last-row
            ;; No different value, but rows below: go to the last row.
            (goto-char last-row)
            (tabularium--view-move-to-column col-idx)
            (message "Reached last row")
            (cl-return-from outer))
           (t
            (message "Already at last row")
            (cl-return-from outer))))))))

(defun tabularium-view-cell-jump-up (&optional n)
  "Jump up to the next row at which the value of the current column differs.
With prefix N, jump N value transitions."
  (interactive "p")
  (let ((col-idx (tabularium--current-column-index))
        (transitions (or n 1)))
    (cl-block outer
      (dotimes (_ transitions)
        (let ((current-val (tabularium-view--get-cell-value-at-column col-idx))
              (found nil)
              (first-row nil))
          (save-excursion
            (while (not (bobp))
              (forward-line -1)
              (when (tabulated-list-get-id)
                (setq first-row (point))
                (let ((new-val (tabularium-view--get-cell-value-at-column col-idx)))
                  (when (and (not found) (not (string-equal new-val current-val)))
                    (setq found (point)))))))
          (cond
           (found
            (goto-char found)
            (tabularium--view-move-to-column col-idx))
           (first-row
            ;; No different value, but rows above: go to the first row.
            (goto-char first-row)
            (tabularium--view-move-to-column col-idx)
            (message "Reached first row")
            (cl-return-from outer))
           (t
            (message "Already at first row")
            (cl-return-from outer))))))))

(defun tabularium-view-cell-jump-forward (&optional n)
  "Move right to the next column with a different value on this row.
With prefix N, jump N value transitions, as the vertical jumps do."
  (interactive "p")
  (let ((transitions (or n 1))
        (num-cols (length tabulated-list-format)))
    (cl-block outer
      (dotimes (_ transitions)
        (let* ((start-col (tabularium--current-column-index))
               (row (tabulated-list-get-entry))
               (current-val (tabularium-view--get-cell-value-at-column start-col))
               (found nil)
               (last-col (1- num-cols)))
          (when (and row current-val)
            (let ((i (1+ start-col)))
              (while (and (not found) (< i num-cols))
                (let ((val (tabularium-view--get-cell-value-at-column i)))
                  (when (and val (not (string-equal val current-val)))
                    (setq found i)))
                (setq i (1+ i)))))
          (cond
           (found
            (tabularium--view-move-to-column found))
           ((< start-col last-col)
            (tabularium--view-move-to-column last-col)
            (message "Reached last column")
            (cl-return-from outer))
           (t
            (message "Already at last column")
            (cl-return-from outer))))))))

(defun tabularium-view-cell-jump-backward (&optional n)
  "Move left to the next column with a different value on this row.
With prefix N, jump N value transitions, as the vertical jumps do."
  (interactive "p")
  (let ((transitions (or n 1)))
    (cl-block outer
      (dotimes (_ transitions)
        (let* ((start-col (tabularium--current-column-index))
               (row (tabulated-list-get-entry))
               (current-val (tabularium-view--get-cell-value-at-column start-col))
               (found nil))
          (when (and row current-val (> start-col 0))
            (let ((i (1- start-col)))
              (while (and (not found) (>= i 0))
                (let ((val (tabularium-view--get-cell-value-at-column i)))
                  (when (and val (not (string-equal val current-val)))
                    (setq found i)))
                (setq i (1- i)))))
          (cond
           (found
            (tabularium--view-move-to-column found))
           ((> start-col 0)
            (tabularium--view-move-to-column 0)
            (message "Reached first column")
            (cl-return-from outer))
           (t
            (message "Already at first column")
            (cl-return-from outer))))))))

;;; * 7 Fuzzy Search

(defun tabularium-view--format-for-search (row columns)
  "Format ROW using COLUMNS for search display."
  (let ((parts '()))
    (cl-loop for column in columns
             for value in row
             for width = (or (plist-get column :width) 20)
             unless (plist-get column :aux)
             do (push (truncate-string-to-width
                       (format "%s" (or value "")) width)
                      parts))
    (string-join (nreverse parts) " | ")))

(defun tabularium-view--search-candidates ()
  "Get all rows formatted for fuzzy search."
  (tabularium--ensure-db)
  (let* ((columns (cl-remove-if (lambda (f)
                                  (or (plist-get f :aux)
                                      (tabularium--computed-column-p f)))
                                (tabularium--schema-columns)))
         (column-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
         (primary-name (symbol-name (tabularium--primary-key-name)))
         (sql (format "SELECT %s FROM %s ORDER BY %s DESC"
                      (tabularium-db-sql-names column-names)
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name primary-name)))
         (rows (tabularium-db-query tabularium--db sql)))
    (mapcar (lambda (row)
              (cons (tabularium-view--format-for-search row columns)
                    (car row)))
            rows)))

;;;###autoload (autoload 'tabularium-row-find "tabularium" nil t)
(defun tabularium-row-find ()
  "Fuzzy-find a row using `completing-read'."
  (interactive)
  (tabularium--ensure-db)
  (let* ((candidates (tabularium-view--search-candidates))
         (selection (completing-read
                     (tabularium--prompt
                      "Find in `%s': "
                      (tabularium-table-label
                       (tabularium--current-table)))
                     candidates nil t))
         (id (cdr (assoc selection candidates))))
    (when id
      (tabularium-entry-form id))))

;;; * 8 View Window Expansion

(defun tabularium-view-show-all ()
  "Show every row in the table.
Removes the page-size limit, ID-range filter, and any active filter,
sort spec, column hiding, and saved-view label.  This is the most
permissive view, for seeing every row
in the database without any constraints.

For showing all rows that match the current filter/view constraints,
use `tabularium-view-show-all-in-view'."
  (interactive)
  (setq tabularium--filter-rules nil)
  (setq tabularium--hidden-columns nil)
  (setq tabularium--sort-columns nil)
  (setq tabularium--sort-ascending
        (if tabularium--open-table
            (not (eq (tabularium--schema-default-sort) 'desc))
          tabularium-view-sort-ascending))
  (setq tabularium--column-order nil)
  (setq tabularium--current-view nil)
  (setq tabularium--view-limit most-positive-fixnum)
  (setq tabularium--view-id-range nil)
  (revert-buffer)
  (message "Showing every row in the table (all constraints cleared)"))

(defun tabularium-view-show-all-in-view ()
  "Show all rows that match the current view constraints.
Removes only the page-size limit and any ID-range filter; the
active filter, sort spec, column hiding, and saved-view label are
preserved.

To clear constraints in addition to expanding the row count, use
`tabularium-view-show-all'."
  (interactive)
  (setq tabularium--view-limit most-positive-fixnum)
  (setq tabularium--view-id-range nil)
  (revert-buffer)
  (message "Showing all rows in current view"))

(defun tabularium-view--restrict-to-ids (ids)
  "Restrict the view to IDS, a sorted list of row-id integers.
A gapless run is stored as a (MIN . MAX) cons and anything with holes
as the explicit list, which is what `tabularium--view-id-range-clause'
expects.  The page limit is lifted too, since a restriction the user
asked for should not then be truncated by the default page size."
  (let* ((lo (car ids))
         (hi (car (last ids)))
         (contiguous (= (length ids) (1+ (- hi lo)))))
    (setq tabularium--view-id-range (if contiguous (cons lo hi) ids))
    (setq tabularium--view-limit most-positive-fixnum)
    contiguous))

(defun tabularium-view-show-range (spec)
  "Restrict the view to the rows named by SPEC.
SPEC is the same comma-and-dash form `tabularium-export-range'
accepts, of single rows and inclusive ranges, as \"3-7,12,20-25\",
read by `tabularium--parse-row-spec': by key, or by display value when
the table declares an integer display column.  Rows whose keys make one
unbroken range are stored as a contiguous range; others as an explicit
set of keys.  Both are honored by the view's row filter."
  (interactive
   (list (read-string (tabularium--row-spec-prompt "Show rows")
                      (when-let* ((id (tabularium--id-at-point)))
                        (tabularium--format-rows (list id))))))
  (let ((ids (tabularium--parse-row-spec spec)))
    (unless ids
      (user-error "No valid row IDs in: %s" spec))
    (let ((contiguous (tabularium-view--restrict-to-ids ids)))
      (revert-buffer)
      (message "Showing %d row%s%s"
               (length ids) (if (= 1 (length ids)) "" "s")
               (if contiguous
                   (format " (%s)" (tabularium--format-rows ids))
                 "")))))

(defun tabularium-view-show-more (&optional count)
  "Increase the number of visible rows by COUNT.
COUNT defaults to `tabularium-view-page-size'."
  (interactive "P")
  (let ((increase (or count tabularium-view-page-size)))
    (setq tabularium--view-limit
          (+ (or tabularium--view-limit tabularium-view-page-size) increase))
    (revert-buffer)
    (message "Showing up to %d rows" tabularium--view-limit)))

(defun tabularium-view-reset-limit ()
  "Reset view to default page size."
  (interactive)
  (setq tabularium--view-limit nil)
  (setq tabularium--view-id-range nil)
  (revert-buffer)
  (message "Reset to default limit (%d)" tabularium-view-page-size))

;;; * 9 Saved View Windows

(defun tabularium-apply-view (view)
  "Apply the saved VIEW to the current buffer.
VIEW is a plist with optional keys :filter, :columns, :sort, :rows,
and :frozen (pinned row IDs)."
  (let ((name (plist-get view :label))
        (filter (plist-get view :filter))
        (columns (plist-get view :columns))
        (sort-spec (plist-get view :sort))
        (rows (plist-get view :rows))
        (frozen (plist-get view :frozen)))
    (setq tabularium--filter-rules
          (when filter
            (list (list :raw t :sql filter :desc name :connective nil))))
    (when columns
      (let ((all-columns (mapcar (lambda (f) (plist-get f :name))
                                 (tabularium--schema-columns))))
        (setq tabularium--hidden-columns
              (cl-remove-if (lambda (col) (memq col columns)) all-columns)))
      (setq tabularium--column-order columns))
    ;; A view with no `:rows' shows the full table; a saved restriction
    ;; lifts the page limit so that every row of it shows.
    (setq tabularium--view-id-range rows)
    (when rows
      (setq tabularium--view-limit most-positive-fixnum))
    (when sort-spec
      (setq tabularium--sort-columns
            (if (and (consp (car sort-spec)) (symbolp (caar sort-spec)))
                sort-spec
              (list sort-spec))))
    (setq tabularium--frozen-ids frozen)
    (setq tabularium--current-view name)
    (revert-buffer)
    (when name
      (message "Applied view: %s" name))))

(defun tabularium-view-load ()
  "Load a saved view of the table, chosen by its label.
The sentinel `<<DEFAULT>>' returns the view to the state in which the
table opens, as `tabularium-view-default' does, and `<<ALL>>' shows
every column with no filter, as `tabularium-view-clear' does."
  (interactive)
  (let* ((views (delq nil (copy-sequence (tabularium--schema-views))))
         (names (mapcar (lambda (v) (plist-get v :label)) views))
         (current tabularium--current-view)
         (prompt (if current
                     (format "Load view (current: %s): " current)
                   "Load view: "))
         (selected (completing-read
                    prompt
                    (append (tabularium--mark-sentinels '("<<DEFAULT>>" "<<ALL>>"))
                            names)
                    nil t)))
    (cond ((string= selected "<<DEFAULT>>") (tabularium-view-default))
          ((string= selected "<<ALL>>") (tabularium-view-clear))
          ((cl-find-if (lambda (v) (string= (plist-get v :label) selected))
                       views)
           (tabularium-apply-view
            (cl-find-if (lambda (v) (string= (plist-get v :label) selected))
                        views))))))

(defun tabularium-view--refuse-unsavable-filter ()
  "Signal when the filter names a column computed in Emacs Lisp.
A saved view holds its filter as SQL, in which such a column has no
form."
  (when-let* ((column (tabularium--filter-elisp-column)))
    (user-error "`%s' is computed in Emacs Lisp, so a view filtered by it cannot be saved"
                (tabularium--column-label column))))

(defun tabularium-view--capture-current-view ()
  "Return a view plist describing the buffer's current visible state.
Captures the active filter (as a SQL WHERE clause), the sort spec,
the visible-columns list (only when the user has customized column
visibility or order---otherwise `:columns' is omitted so the view
follows the schema default), and the row-ID restriction set by
`tabularium-view-show-range' (the `:rows' key)."
  (tabularium-view--refuse-unsavable-filter)
  (let* ((filter (tabularium--build-filter-clause))
         (sort-spec tabularium--sort-columns)
         ;; Auxiliary columns hidden, as the view opens, is no customization.
         (columns-customized (or (cl-set-exclusive-or
                                  tabularium--hidden-columns
                                  (tabularium-view--auxiliary-columns))
                                 tabularium--column-order))
         (visible-cols
          (when columns-customized
            (mapcar (lambda (f) (plist-get f :name))
                    (tabularium--view-ordered-visible-columns)))))
    (append
     (when filter (list :filter filter))
     (when visible-cols (list :columns visible-cols))
     ;; The row restriction, stored as `tabularium-view-show-range'
     ;; applied it; with none, the key is omitted.
     (when tabularium--view-id-range
       (list :rows tabularium--view-id-range))
     (when tabularium--frozen-ids
       (list :frozen tabularium--frozen-ids))
     (when sort-spec
       (list :sort (if (= 1 (length sort-spec))
                       (car sort-spec)
                     sort-spec))))))

(defun tabularium-view-save (slot &optional name)
  "Save the current visible state as saved view number SLOT.
SLOT is 1..9---the index into the schema's `:views' list.
NAME is the display name; when called interactively, prompts for
both.  Overwrites an existing view at SLOT after confirmation.

The captured view includes the active filter, current sort, any
frozen (pinned) rows, and the visible-columns list (only when the
user has hidden or reordered columns---otherwise the view tracks the
schema default).  The view is persisted to the schema file immediately
so it survives Emacs restarts."
  (interactive
   (progn
     (unless (derived-mode-p 'tabularium-view-mode)
       (user-error "Not in a Tabularium view buffer"))
     (tabularium-view--refuse-unsavable-filter)
     (let* ((views (tabularium--schema-views))
            (taken (mapcar (lambda (v) (plist-get v :label)) views))
            (slot-choices
             (mapcar (lambda (i)
                       (let ((existing (nth (1- i) views)))
                         (format "%d%s" i
                                 (if existing
                                     (format " (currently: %s)"
                                             (plist-get existing :label))
                                   ""))))
                     (number-sequence 1 9)))
            (slot-pick (completing-read "Save as view slot: "
                                        slot-choices nil t))
            (slot-num (string-to-number slot-pick))
            (existing (nth (1- slot-num) views))
            (default-name (or (and existing (plist-get existing :label))
                              tabularium--current-view))
            (name (read-string
                   (format "View name%s: "
                           (if default-name
                               (format " [%s]" default-name)
                             ""))
                   nil nil default-name)))
       (when (string-empty-p (string-trim name))
         (user-error "View name cannot be empty"))
       (when (and existing
                  (not (yes-or-no-p (tabularium--prompt "Slot %d already has view `%s'.  Overwrite? "
                                                        slot-num (plist-get existing :label)))))
         (user-error "Canceled"))
       (when (and (member name taken)
                  (not (and existing (equal name (plist-get existing :label))))
                  (not (y-or-n-p (tabularium--prompt "A view named `%s' already exists in another slot.  Continue? "
                                                     name))))
         (user-error "Canceled"))
       (list slot-num name))))
  (unless (and (integerp slot) (<= 1 slot 9))
    (user-error "Slot must be an integer between 1 and 9"))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (views (or (plist-get plist :views) '()))
         (captured (tabularium-view--capture-current-view))
         (new-view (append (list :label name) captured))
         (padded (append views (make-list (max 0 (- slot (length views))) nil)))
         (idx 0)
         (updated (mapcar (lambda (v)
                            (cl-incf idx)
                            (if (= idx slot) new-view v))
                          padded)))
    (setq plist (plist-put plist :views updated))
    (setf (cdr schema) plist)
    (tabularium--save-schema-to-file schema-name)
    (setq tabularium--current-view name)
    (tabularium--update-mode-name)
    (message "Saved view #%d: %s" slot name)))

(defun tabularium-view-expunge (slots)
  "Remove saved view SLOTS from the schema file.
SLOTS is a list of slot numbers (1..9).  Interactively, offers the
slots that hold a view, with an `<<ALL>>' sentinel for all of them,
and confirms before writing.

This deletes the saved view definition, not the data or the current
display---the counterpart of `tabularium-view-save'.  Clearing the
*current* view without touching what is saved is
`tabularium-view-clear'."
  (interactive
   (let* ((views (tabularium--schema-views))
          (filled (cl-remove-if-not
                   #'cdr
                   (let ((i 0))
                     (mapcar (lambda (v) (cl-incf i) (cons i v)) views))))
          (choices (mapcar (lambda (pair)
                             (format "%d (%s)" (car pair)
                                     (plist-get (cdr pair) :label)))
                           filled)))
     (unless choices
       (user-error "No saved views to expunge"))
     (let ((picked (tabularium--read-multiple
                    "Expunge views [<<ALL>>, or comma-separated]: "
                    (tabularium--mark-sentinels (cons "<<ALL>>" choices)) nil t)))
       (list (if (or (null picked) (member "<<ALL>>" picked))
                 (mapcar #'car filled)
               (mapcar #'string-to-number picked))))))
  (unless slots
    (user-error "No views selected"))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (views (or (plist-get plist :views) '()))
         (names (delq nil
                      (mapcar (lambda (n)
                                (when-let* ((v (nth (1- n) views)))
                                  (plist-get v :label)))
                              slots))))
    (unless names
      (user-error "No saved view in those slots"))
    (unless (yes-or-no-p
             (format "Expunge %d saved view%s (%s) from the schema? "
                     (length names) (if (= 1 (length names)) "" "s")
                     (mapconcat #'identity names ", ")))
      (user-error "Canceled"))
    (let* ((idx 0)
           ;; Emptied rather than removed: slots are positional, and the
           ;; numbers are what `v 1' to `v 9' address.
           (updated (mapcar (lambda (v)
                              (cl-incf idx)
                              (if (memq idx slots) nil v))
                            views))
           (trimmed (let ((r (reverse updated)))
                      (while (and r (null (car r))) (pop r))
                      (nreverse r))))
      (setq plist (plist-put plist :views trimmed))
      (setf (cdr schema) plist)
      (tabularium--save-schema-to-file schema-name)
      (when (member tabularium--current-view names)
        (setq tabularium--current-view nil)
        (tabularium--update-mode-name))
      (message "Expunged %d view%s" (length names)
               (if (= 1 (length names)) "" "s")))))

(defun tabularium-view-clear ()
  "Clear the current view: no filter, all columns, default sort.
Frozen (pinned) rows are released as well, so the buffer returns to a
completely unrestricted state."
  (interactive)
  (setq tabularium--filter-rules nil)
  (setq tabularium--hidden-columns nil)
  (setq tabularium--sort-columns nil)
  (setq tabularium--frozen-ids nil)
  (setq tabularium--sort-ascending
        (if tabularium--open-table
            (not (eq (tabularium--schema-default-sort) 'desc))
          tabularium-view-sort-ascending))
  (setq tabularium--column-order nil)
  (setq tabularium--current-view nil)
  (revert-buffer)
  (message "Cleared the view: every row and column is shown, in the default order, with no rows frozen"))

(defun tabularium-view--apply-view-by-index (index)
  "Apply view number INDEX of the schema, counting from 1.
Returns t if view was applied, nil otherwise."
  (let* ((views (tabularium--schema-views))
         (view (nth (1- index) views)))
    (if view
        (progn
          (tabularium-apply-view view)
          t)
      (message "No view #%d defined (%d views available)" index (length views))
      nil)))

(defun tabularium-view-default ()
  "Return the view to the state in which the table opens.
The auxiliary columns are hidden again, the schema's default sort and
its default saved view, if it declares one, are applied, and every
other filter, sort, column arrangement, frozen row, and restriction of
the rows shown is removed.  Marks and highlight rules are kept, as
`tabularium-view-clear' keeps them; that command shows every column
instead."
  (interactive)
  (setq tabularium--filter-rules nil
        tabularium--hidden-columns (tabularium-view--auxiliary-columns)
        tabularium--sort-columns nil
        tabularium--sort-ascending
        (if tabularium--open-table
            (not (eq (tabularium--schema-default-sort) 'desc))
          tabularium-view-sort-ascending)
        tabularium--column-order nil
        tabularium--frozen-ids nil
        tabularium--current-view nil
        tabularium--view-limit nil
        tabularium--view-id-range nil)
  (tabularium-view--apply-default-view)
  (revert-buffer)
  (message (if tabularium--current-view
               (format "Default view: %s" tabularium--current-view)
             "Default view")))
(defun tabularium-view-1 () "Apply view #1 from schema." (interactive) (tabularium-view--apply-view-by-index 1))
(defun tabularium-view-2 () "Apply view #2 from schema." (interactive) (tabularium-view--apply-view-by-index 2))
(defun tabularium-view-3 () "Apply view #3 from schema." (interactive) (tabularium-view--apply-view-by-index 3))
(defun tabularium-view-4 () "Apply view #4 from schema." (interactive) (tabularium-view--apply-view-by-index 4))
(defun tabularium-view-5 () "Apply view #5 from schema." (interactive) (tabularium-view--apply-view-by-index 5))
(defun tabularium-view-6 () "Apply view #6 from schema." (interactive) (tabularium-view--apply-view-by-index 6))
(defun tabularium-view-7 () "Apply view #7 from schema." (interactive) (tabularium-view--apply-view-by-index 7))
(defun tabularium-view-8 () "Apply view #8 from schema." (interactive) (tabularium-view--apply-view-by-index 8))
(defun tabularium-view-9 () "Apply view #9 from schema." (interactive) (tabularium-view--apply-view-by-index 9))

(defun tabularium-view--apply-default-view ()
  "Apply the default view if one is defined in the schema.
Called automatically when opening a database.
Set view parameters without calling `revert-buffer' (caller should refresh)."
  (when-let* ((default-view (tabularium--schema-default-view)))
    (let ((name (plist-get default-view :label))
          (filter (plist-get default-view :filter))
          (columns (plist-get default-view :columns))
          (sort-spec (plist-get default-view :sort)))
      (setq tabularium--filter-rules
            (when filter
              (list (list :raw t :sql filter :desc name :connective nil))))
      (when columns
        (let ((all-columns (mapcar (lambda (f) (plist-get f :name))
                                   (tabularium--schema-columns))))
          (setq tabularium--hidden-columns
                (cl-remove-if (lambda (col) (memq col columns)) all-columns)))
        (setq tabularium--column-order columns))
      (when sort-spec
        (setq tabularium--sort-columns
              (if (and (consp (car sort-spec)) (symbolp (caar sort-spec)))
                  sort-spec
                (list sort-spec))))
      (setq tabularium--frozen-ids (plist-get default-view :frozen))
      (setq tabularium--current-view name))))

;;; * 10 Appearance of the View

(defface tabularium-column-header
  '((t :inherit header-line))
  "Face for the column header of an ordinary table.

Inherits by default, so a theme's own header colors are what shows
until this is set.  It exists so the header can say something without
the columns having to move over for it: a read-only table wants to
look different, not to lose a line to a banner."
  :group 'tabularium-faces)

(defface tabularium-join-header
  '((((class color) (min-colors 88) (background dark))
     :inherit header-line :background "#3a2a2a" :foreground "#ffd7af")
    (((class color) (min-colors 88) (background light))
     :inherit header-line :background "#ffe8d5" :foreground "#5f3700")
    (t :inherit header-line :inverse-video t))
  "Face for the column header of a join.

A join is read-only and derived, and looks exactly like a table it was
drawn from until a command refuses.  Coloring the header says so
before the typing rather than after."
  :group 'tabularium-faces)

(defface tabularium-pivot-header
  '((((class color) (min-colors 88) (background dark))
     :inherit header-line :background "#35568a" :foreground "#eaf2ff")
    (((class color) (min-colors 88) (background light))
     :inherit header-line :background "#bcd4fb" :foreground "#0b2a57")
    (t :inherit header-line :inverse-video t))
  "Face for the column header of a pivot.

Blue beside the amber of a join.  Both are read-only and derived, and
the rows of a pivot are groups rather than records, which is worth
knowing before a command is refused for it.  Lighter than the blue of
a frozen row, which it otherwise passed for under a dark theme."
  :group 'tabularium-faces)

(defface tabularium-primary-key
  '((((class color) (min-colors 88) (background dark))
     :foreground "#87afaf")
    (((class color) (min-colors 88) (background light))
     :foreground "#005f5f"))
  "Face for the primary-key column.

The key is what every other command identifies a row by---undo,
marks, foreign keys, sort---and in a wide table it is the column looked
for first.  Off by default: see `tabularium-highlight-primary-key'."
  :group 'tabularium-faces)

(defcustom tabularium-highlight-primary-key nil
  "Whether to draw the primary-key column in its own face.

The value every view starts with; `tabularium-view-toggle-key-highlight'
changes it for the session."
  :type 'boolean
  :group 'tabularium)

(defcustom tabularium-zebra-stripes nil
  "Whether to shade alternate rows.

The value every view starts with; `tabularium-view-toggle-stripes' changes
it for the session."
  :type 'boolean
  :group 'tabularium)

;;;###autoload (autoload 'tabularium-view-toggle-stripes "tabularium" nil t)
(defun tabularium-view-toggle-stripes ()
  "Shade alternate rows, or stop."
  (interactive)
  (setq tabularium-zebra-stripes (not tabularium-zebra-stripes))
  (when (derived-mode-p 'tabularium-view-mode) (revert-buffer))
  (message "Striping %s" (if tabularium-zebra-stripes "on" "off")))

;;;###autoload (autoload 'tabularium-view-toggle-key-highlight "tabularium" nil t)
(defun tabularium-view-toggle-key-highlight ()
  "Draw the primary-key column in its own face, or stop."
  (interactive)
  (setq tabularium-highlight-primary-key
        (not tabularium-highlight-primary-key))
  (when (derived-mode-p 'tabularium-view-mode) (revert-buffer))
  (message "Primary key %s"
           (if tabularium-highlight-primary-key "highlighted" "plain")))

;;; ** 10.1 Zebra Stripes

(defcustom tabularium-zebra-stripes-color nil
  "Background for striped rows, or nil to work one out.

Worked out from the frame: the default background shifted toward its
opposite by `tabularium-zebra-stripes-strength', lighter on a dark theme and
darker on a light one, so that the stripes suit whatever theme is in
use."
  :type '(choice (const :tag "Derive from the background" nil) color)
  :group 'tabularium)

(defcustom tabularium-zebra-stripes-strength 0.10
  "How far a striped row's background moves, as a fraction.

A stripe keeps the eye on one row across a wide table.  Anything
strong enough to notice on its own competes with the highlight rules,
which carry meaning where this carries none."
  :type 'number
  :group 'tabularium)

(defun tabularium-view--hex-to-rgb (color)
  "Return COLOR as a list of three 0..1 floats when it is a hex string."
  (when (and (stringp color)
             (string-match "\\`#\\([0-9a-fA-F]+\\)\\'" color))
    (let* ((digits (match-string 1 color))
           (n (/ (length digits) 3)))
      (when (memq n '(1 2 3 4))
        (let ((max (float (1- (expt 16 n)))))
          (mapcar (lambda (i)
                    (/ (string-to-number
                        (substring digits (* i n) (* (1+ i) n)) 16)
                       max))
                  '(0 1 2)))))))

(defun tabularium-view--shift-color (color fraction)
  "Return COLOR moved FRACTION of the way toward its opposite end.

Toward white on a dark background and toward black on a light one, so
one number reads the same on either---which is what makes a stripe
follow the theme instead of needing a color per theme."
  (let* ((rgb (or (color-name-to-rgb color)
                  ;; `color-name-to-rgb' asks the display, which batch
                  ;; or a TTY may lack, and a hex string carries its
                  ;; own values.
                  (tabularium-view--hex-to-rgb color)))
         (dark (and rgb (< (+ (nth 0 rgb) (nth 1 rgb) (nth 2 rgb)) 1.5)))
         (target (if dark 1.0 0.0)))
    (if (null rgb)
        color
      (apply #'color-rgb-to-hex
             (append (mapcar (lambda (c)
                               (+ c (* fraction (- target c))))
                             rgb)
                     (list 2))))))

(defun tabularium-view--zebra-background ()
  "Return the background a striped row should use."
  (or tabularium-zebra-stripes-color
      (tabularium-view--shift-color
       (or (face-background 'default nil t) "#000000")
       tabularium-zebra-stripes-strength)))

(defun tabularium-view--clear-zebra-stripes ()
  "Remove the shade that `tabularium-view--apply-zebra-stripes' laid."
  (let ((pos (point-min)))
    (while (setq pos (text-property-not-all pos (point-max)
                                            'tabularium-zebra-stripe nil))
      (let ((stripe (get-text-property pos 'tabularium-zebra-stripe))
            (end (next-single-property-change pos 'tabularium-zebra-stripe
                                              nil (point-max))))
        (tabularium--map-face-runs
         pos end (lambda (value) (tabularium--face-without value stripe)))
        (remove-list-of-text-properties pos end '(tabularium-zebra-stripe))
        (setq pos end)))))

(defun tabularium-view--apply-zebra-stripes ()
  "Shade alternate rows of the printed table.

The shade is a face appended to the text of the whole line, its newline
included: a cell stops at the last column, and `:extend' on the newline
carries the shade from there to the edge of the window.  Appended, the
shade yields to every face the line already has, so that a highlight
rule keeps whatever it set, a background included.  An overlay does not
serve: the face of an overlay takes precedence over the faces of the
text whatever the priority of the overlay, and the shade would then
cover the background of every highlight on an alternate row.

The shade of an earlier call is removed first, so that a second call
neither doubles it nor leaves it on rows that have since moved."
  (with-silent-modifications
    (tabularium-view--clear-zebra-stripes)
    (when tabularium-zebra-stripes
      (let ((stripe (list :background (tabularium-view--zebra-background) :extend t))
            (n 0))
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (when (tabulated-list-get-id)
              ;; A frozen row has a shade of its own.
              (when (and (cl-oddp n)
                         (not (member (tabulated-list-get-id)
                                      tabularium--frozen-ids)))
                (let ((start (line-beginning-position))
                      (end (min (point-max) (1+ (line-end-position)))))
                  (tabularium--append-face start end stripe)
                  (put-text-property start end 'tabularium-zebra-stripe stripe)))
              (cl-incf n))
            (forward-line 1)))))))

;;; * 11 Marking Operations

(defun tabularium--view-update-mark-display ()
  "Draw the mark column of the view again.
Draws nothing while `tabularium--replace-suppress-marks' is set: the
visible-scoped replace commands bind the marked set to the visible
rows as a scope, and painting every one of them as marked partway
through a query replacement would misreport a selection the user never
made."
  (remove-overlays (point-min) (point-max) 'tabularium-mark t)
  (unless tabularium--replace-suppress-marks
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((id (tabulated-list-get-id)))
          (when (member id tabularium--marked-rows)
            (let ((ov (make-overlay (line-beginning-position) (line-end-position))))
              (overlay-put ov 'tabularium-mark t)
              (overlay-put ov 'face 'tabularium-marked)
              (overlay-put ov 'priority 100)
              (overlay-put ov 'before-string (propertize "* " 'face 'tabularium-marked)))))
        (forward-line 1)))))

(defun tabularium-view-mark ()
  "Mark row at point, or all rows in the active region."
  (interactive)
  (if (use-region-p)
      (let ((start (region-beginning))
            (end (region-end))
            (count 0))
        (save-excursion
          (goto-char start)
          (while (< (point) end)
            (when-let* ((id (tabularium--id-at-point)))
              (unless (member id tabularium--marked-rows)
                (push id tabularium--marked-rows)
                (cl-incf count)))
            (forward-line 1)))
        (deactivate-mark)
        (tabularium--view-update-mark-display)
        (message "Marked region (%d marked)" (length tabularium--marked-rows)))
    (when-let* ((id (tabularium--id-at-point)))
      ;; Keep the column across the move to the next row, so that
      ;; marking a run and acting on it is one motion.
      (let ((col (tabularium--column-name-at-point)))
        (unless (member id tabularium--marked-rows)
          (push id tabularium--marked-rows))
        (tabularium--view-update-mark-display)
        (forward-line 1)
        (when col (tabularium--view-goto-column col))
        (message "Marked %d rows" (length tabularium--marked-rows))))))

(defun tabularium-view-unmark ()
  "Unmark row at point, or all rows in the active region."
  (interactive)
  (if (use-region-p)
      (let ((start (region-beginning))
            (end (region-end)))
        (save-excursion
          (goto-char start)
          (while (< (point) end)
            (when-let* ((id (tabularium--id-at-point)))
              (setq tabularium--marked-rows (delete id tabularium--marked-rows)))
            (forward-line 1)))
        (deactivate-mark)
        (tabularium--view-update-mark-display)
        (message "Unmarked region (%d still marked)"
                 (length tabularium--marked-rows)))
    (when-let* ((id (tabularium--id-at-point)))
      (let ((was-marked (member id tabularium--marked-rows))
            (col (tabularium--column-name-at-point)))
        (setq tabularium--marked-rows (delete id tabularium--marked-rows))
        (tabularium--view-update-mark-display)
        (forward-line 1)
        (when col (tabularium--view-goto-column col))
        (message "%s (%d marked)"
                 (if was-marked "Unmarked" "Not marked")
                 (length tabularium--marked-rows))))))

(defun tabularium-view-unmark-all ()
  "Unmark all rows."
  (interactive)
  (setq tabularium--marked-rows nil)
  (tabularium--view-update-mark-display)
  (message "All marks cleared"))

(defun tabularium-view-toggle-marks ()
  "Invert the mark of every visible row."
  (interactive)
  (let ((visible-ids (mapcar #'car tabulated-list-entries)))
    (dolist (id visible-ids)
      (if (member id tabularium--marked-rows)
          (setq tabularium--marked-rows (delete id tabularium--marked-rows))
        (push id tabularium--marked-rows))))
  (tabularium--view-update-mark-display)
  (message "Marked %d rows" (length tabularium--marked-rows)))

(defun tabularium-view-mark-range (spec)
  "Mark rows by position: SPEC names rows, as in \"2,3,5-9\".
The rows are named by key, or by display value when the table declares
an integer display column, as `tabularium--parse-row-spec' reads them.
Marking can already select by value; this selects by position, which is
what a row range needs.  Marks add to any already set, so several ranges
can be combined.

Marks are how a filter or highlight rule is limited to certain rows
\\(see `tabularium--read-row-restriction'), so this is the usual way to
build such a restriction."
  (interactive (list (read-string (tabularium--row-spec-prompt "Mark rows"))))
  (let ((ids (tabularium--parse-row-spec spec)))
    (unless ids
      (user-error "No rows parsed from %S" spec))
    (let ((added 0))
      (dolist (id ids)
        (unless (member id tabularium--marked-rows)
          (push id tabularium--marked-rows)
          (cl-incf added)))
      (revert-buffer)
      (message "Marked %d row%s (total marked: %d)"
               added (if (= 1 added) "" "s")
               (length tabularium--marked-rows)))))

(defun tabularium-view-mark-matching (value &optional columns)
  "Mark all rows where VALUE appears as a substring in COLUMNS.
COLUMNS is a list of column name strings.  If nil, searches all columns."
  (interactive
   (let* ((value (read-string "Mark containing: " nil 'tabularium-search-history))
          (columns (tabularium--column-crm)))
     (list value columns)))
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (like-op (tabularium-db-like-op tabularium-case-sensitive))
         (esc (tabularium-db-like-escape-clause tabularium-case-sensitive))
         (search-columns (or columns (tabularium--stored-column-names)))
         (conditions (mapcar (lambda (f) (format "%s %s ?%s"
                                                 (tabularium-db-sql-name f) like-op esc))
                             search-columns))
         (where (string-join conditions " OR "))
         (params (mapcar (lambda (_) (tabularium-db-like-pattern value tabularium-case-sensitive)) search-columns))
         (sql (format "SELECT %s FROM %s WHERE %s"
                      (tabularium-db-sql-name primary-name)
                      (tabularium-db-sql-name (tabularium-schema-table)) where))
         (ids (mapcar #'car (tabularium-db-query tabularium--db sql params))))
    (setq tabularium--marked-rows (cl-union tabularium--marked-rows ids))
    (tabularium--view-update-mark-display)
    (message "Marked %d rows containing `%s' (total: %d)"
             (length ids) value (length tabularium--marked-rows))))

(defun tabularium-view-mark-exact (value &optional columns)
  "Mark all rows where VALUE equals a cell value exactly in COLUMNS.
COLUMNS is a list of column name strings.  If nil, searches all columns."
  (interactive
   (let* ((value (read-string "Mark equal to: " nil 'tabularium-search-history))
          (columns (tabularium--column-crm)))
     (list value columns)))
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (collate (tabularium-db-collate tabularium-case-sensitive))
         (search-columns (or columns (tabularium--stored-column-names)))
         (conditions (mapcar (lambda (f) (format "%s%s = ?"
                                                 (tabularium-db-sql-name f)
                                                 collate))
                             search-columns))
         (where (string-join conditions " OR "))
         (params (mapcar (lambda (_) value) search-columns))
         (sql (format "SELECT %s FROM %s WHERE %s"
                      (tabularium-db-sql-name primary-name)
                      (tabularium-db-sql-name (tabularium-schema-table)) where))
         (ids (mapcar #'car (tabularium-db-query tabularium--db sql params))))
    (setq tabularium--marked-rows (cl-union tabularium--marked-rows ids))
    (tabularium--view-update-mark-display)
    (message "Marked %d rows equal to `%s' (total: %d)"
             (length ids) value (length tabularium--marked-rows))))

(defun tabularium-view-mark-pattern (pattern &optional columns)
  "Mark all rows where COLUMNS match PATTERN.
When case-sensitive (default), uses GLOB with wildcards * and ?.
When case-insensitive, uses LIKE with wildcards %% and _.
COLUMNS is a list of column name strings.  If nil, searches all columns."
  (interactive
   (let* ((pattern (read-string (format "Mark matching %s pattern: "
                                        (tabularium-db-like-op tabularium-case-sensitive))))
          (columns (tabularium--column-crm)))
     (list pattern columns)))
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (like-op (tabularium-db-like-op tabularium-case-sensitive))
         (search-columns (or columns (tabularium--stored-column-names)))
         (conditions (mapcar (lambda (f) (format "%s %s ?" (tabularium-db-sql-name f) like-op))
                             search-columns))
         (where (string-join conditions " OR "))
         (params (mapcar (lambda (_) pattern) search-columns))
         (sql (format "SELECT %s FROM %s WHERE %s"
                      (tabularium-db-sql-name primary-name)
                      (tabularium-db-sql-name (tabularium-schema-table)) where))
         (ids (mapcar #'car (tabularium-db-query tabularium--db sql params))))
    (setq tabularium--marked-rows (cl-union tabularium--marked-rows ids))
    (tabularium--view-update-mark-display)
    (message "Marked %d rows matching `%s' (total: %d)"
             (length ids) pattern (length tabularium--marked-rows))))

(defun tabularium-view-mark-regexp (regexp &optional columns)
  "Mark all rows where COLUMNS match Emacs REGEXP.
Uses Emacs regular expressions (not SQL patterns).
COLUMNS is a list of column name strings.  If nil, searches all columns."
  (interactive
   (let* ((regexp (read-string "Mark matching regexp: " nil 'tabularium-regexp-history))
          (columns (tabularium--column-crm)))
     (list regexp columns)))
  (tabularium--ensure-db)
  (let* ((primary-name (symbol-name (tabularium--primary-key-name)))
         (search-columns (or columns (tabularium--stored-column-names)))
         (case-fold (not tabularium-case-sensitive))
         (matching-ids '()))
    (dolist (column search-columns)
      (let* ((sql (format "SELECT %s, %s FROM %s"
                          (tabularium-db-sql-name primary-name)
                          (tabularium-db-sql-name column)
                          (tabularium-db-sql-name (tabularium-schema-table))))
             (rows (tabularium-db-query tabularium--db sql nil)))
        (dolist (row rows)
          (let ((id (car row))
                (val (if (cadr row) (format "%s" (cadr row)) "")))
            (when (let ((case-fold-search case-fold))
                    (string-match-p regexp val))
              (push id matching-ids))))))
    (setq matching-ids (delete-dups matching-ids))
    (setq tabularium--marked-rows (cl-union tabularium--marked-rows matching-ids))
    (tabularium--view-update-mark-display)
    (message "Marked %d rows matching regexp `%s' (total: %d)"
             (length matching-ids) regexp (length tabularium--marked-rows))))

;;;###autoload (autoload 'tabularium-view-count-marked "tabularium" nil t)
(defun tabularium-view-count-marked ()
  "Count marked rows."
  (interactive)
  (message "Marked: %d rows" (length tabularium--marked-rows)))

(defun tabularium-view-action ()
  "Execute an action on marked rows or row at point.
Presents a completion menu of available operations."
  (interactive)
  (let* ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0)))
         (count (if has-marks (length tabularium--marked-rows) 1))
         (target (if has-marks
                     (format "%d marked rows" count)
                   "row at point"))
         (actions '(("Copy"         . tabularium-view-copy)
                    ("Cut"          . tabularium-view-cut)
                    ("Delete"       . tabularium-view-delete)
                    ("Duplicate"    . tabularium-view-duplicate)
                    ("Edit"         . tabularium-view-edit)
                    ("Export"       . tabularium-export)
                    ("Fill"         . tabularium-view-fill-forward)
                    ("Freeze"       . tabularium-view-freeze)
                    ("Move"         . tabularium-view-move)
                    ("Swap"         . tabularium-view-swap)))
         (choice (completing-read (format "Action on %s: " target)
                                  (mapcar #'car actions) nil t))
         (fn (alist-get choice actions nil nil #'string=)))
    (when fn
      (call-interactively fn))))

;;; * 12 Provide

(provide 'tabularium-view)

;;; tabularium-view.el ends here
