;;; tabularium-details.el --- Hint lines, ornaments, and details buffers for Tabularium  -*- lexical-binding: t; -*-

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

;; The hint lines that name keys as they are bound, the boxes and
;; rules buffers are drawn with, and the details buffers that describe
;; a database, a table, a join, or a pivot.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabularium-db)
(require 'tabularium-core)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--as-list "tabularium-schema")
(declare-function tabularium--auxiliary-column-p "tabularium-schema")
(declare-function tabularium--computed-sql-of "tabularium-join")
(declare-function tabularium--derived-dependents "tabularium-schema")
(declare-function tabularium--get-schema "tabularium-schema")
(declare-function tabularium--schema-ordinal "tabularium-schema")
(declare-function tabularium--current-table "tabularium-schema")
(declare-function tabularium--join-describe "tabularium-join")
(declare-function tabularium-join-p "tabularium-join")
(declare-function tabularium--pivot-describe "tabularium-pivot")
(declare-function tabularium-pivot-p "tabularium-pivot")
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium-schema-table "tabularium-schema")
(defvar tabularium-form-mode-map)
(defvar tabularium-filter-mode-map)
(defvar tabularium-highlight-mode-map)
(defvar tabularium-kill-ring-mode-map)
(defvar tabularium-long-edit-mode-map)
(defvar tabularium-long-keys-mode-map)
(defvar tabularium-registry-mode-map)
(defvar tabularium-schema-capture-mode-map)
(defvar tabularium-sort-mode-map)
(defvar tabularium-summary-mode-map)
(defvar tabularium-table-order-mode-map)

;;; * 1 Key Hints

;; The lines of keys under a list, a form, or a draft name what the
;; buffer's own map binds, read when the line is drawn.  Each names the
;; key it was written with while that key still runs its command, and
;; otherwise the key the command has moved to, so a rebinding shows in
;; the hint and a command left unbound drops out of it.

(defvar tabularium--shipped-keymaps nil
  "Copies of the keymaps hints read, as the package defines them.
An alist of (MAP . COPY), recorded once the package has loaded; a key
MAP binds that its copy does not is one the user added.  Another
package records its own keymaps with `tabularium-record-hint-keymap'.")

(defun tabularium-details--command-keys (map command)
  "Return the keys MAP binds COMMAND to, leaving out mouse and menu events.
A key counts only where it runs COMMAND itself: one bound to a command
that another keymap remaps to COMMAND runs something else in MAP."
  (cl-remove-if (lambda (k)
                  (or (not (arrayp k))
                      (string-match-p "mouse\\|menu\\|remap" (key-description k))
                      (not (eq (lookup-key map k) command))))
                (and map (where-is-internal command (list map) nil nil t))))

(defun tabularium-details--hint-slot (map command key &optional shown)
  "Return how a hint writes KEY for COMMAND in MAP, or nil.
KEY, in `kbd' syntax, while it still runs COMMAND, written as SHOWN if
that is given.  Once it does not, nothing: another key the package
binds COMMAND to has an item of its own, or none on purpose."
  (and (eq (lookup-key map (kbd key)) command)
       (or shown (key-description (kbd key)))))

(defun tabularium--hint-keys (map slots)
  "Return the keys SLOTS name in MAP, joined by slashes, or nil.
SLOTS are (COMMAND KEY [SHOWN]) lists, as `tabularium-details--hint-slot'
reads them.  After them come the keys the user has bound the same
commands to, which the package did not; a key named twice is named
once."
  (let* ((shipped-map (cdr (assq map tabularium--shipped-keymaps)))
         (added (mapcan
                 (lambda (command)
                   (mapcar #'key-description
                           (cl-remove-if (lambda (k)
                                           (and shipped-map
                                                (eq (lookup-key shipped-map k) command)))
                                         (tabularium-details--command-keys map command))))
                 (delete-dups (mapcar #'car slots))))
         (texts (delete-dups
                 (append (delq nil (mapcar (lambda (slot)
                                             (apply #'tabularium-details--hint-slot map slot))
                                           slots))
                         added))))
    (and texts
         (mapconcat (lambda (k) (propertize k 'face 'help-key-binding))
                    texts "/"))))

(defun tabularium--record-shipped-keymaps ()
  "Record the keymaps from which hints are read, as defined by the package.
The records of other packages' keymaps are kept: Tabularium loaded
again would otherwise take the keys they ship for keys the user added."
  (let ((own (mapcar #'symbol-value
                     (seq-filter #'boundp
                                 '(tabularium-details-mode-map tabularium-summary-mode-map
                                   tabularium-kill-ring-mode-map tabularium-registry-mode-map
                                   tabularium-highlight-mode-map tabularium-sort-mode-map
                                   tabularium-filter-mode-map tabularium-form-mode-map
                                   tabularium-schema-capture-mode-map
                                   tabularium-long-edit-mode-map tabularium-long-keys-mode-map
                                   tabularium-table-order-mode-map)))))
    (setq tabularium--shipped-keymaps
          (append (mapcar (lambda (map) (cons map (copy-keymap map))) own)
                  (cl-remove-if (lambda (entry) (memq (car entry) own))
                                tabularium--shipped-keymaps)))))

(defun tabularium--hint-text (map &rest items)
  "Return the keys of ITEMS as MAP binds them, each before its label.
ITEMS are (LABEL . SLOTS) lists, SLOTS as `tabularium--hint-keys'
reads them.  An item none of whose commands is bound is left out, and
nil is returned when every one is."
  (let ((parts (delq nil (mapcar (lambda (item)
                                   (let ((keys (tabularium--hint-keys map (cdr item))))
                                     (and keys (concat keys " " (car item)))))
                                 items))))
    (and parts (string-join parts "   "))))

(defun tabularium--hint-line (map &rest items)
  "Return the hint for MAP and ITEMS as a line of its own.
As `tabularium--hint-text' reads them, indented two columns and ended
with a newline; empty when nothing in it is bound, so it can be
inserted either way."
  (let ((text (apply #'tabularium--hint-text map items)))
    (if text (concat "  " text "\n") "")))

;;; * 2 Display Ornamentation

(defun tabularium--make-box-header (title &optional width style)
  "Create a centered box-style header with TITLE.
WIDTH defaults to 80 characters.
STYLE can be:
  nil or `single'  a single line: ┌──────[ Title ]──────┐
  `double'         a double line: ╔══════[ Title ]══════╗
  `heavy'          a heavy line:  ┏━━━━━━[ Title ]━━━━━━┓"
  (let* ((width (or width 80))
         (title (if (> (string-width title) (- width 8))
                    (concat (truncate-string-to-width title (- width 9)) "…")
                  title))
         (title-with-brackets (format "[ %s ]" title))
         (title-len (length title-with-brackets))
         (available (- width 2))
         (padding (- available title-len))
         (left-pad (/ padding 2))
         (right-pad (- padding left-pad)))
    (pcase style
      ('double
       (concat "╔"
               (make-string left-pad ?═)
               title-with-brackets
               (make-string right-pad ?═)
               "╗"))
      ('heavy
       (concat "┏"
               (make-string left-pad ?━)
               title-with-brackets
               (make-string right-pad ?━)
               "┓"))
      (_
       (concat "┌"
               (make-string left-pad ?─)
               title-with-brackets
               (make-string right-pad ?─)
               "┐")))))

(defun tabularium--make-box-footer (&optional width style)
  "Create a box-style footer line.
WIDTH defaults to 80 characters.
STYLE can be:
  nil or `single'  a single line: └────────────────────┘
  `double'         a double line: ╚════════════════════╝
  `heavy'          a heavy line:  ┗━━━━━━━━━━━━━━━━━━━━┛"
  (let ((width (or width 80)))
    (pcase style
      ('double
       (concat "╚" (make-string (- width 2) ?═) "╝"))
      ('heavy
       (concat "┗" (make-string (- width 2) ?━) "┛"))
      (_
       (concat "└" (make-string (- width 2) ?─) "┘")))))

;;; * 3 Popup Windows

(defcustom tabularium-popup-width nil
  "Columns of text a window Tabularium opens beside another is given.
nil leaves the width to Emacs's own display settings.  A number sizes
such a window to that many columns of text, fringes and margins
aside.  Tabularium draws its details, lists, and forms within 80
columns, so 80 fits every one of them.  A window alone across its
frame is left as it is."
  :type '(choice (const :tag "Emacs's own settings" nil)
                 (integer :tag "Columns"))
  :group 'tabularium-display)

(defun tabularium--fit-popup-width (window)
  "Size WINDOW to `tabularium-popup-width' columns of text, when that is set.
Only a window with another beside it is resized.  Returns WINDOW."
  (when (and (integerp tabularium-popup-width)
             (window-live-p window)
             (or (window-in-direction 'left window)
                 (window-in-direction 'right window)))
    (ignore-errors
      (window-resize window (- tabularium-popup-width (window-body-width window)) t)))
  window)

(defun tabularium--pop-to-buffer (buffer &optional action)
  "Pop to BUFFER as `pop-to-buffer' does with ACTION, then size its window.
The width is the one `tabularium-popup-width' gives, where it is set.
Returns BUFFER."
  (pop-to-buffer buffer action)
  (tabularium--fit-popup-width (get-buffer-window buffer))
  buffer)

;;; * 4 Details Buffers

;; The buffers that describe something rather than edit it: a database
;; (`?'), a table, join, or pivot (`t ?'), a column (`% %').  One look
;; for all of them: a double box titled with labels, sections in bold
;; over a rule in the shadow face, nothing wider than the box, and the
;; keys they answer to under it.

(defconst tabularium-details-width 80
  "Width of a details buffer: its box, its rules, and its longest line.")

(defvar-local tabularium--details-render nil
  "The function that draws this details buffer, called again on refresh.")

(defvar tabularium-details-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'tabularium-details-refresh)
    (define-key map (kbd "=") #'tabularium-details-refresh)
    map)
  "Keymap for `tabularium-details-mode'.")

(define-derived-mode tabularium-details-mode special-mode "Tabularium-Details"
  "Mode for the buffers that describe a database, a table, or a column.
\\{tabularium-details-mode-map}"
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function
              (lambda (&rest _) (tabularium-details-refresh))))

(defun tabularium-details-refresh ()
  "Draw this details buffer again from the database as it is now."
  (interactive)
  (unless tabularium--details-render
    (user-error "This buffer has nothing to refresh"))
  (let ((line (line-number-at-pos))
        (render tabularium--details-render))
    (let ((inhibit-read-only t))
      (funcall render))
    (setq tabularium--details-render render)
    (goto-char (point-min))
    (forward-line (1- line))))

(defun tabularium--show-details (buffer-name render)
  "Draw details buffer BUFFER-NAME with RENDER, and return the buffer.
RENDER draws into the current buffer, and is kept so
`tabularium-details-refresh' can call it again; it should bind whatever
schema it describes itself, since the details buffer is not a table's."
  (let ((buf (tabularium--kept-buffer buffer-name 'tabularium-details-mode t)))
    (with-current-buffer buf
      (tabularium-details-mode)
      (setq tabularium--details-render render)
      (let ((inhibit-read-only t))
        (funcall render))
      (goto-char (point-min)))
    buf))

(defun tabularium--details-fit (text &optional width)
  "Return TEXT cut to WIDTH columns with an ellipsis, or whole if it fits.
WIDTH defaults to two short of the box, the margin every line keeps."
  (let ((width (or width (- tabularium-details-width 2))))
    (if (> (string-width text) width)
        (truncate-string-to-width text width nil nil "…")
      text)))

(defun tabularium--details-begin (title)
  "Start drawing a details buffer: erase it, then its box titled TITLE."
  (erase-buffer)
  (insert (tabularium--make-box-header
           (tabularium--details-fit title (- tabularium-details-width 8))
           tabularium-details-width 'double)
          "\n"))

(defun tabularium--details-section (name)
  "Insert section NAME: bold, over a rule in the shadow face."
  (insert "\n" (propertize (format "  %s\n" name) 'face 'bold)
          (propertize (concat "  " (make-string (- tabularium-details-width 4) ?─) "\n")
                      'face 'shadow)))

(defun tabularium--details-field (label value)
  "Insert LABEL and VALUE on a line, cut to the width of the box.
VALUE may be a list: one item a line, each under the first, so a long
list of tables reads down the page instead of off its edge.  A colon
ends LABEL, added where it is not already there."
  (let* ((named (if (string-suffix-p ":" label) label (concat label ":")))
         (head (if (>= (string-width named) 14) (concat named " ") (format "%-14s" named)))
         (indent (+ 2 (string-width head)))
         (items (if (listp value)
                    (or value (list ""))
                  ;; A long value wraps under itself rather than running
                  ;; off the box or losing its end to an ellipsis.
                  (or (mapcar #'string-trim-left
                              (tabularium--details-wrap (format "%s" value) indent 0))
                      (list ""))))
         (first t))
    (dolist (item items)
      (insert (tabularium--details-fit
               (concat "  "
                       (if first
                           (propertize head 'face 'font-lock-keyword-face)
                         (make-string (string-width head) ?\s))
                       (format "%s" item)))
              "\n")
      (setq first nil))))

(defun tabularium--details-end (&optional map &rest hints)
  "Close a details buffer: its box, then the keys it answers to.
MAP holds the buffer's keys, its local map by default.  HINTS are
more items after quitting and refreshing, as `tabularium--hint-text'
reads them."
  (let* ((map (or map (current-local-map)))
         (hint (and map
                    (apply #'tabularium--hint-text map
                           '("Quit" (quit-window "q"))
                           '("Refresh" (tabularium-details-refresh "g")
                             (tabularium-details-refresh "=")
                             (revert-buffer "g") (revert-buffer "="))
                           hints))))
    (insert "\n" (tabularium--make-box-footer tabularium-details-width 'double) "\n")
    (when hint
      (insert "  " hint "\n"))))

(defun tabularium--details-wrap (text indent &optional hang)
  "Return TEXT broken at spaces into lines no wider than the box.
The first line starts after INDENT columns and the rest after INDENT
plus HANG, 4 by default.  A word longer than the room is left whole."
  (let* ((hang (or hang 4))
         (limit (- tabularium-details-width 2 indent))
         (lines '())
         (line nil))
    (dolist (w (split-string text " " t))
      (let ((longer (if line (concat line " " w) w)))
        (if (and line (> (string-width longer) limit))
            (progn (push line lines)
                   (setq line w
                         limit (- tabularium-details-width 2 indent hang)))
          (setq line longer))))
    (when line (push line lines))
    (let ((first t))
      (mapcar (lambda (l)
                (prog1 (concat (make-string (if first indent (+ indent hang)) ?\s) l)
                  (setq first nil)))
              (nreverse lines)))))

;;; ** 4.1 SQL Layout

(defun tabularium-details--split-top-level (text)
  "Return TEXT split at the commas outside parentheses and quotes."
  (let ((depth 0) (quoted nil) (start 0) (out '()))
    (dotimes (i (length text))
      (let ((c (aref text i)))
        (cond (quoted (when (eq c ?') (setq quoted nil)))
              ((eq c ?') (setq quoted t))
              ((eq c ?\() (cl-incf depth))
              ((eq c ?\)) (cl-decf depth))
              ((and (eq c ?,) (= depth 0))
               (push (substring text start i) out)
               (setq start (1+ i))))))
    (push (substring text start) out)
    (mapcar #'string-trim (nreverse out))))

(defun tabularium--details-sql-lines (sql)
  "Return SELECT statement SQL laid out for a details buffer, as lines.
A clause a line and a select item a line, each wrapped to the box:
the SQL of a pivot or a join is one line as SQLite holds it, and too
long to read as one."
  (let ((keywords '("FROM" "WHERE" "GROUP BY" "ORDER BY" "INNER JOIN" "LEFT JOIN"))
        (depth 0) (quoted nil) (start 0) (clauses '()) (i 0) (n (length sql)))
    (while (< i n)
      (let ((c (aref sql i)))
        (cond (quoted (when (eq c ?') (setq quoted nil)))
              ((eq c ?') (setq quoted t))
              ((eq c ?\() (cl-incf depth))
              ((eq c ?\)) (cl-decf depth))
              ((and (= depth 0) (eq c ?\s)
                    (let ((ahead (substring sql i (min n (+ i 12)))))
                      (cl-some (lambda (k) (string-prefix-p (concat " " k " ") ahead))
                               keywords)))
               (push (substring sql start i) clauses)
               (setq start (1+ i)))))
      (cl-incf i))
    (push (substring sql start) clauses)
    (let ((out '()))
      (dolist (clause (nreverse clauses))
        (cond
         ((string-prefix-p "SELECT " clause)
          (let* ((items (tabularium-details--split-top-level (substring clause 7)))
                 (last (car (last items)))
                 (first t))
            (dolist (item items)
              (let ((text (concat (if first "SELECT " "") item
                                  (if (eq item last) "" ","))))
                (setq out (append out (tabularium--details-wrap
                                       text (if first 2 9) (if first 7 4))))
                (setq first nil)))))
         ((string-match-p "\\`\\(INNER\\|LEFT\\) JOIN " clause)
          (setq out (append out (tabularium--details-wrap clause 4))))
         (t (setq out (append out (tabularium--details-wrap clause 2))))))
      out)))

(defun tabularium-details--sql-definition-lines (sql)
  "Return SQL, a CREATE statement, broken after each top-level comma.
Commas inside a column's own parentheses, or inside a quoted default,
stay where they are."
  (let ((depth 0)
        (quoted nil)
        (start 0)
        (out '()))
    (dotimes (i (length sql))
      (let ((c (aref sql i)))
        (cond (quoted (when (eq c ?') (setq quoted nil)))
              ((eq c ?') (setq quoted t))
              ((eq c ?\() (cl-incf depth))
              ((eq c ?\)) (cl-decf depth))
              ((and (eq c ?,) (= depth 1))
               (push (substring sql start (1+ i)) out)
               (setq start (1+ i))))))
    (push (substring sql start) out)
    (mapcar #'string-trim (nreverse out))))

;;; ** 4.2 Table Descriptions

(defun tabularium-details--describe-column-note (name column)
  "Return what a description of table NAME states of COLUMN beyond its type."
  (let ((fk (tabularium-column-fk column))
        (computed (plist-get column :computed))
        (choice (plist-get column :choice)))
    (string-join
     (delq nil
           (list (and (plist-get column :pk) "key")
                 (and fk (format "→ %s" (tabularium-table-label
                                         (plist-get fk :schema))))
                 (and (plist-get column :required) "required")
                 (and (plist-get column :unique) "unique")
                 (and (consp choice)
                      (mapconcat (lambda (v) (format "%s" v)) choice ", "))
                 (and computed
                      (if (tabularium--in-schema name
                            (ignore-errors
                              (or (tabularium--computed-sql-of column)
                                  (stringp computed))))
                          "computed in SQL"
                        "computed in Emacs Lisp"))
                 (and (tabularium--auxiliary-column-p column name) "auxiliary")))
     "; ")))

(defun tabularium-details--describe-plain-table (name)
  "Describe table NAME, its foreign keys, and its SQL.  Return the buffer."
  (tabularium--show-details
   "*Tabularium Table Details*"
   (lambda ()
     (tabularium--in-schema name
       (when tabularium--db (ignore-errors (tabularium--ensure-db)))
       (tabularium-details--draw-plain-table name)))))

(defun tabularium-details--draw-plain-table (name)
  "Draw the description of table NAME, its foreign keys, and its SQL, here."
  (let* ((plist (tabularium--get-schema name))
         (relation (tabularium-schema-table plist))
         (columns (plist-get plist :columns))
         (rows (and tabularium--db
                    (ignore-errors
                      (caar (tabularium-db-query
                             tabularium--db
                             (format "SELECT COUNT(*) FROM %s"
                                     (tabularium-db-sql-name relation)))))))
         (sql (and tabularium--db
                   (ignore-errors
                     (caar (tabularium-db-query
                            tabularium--db
                            "SELECT sql FROM sqlite_master WHERE name = ?"
                            (list relation))))))
         (fks (delq nil (mapcar (lambda (c)
                                  (let ((fk (tabularium-column-fk c)))
                                    (and fk (cons (plist-get c :name) fk))))
                                columns)))
         (child-keys (ignore-errors (tabularium-child-tables name)))
         (readers (tabularium--derived-dependents name))
         (width (min 24 (apply #'max 8 (mapcar (lambda (c)
                                                 (length (symbol-name (plist-get c :name))))
                                               columns))))
         (lwidth (min 20 (apply #'max 5 (mapcar (lambda (c)
                                                  (string-width (or (plist-get c :label) "")))
                                                columns)))))
    (tabularium--details-begin (format "Table: %s" (tabularium-table-label name)))
    (tabularium--details-section "General")
    (tabularium--details-field "Relation"
                               (format "%s, in %s" relation
                                       (file-name-nondirectory
                                        (or (plist-get plist :file) ""))))
    (when rows
      (tabularium--details-field "Rows" rows))
    (when (plist-get plist :read-only)
      (tabularium--details-field "Access" "read-only"))
    (let ((sort (plist-get plist :default-sort))
          (order (plist-get plist :order-column))
          (arrow (lambda (dir) (if (eq dir 'desc) "↓" "↑"))))
      (tabularium--details-field
       "Sorted by"
       (cond ((consp sort)
              (mapconcat (lambda (k) (format "%s %s" (car k) (funcall arrow (cdr k))))
                         sort ", "))
             ((and order (null sort))
              (mapconcat (lambda (c) (format "%s ↑" c))
                         (append (tabularium--as-list (plist-get plist :order-within))
                                 (list order))
                         ", "))
             (t (format "key %s" (funcall arrow sort)))))
      (when order
        (tabularium--details-field
         "Hand order"
         (let ((within (tabularium--as-list (plist-get plist :order-within))))
           (if within
               (format "by %s, within each %s" order
                       (mapconcat #'symbol-name within ", "))
             (format "by %s" order))))))
    (when-let* ((ordinal (tabularium--schema-ordinal plist)))
      (tabularium--details-field "Ordinal" ordinal))
    (when fks
      (tabularium--details-field
       "Foreign keys"
       (cl-mapcan (lambda (l)
                    (let ((delete (plist-get (cdr l) :on-delete))
                          (scope (tabularium--fk-scope (cdr l))))
                      (cons (format "%s → %s%s" (car l)
                                    (plist-get (cdr l) :schema)
                                    (if delete (format " (on delete %s)" delete) ""))
                            (and scope
                                 (list (format "  scoped by %s"
                                               (mapconcat
                                                (lambda (p)
                                                  (if (eq (car p) (cdr p))
                                                      (symbol-name (car p))
                                                    (format "%s = %s" (car p) (cdr p))))
                                                scope ", ")))))))
                  fks)))
    (when child-keys
      (tabularium--details-field
       "Child keys"
       (mapcar (lambda (d)
                 (format "%s.%s" (car d) (cadr d)))
               child-keys)))
    (when readers
      (tabularium--details-field "Read by" readers))
    (tabularium--details-section (format "Columns (%d)" (length columns)))
    (dolist (c columns)
      (insert (tabularium--details-fit
               (string-trim-right
                (format (format "  %%-%ds  %%-%ds  %%-9s %%s" width lwidth)
                        (plist-get c :name)
                        (tabularium--details-fit (or (plist-get c :label) "") lwidth)
                        (or (plist-get c :type) 'text)
                        (tabularium-details--describe-column-note name c))))
              "\n"))
    (when sql
      (tabularium--details-section "SQL")
      (let ((first t))
        (dolist (line (tabularium-details--sql-definition-lines (format "%s" sql)))
          (dolist (l (tabularium--details-wrap line (if first 2 6)))
            (insert l "\n"))
          (setq first nil))))
    (tabularium--details-end)))

(defun tabularium-table-describe ()
  "Show what the current table is: its columns and foreign keys, or its spec.

A table shows its rows, its key, its foreign keys in each direction, the joins
and pivots that read it, its columns, and the SQL that created it.  A
join shows what it selects, and a pivot what it groups and measures,
each with the SQL it becomes.  Narrower than
`tabularium-database-describe', which is about the file."
  (interactive)
  (let ((name (tabularium--current-table)))
    ;; Selected, so `q' quits it without a trip through `C-x o'.
    (select-window
     (tabularium--fit-popup-width
      (display-buffer (cond ((tabularium-join-p) (tabularium--join-describe name))
                            ((tabularium-pivot-p) (tabularium--pivot-describe name))
                            (t (tabularium-details--describe-plain-table name))))))))

;;; * 5 Provide

(provide 'tabularium-details)

;;; tabularium-details.el ends here
