;;; tabularium-highlight.el --- Highlight rules for Tabularium  -*- lexical-binding: t; -*-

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

;; Highlight rules: conditional formatting of rows, columns, and
;; cells, kept for a session or saved in the schema file.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'seq)
(require 'tabulated-list)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-wizard)
(require 'tabularium-undo)
(require 'tabularium-registry)
(require 'tabularium-import)
(require 'tabularium-edit)
(require 'tabularium-filter)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--id-at-point "tabularium-view")
(declare-function tabularium--view-ordered-visible-columns "tabularium-view")
(declare-function tabularium--view-update-mark-display "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-highlight-mode-map)

;;; * 1 Highlight Faces

;; Highlight palette---ten hues, each available as a background fill
;; and as a foreground (text) color.  Every face is theme-aware: the
;; `dark' and `light' specs are independently tuned so the cell text
;; meets WCAG AAA contrast (>= 7:1) against its theme.  A single fixed
;; color cannot be AAA on both a near-white and a near-black
;; background at once, so the two specs differ deliberately.
;;
;; Background faces: dark theme = deep fill + white text; light theme
;; = pale fill + black text.  Foreground faces: dark theme = light
;; hue on the dark editor background; light theme = deep hue on white.

(defmacro tabularium-highlight--def-bg (name dark-bg light-bg doc)
  "Define background highlight face NAME, documented by DOC.
DARK-BG and LIGHT-BG give the color on each background."
  (declare (indent 1))
  `(defface ,name
     '((((class color) (background dark))
        :background ,dark-bg :extend t)
       (((class color) (background light))
        :background ,light-bg :extend t)
       (t :inherit highlight))
     ,doc
     :group 'tabularium-faces))

(defmacro tabularium-highlight--def-fg (name dark-fg light-fg doc)
  "Define foreground highlight face NAME, documented by DOC.
DARK-FG and LIGHT-FG give the color on each background."
  (declare (indent 1))
  `(defface ,name
     '((((class color) (background dark)) :foreground ,dark-fg)
       (((class color) (background light)) :foreground ,light-fg)
       (t :inherit default))
     ,doc
     :group 'tabularium-faces))

(tabularium-highlight--def-bg tabularium-highlight-bg-red
  "#7a1f1f" "#ffd4d4" "Red background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-orange
  "#7a3d00" "#ffe0bf" "Orange background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-amber
  "#6b4a00" "#ffeab0" "Amber background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-yellow
  "#5c5200" "#fbf3a8" "Yellow background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-green
  "#1f5223" "#c8f0c2" "Green background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-teal
  "#0d4f4a" "#bdeee8" "Teal background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-cyan
  "#0c4a57" "#bfeaf2" "Cyan background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-blue
  "#1a3d70" "#cfddff" "Blue background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-purple
  "#43306b" "#e0d4f7" "Purple background highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-bg tabularium-highlight-bg-magenta
  "#6b1f55" "#fbcdee" "Magenta background highlight face (WCAG AAA, theme-aware).")

(tabularium-highlight--def-fg tabularium-highlight-fg-red
  "#ff9d9d" "#a01010" "Red foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-orange
  "#ffb870" "#9a4a00" "Orange foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-amber
  "#e8c25a" "#7d5700" "Amber foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-yellow
  "#dcd06a" "#6b6000" "Yellow foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-green
  "#86d98a" "#1d6b22" "Green foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-teal
  "#74d6cc" "#0a625b" "Teal foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-cyan
  "#79cfe0" "#0a5c6b" "Cyan foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-blue
  "#9db8ff" "#1a4499" "Blue foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-purple
  "#c5a8f0" "#5a3a96" "Purple foreground highlight face (WCAG AAA, theme-aware).")
(tabularium-highlight--def-fg tabularium-highlight-fg-magenta
  "#f0a0d8" "#8a1f6f" "Magenta foreground highlight face (WCAG AAA, theme-aware).")

(defface tabularium-highlight-style-bold '((t :inherit bold))
  "Bold style highlight face."
  :group 'tabularium-faces)

(defface tabularium-highlight-style-italic '((t :inherit italic))
  "Italic style highlight face."
  :group 'tabularium-faces)

(defface tabularium-highlight-style-underline '((t :inherit underline))
  "Underline style highlight face."
  :group 'tabularium-faces)

(defface tabularium-highlight-style-strike '((t :strike-through t))
  "Strike-through style highlight face."
  :group 'tabularium-faces)

(defcustom tabularium-highlight-faces
  '(("bg: Red"     . tabularium-highlight-bg-red)
    ("bg: Orange"  . tabularium-highlight-bg-orange)
    ("bg: Amber"   . tabularium-highlight-bg-amber)
    ("bg: Yellow"  . tabularium-highlight-bg-yellow)
    ("bg: Green"   . tabularium-highlight-bg-green)
    ("bg: Teal"    . tabularium-highlight-bg-teal)
    ("bg: Cyan"    . tabularium-highlight-bg-cyan)
    ("bg: Blue"    . tabularium-highlight-bg-blue)
    ("bg: Purple"  . tabularium-highlight-bg-purple)
    ("bg: Magenta" . tabularium-highlight-bg-magenta)
    ("fg: Red"     . tabularium-highlight-fg-red)
    ("fg: Orange"  . tabularium-highlight-fg-orange)
    ("fg: Amber"   . tabularium-highlight-fg-amber)
    ("fg: Yellow"  . tabularium-highlight-fg-yellow)
    ("fg: Green"   . tabularium-highlight-fg-green)
    ("fg: Teal"    . tabularium-highlight-fg-teal)
    ("fg: Cyan"    . tabularium-highlight-fg-cyan)
    ("fg: Blue"    . tabularium-highlight-fg-blue)
    ("fg: Purple"  . tabularium-highlight-fg-purple)
    ("fg: Magenta" . tabularium-highlight-fg-magenta)
    ("style: Bold"      . tabularium-highlight-style-bold)
    ("style: Italic"    . tabularium-highlight-style-italic)
    ("style: Underline" . tabularium-highlight-style-underline)
    ("style: Strike"    . tabularium-highlight-style-strike))
  "Palette offered when adding a highlight rule.
An alist mapping a human-readable name (the string shown in the
`completing-read' face prompt of the highlight commands) to a face
symbol.  The defaults are grouped into three independent categories---
\"bg:\" background fills, \"fg:\" foreground text colors, and \"style:\"
attributes---so a cell can carry one of each at once when several
highlight rules stack.  The same ten hues are offered for both the
background and foreground groups.  Every default face is
theme-aware and tuned for WCAG AAA contrast on both dark and light
backgrounds.  Customize this to add faces or reorder the
choices.  The first row is the default."
  :type '(alist :key-type string :value-type face)
  :group 'tabularium-faces)

;;; * 2 Matching Rules

;; Schema-level rules that drive how rows and individual cells are
;; faced in `tabularium-view-mode'.  A rule is a plist:
;;
;;   (:scope row  :test FN :face FACE)
;;   (:scope cell :column FIELD :test FN :face FACE)
;;
;; The :test function receives the row alist (rows) or the cell value
;; followed by the row alist (cells) and returns non-nil on a match.
;; Every rule that matches contributes its face; the faces stack, a
;; later rule over an earlier one.
;;
;; As shorthand, :value LIT replaces :test with an `equal' check; the
;; LIT side is coerced to a string for cell scope.

(defvar tabularium--highlight-rules-cache 'unset
  "Per-refresh memo of `tabularium--highlight-rules', or the symbol `unset'.
The view's print path resolves the active highlight rules once per
refresh and binds this around the row/cell rendering loop, so the
identical rule list is not recomputed once per cell.  When unbound
\(value `unset') `tabularium--highlight-rules' computes fresh every call,
preserving the original behavior for any interactive caller.")

(defun tabularium--highlight-rules ()
  "Return the active highlight rules, or nil.
Memoized for the duration of a view refresh via
`tabularium--highlight-rules-cache'; see `tabularium--compute-highlight-rules'
for the actual computation."
  (if (eq tabularium--highlight-rules-cache 'unset)
      (tabularium--compute-highlight-rules)
    tabularium--highlight-rules-cache))

(defun tabularium--compute-highlight-rules ()
  "Compute the active highlight rules, or nil.
Combines the active schema's `:highlight' rules---minus any saved
rules the user has hidden in this view (see
`tabularium--highlight-suppressed')---with the buffer-local
runtime rules in `tabularium--highlight-runtime-rules'.  Validates
each rule's `:scope', omits malformed rules with a message, and
returns the survivors in evaluation order: saved rules first as
the stable base, runtime rules stacked on top so a freshly
applied highlight takes precedence."
  (let* ((schema-rules
          (plist-get (tabularium--get-schema (tabularium--current-table))
                     :highlight))
         (visible-schema
          (if tabularium--highlight-suppressed
              (cl-remove-if (lambda (r)
                              (member r tabularium--highlight-suppressed))
                            schema-rules)
            schema-rules))
         (raw (append visible-schema tabularium--highlight-runtime-rules)))
    (when raw
      (delq nil
            (mapcar
             (lambda (rule)
               (let ((scope (plist-get rule :scope)))
                 (cond
                  ((memq scope '(row cell column)) rule)
                  (t (message
                      "Tabularium highlight: ignoring a rule with an invalid :scope %S"
                      scope)
                     nil))))
             raw)))))

(defun tabularium-highlight--same-id-p (a b)
  "Return non-nil when the row ids A and B are written alike.
Two integers, or two strings, are compared as they are.  Ids of other
types are compared as text, so that a key read from the database as a
number matches the same key kept in a rule as a string.  The comparison
is made once per row for each id of a rule, and in the common cases it
allocates nothing."
  (or (equal a b)
      (and (not (and (integerp a) (integerp b)))
           (not (and (stringp a) (stringp b)))
           (equal (format "%s" a) (format "%s" b)))))

(defun tabularium-highlight--built-in-matches-p (rule value &optional row-alist)
  "Return non-nil if built-in highlight RULE matches cell VALUE.
ROW-ALIST is the row, which a row rule needs.  The rule's `:built-in'
names its type; every type is data, so a rule round-trips through a
schema file:

  compare     `:op' against `:operand', numerically when both parse
              as numbers and as text otherwise
  regexp      `:regexp' found in VALUE, case-sensitively
  duplicates  VALUE occurs more than once in its column
  unique      VALUE occurs exactly once in its column
  all         always, to paint a whole column
  rows        the row's key is among `:row-ids'"
  (let* ((type (plist-get rule :built-in))
         (str (if value (format "%s" value) ""))
         (blank (string-empty-p (string-trim str))))
    (pcase type
      ('all t)
      ('rows
       (let* ((pk (tabularium--primary-key-name))
              (id (and pk (alist-get pk row-alist))))
         (and id
              (cl-some (lambda (x) (tabularium-highlight--same-id-p x id))
                       (plist-get rule :row-ids)))))
      ('regexp
       (let ((rx (plist-get rule :regexp)))
         (and rx (not blank)
              (let ((case-fold-search nil))
                (string-match-p rx str)))))
      ('duplicates
       (let* ((column (plist-get rule :column))
              (tbl (and tabularium--highlight-dup-cache
                        (gethash column tabularium--highlight-dup-cache))))
         (and tbl (not blank)
              (> (or (gethash str tbl) 0) 1))))
      ('unique
       (let* ((column (plist-get rule :column))
              (tbl (and tabularium--highlight-dup-cache
                        (gethash column tabularium--highlight-dup-cache))))
         (and tbl (not blank)
              (= (or (gethash str tbl) 0) 1))))
      ('compare
       (let* ((op (plist-get rule :op))
              (operand (plist-get rule :operand))
              (operand-str (format "%s" (or operand "")))
              (num-cell (and (not blank)
                             (string-match-p "\\`-?[0-9.]+\\'" str)
                             (string-to-number str)))
              (num-op (and (string-match-p "\\`-?[0-9.]+\\'" operand-str)
                           (string-to-number operand-str)))
              (numeric (and num-cell num-op)))
         (unless blank
           (pcase op
             ("="  (if numeric (= num-cell num-op) (string= str operand-str)))
             ("!=" (if numeric (/= num-cell num-op) (not (string= str operand-str))))
             (">"  (if numeric (> num-cell num-op) (string> str operand-str)))
             ("<"  (if numeric (< num-cell num-op) (string< str operand-str)))
             (">=" (if numeric (>= num-cell num-op)
                     (not (string< str operand-str))))
             ("<=" (if numeric (<= num-cell num-op)
                     (not (string> str operand-str))))
             (_ nil)))))
      (_ nil))))

(defun tabularium-highlight--rule-matches-p (rule value row-alist)
  "Return non-nil if RULE is met by VALUE in ROW-ALIST.
For row-scoped rules VALUE is ignored.  A `:built-in' rule is
dispatched to `tabularium-highlight--built-in-matches-p' (cell
scope only).  The `:value' shorthand is honored for cell rules
only and is compared with `equal' after string-coercion.  A custom
`:test' function is called with VALUE and ROW-ALIST for cell
rules, or just ROW-ALIST for row rules."
  (let ((scope (plist-get rule :scope))
        (built-in (plist-get rule :built-in))
        (test (plist-get rule :test))
        (has-value (plist-member rule :value))
        (lit (plist-get rule :value)))
    (condition-case err
        (cond
         ;; A rule limited to certain rows never applies outside them.
         ;; The row id is always in ROW-ALIST, even when the primary key
         ;; is not a visible column.
         ((and (plist-get rule :rows)
               (not (member (cdr (assq (tabularium--primary-key-name)
                                       row-alist))
                            (plist-get rule :rows))))
          nil)
         ((and built-in (eq scope 'cell))
          (tabularium-highlight--built-in-matches-p rule value row-alist))
         ((and built-in (eq scope 'row) (eq built-in 'rows))
          (tabularium-highlight--built-in-matches-p rule value row-alist))
         ;; A row rule naming a column tests that column's value in the row,
         ;; tinting the whole row when it matches---the row analog of a
         ;; cell rule, and the mirror of a row filter.
         ((and built-in (eq scope 'row) (plist-get rule :column))
          (tabularium-highlight--built-in-matches-p
           rule (cdr (assq (plist-get rule :column) row-alist)) row-alist))
         ((and built-in (eq scope 'row))
          (message
           "Tabularium highlight: :built-in rules are cell-scoped; ignoring")
          nil)
         ((and (not test) has-value (eq scope 'cell))
          (equal (format "%s" (or lit ""))
                 (format "%s" (or value ""))))
         ((and (not test) has-value (eq scope 'row))
          (message
           "Tabularium highlight: ignoring row rule with :value (use :test instead)")
          nil)
         ((functionp test)
          (if (eq scope 'cell)
              (funcall test value row-alist)
            (funcall test row-alist)))
         (t nil))
      (error
       (message "Tabularium highlight: rule error (%s); skipping"
                (error-message-string err))
       nil))))

(defun tabularium--highlight-row-face (row-alist)
  "Return the faces to apply to ROW-ALIST per row-scoped highlight rules.
Every row-scoped rule that matches contributes its `:face'; the
faces are stacked into a list, so several rules can decorate the
same row at once---for example one rule adding `bold' and another
a background color.

The list is ordered highest-numbered rule first.  Emacs resolves a
face list left to right, so the most recently added rule wins any
attribute the rules disagree on, and earlier rules still supply the
attributes it leaves unset.  Returns a single face symbol when
exactly one rule matches, a list when several do, or nil when none
do."
  (let ((faces '()))
    (dolist (rule (tabularium--highlight-rules))
      (when (and (eq (plist-get rule :scope) 'row)
                 (tabularium-highlight--rule-matches-p rule nil row-alist))
        ;; `push' leaves the newest rule at the head, which is the
        ;; priority end of a face list---so no reversal here.
        (push (plist-get rule :face) faces)))
    (cond ((null faces) nil)
          ((null (cdr faces)) (car faces))
          (t faces))))

(defvar-local tabularium--highlight-column-faces nil
  "Alist of (COLUMN . PAIRS) for column rules that matched this refresh.
Each PAIR is (INDEX . FACE), INDEX being the rule's position in the
rule list, so the cell-face path can order column rules against cell
rules by rule number.  A column-scoped rule considers every column, so
which columns it tints is known only once the rows have been fetched.
Recomputed each refresh by `tabularium--view-refresh'; the cell-face
path then does a lookup.")

(defun tabularium-highlight--column-rule-matches-p (rule column rows
                                                         visible-columns
                                                         display-offset)
  "Return non-nil if RULE matches column COLUMN over ROWS.
VISIBLE-COLUMNS and DISPLAY-OFFSET place the column in the view.
A column rule carries no column of its own---it is offered every column
and tints the ones that match---so COLUMN is supplied here and folded
into the rule, which also gives the duplicate and unique tests the
column they count values in.  Rows are limited to those named by the
rule's `:rows', when it has any.  A rule carrying `:columns' tints only
those columns, so COLUMN outside that set never matches."
  (let* ((cols (plist-get rule :columns))
         (idx (cl-position column visible-columns
                           :key (lambda (f) (plist-get f :name))))
         (ids (plist-get rule :rows))
         (probe (plist-put (copy-sequence rule) :column column)))
    (when (and idx (or (null cols) (memq column cols)))
      (cl-some
       (lambda (r)
         (and (or (null ids) (member (car r) ids))
              ;; No type that a column rule can have reads the row.
              (tabularium-highlight--built-in-matches-p
               probe (nth (+ display-offset idx) r))))
       rows))))

(defun tabularium--highlight-column-face-alist (rules rows visible-columns
                                                      display-offset)
  "Return an alist of (COLUMN . PAIRS) for the column RULES matching ROWS.
VISIBLE-COLUMNS and DISPLAY-OFFSET place each column in the view.
Each PAIR is (INDEX . FACE), where INDEX is the rule's position in
RULES.  The index travels with the face so `tabularium--highlight-cell-face'
can order column and cell rules against each other by rule number
rather than by which of the two lists it happened to read first."
  (let ((out '())
        (idx -1))
    (dolist (rule rules)
      (setq idx (1+ idx))
      (when (eq (plist-get rule :scope) 'column)
        (dolist (f visible-columns)
          (let ((column (plist-get f :name)))
            (when (tabularium-highlight--column-rule-matches-p
                   rule column rows visible-columns display-offset)
              (push (cons idx (plist-get rule :face))
                    (alist-get column out)))))))
    out))

(defun tabularium--highlight-row-pairs (row-alist)
  "Return a pair (INDEX . FACE) for each row rule that matches ROW-ALIST.
INDEX is the position of the rule among `tabularium--highlight-rules'.
The pairs are in descending order of INDEX.  A row is judged against the
row rules once, here, and the result serves every cell of the row."
  (let ((pairs '())
        (idx -1))
    (when row-alist
      (dolist (rule (tabularium--highlight-rules))
        (setq idx (1+ idx))
        (when (and (eq (plist-get rule :scope) 'row)
                   (tabularium-highlight--rule-matches-p rule nil row-alist))
          (push (cons idx (plist-get rule :face)) pairs))))
    pairs))

(defun tabularium--highlight-cell-face (column-name value row-alist
                                                    &optional row-pairs)
  "Return the merged faces for COLUMN-NAME's VALUE in ROW-ALIST.
COLUMN-NAME is a symbol matching a rule's `:column', and ROW-ALIST is the
row being rendered.  Every rule that reaches this cell contributes its
`:face'---cell rules on this column, column rules that tinted this
column, and row rules that matched this row---so highlight rules
compose: bold from one, italic from a second, a background from a
third.

All three scopes are merged here, and ordered highest-numbered rule
first.  Emacs resolves a face list left to right, so the most recently
added rule wins any attribute the rules disagree on, and earlier rules
still supply the attributes it leaves unset.  Merging the scopes rather
than layering them is what makes that true at the intersections: a row
face drawn separately over the line could not be outranked by a newer
column rule, because paint order rather than rule order would decide
the result.

ROW-PAIRS, when given, is what `tabularium--highlight-row-pairs' returned
for ROW-ALIST, or the symbol `none' when it returned nil; the row rules
are then not judged again for this cell.

Return a single face when one rule matches, a list when several do, or
nil when none do."
  (let ((pairs (cond ((eq row-pairs 'none) nil)
                     (row-pairs row-pairs)
                     (t (tabularium--highlight-row-pairs row-alist))))
        (idx -1))
    (dolist (rule (tabularium--highlight-rules))
      (setq idx (1+ idx))
      (when (and (eq (plist-get rule :scope) 'cell)
                 (memq (plist-get rule :column) (list column-name '*))
                 (tabularium-highlight--rule-matches-p rule value row-alist))
        (push (cons idx (plist-get rule :face)) pairs)))
    ;; Column rules tint every cell of the columns they matched, each
    ;; face carrying the index of its rule.  Sorted as a new list,
    ;; since the pairs are shared.
    (let* ((sorted (sort (append pairs
                                 (alist-get column-name
                                            tabularium--highlight-column-faces)
                                 nil)
                         (lambda (a b) (> (car a) (car b)))))
           (faces (mapcar #'cdr sorted)))
      (when (and sorted tabularium--highlight-newest)
        (setq tabularium--highlight-newest
              (max tabularium--highlight-newest (caar sorted))))
      (cond ((null faces) nil)
            ((null (cdr faces)) (car faces))
            (t faces)))))

(defun tabularium--view-update-highlight-display ()
  "Apply row-scoped highlight faces across each matched row.
Reads `tabularium--highlight-row-faces' (populated by
`tabularium--view-refresh').

The face is added as a text property rather than an overlay, and
appended rather than prepended, so it sits *behind* whatever face the
cells already carry.  This is what lets rule order decide the result:
an overlay wins over a text property unconditionally, so a row face
drawn as an overlay would always beat a column rule on the cell where
the two met, however much newer the column rule was.  The cells
themselves already carry the fully merged face---row, cell, and column
rules sorted by rule number, see `tabularium--highlight-cell-face'---so
appending here only tints what the cells do not cover, which is the
padding between columns."
  (when (and tabularium--highlight-row-faces
             (> (hash-table-count tabularium--highlight-row-faces) 0))
    (with-silent-modifications
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((id (tabulated-list-get-id))
                      (face (gethash id tabularium--highlight-row-faces)))
            (tabularium--append-face (line-beginning-position)
                                     (line-end-position)
                                     face))
          (forward-line 1))))))

(defun tabularium--highlight-row-alist (row visible-columns display-offset)
  "Build a column-name → value alist for ROW.
ROW is a database result row, VISIBLE-COLUMNS is the ordered column
list used to build the SELECT, and DISPLAY-OFFSET is 0 when the
primary key is among them or 1 when it was prepended.  Used by the
CF predicates so user functions can refer to columns by symbol.
The primary-key column is always included, even when it is not a
visible column, so row-scoped rules can match on the row id."
  (let* ((values (nthcdr display-offset row))
         (alist (cl-mapcar (lambda (f v) (cons (plist-get f :name) v))
                           visible-columns values)))
    ;; When the primary key was prepended (offset 1) it is not in
    ;; VISIBLE-COLUMNS; add it so row-id rules can see it.
    (if (and (= display-offset 1) row)
        (cons (cons (tabularium--primary-key-name) (car row)) alist)
      alist)))

;;; * 3 Adding, Removing, and Saving Rules

;;; ** 3.1 Rule State

(defun tabularium-highlight--schema-rules ()
  "Return the active schema's saved `:highlight' rule list."
  (plist-get (tabularium--get-schema (tabularium--current-table))
             :highlight))

(defun tabularium-highlight--set-schema-rules (rules)
  "Replace the active schema's saved `:highlight' rules with RULES.
Updates only the in-memory schema; the schema file is rewritten
only by `tabularium-view-highlight-save' and
`tabularium-view-highlight-expunge'."
  (let ((schema (assoc (tabularium--current-table) tabularium-schemata)))
    (when schema
      (setf (cdr schema)
            (plist-put (cdr schema) :highlight rules)))))

(defun tabularium--highlight-restore-state (runtime schema-rules suppressed)
  "Restore the highlight rule state to RUNTIME, SCHEMA-RULES, SUPPRESSED.
RUNTIME becomes the buffer-local runtime stack; SCHEMA-RULES
becomes the in-memory schema `:highlight' list; SUPPRESSED becomes
the buffer-local list of hidden saved rules.  Used by the undo
system to revert a highlight rule-set change."
  (setq tabularium--highlight-runtime-rules (copy-sequence runtime))
  (setq tabularium--highlight-suppressed (copy-sequence suppressed))
  (tabularium-highlight--set-schema-rules (copy-sequence schema-rules))
  (tabularium-highlight--sync))

(defmacro tabularium-highlight--with-undo (&rest body)
  "Run BODY, recording the highlight rule-state change for undo.
Snapshots the runtime stack, the schema `:highlight' list, and the
buffer-local suppressed-rule list before and after BODY; if any
changed, pushes a `highlight' undo operation.  BODY is responsible
for the mutation itself and for refreshing the view."
  (declare (indent 0) (debug t))
  `(let ((tabularium--hl-before-runtime
          (copy-sequence tabularium--highlight-runtime-rules))
         (tabularium--hl-before-schema
          (copy-sequence (tabularium-highlight--schema-rules)))
         (tabularium--hl-before-suppressed
          (copy-sequence tabularium--highlight-suppressed)))
     (prog1 (progn ,@body)
       (let ((after-runtime
              (copy-sequence tabularium--highlight-runtime-rules))
             (after-schema
              (copy-sequence (tabularium-highlight--schema-rules)))
             (after-suppressed
              (copy-sequence tabularium--highlight-suppressed)))
         (unless (and (equal tabularium--hl-before-runtime after-runtime)
                      (equal tabularium--hl-before-schema after-schema)
                      (equal tabularium--hl-before-suppressed
                             after-suppressed))
           (tabularium--undo-push
            (list :type 'highlight
                  :before-runtime tabularium--hl-before-runtime
                  :after-runtime after-runtime
                  :before-schema tabularium--hl-before-schema
                  :after-schema after-schema
                  :before-suppressed tabularium--hl-before-suppressed
                  :after-suppressed after-suppressed))
           (tabularium-highlight--sync))))))

;;; ** 3.2 Reading Rules

(defvar tabularium-highlight--rule-rows nil
  "Row ids a column-scoped highlight rule should be judged over.
Bound by `tabularium-view-highlight-add' and folded into the rule by
`tabularium-highlight--add-rules'; nil means every row.")

(defvar tabularium-highlight--rule-scope 'cell
  "Scope given to rules built by the typed highlight commands.
`cell' tints the matching cells, `row' tints the whole row when the
tested column matches.  Bound by `tabularium-view-highlight-add'; the
commands default to cell scope when called directly.")

(defun tabularium--highlight-read-face ()
  "Prompt for a highlight face from `tabularium-highlight-faces'.
Returns the chosen face symbol."
  (let* ((names (mapcar #'car tabularium-highlight-faces))
         (choice (completing-read
                  (format "Highlight face [%s]: " (car names))
                  names nil t nil nil (car names))))
    (cdr (assoc choice tabularium-highlight-faces))))

(defun tabularium-highlight--read-columns (&optional types prompt)
  "Prompt for the columns a new highlight rule should target.
Uses a `completing-read-multiple' column selector with the
`<<ALL>>' sentinel---the same selector the filter and mark
commands use---so a rule can target one column, several, or every
applicable column.

With TYPES nil every visible column is offered (computed columns
included, since highlight rules can target them).  When TYPES is a
list of column-type symbols, only columns of those types are
offered---used by the numeric/comparison rule, which is
meaningless on, say, a free-text column.  PROMPT overrides the
minibuffer prompt.  Returns a list of column-name symbols.

Signals a `user-error' when no column qualifies."
  (let* ((all-columns (tabularium--view-ordered-visible-columns))
         (eligible (if types
                       (cl-remove-if-not
                        (lambda (f) (memq (plist-get f :type) types))
                        all-columns)
                     all-columns))
         (names (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                        eligible)))
    (unless names
      (user-error "No %scolumns to highlight"
                  (if types "applicable " "")))
    (let* ((selected (tabularium--complete-columns
                      (or prompt
                          "Highlight columns [<<ALL>>, or comma-separated]: ")
                      (cons "<<ALL>>" names) nil t nil nil "<<ALL>>"))
           (syms (if (or (null selected) (member "<<ALL>>" selected))
                     (mapcar (lambda (f) (plist-get f :name)) eligible)
                   (mapcar #'intern selected))))
      (or syms (user-error "No columns to highlight")))))

;;; ** 3.3 Descriptions of Rules

(defun tabularium-highlight--scope-wrap (rule column)
  "Wrap RULE's target in the braces that mark its scope, with rows prefixed.
For a column rule the brace names the eligible columns (`*' meaning
every column, or the chosen subset); for a row or value rule it names
COLUMN.  A leading \"[…]\" shows the rows the rule is judged over, when
narrowed to a subset."
  (let* ((rows (plist-get rule :rows))
         (inner (if (eq (plist-get rule :scope) 'column)
                    (tabularium--format-column-names
                     (mapcar #'tabularium--column-label (plist-get rule :columns)))
                  (tabularium--column-label column)))
         (body (format "{%s}" inner)))
    (if rows
        (format "[%s]%s" (tabularium--format-rows rows) body)
      body)))

(defun tabularium-highlight--scope-tag (rule)
  "Return a short word for what RULE tints: rows, a column, or values."
  (pcase (plist-get rule :scope)
    ('row "row")
    ('column "col")
    (_ "value")))

(defun tabularium-highlight--describe-rule (rule)
  "Return a short human-readable description of a highlight RULE.
Built-in rule types are rendered with logical/operator notation
rather than prose: `≈' for regexp match and `∈ dups' for
membership in the set of duplicated values, matching the
AND/OR/NOT operator style used by the filter stack."
  (let ((column (plist-get rule :column))
        (built-in (plist-get rule :built-in)))
    (pcase built-in
      ('compare (format "%s %s %s" (tabularium-highlight--scope-wrap rule column)
                        (plist-get rule :op)
                        (plist-get rule :operand)))
      ('regexp (format "%s ≈ /%s/" (tabularium-highlight--scope-wrap rule column)
                       (plist-get rule :regexp)))
      ('duplicates (format "%s ∈ dups"
                           (tabularium-highlight--scope-wrap rule column)))
      ('unique (format "%s ∉ dups"
                       (tabularium-highlight--scope-wrap rule column)))
      ('all (format "{%s}" (tabularium--column-label column)))
      ('rows (format "[%s]"
                     (tabularium--format-rows (plist-get rule :row-ids))))
      (_ (if (plist-member rule :value)
             (format "%s = %s" (tabularium-highlight--scope-wrap rule column)
                     (plist-get rule :value))
           (format "%s (custom)"
                   (tabularium-highlight--scope-wrap rule column)))))))

(defun tabularium-highlight--all-rules ()
  "Return all highlight rules as a numbered list, in evaluation order.
Each element is a plist (:n N :rule RULE :saved BOOL).  Saved
schema rules come first---they are the stable, persisted base and
keep their order across sessions---then the runtime rules added
this session; numbering is 1-based and continuous across both
groups, so the number reflects the stacking hierarchy.

Saved rules that have been hidden in this view (see
`tabularium--highlight-suppressed') are omitted---they no longer
take effect and so are not part of the active set."
  (let ((n 0) (out '()))
    (dolist (r (tabularium-highlight--schema-rules))
      (unless (member r tabularium--highlight-suppressed)
        (cl-incf n)
        (push (list :n n :rule r :saved t) out)))
    (dolist (r tabularium--highlight-runtime-rules)
      (cl-incf n)
      (push (list :n n :rule r :saved nil) out))
    (nreverse out)))

(defun tabularium-highlight--face-label (face)
  "Return a display label for FACE, rendered in FACE itself.
Uses the palette name from `tabularium-highlight-faces' (for example
\"bg: Red\") so the label states which attribute the rule sets, and
propertizes it with FACE so the effect is visible directly."
  (if (null face)
      ""
    (let ((name (or (car (rassq face tabularium-highlight-faces))
                    (symbol-name face))))
      (propertize name 'face face))))

(defun tabularium-highlight--row-label (row)
  "Return the `completing-read' label for a numbered rule ROW.
Includes a swatch of the rule's own face, so the list shows which rule
produces which formatting."
  (let* ((rule (plist-get row :rule))
         (swatch (tabularium-highlight--face-label (plist-get rule :face))))
    (format "%d. %s%s%s%s"
            (plist-get row :n)
            (format "%s  " (tabularium-highlight--scope-tag rule))
            (if (string-empty-p swatch) "" (concat swatch "  "))
            (tabularium-highlight--describe-rule rule)
            (if (plist-get row :saved) "  [saved]" "  [unsaved]"))))

;;; ** 3.4 Highlight Commands

(defun tabularium-highlight--collapse-rules (rules)
  "Collapse RULES that cover every visible column into a single rule.
Choosing `<<ALL>>' columns otherwise yields one rule per column, which
buries the rule list.  When cell rules differ only by `:column' and
together cover every visible column, they become one rule whose
`:column' is the symbol `*', displayed as \"{*}\"."
  (if (or (null (cdr rules))
          ;; Only cell rules collapse: `*' has no meaning for a row
          ;; rule or a column rule, and duplicate and unique rules
          ;; each count in their own column.
          (not (eq (plist-get (car rules) :scope) 'cell))
          (memq (plist-get (car rules) :built-in) '(duplicates unique)))
      rules
    (let* ((visible (mapcar (lambda (f) (plist-get f :name))
                            (tabularium--view-ordered-visible-columns)))
           (columns (mapcar (lambda (r) (plist-get r :column)) rules))
           ;; Everything but :column is compared, so rules differing in
           ;; their row restriction are never merged.
           (rest (lambda (r) (let ((c (copy-sequence r)))
                               (cl-remf c :column) c)))
           (same (cl-every (lambda (r) (equal (funcall rest r)
                                              (funcall rest (car rules))))
                           rules)))
      (if (and same visible
               (cl-every (lambda (f) (memq f columns)) visible))
          (list (plist-put (copy-sequence (car rules)) :column '*))
        rules))))

(defun tabularium-highlight--add-rules (rules)
  "Append RULES to the runtime highlight stack and refresh the view.
RULES is a list of rule plists.  They go on the end, which is the top
of the stack: `tabularium--highlight-cell-face' collects faces in evaluation
order and the last match ends up first in the face list, so the newest
rule overrides the ones beneath it.  The change is recorded for undo."
  (setq rules (tabularium-highlight--collapse-rules rules))
  (tabularium-highlight--with-undo
    (setq tabularium--highlight-runtime-rules
          (append tabularium--highlight-runtime-rules
                  (mapcar
                   (lambda (rule)
                     ;; A column rule carries the rows it is judged over.
                     (if (and tabularium-highlight--rule-rows
                              (eq (plist-get rule :scope) 'column))
                         (plist-put (copy-sequence rule)
                                    :rows tabularium-highlight--rule-rows)
                       rule))
                   rules))))
  (revert-buffer)
  (if (cl-some (lambda (r) (eq (plist-get r :scope) 'column)) rules)
      ;; A column rule is offered every column and tints those that
      ;; matched, which the refresh above has judged, so report the
      ;; matches.
      (let ((hit (length tabularium--highlight-column-faces)))
        (message "Highlight added: %d column%s matched"
                 hit (if (= 1 hit) "" "s")))
    (message "Highlight added: %s%s"
             (tabularium-highlight--describe-rule (car rules))
             (if (> (length rules) 1)
                 (format " (and %d more columns)" (1- (length rules)))
               ""))))

;;;###autoload (autoload 'tabularium-view-highlight-add "tabularium" nil t)
(defun tabularium-view-highlight-add ()
  "Add a highlight rule, asking the shared questions of a new rule.
Asks for the rule type and its operand, then the target (rows, columns,
or values), then the set to search, then the row range, then the
face---see `tabularium--read-rule'.  The target decides what a match tints: the
whole row, the whole column, or just the matching cells.

A column rule considers its eligible columns---every column by default,
or a chosen subset---and tints the ones that match, judged over the rows
named earlier; it is the transpose of a column filter."
  (interactive)
  (let* ((spec (tabularium--read-rule 'highlight))
         (target (plist-get spec :target))
         (face (plist-get spec :face))
         (op (plist-get spec :op))
         (value (plist-get spec :value))
         (built-in (pcase (plist-get spec :rule-type)
                     ("substring" 'regexp)
                     ("regexp" 'regexp)
                     ("unique" 'unique)
                     ("duplicates" 'duplicates)
                     (_ 'compare)))
         (base (pcase (plist-get spec :rule-type)
                 ("substring" (list :built-in 'regexp
                                    :regexp (regexp-quote (or value ""))))
                 ("regexp" (list :built-in 'regexp :regexp value))
                 ("unique" (list :built-in 'unique))
                 ("duplicates" (list :built-in 'duplicates))
                 (_ (list :built-in built-in
                          :op (pcase op
                                ('before "<") ('after ">") ('between "=")
                                ((pred symbolp) (symbol-name op))
                                (_ op))
                          :operand value)))))
    (cond
     ((equal target "columns")
      (tabularium-highlight--add-rules
       (list (append (list :scope 'column :face face) base
                     (when (plist-get spec :rows)
                       (list :rows (plist-get spec :rows)))
                     (when (plist-get spec :columns)
                       (list :columns (plist-get spec :columns)))))))
     (t
      (let ((scope (if (equal target "rows") 'row 'cell))
            ;; Row and value rules alike apply only within these rows.
            (rows (plist-get spec :rows)))
        (tabularium-highlight--add-rules
         (mapcar (lambda (name)
                   (append (list :scope scope :column (intern name) :face face)
                           base
                           (when rows (list :rows rows))))
                 (plist-get spec :columns))))))))

;;;###autoload (autoload 'tabularium-view-highlight-numeric "tabularium" nil t)
(defun tabularium-view-highlight-numeric (columns op operand face)
  "Add a numeric/comparison highlight rule for COLUMNS.
COLUMNS is a list of column-name symbols; OP is one of the comparison
strings (>, <, >=, <=, =, !=); OPERAND is the literal compared
against; FACE is the face to apply.  Cells in each column whose
value satisfies the comparison are highlighted.

Numeric comparison is used when both the cell and the operand
parse as numbers, string comparison otherwise.  Because ISO
date/time strings (\"YYYY-MM-DD\", \"HH:MM\", \"YYYY-MM-DD HH:MM\")
order chronologically as text, the same rule expresses
\"later/earlier than\" for date, time, and datetime columns---so
those columns are offered alongside the numeric ones.

Interactively only columns where a comparison is meaningful---
integer, number, date, time, and datetime---are offered in the
`completing-read-multiple' selector.  The rule is added to the
buffer-local runtime stack; use `tabularium-view-highlight-save'
to persist it."
  (interactive
   (let* ((op (completing-read "Operator: "
                               '(">" "<" ">=" "<=" "=" "!=") nil t))
          (operand (read-string (format "Highlight where value %s: " op))))
     (list (tabularium-highlight--read-columns
            '(integer number date time datetime)
            "Highlight columns [<<ALL>> numeric/date, or list]: ")
           op operand
           (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'compare
                   :op op :operand operand :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-unique "tabularium" nil t)
(defun tabularium-view-highlight-unique (columns face)
  "Highlight cells whose value occurs exactly once in their column.
COLUMNS is a list of column-name symbols; FACE is the face to apply.  The
complement of `tabularium-view-highlight-duplicates', for spotting the
values that stand alone in the current view.

Interactively the columns are chosen with a `completing-read-multiple'
selector (the `<<ALL>>' sentinel means every visible column).  The
rule is added to the runtime stack; persist with
`tabularium-view-highlight-save'."
  (interactive
   (let ((columns (tabularium-highlight--read-columns)))
     (list columns (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'unique :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-duplicates "tabularium" nil t)
(defun tabularium-view-highlight-duplicates (columns face)
  "Highlight cells whose value is duplicated within their column.
COLUMNS is a list of column-name symbols; FACE is the face to apply.
A cell matches when its value occurs more than once in the same
column of the current view.

Interactively the columns are chosen with a `completing-read-multiple'
selector (the `<<ALL>>' sentinel means every visible column).  The
rule is added to the runtime stack; persist with
`tabularium-view-highlight-save'."
  (interactive
   (list (tabularium-highlight--read-columns)
         (tabularium--highlight-read-face)))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'duplicates
                   :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-regexp "tabularium" nil t)
(defun tabularium-view-highlight-regexp (columns regexp face)
  "Highlight cells in COLUMNS whose text matches REGEXP.
COLUMNS is a list of column-name symbols; REGEXP is an Emacs regexp,
matched case-sensitively; FACE is the face to apply.

Interactively the columns are chosen with a `completing-read-multiple'
selector (the `<<ALL>>' sentinel means every visible column).  The
rule is added to the runtime stack; persist with
`tabularium-view-highlight-save'."
  (interactive
   (let ((regexp (read-regexp "Highlight cells matching regexp: ")))
     (when (string-empty-p regexp)
       (user-error "Empty regexp"))
     (list (tabularium-highlight--read-columns) regexp
           (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'regexp
                   :regexp regexp :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-substring "tabularium" nil t)
(defun tabularium-view-highlight-substring (columns value face)
  "Highlight cells in COLUMNS containing the literal text VALUE.
COLUMNS is a list of column-name symbols; FACE is the face to apply.
The text is matched literally (it is regexp-quoted), case-sensitively;
use `tabularium-view-highlight-regexp' for pattern matching.  The
highlight counterpart of `tabularium-view-filter-substring'.

Interactively the columns are chosen with a `completing-read-multiple'
selector (the `<<ALL>>' sentinel means every visible column)."
  (interactive
   (let ((value (read-string "Highlight cells containing: ")))
     (when (string-empty-p value)
       (user-error "Empty text"))
     (list (tabularium-highlight--read-columns) value
           (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'regexp
                   :regexp (regexp-quote value) :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-exact "tabularium" nil t)
(defun tabularium-view-highlight-exact (columns value face)
  "Highlight cells in COLUMNS whose value is exactly VALUE.
COLUMNS is a list of column-name symbols; FACE is the face to apply.
The highlight counterpart of `tabularium-view-filter-exact'.

Interactively the columns are chosen with a `completing-read-multiple'
selector (the `<<ALL>>' sentinel means every visible column)."
  (interactive
   (let ((value (read-string "Highlight cells equal to: ")))
     (list (tabularium-highlight--read-columns) value
           (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'compare
                   :op "=" :operand value :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-datetime "tabularium" nil t)
(defun tabularium-view-highlight-datetime (columns op operand face)
  "Highlight cells in COLUMNS by a chronological comparison.
COLUMNS is a list of column-name symbols; OP is one of the comparison
strings (\"<\", \">\", \"=\"); OPERAND is the ISO date/time compared
against; FACE is the face to apply.

One command covers date, time, and datetime columns, since ISO strings
order chronologically as text.  Interactively the comparison and its
operand are read first, in any format of the visible date/time columns,
and then the columns that the operand's format suits.  The highlight
counterpart of `tabularium-view-filter-datetime'; a `range' is
expressed there rather than here, as a highlight rule tests one
comparison at a time."
  (interactive
   (let* ((types (tabularium--datetime-types
                  (tabularium--view-ordered-visible-columns)))
          (_ (unless types
               (user-error "No date, time, or datetime columns to highlight")))
          (op-name (completing-read "Comparison: "
                                    '("before" "after" "exact") nil t))
          (op (pcase op-name ("before" "<") ("after" ">") (_ "=")))
          (operand (tabularium--read-datetime-operand
                    (format "Highlight %s" op-name) types)))
     (list (tabularium-highlight--read-columns
            (tabularium--datetime-compatible-types (cdr operand))
            "Highlight columns [<<ALL>> date/time, or list]: ")
           op (car operand) (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (column)
             (list :scope tabularium-highlight--rule-scope :column column :built-in 'compare
                   :op op :operand operand :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-rows "tabularium" nil t)
(defun tabularium-view-highlight-rows (face)
  "Quick-highlight the marked rows, or the row at point if none are marked.
Prompts only for FACE.  Adds a row-scoped `rows' rule pinned to
those row ids---it appears in the highlight rule list like any
other rule and can be removed or saved there.  A fast way to flag
a handful of rows without composing a full rule."
  (interactive (list (tabularium--highlight-read-face)))
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let* ((from-marks (and tabularium--marked-rows t))
         (ids (or tabularium--marked-rows
                  (when-let* ((id (tabularium--id-at-point)))
                    (list id)))))
    (unless ids
      (user-error "No marked rows and no row at point"))
    (tabularium-highlight--add-rules
     (list (list :scope 'row :built-in 'rows
                 :row-ids (copy-sequence ids) :face face)))
    (when from-marks
      (setq tabularium--marked-rows nil)
      (tabularium--view-update-mark-display))))

;;;###autoload (autoload 'tabularium-view-highlight-column "tabularium" nil t)
(defun tabularium-view-highlight-column (face)
  "Quick-highlight every cell of the column at point.
Prompts only for FACE.  Adds a cell-scoped `all' rule for the
column under point---it appears in the highlight rule list like
any other rule.  A fast way to tint a whole column."
  (interactive (list (tabularium--highlight-read-face)))
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let ((col (tabularium--column-name-at-point)))
    (unless col
      (user-error "No column at point"))
    (tabularium-highlight--add-rules
     (list (list :scope 'cell :built-in 'all :column col :face face)))))

;;;###autoload (autoload 'tabularium-view-highlight-columns "tabularium" nil t)
(defun tabularium-view-highlight-columns (columns face)
  "Quick-highlight every cell of one or more chosen columns.
Prompts for COLUMNS with the `<<ALL>>' / comma-separated selector,
then for FACE.  Adds one cell-scoped `all' rule per column; each
appears in the highlight rule list."
  (interactive
   (let ((columns (tabularium-highlight--read-columns)))
     (list columns (tabularium--highlight-read-face))))
  (tabularium-highlight--add-rules
   (mapcar (lambda (col)
             (list :scope 'cell :built-in 'all :column col :face face))
           columns)))

;;;###autoload (autoload 'tabularium-view-highlight-remove "tabularium" nil t)
(defun tabularium-view-highlight-remove (target)
  "Remove highlight rules from the current view.
TARGET is a rule from `tabularium-highlight--all-rules', `all' for
every rule, or `unsaved' for every rule not saved.  Interactively,
every rule is offered, with <<ALL>> and <<UNSAVED>>.  The default is
the newest rule that tints the row at point, so that a highlight is
stripped from it one rule at a time, or <<ALL>> when no rule tints it.
A saved rule is only hidden in this view and returns when the database
is reopened; `tabularium-view-highlight-expunge' removes saved rules
from the schema file.  Undoable."
  (interactive
   (let* ((rows (tabularium-highlight--all-rules))
          (row-alist (mapcar (lambda (e)
                               (cons (tabularium-highlight--row-label e)
                                     e))
                             rows))
          (newest (when-let* ((id (tabulated-list-get-id))
                              (table tabularium--highlight-row-newest)
                              (rule (gethash id table)))
                    (car (cl-find-if (lambda (pair)
                                       (eq (plist-get (cdr pair) :rule) rule))
                                     row-alist))))
          (default (or newest "<<ALL>>"))
          (candidates (append '("<<ALL>>" "<<UNSAVED>>")
                              (mapcar #'car row-alist)))
          (choice (completing-read
                   (format "Remove highlight [%s]: "
                           (truncate-string-to-width
                            (substring-no-properties default) 48 nil nil "…"))
                   (tabularium--mark-sentinels candidates) nil t nil nil default)))
     (list (cond ((equal choice "<<ALL>>") 'all)
                 ((equal choice "<<UNSAVED>>") 'unsaved)
                 (t (cdr (assoc choice row-alist)))))))
  (cond
   ((eq target 'all)
    (let* ((rows (tabularium-highlight--all-rules))
           (n (length rows)))
      (if (zerop n)
          (message "No highlight rules to remove")
        (tabularium-highlight--with-undo
          (setq tabularium--highlight-runtime-rules nil)
          ;; The schema is untouched, so that a reload brings them back.
          (dolist (e rows)
            (when (plist-get e :saved)
              (cl-pushnew (plist-get e :rule)
                          tabularium--highlight-suppressed
                          :test #'equal))))
        (revert-buffer)
        (message "Removed %d highlight rule%s (schema file unchanged)"
                 n (if (= n 1) "" "s")))))
   ((eq target 'unsaved)
    (if (null tabularium--highlight-runtime-rules)
        (message "No unsaved highlight rules to remove")
      (let ((n (length tabularium--highlight-runtime-rules)))
        (tabularium-highlight--with-undo
          (setq tabularium--highlight-runtime-rules nil))
        (revert-buffer)
        (message "Removed %d unsaved highlight rule%s (schema file unchanged)"
                 n (if (= n 1) "" "s")))))
   ((null target)
    (message "No highlight rule selected"))
   (t
    (let ((rule (plist-get target :rule))
          (saved (plist-get target :saved)))
      (tabularium-highlight--with-undo
        (if saved
            (cl-pushnew rule tabularium--highlight-suppressed
                        :test #'equal)
          (setq tabularium--highlight-runtime-rules
                (delq rule tabularium--highlight-runtime-rules))))
      (revert-buffer)
      (message "Removed 1 highlight rule (schema file unchanged)")))))

;;; ** 3.5 Saving Rules

;;;###autoload (autoload 'tabularium-view-highlight-expunge "tabularium" nil t)
(defun tabularium-view-highlight-expunge ()
  "Expunge the saved highlight rules from the schema file.
Removes the `:highlight' property from the active schema and
writes the schema file, permanently discarding every saved
highlight rule.  Runtime rules added this session are not touched
\(use `tabularium-view-highlight-remove' for those).  Prompts for
confirmation, since this rewrites the schema file."
  (interactive)
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (existing (and plist (plist-get plist :highlight))))
    (unless schema
      (user-error "The current table has no schema"))
    (if (null existing)
        (message "No saved highlight rules to expunge")
      (when (yes-or-no-p
             (format "Expunge %d saved highlight rule%s from the schema? "
                     (length existing)
                     (if (= 1 (length existing)) "" "s")))
        (let ((n (length existing)))
          (setq plist (plist-put plist :highlight nil))
          (setf (cdr schema) plist)
          (tabularium--save-schema-to-file schema-name)
          (revert-buffer)
          (tabularium-highlight--sync)
          (message
           "Expunged %d highlight rule%s (schema file %s updated)"
           n (if (= n 1) "" "s")
           (file-name-nondirectory
            (tabularium--registry-schema-file-for-db
             (plist-get plist :file)))))))))

(defun tabularium-highlight--write-schema (rules)
  "Write RULES as the active schema's `:highlight' and save the file."
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata)))
    (unless schema
      (user-error "The current table has no schema"))
    (setf (cdr schema)
          (plist-put (cdr schema) :highlight rules))
    (tabularium--save-schema-to-file schema-name)))

;;;###autoload (autoload 'tabularium-view-highlight-save "tabularium" nil t)
(defun tabularium-view-highlight-save (rule &optional quiet)
  "Save one runtime highlight RULE into the schema file.
Prompts for one of the rules added this session and persists just
that rule---appending it to the schema's `:highlight' property,
writing the schema file, and removing it from the runtime stack.
The other runtime rules, and any rules hidden in this view, are
left as they are.

With QUIET non-nil the per-rule confirmation message and the view
refresh are skipped---used when a caller drives this in a loop and
will report and refresh once at the end.

To persist the whole view state at once use
`tabularium-view-highlight-save-all'."
  (interactive
   (progn
     (unless tabularium--highlight-runtime-rules
       (user-error "No unsaved highlight rules to save"))
     (let* ((rules tabularium--highlight-runtime-rules)
            (alist (let ((i 0))
                     (mapcar (lambda (r)
                               (cl-incf i)
                               (cons (format "%d. %s" i
                                             (tabularium-highlight--describe-rule
                                              r))
                                     r))
                             (reverse rules))))
            (choice (completing-read "Save highlight rule: "
                                     (mapcar #'car alist) nil t)))
       (list (cdr (assoc choice alist))))))
  (unless (memq rule tabularium--highlight-runtime-rules)
    (user-error "Not a current runtime rule"))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (existing (plist-get (cdr schema) :highlight)))
    (tabularium-highlight--write-schema (append existing (list rule)))
    (setq tabularium--highlight-runtime-rules
          (delq rule tabularium--highlight-runtime-rules))
    (unless quiet
      (revert-buffer)
      (tabularium-highlight--sync)
      (message "Saved highlight rule: %s"
               (tabularium-highlight--describe-rule rule)))))

;;;###autoload (autoload 'tabularium-view-highlight-save-all "tabularium" nil t)
(defun tabularium-view-highlight-save-all ()
  "Save the whole view's highlight state into the schema file.
Persists the active highlight set---the schema's existing saved
rules, minus any hidden in this view (see
`tabularium--highlight-suppressed'), plus every runtime rule added
this session---and writes the schema file, so the highlights
persist across sessions the same way `tabularium-view-save'
persists a view.  The runtime stack and the suppressed list are
then cleared, since the saved set now reflects the view.

To save just one runtime rule use
`tabularium-view-highlight-save'."
  (interactive)
  (unless (or tabularium--highlight-runtime-rules
              tabularium--highlight-suppressed)
    (user-error "No highlight changes to save"))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (existing (plist-get (cdr schema) :highlight))
         (kept (if tabularium--highlight-suppressed
                   (cl-remove-if
                    (lambda (r) (member r tabularium--highlight-suppressed))
                    existing)
                 existing))
         ;; Runtime rules are most-recent-first; reverse so they append
         ;; in the order they were added, after the kept rules.
         (merged (append kept
                         (reverse tabularium--highlight-runtime-rules)))
         (n-added (length tabularium--highlight-runtime-rules))
         (n-dropped (- (length existing) (length kept))))
    (unless schema
      (user-error "The current table has no schema"))
    (tabularium-highlight--write-schema merged)
    (setq tabularium--highlight-runtime-rules nil)
    (setq tabularium--highlight-suppressed nil)
    (revert-buffer)
    (tabularium-highlight--sync)
    (message "Saved highlight rules to the schema (%d added, %d removed)"
             n-added n-dropped)))

;;; * 4 Highlight Rule List Buffer

(defvar-local tabularium-highlight--view nil
  "The view buffer whose highlight rules a Highlight Rules buffer edits.")

(defvar-local tabularium-highlight--marks nil
  "List of rule numbers marked for removal in a Highlight Rules buffer.")

(defvar-local tabularium-highlight--first-pos nil
  "Buffer position of the first rule row, for cursor placement.")

(defvar-local tabularium-highlight--first-line nil
  "Line number of the first rule row, for bounded cursor motion.")

(defvar-local tabularium-highlight--last-line nil
  "Line number of the last rule row, for bounded cursor motion.")

(defun tabularium-highlight--refresh ()
  "Redraw the highlight rule list buffer from the owning view's rules.
Uses the single-line box ornament---this is a lightweight
`view-mode' side buffer---with key hints faced like the registry
and the cursor left on the first rule."
  (let ((inhibit-read-only t)
        (rows (with-current-buffer tabularium-highlight--view
                (tabularium-highlight--all-rules)))
        (marks tabularium-highlight--marks)
        (first-pos nil)
        (first-line nil)
        (last-line nil))
    (erase-buffer)
    (insert (tabularium--make-box-header "Highlight Rule List" 80 'single)
            "\n\n")
    (insert (format "  %-3s %-6s %-6s %-16s %s\n"
                    "#" "Saved?" "Type" "Face" "Rule"))
    (insert (propertize (concat "  " (make-string 76 ?─) "\n")
                        'face 'shadow))
    (if (null rows)
        (insert (propertize "  No highlight rules.\n" 'face 'shadow))
      (dolist (row rows)
        (let* ((n (plist-get row :n))
               (rule (plist-get row :rule))
               (saved (plist-get row :saved))
               (marked (memq n marks))
               (start (point))
               (line (line-number-at-pos start)))
          (unless first-pos
            (setq first-pos start first-line line))
          (setq last-line line)
          (let ((text (format "%s %-3d %-6s %-6s %-16s %s\n"
                              (if marked
                                  (propertize "*" 'face 'tabularium-marked)
                                " ")
                              n
                              (if saved "Yes" "No")
                              (tabularium-highlight--scope-tag rule)
                              (tabularium-highlight--face-label
                               (plist-get rule :face))
                              (with-current-buffer tabularium-highlight--view
                                (tabularium-highlight--describe-rule rule)))))
            ;; Only override the line face when marked; propertizing with a
            ;; nil face would erase the swatch's own face.
            (when marked
              (setq text (propertize text 'face 'tabularium-marked)))
            (insert (propertize text 'tabularium-highlight-n n))))))
    (insert "\n")
    (insert (tabularium--make-box-footer 80 'single) "\n")
    (insert (format "  Total: %d rule%s\n\n"
                    (length rows)
                    (if (= 1 (length rows)) "" "s")))
    (let ((map tabularium-highlight-mode-map))
      (insert
       (tabularium--hint-line
        map
        '("Insert" (tabularium-highlight-insert "I"))
        '("Add" (tabularium-highlight-add "A"))
        '("Mark" (tabularium-highlight-mark "m"))
        '("Unmark" (tabularium-highlight-unmark "u"))
        '("Unmark all" (tabularium-highlight-unmark-all "U"))
        '("Toggle" (tabularium-highlight-toggle-marks "t"))
        '("Remove" (tabularium-highlight-remove "x")))
       (tabularium--hint-line
        map
        '("Nav" (tabularium-highlight-next "TAB")
          (tabularium-highlight-previous "<backtab>" "S-TAB"))
        '("Move" (tabularium-highlight-move-up "M-p")
          (tabularium-highlight-move-down "M-n"))
        '("Modify" (tabularium-highlight-modify "RET")))
       (tabularium--hint-line
        map
        '("Save" (tabularium-highlight-save "."))
        '("Save all" (tabularium-highlight-save-all ">"))
        '("Expunge" (tabularium-highlight-expunge "X")))
       (tabularium--hint-line
        map
        '("Quit" (quit-window "q"))
        '("Refresh" (tabularium-highlight-revert "g")
          (tabularium-highlight-revert "=")))))
    (setq tabularium-highlight--first-pos
          (or first-pos (point-min)))
    (setq tabularium-highlight--first-line (or first-line 5))
    (setq tabularium-highlight--last-line (or last-line 5))
    (goto-char tabularium-highlight--first-pos)))

(defun tabularium-highlight--sync ()
  "Refresh an open highlight rule list buffer, if any.
Called after the highlight rules change (add, remove, undo) so the
list buffer stays in step with the view without a manual refresh."
  (let ((buf (tabularium--kept-buffer "*Tabularium Highlight Rule List*"
                                      'tabularium-highlight-mode)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (when (derived-mode-p 'tabularium-highlight-mode)
          (let ((saved-n (tabularium-highlight--n-at-point)))
            (tabularium-highlight--refresh)
            (when saved-n
              (tabularium-highlight--goto-n saved-n))))))))

(defun tabularium-highlight--n-at-point ()
  "Return the rule number on the current line, or nil."
  (get-text-property (line-beginning-position) 'tabularium-highlight-n))

(defun tabularium-highlight--goto-n (n)
  "Move point to the line of rule number N, if present.
Point is only moved when N is found; return the position, or nil."
  (let ((pos (save-excursion
               (goto-char (point-min))
               (let (found)
                 (while (and (not found) (not (eobp)))
                   (when (eql n (get-text-property (line-beginning-position)
                                                   'tabularium-highlight-n))
                     (setq found (line-beginning-position)))
                   (forward-line 1))
                 found))))
    (when pos (goto-char pos) pos)))

(defun tabularium-highlight-mark ()
  "Mark the highlight rule at point for removal, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-highlight--n-at-point)))
    (unless n (user-error "No highlight rule at point"))
    (cl-pushnew n tabularium-highlight--marks)
    (tabularium-highlight--refresh)
    (or (tabularium-highlight--goto-n (1+ n))
        (tabularium-highlight--goto-n n))))

(defun tabularium-highlight-unmark ()
  "Unmark the highlight rule at point, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-highlight--n-at-point)))
    (unless n (user-error "No highlight rule at point"))
    (setq tabularium-highlight--marks
          (delq n tabularium-highlight--marks))
    (tabularium-highlight--refresh)
    (or (tabularium-highlight--goto-n (1+ n))
        (tabularium-highlight--goto-n n))))

(defun tabularium-highlight-unmark-all ()
  "Clear every mark in the highlight rule list buffer."
  (interactive)
  (setq tabularium-highlight--marks nil)
  (tabularium-highlight--refresh))

(defun tabularium-highlight-next ()
  "Move to the next rule, respecting bounds."
  (interactive)
  (if (< (line-number-at-pos)
         (or tabularium-highlight--last-line 5))
      (forward-line 1)
    (message "Last rule")))

(defun tabularium-highlight-previous ()
  "Move to the previous rule, respecting bounds."
  (interactive)
  (if (> (line-number-at-pos)
         (or tabularium-highlight--first-line 5))
      (forward-line -1)
    (message "First rule")))

(defun tabularium-highlight-remove ()
  "Remove the marked highlight rules, or the rule at point if none marked."
  (interactive)
  (let* ((nums (or tabularium-highlight--marks
                   (when-let* ((n (tabularium-highlight--n-at-point)))
                     (list n))))
         (view tabularium-highlight--view))
    (unless nums (user-error "No highlight rule marked or at point"))
    (with-current-buffer view
      (let* ((rows (tabularium-highlight--all-rules))
             (doomed (cl-remove-if-not
                      (lambda (e) (memq (plist-get e :n) nums))
                      rows)))
        (tabularium-highlight--with-undo
          (dolist (row doomed)
            (let ((rule (plist-get row :rule)))
              (if (plist-get row :saved)
                  ;; The schema keeps it, as with `h x'.
                  (cl-pushnew rule tabularium--highlight-suppressed
                              :test #'equal)
                (setq tabularium--highlight-runtime-rules
                      (delq rule tabularium--highlight-runtime-rules))))))
        (revert-buffer)))
    (setq tabularium-highlight--marks nil)
    (tabularium-highlight--refresh)
    (message "Removed %d highlight rule%s (schema file unchanged)"
             (length nums) (if (= 1 (length nums)) "" "s"))))

(defun tabularium-highlight-toggle-marks ()
  "Toggle every mark in the highlight rule list buffer."
  (interactive)
  (let ((all (mapcar (lambda (e) (plist-get e :n))
                     (with-current-buffer tabularium-highlight--view
                       (tabularium-highlight--all-rules))))
        (n-at (tabularium-highlight--n-at-point)))
    (setq tabularium-highlight--marks
          (cl-set-difference all tabularium-highlight--marks))
    (tabularium-highlight--refresh)
    (when n-at (tabularium-highlight--goto-n n-at))))

(defun tabularium-highlight-add ()
  "Add a new highlight rule from the highlight rule list buffer.
Runs `tabularium-view-highlight-add' in the owning view, which
prompts for the rule type."
  (interactive)
  (with-current-buffer tabularium-highlight--view
    (call-interactively #'tabularium-view-highlight-add))
  (tabularium-highlight--refresh))

(defun tabularium-highlight-insert ()
  "Insert a new highlight rule at the rule at point.
Prompts for a rule as `tabularium-highlight-add' does, then places it
at the current line.  A new rule is always an unsaved (runtime) rule
and the saved and unsaved groups are kept distinct, so when point is
on a saved rule the new rule is placed at the head of the unsaved
group---the nearest position it can occupy.  With no rule at point it
simply adds."
  (interactive)
  (let ((n (tabularium-highlight--n-at-point))
        (view tabularium-highlight--view)
        row saved target before added)
    (with-current-buffer view
      (setq row (when n (nth (1- n) (tabularium-highlight--all-rules))))
      (setq saved (plist-get row :saved))
      (setq target (plist-get row :rule))
      (setq before (length tabularium--highlight-runtime-rules))
      (call-interactively #'tabularium-view-highlight-add)
      (let ((k (- (length tabularium--highlight-runtime-rules) before)))
        (setq added (> k 0))
        ;; New rules are pushed onto the head of the runtime stack; move
        ;; them down to the position of the rule at point in that group.
        (when (and added target (not saved))
          (let* ((runtime tabularium--highlight-runtime-rules)
                 (new-rules (seq-take runtime k))
                 (rest (seq-drop runtime k))
                 (idx (or (cl-position target rest :test #'equal) 0)))
            (setq tabularium--highlight-runtime-rules
                  (append (seq-take rest idx)
                          new-rules
                          (seq-drop rest idx)))
            (revert-buffer)))))
    (tabularium-highlight--refresh)
    (when n (tabularium-highlight--goto-n n))
    (when (and added saved)
      (message "New rules are unsaved; inserted above the unsaved rules"))))

(defun tabularium-highlight-save ()
  "Save the marked highlight rules, or the rule at point if none marked.
Only unsaved (runtime) rules can be saved; a marked rule that is
already saved in the schema is skipped.  To save every rule at
once use `tabularium-highlight-save-all'."
  (interactive)
  (let* ((nums (or tabularium-highlight--marks
                   (when-let* ((n (tabularium-highlight--n-at-point)))
                     (list n))))
         (view tabularium-highlight--view)
         (saved-count 0))
    (unless nums (user-error "No highlight rule marked or at point"))
    (with-current-buffer view
      (let* ((rows (tabularium-highlight--all-rules))
             (chosen (cl-remove-if-not
                      (lambda (e) (memq (plist-get e :n) nums))
                      rows))
             (runtime (cl-remove-if #'(lambda (e) (plist-get e :saved))
                                    chosen)))
        (dolist (row runtime)
          (let ((rule (plist-get row :rule)))
            (when (memq rule tabularium--highlight-runtime-rules)
              (tabularium-view-highlight-save rule t)
              (cl-incf saved-count))))
        (when (> saved-count 0)
          (revert-buffer))))
    (setq tabularium-highlight--marks nil)
    (tabularium-highlight--refresh)
    (message "Saved %d highlight rule%s%s"
             saved-count (if (= 1 saved-count) "" "s")
             (if (< saved-count (length nums))
                 " (already-saved rules skipped)" ""))))

(defun tabularium-highlight-save-all ()
  "Save the whole view's highlight state from the rule list buffer."
  (interactive)
  (with-current-buffer tabularium-highlight--view
    (call-interactively #'tabularium-view-highlight-save-all))
  (tabularium-highlight--refresh))

(defun tabularium-highlight-expunge ()
  "Expunge the marked rules, or the rule at point if none are marked.
Permanently discards the selected rules: saved rules are removed
from the schema's `:highlight' property and the schema file is
rewritten; runtime (unsaved) rules are removed from the session
stack.  Unlike `tabularium-highlight-remove', expunge has no
safety net: a saved rule expunged here does not return on a database
reload.  Prompts once for confirmation."
  (interactive)
  (let* ((nums (or tabularium-highlight--marks
                   (when-let* ((n (tabularium-highlight--n-at-point)))
                     (list n))))
         (view tabularium-highlight--view))
    (unless nums (user-error "No highlight rule marked or at point"))
    (with-current-buffer view
      (let* ((rows (tabularium-highlight--all-rules))
             (chosen (cl-remove-if-not
                      (lambda (e) (memq (plist-get e :n) nums))
                      rows))
             (saved-rules (mapcar (lambda (e) (plist-get e :rule))
                                  (cl-remove-if-not
                                   (lambda (e) (plist-get e :saved))
                                   chosen)))
             (runtime-rules (mapcar (lambda (e) (plist-get e :rule))
                                    (cl-remove-if
                                     (lambda (e) (plist-get e :saved))
                                     chosen)))
             (total (+ (length saved-rules) (length runtime-rules))))
        (when (yes-or-no-p
               (format "Expunge %d highlight rule%s%s? "
                       total (if (= 1 total) "" "s")
                       (if saved-rules
                           (format " (%d from the schema file)"
                                   (length saved-rules))
                         "")))
          (when saved-rules
            (tabularium-highlight--write-schema
             (cl-remove-if (lambda (r) (member r saved-rules))
                           (tabularium-highlight--schema-rules))))
          (when runtime-rules
            (setq tabularium--highlight-runtime-rules
                  (cl-remove-if (lambda (r) (member r runtime-rules))
                                tabularium--highlight-runtime-rules)))
          (revert-buffer)
          (message "Expunged %d highlight rule%s%s"
                   total (if (= 1 total) "" "s")
                   (if saved-rules " (schema file updated)" "")))))
    (setq tabularium-highlight--marks nil)
    (tabularium-highlight--refresh)))

(defun tabularium-highlight-revert ()
  "Refresh the highlight rule list buffer."
  (interactive)
  (tabularium-highlight--refresh))

(defun tabularium-highlight--move (direction)
  "Move the rule at point one step in DIRECTION (`up' or `down').
Reordering happens within the rule's own group---saved rules
reorder among the saved rules, runtime rules among the runtime
rules---since the saved/runtime boundary is meaningful.  Crossing
it would mean saving a rule or removing a saved one, for which there
are commands of their own."
  (let ((n (tabularium-highlight--n-at-point))
        (view tabularium-highlight--view))
    (unless n (user-error "No highlight rule at point"))
    (with-current-buffer view
      (let* ((rows (tabularium-highlight--all-rules))
             (row (nth (1- n) rows))
             (saved (plist-get row :saved))
             (group (if saved
                        (cl-remove-if-not (lambda (e) (plist-get e :saved))
                                          rows)
                      (cl-remove-if (lambda (e) (plist-get e :saved))
                                    rows)))
             (gi (cl-position n group :key (lambda (e) (plist-get e :n))))
             (gj (if (eq direction 'up) (1- gi) (1+ gi))))
        (when (or (< gj 0) (>= gj (length group)))
          (user-error "Cannot move %s any further within the %s rules"
                      direction (if saved "saved" "unsaved")))
        (let* ((rules (mapcar (lambda (e) (plist-get e :rule)) group))
               (tmp (nth gi rules)))
          (setf (nth gi rules) (nth gj rules))
          (setf (nth gj rules) tmp)
          (if saved
              (tabularium-highlight--write-schema rules)
            ;; The runtime group is displayed in storage order, so it is
            ;; stored back as-is; reversing here would scramble the group.
            (setq tabularium--highlight-runtime-rules rules)))
        (revert-buffer)))
    (tabularium-highlight--refresh)
    (tabularium-highlight--goto-n (if (eq direction 'up) (1- n) (1+ n)))))

(defun tabularium-highlight-move-up ()
  "Move the highlight rule at point one position earlier in its group."
  (interactive)
  (tabularium-highlight--move 'up))

(defun tabularium-highlight-move-down ()
  "Move the highlight rule at point one position later in its group."
  (interactive)
  (tabularium-highlight--move 'down))

(defun tabularium-highlight-modify ()
  "Re-enter the highlight rule at point.
Removes the rule and restarts `tabularium-view-highlight-add' from the
top, so the scope---rows, columns, or values---is asked again along with
the type, columns, operands, and face.  A saved rule being modified is
first hidden (the schema is untouched until the rules are saved again);
the replacement is a new runtime rule."
  (interactive)
  (let ((n (tabularium-highlight--n-at-point))
        (view tabularium-highlight--view))
    (unless n (user-error "No highlight rule at point"))
    (with-current-buffer view
      (let* ((row (nth (1- n) (tabularium-highlight--all-rules)))
             (rule (plist-get row :rule))
             (saved (plist-get row :saved)))
        (if saved
            (cl-pushnew rule tabularium--highlight-suppressed :test #'equal)
          (setq tabularium--highlight-runtime-rules
                (cl-remove rule tabularium--highlight-runtime-rules
                           :test #'equal :count 1)))
        (revert-buffer)
        (call-interactively #'tabularium-view-highlight-add)))
    (tabularium-highlight--refresh)))

(defvar tabularium-highlight-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "A") #'tabularium-highlight-add)
    (define-key map (kbd "I") #'tabularium-highlight-insert)
    (define-key map (kbd "m") #'tabularium-highlight-mark)
    (define-key map (kbd "u") #'tabularium-highlight-unmark)
    (define-key map (kbd "U") #'tabularium-highlight-unmark-all)
    (define-key map (kbd "t") #'tabularium-highlight-toggle-marks)
    (define-key map (kbd "x") #'tabularium-highlight-remove)
    (define-key map (kbd "RET") #'tabularium-highlight-modify)
    (define-key map (kbd "M-p") #'tabularium-highlight-move-up)
    (define-key map (kbd "M-n") #'tabularium-highlight-move-down)
    (define-key map (kbd "M-<up>") #'tabularium-highlight-move-up)
    (define-key map (kbd "M-<down>") #'tabularium-highlight-move-down)
    (define-key map (kbd ".") #'tabularium-highlight-save)
    (define-key map (kbd ">") #'tabularium-highlight-save-all)
    (define-key map (kbd "X") #'tabularium-highlight-expunge)
    (define-key map (kbd "g") #'tabularium-highlight-revert)
    (define-key map (kbd "=") #'tabularium-highlight-revert)
    (define-key map (kbd "n") #'tabularium-highlight-next)
    (define-key map (kbd "p") #'tabularium-highlight-previous)
    (define-key map (kbd "TAB") #'tabularium-highlight-next)
    (define-key map (kbd "<backtab>") #'tabularium-highlight-previous)
    (define-key map (kbd "<down>") #'tabularium-highlight-next)
    (define-key map (kbd "<up>") #'tabularium-highlight-previous)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-highlight-mode'.")

(define-derived-mode tabularium-highlight-mode special-mode
  "Tabularium-Highlight"
  "Major mode for the interactive highlight rule list buffer.
Lists every highlight rule for a view---runtime (unsaved) rules
and schema-saved rules alike---numbered in evaluation order.
Rules can be marked and removed, new rules added, and the runtime
set saved to the schema, all without leaving the buffer."
  (setq-local revert-buffer-function
              (lambda (&rest _) (tabularium-highlight--refresh))))

;;;###autoload (autoload 'tabularium-view-highlight-buffer "tabularium" nil t)
(defun tabularium-view-highlight-buffer ()
  "Open the interactive highlight rule list buffer for the current view.
Lists every highlight rule numbered in evaluation order, with
keys to mark and remove rules, add new ones, and save the runtime
set to the schema."
  (interactive)
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let ((view (current-buffer))
        (buf (tabularium--kept-buffer "*Tabularium Highlight Rule List*"
                                      'tabularium-highlight-mode t)))
    (with-current-buffer buf
      (tabularium-highlight-mode)
      (setq tabularium-highlight--view view)
      (setq tabularium-highlight--marks nil)
      (tabularium-highlight--refresh))
    (tabularium--pop-to-buffer buf)
    ;; After display, so that redisplay does not reset point to the start.
    (with-current-buffer buf
      (goto-char (or tabularium-highlight--first-pos (point-min))))))

;;; * 5 Provide

(provide 'tabularium-highlight)

;;; tabularium-highlight.el ends here
