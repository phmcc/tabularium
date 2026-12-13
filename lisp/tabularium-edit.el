;;; tabularium-edit.el --- Row, column, and fill operations for Tabularium  -*- lexical-binding: t; -*-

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

;; Operations on rows and columns: adding, deleting, moving, copying,
;; pasting, freezing, and filling them, and the sort rules of the view
;; with the buffer that lists them.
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
(declare-function tabularium--id-at-point "tabularium-view")
(declare-function tabularium--view-column-start-position "tabularium-view")
(declare-function tabularium--view-column-visible-p "tabularium-view")
(declare-function tabularium--view-goto-column "tabularium-view")
(declare-function tabularium--view-goto-position "tabularium-view")
(declare-function tabularium--view-arrowed-sort "tabularium-view")
(declare-function tabularium--view-ordered-visible-columns "tabularium-view")
(declare-function tabularium--view-update-mark-display "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-sort-mode-map)

;;; * 1 Sorting

;;; ** 1.1 Sort Keys

(defface tabularium-sort-indicator
  '((t :inherit header-line :weight bold))
  "Face for the sort-direction indicator (`↑'/`↓') in column headers.

Inherits the header rather than a syntax face, so that the indicator
takes whatever color the header has; the header of a join, for one,
is not colored as that of a table is.

Appended to a column's label in `tabularium--view-setup-columns'
when the column appears in `tabularium--sort-columns'."
  :group 'tabularium-faces)

(defun tabularium-edit--sortable-column-at-point ()
  "Return the column at point for sorting, or nil.
A stored column, or a computed column backed by a SQL expression (which
orders by that expression), is returned.  A column computed in Emacs
Lisp has no SQL form, so it is not returned and callers fall back to
the index column.  The ordinal is refused: it is the order, and not a
thing to order by."
  (tabularium--refuse-ordinal-at-point "sorted on")
  (and (derived-mode-p 'tabularium-view-mode)
       (tabularium--column-name-at-point)))

(defun tabularium-edit--sort-by-column-toggle (col start-desc)
  "Add COL as a sort key, or flip its direction if it is already one.
A fresh column joins the end of the sort, ascending, or descending
when START-DESC is non-nil; applying it again flips that column's
direction and leaves the rest of the sort alone.  With no sort of its
own, the view is in the schema's default order, and a column of that
order is flipped within it, as if that order had been set here.

Additive because a sort is built up: replacing the whole stack meant
sorting by a second column silently discarded the first, and there
was no way back to it but to re-enter it.  A sort is discarded
deliberately, by `tabularium-view-sort-remove-all'."
  (let* ((default (and (null tabularium--sort-columns)
                       (ignore-errors (tabularium--default-sort-keys))))
         (base (if (assq col default) default tabularium--sort-columns))
         (existing (assq col base))
         (new-dir (cond
                   (existing (if (eq (cdr existing) 'asc) 'desc 'asc))
                   (start-desc 'desc)
                   (t 'asc))))
    (tabularium--sort-push-undo)
    (setq tabularium--sort-columns
          (if existing
              ;; Flip in place, so the column keeps its position in the
              ;; sequence---a sort's order is what makes it a sort.
              (mapcar (lambda (pair)
                        (if (eq (car pair) col) (cons col new-dir) pair))
                      base)
            (append base (list (cons col new-dir)))))
    (revert-buffer)
    (tabularium-edit--sort-sync)
    (message "Sort: %s" (tabularium--sort-description))))

(defun tabularium-view-sort-reverse ()
  "Sort by the column at point, descending first.
The column joins the sort rather than replacing it, so applying it to a
second column sorts within the first.  Applying it again on a column
already in the sort, or in the default order of a view that has no
sort of its own, flips that column's direction and leaves the rest
alone.

Falls back to the primary-key (index) column when point is not on a
sortable column.  `tabularium-view-sort-remove-all' discards the sort."
  (interactive)
  (tabularium-edit--sort-by-column-toggle
   (or (tabularium-edit--sortable-column-at-point)
       (tabularium--primary-key-name))
   t))

(defun tabularium-view-sort-index ()
  "Sort by the primary-key (index) column, ascending first.
Joins the sort rather than replacing it, as
`tabularium-view-sort-reverse' does; this is the explicit \"sort by
index\" command, distinct from that one, which uses the column at
point."
  (interactive)
  (tabularium-edit--sort-by-column-toggle (tabularium--primary-key-name) nil))

(defun tabularium-view-sort-add (column direction)
  "Add COLUMN as additional sort key with DIRECTION."
  (interactive
   (let* ((existing (mapcar #'car tabularium--sort-columns))
          (columns (cl-remove-if
                    (lambda (name) (or (memq (intern name) existing)
                                       (tabularium--hidden-made-key-p name)))
                    ;; Computed columns are offered too; an elisp-computed
                    ;; key is sorted in Emacs after the fetch.
                    (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                            (tabularium--schema-columns))))
          (prompt (if tabularium--sort-columns
                      (format "Add to sort [%s]: " (tabularium--sort-description))
                    "Sort by: "))
          (col (tabularium--complete-column prompt columns nil t))
          (dir-choice (completing-read (tabularium--prompt "Direction for `%s': "
                                                           (tabularium--column-label col))
                                       '("ascending" "descending") nil t nil nil "ascending"))
          (dir (if (string= dir-choice "ascending") 'asc 'desc)))
     (list (intern col) dir)))
  (tabularium--sort-push-undo)
  (setq tabularium--sort-columns
        (append tabularium--sort-columns
                (list (cons column direction))))
  (revert-buffer)
  (tabularium-edit--sort-sync)
  (message "Sort: %s" (tabularium--sort-description)))

(defun tabularium-view-sort-cycle (column)
  "Flip the sort direction of COLUMN in the current sort.
Interactively the active sort columns are offered; the chosen
column's direction toggles between ascending and descending.  The
view-level counterpart of the rule list buffer's cycle command."
  (interactive
   (if (null tabularium--sort-columns)
       (user-error "No sort columns to cycle")
     (let* ((current (mapcar (lambda (x)
                               (format "%s %s" (tabularium--column-candidate (car x))
                                       (if (eq (cdr x) 'asc) "↑" "↓")))
                             tabularium--sort-columns))
            (col-name (tabularium--complete-column
                       "Cycle order on column: " current nil t)))
       (list (intern col-name)))))
  (let ((cell (assq column tabularium--sort-columns)))
    (unless cell (user-error "Column %s is not a sort key" column))
    (setcdr cell (if (eq (cdr cell) 'asc) 'desc 'asc))
    (revert-buffer)
    (tabularium-edit--sort-sync)
    (message "Sort: %s" (tabularium--sort-description))))

(defun tabularium-view-sort-remove (target)
  "Remove sort columns from the current view.
TARGET is a column symbol to remove, or the symbol `all' to clear
the whole custom sort and return to the default order.

Interactively every active sort column is listed alongside the
`<<ALL>>' sentinel (the default), as `tabularium-view-filter-remove'
lists the filter rules."
  (interactive
   (if (null tabularium--sort-columns)
       (user-error "No sort columns to remove")
     (let* ((labels (mapcar (lambda (x)
                              (format "%s %s" (car x)
                                      (if (eq (cdr x) 'asc) "↑" "↓")))
                            tabularium--sort-columns))
            (choice (completing-read
                     "Remove sort [<<ALL>>]: "
                     (tabularium--mark-sentinels (cons "<<ALL>>" labels))
                     nil t nil nil "<<ALL>>")))
       (list (if (equal choice "<<ALL>>")
                 'all
               (intern (car (split-string choice " "))))))))
  (cond
   ((eq target 'all)
    (setq tabularium--sort-columns nil)
    (revert-buffer)
    (tabularium-edit--sort-sync)
    (message "Sort cleared (default order)"))
   ((null target)
    (message "No sort column selected"))
   (t
    (setq tabularium--sort-columns
          (cl-remove-if (lambda (x) (eq (car x) target))
                        tabularium--sort-columns))
    (revert-buffer)
    (tabularium-edit--sort-sync)
    (if tabularium--sort-columns
        (message "Sort: %s" (tabularium--sort-description))
      (message "Sort cleared (default order)")))))

(defun tabularium-view-sort-remove-all ()
  "Remove every sort rule, returning to the default order.
A direct equivalent of choosing `<<ALL>>' in
`tabularium-view-sort-remove'."
  (interactive)
  (if (null tabularium--sort-columns)
      (user-error "No sort rules to remove")
    (tabularium-view-sort-remove 'all)))

(defun tabularium-edit--sort-label (column)
  "Return the label of sort key COLUMN, or its name where it has none.
The name stands in, too, where no table is open to read the label from."
  (or (ignore-errors (tabularium--column-label column))
      (format "%s" column)))

(defun tabularium--sort-description ()
  "Return human-readable sort description.
The interactive sort; or, without one, the default, spelled out when
the schema declares it by column.  Each column is named by its label."
  (let ((describe (lambda (keys)
                    (mapconcat (lambda (x)
                                 (format "%s %s" (tabularium-edit--sort-label (car x))
                                         (if (eq (cdr x) 'asc) "↑" "↓")))
                               keys " → "))))
    (cond
     (tabularium--sort-columns (funcall describe tabularium--sort-columns))
     ((when-let* ((keys (ignore-errors (tabularium--view-arrowed-sort))))
        (format "default (%s)" (funcall describe keys))))
     (t "default"))))

(defun tabularium--build-order-clause ()
  "Build the ORDER BY clause for the sort in force.
That is the interactive sort, or else the schema's default, with the
primary key last; see `tabularium--effective-sort-keys'.  Each key is
resolved with `tabularium--column-sql-ref', so a computed column backed
by a SQL expression sorts by that expression.  A key with no SQL form
\(an elisp-computed column) is skipped rather than ordering by its NULL
placeholder, which would silently do nothing; such a key is applied in
Emacs after the fetch."
  (mapconcat #'identity
             (delq nil
                   (mapcar
                    (lambda (x)
                      (when-let* ((ref (tabularium--column-sql-ref (car x))))
                        (format "%s %s" ref (upcase (symbol-name (cdr x))))))
                    (tabularium--effective-sort-keys)))
             ", "))

;;; ** 1.2 Sort Rule List Buffer

(defvar-local tabularium-edit--sort-view nil
  "The view buffer whose sort rules a sort rule list buffer edits.")

(defvar-local tabularium-edit--sort-marks nil
  "List of 1-based sort-rule indices marked for removal in the buffer.")

(defvar-local tabularium-edit--sort-first-pos nil
  "Buffer position of the first sort rule, for cursor placement.")

(defvar-local tabularium-edit--sort-first-line nil
  "Line number of the first sort rule, for bounded cursor motion.")

(defvar-local tabularium-edit--sort-last-line nil
  "Line number of the last sort rule, for bounded cursor motion.")

(defun tabularium-edit--sort-refresh ()
  "Redraw the sort rule list buffer from the owning view's sort keys.
Lists every sort column in priority order with its direction in a
dedicated column, key hints faced like the registry, and the
cursor left on the first rule.  Sort keys apply in sequence---each
tie broken by the next---shown joined by an arrow (→)."
  (let ((inhibit-read-only t)
        (rules (with-current-buffer tabularium-edit--sort-view
                 (mapcar (lambda (rule)
                           (cons (tabularium-edit--sort-label (car rule)) (cdr rule)))
                         tabularium--sort-columns)))
        (marks tabularium-edit--sort-marks)
        (first-pos nil)
        (first-line nil)
        (last-line nil))
    (erase-buffer)
    (insert (tabularium--make-box-header "Sort Rule List" 80 'single)
            "\n\n")
    (insert (format "  %-3s %-5s %s\n" "#" "Order" "Column"))
    (insert (propertize (concat "  " (make-string 76 ?─) "\n")
                        'face 'shadow))
    (if (null rules)
        (insert (propertize "  No sort rules (default order).\n" 'face 'shadow))
      (let ((n 0))
        (dolist (rule rules)
          (cl-incf n)
          (let* ((dir (cdr rule))
                 (dir-str (if (eq dir 'asc) "↑" "↓"))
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
                             n dir-str (car rule))
                     'tabularium-sort-n n
                     'face (and marked 'tabularium-marked)))))))
    (insert "\n")
    (insert (tabularium--make-box-footer 80 'single) "\n")
    (insert (format "  Total: %d rule%s\n\n"
                    (length rules)
                    (if (= 1 (length rules)) "" "s")))
    (let ((map tabularium-sort-mode-map))
      (insert
       (tabularium--hint-line
        map
        '("Mark" (tabularium-sort-mark "m"))
        '("Unmark" (tabularium-sort-unmark "u"))
        '("Unmark all" (tabularium-sort-unmark-all "U"))
        '("Toggle" (tabularium-sort-toggle-marks "t"))
        '("Remove" (tabularium-sort-remove "x")))
       (tabularium--hint-line
        map
        '("Nav" (tabularium-sort-next "TAB") (tabularium-sort-previous "<backtab>" "S-TAB"))
        '("Move" (tabularium-sort-move-up "M-p") (tabularium-sort-move-down "M-n"))
        '("Cycle order" (tabularium-sort-cycle-order "y")))
       (tabularium--hint-line
        map
        '("Insert" (tabularium-sort-insert "I"))
        '("Add" (tabularium-sort-add "A"))
        '("Modify" (tabularium-sort-modify "RET")))
       (tabularium--hint-line
        map
        '("Quit" (quit-window "q"))
        '("Refresh" (tabularium-sort-revert "g") (tabularium-sort-revert "=")))))
    (setq tabularium-edit--sort-first-pos (or first-pos (point-min)))
    (setq tabularium-edit--sort-first-line (or first-line 5))
    (setq tabularium-edit--sort-last-line (or last-line 5))
    (goto-char tabularium-edit--sort-first-pos)))

(defun tabularium-edit--sort-sync ()
  "Refresh an open sort rule list buffer, if any.
Called after the sort keys change so the list buffer stays in step
with the view without a manual refresh."
  (let ((buf (tabularium--kept-buffer "*Tabularium Sort Rule List*"
                                      'tabularium-sort-mode)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (when (derived-mode-p 'tabularium-sort-mode)
          (let ((saved-n (tabularium-edit--sort-n-at-point)))
            (tabularium-edit--sort-refresh)
            (when saved-n
              (tabularium-edit--sort-goto-n saved-n))))))))

(defun tabularium-edit--sort-n-at-point ()
  "Return the sort-rule index on the current line, or nil."
  (get-text-property (line-beginning-position) 'tabularium-sort-n))

(defun tabularium-edit--sort-goto-n (n)
  "Move point to the line of sort-rule index N, if present.
Point is only moved when N is found; return the position, or nil."
  (let ((pos (save-excursion
               (goto-char (point-min))
               (let (found)
                 (while (and (not found) (not (eobp)))
                   (when (eql n (get-text-property (line-beginning-position)
                                                   'tabularium-sort-n))
                     (setq found (line-beginning-position)))
                   (forward-line 1))
                 found))))
    (when pos (goto-char pos) pos)))

(defun tabularium-sort-mark ()
  "Mark the sort rule at point for removal, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-edit--sort-n-at-point)))
    (unless n (user-error "No sort rule at point"))
    (cl-pushnew n tabularium-edit--sort-marks)
    (tabularium-edit--sort-refresh)
    (or (tabularium-edit--sort-goto-n (1+ n))
        (tabularium-edit--sort-goto-n n))))

(defun tabularium-sort-unmark ()
  "Unmark the sort rule at point, then advance.
At the last rule, point stays on it rather than leaving the list."
  (interactive)
  (let ((n (tabularium-edit--sort-n-at-point)))
    (unless n (user-error "No sort rule at point"))
    (setq tabularium-edit--sort-marks (delq n tabularium-edit--sort-marks))
    (tabularium-edit--sort-refresh)
    (or (tabularium-edit--sort-goto-n (1+ n))
        (tabularium-edit--sort-goto-n n))))

(defun tabularium-sort-unmark-all ()
  "Clear every mark in the sort rule list buffer."
  (interactive)
  (setq tabularium-edit--sort-marks nil)
  (tabularium-edit--sort-refresh))

(defun tabularium-sort-next ()
  "Move to the next sort rule, respecting bounds."
  (interactive)
  (if (< (line-number-at-pos) (or tabularium-edit--sort-last-line 5))
      (forward-line 1)
    (message "Last rule")))

(defun tabularium-sort-previous ()
  "Move to the previous sort rule, respecting bounds."
  (interactive)
  (if (> (line-number-at-pos) (or tabularium-edit--sort-first-line 5))
      (forward-line -1)
    (message "First rule")))

(defun tabularium-sort-remove ()
  "Remove the marked sort rules, or the rule at point if none marked."
  (interactive)
  (let* ((nums (or tabularium-edit--sort-marks
                   (when-let* ((n (tabularium-edit--sort-n-at-point)))
                     (list n))))
         (view tabularium-edit--sort-view))
    (unless nums (user-error "No sort rule marked or at point"))
    (with-current-buffer view
      (let ((i 0))
        (tabularium--sort-push-undo)
        (setq tabularium--sort-columns
              (cl-remove-if (lambda (_) (memq (cl-incf i) nums))
                            tabularium--sort-columns)))
      (revert-buffer))
    (setq tabularium-edit--sort-marks nil)
    (tabularium-edit--sort-refresh)
    (message "Removed %d sort rule%s"
             (length nums) (if (= 1 (length nums)) "" "s"))))

(defun tabularium-sort-remove-all ()
  "Remove every sort rule, returning to the default order."
  (interactive)
  (with-current-buffer tabularium-edit--sort-view
    (tabularium--sort-push-undo)
    (setq tabularium--sort-columns nil)
    (revert-buffer))
  (setq tabularium-edit--sort-marks nil)
  (tabularium-edit--sort-refresh)
  (message "Removed all sort rules"))

(defun tabularium-sort-toggle-marks ()
  "Toggle every mark in the sort rule list buffer."
  (interactive)
  (let* ((rules (with-current-buffer tabularium-edit--sort-view
                  tabularium--sort-columns))
         (all (number-sequence 1 (length rules)))
         (n-at (tabularium-edit--sort-n-at-point)))
    (setq tabularium-edit--sort-marks
          (cl-set-difference all tabularium-edit--sort-marks))
    (tabularium-edit--sort-refresh)
    (when n-at (tabularium-edit--sort-goto-n n-at))))

(defun tabularium-sort-cycle-order ()
  "Flip the sort direction of the rule at point (ascending ↔ descending)."
  (interactive)
  (let ((n (tabularium-edit--sort-n-at-point))
        (view tabularium-edit--sort-view))
    (unless n (user-error "No sort rule at point"))
    (with-current-buffer view
      (let ((cell (nth (1- n) tabularium--sort-columns)))
        (setcdr cell (if (eq (cdr cell) 'asc) 'desc 'asc)))
      (revert-buffer))
    (tabularium-edit--sort-refresh)
    (tabularium-edit--sort-goto-n n)))

(defun tabularium-sort-revert ()
  "Refresh the sort rule list buffer."
  (interactive)
  (tabularium-edit--sort-refresh))

(defun tabularium-edit--sort-move (direction)
  "Move the sort rule at point one step in DIRECTION (`up' or `down').
Reorders `tabularium--sort-columns' in the owning view, changing
sort priority.  Unlike filter rules, sort keys carry no connective,
so nothing needs repairing after the swap."
  (let ((n (tabularium-edit--sort-n-at-point))
        (view tabularium-edit--sort-view))
    (unless n (user-error "No sort rule at point"))
    (with-current-buffer view
      (let* ((rules (copy-sequence tabularium--sort-columns))
             (len (length rules))
             (i (1- n))
             (j (if (eq direction 'up) (1- i) (1+ i))))
        (when (or (< j 0) (>= j len))
          (user-error "Cannot move %s any further" direction))
        (let ((tmp (nth i rules)))
          (setf (nth i rules) (nth j rules))
          (setf (nth j rules) tmp))
        (tabularium--sort-push-undo)
        (setq tabularium--sort-columns rules)
        (revert-buffer)))
    (tabularium-edit--sort-refresh)
    (tabularium-edit--sort-goto-n (if (eq direction 'up) (1- n) (1+ n)))))

(defun tabularium-sort-move-up ()
  "Move the sort rule at point one position earlier (higher priority)."
  (interactive)
  (tabularium-edit--sort-move 'up))

(defun tabularium-sort-move-down ()
  "Move the sort rule at point one position later (lower priority)."
  (interactive)
  (tabularium-edit--sort-move 'down))

(defun tabularium-sort-modify ()
  "Re-enter the sort rule at point.
Removes the rule and re-prompts for a column and direction via
`tabularium-view-sort-add', so it can be re-specified.  The new
rule is added at the end (lowest priority)."
  (interactive)
  (let ((n (tabularium-edit--sort-n-at-point))
        (view tabularium-edit--sort-view))
    (unless n (user-error "No sort rule at point"))
    (with-current-buffer view
      (tabularium--sort-push-undo)
      (setq tabularium--sort-columns
            (cl-remove-if (let ((i 0))
                            (lambda (_) (= (cl-incf i) n)))
                          tabularium--sort-columns))
      (call-interactively #'tabularium-view-sort-add))
    (tabularium-edit--sort-refresh)))

(defun tabularium-sort-add ()
  "Add a new sort key at the end (lowest priority).
Runs `tabularium-view-sort-add' in the owning view."
  (interactive)
  (with-current-buffer tabularium-edit--sort-view
    (call-interactively #'tabularium-view-sort-add))
  (tabularium-edit--sort-refresh))

(defun tabularium-sort-insert ()
  "Insert a new sort key before the key at point.
Prompts as `tabularium-sort-add' does, then moves the new key to the
current line.  With no key at point (empty list) it simply adds."
  (interactive)
  (let* ((n (tabularium-edit--sort-n-at-point))
         (view tabularium-edit--sort-view)
         (before (with-current-buffer view (length tabularium--sort-columns))))
    (with-current-buffer view
      (call-interactively #'tabularium-view-sort-add))
    (let ((after (with-current-buffer view (length tabularium--sort-columns))))
      (when (and n (> after before))
        (with-current-buffer view
          (let* ((cols (copy-sequence tabularium--sort-columns))
                 (new-col (car (last cols)))
                 (without (butlast cols))
                 (idx (1- n)))
            (tabularium--sort-push-undo)
            (setq tabularium--sort-columns
                  (append (seq-take without idx)
                          (list new-col)
                          (seq-drop without idx)))
            (revert-buffer))))
      (tabularium-edit--sort-refresh)
      (when n (tabularium-edit--sort-goto-n n)))))

(defvar tabularium-sort-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "m") #'tabularium-sort-mark)
    (define-key map (kbd "u") #'tabularium-sort-unmark)
    (define-key map (kbd "U") #'tabularium-sort-unmark-all)
    (define-key map (kbd "t") #'tabularium-sort-toggle-marks)
    (define-key map (kbd "x") #'tabularium-sort-remove)
    (define-key map (kbd "X") #'tabularium-sort-remove-all)
    (define-key map (kbd "y") #'tabularium-sort-cycle-order)
    (define-key map (kbd "M-p") #'tabularium-sort-move-up)
    (define-key map (kbd "M-n") #'tabularium-sort-move-down)
    (define-key map (kbd "M-<up>") #'tabularium-sort-move-up)
    (define-key map (kbd "M-<down>") #'tabularium-sort-move-down)
    (define-key map (kbd "RET") #'tabularium-sort-modify)
    (define-key map (kbd "g") #'tabularium-sort-revert)
    (define-key map (kbd "=") #'tabularium-sort-revert)
    (define-key map (kbd "n") #'tabularium-sort-next)
    (define-key map (kbd "p") #'tabularium-sort-previous)
    (define-key map (kbd "TAB") #'tabularium-sort-next)
    (define-key map (kbd "<backtab>") #'tabularium-sort-previous)
    (define-key map (kbd "I") #'tabularium-sort-insert)
    (define-key map (kbd "A") #'tabularium-sort-add)
    (define-key map (kbd "<down>") #'tabularium-sort-next)
    (define-key map (kbd "<up>") #'tabularium-sort-previous)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-sort-mode'.")

(define-derived-mode tabularium-sort-mode special-mode
  "Tabularium-Sort"
  "Major mode for the interactive sort rule list buffer.
Lists every sort key of a view in priority order, with its
direction shown in a dedicated column.  Rules can be marked and
removed, their direction cycled, and their priority reordered,
without leaving the buffer.  A companion to the single-line sort
description shown in the modeline."
  (setq-local revert-buffer-function
              (lambda (&rest _) (tabularium-edit--sort-refresh))))

;;;###autoload (autoload 'tabularium-view-sort-buffer "tabularium" nil t)
(defun tabularium-view-sort-buffer ()
  "Open the interactive sort rule list buffer for the current view.
Lists every sort key numbered in priority order, with keys to mark
and remove rules, cycle their direction, and reorder them."
  (interactive)
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (let ((view (current-buffer))
        (buf (tabularium--kept-buffer "*Tabularium Sort Rule List*"
                                      'tabularium-sort-mode t)))
    (with-current-buffer buf
      (tabularium-sort-mode)
      (setq tabularium-edit--sort-view view)
      (setq tabularium-edit--sort-marks nil)
      (tabularium-edit--sort-refresh))
    (tabularium--pop-to-buffer buf)
    (with-current-buffer buf
      (goto-char (or tabularium-edit--sort-first-pos (point-min))))))

;;; * 2 Row Operations

;;; ** 2.1 Copying and Pasting Rows

(defun tabularium-view-copy ()
  "Copy row at point, or all marked rows as a batch.
Clears marks after copying."
  (interactive)
  (let ((ids (or (and tabularium--marked-rows
                      (tabularium--sorted-ids tabularium--marked-rows))
                 (when-let* ((id (tabularium--id-at-point))) (list id)))))
    (unless ids
      (user-error "No row at point"))
    (let ((schema (tabularium--current-table))
          (rows '()))
      (dolist (id ids)
        (when-let* ((data (tabularium--get-row-by-id id)))
          (push data rows)))
      (setq rows (nreverse rows))
      (tabularium--add-to-kill-ring schema rows)
      (when tabularium--marked-rows
        (setq tabularium--marked-rows nil)
        (tabularium--view-update-mark-display))
      (message "Copied %d %s" (length rows)
               (if (= 1 (length rows)) "row" "rows")))))

(defun tabularium-view-cut ()
  "Cut row at point, or all marked rows as a batch.
Clears marks after cutting.  Undoable."
  (interactive)
  (tabularium--ensure-writable "cut rows")
  (let ((ids (or (and tabularium--marked-rows
                      (tabularium--sorted-ids tabularium--marked-rows))
                 (when-let* ((id (tabularium--id-at-point))) (list id)))))
    (unless ids
      (user-error "No row at point"))
    ;; Through the same path as `D': a cut is a delete that keeps a
    ;; copy, so that its children are checked and snapshotted alike.
    (let* ((schema (tabularium--current-table))
           (children (tabularium--child-rows-deep ids))
           (rows (delq nil (mapcar #'tabularium--get-row-by-id ids))))
      (tabularium--check-delete-policy ids children)
      (tabularium-db-with-transaction tabularium--db
        (tabularium--delete-rows ids children)
        (tabularium--add-to-kill-ring schema rows)
        (setq tabularium--marked-rows nil))
      (tabularium--invalidate-data-cache)
      (let ((line (line-number-at-pos)))
        (revert-buffer)
        (goto-char (point-min))
        (forward-line (1- (min line (count-lines (point-min) (point-max))))))
      (tabularium--view-update-mark-display)
      (message "Cut %d %s" (length rows)
               (if (= 1 (length rows)) "row" "rows")))))

(defun tabularium-view-paste (&optional consume)
  "Paste the most recent kill ring batch at point.
With prefix arg CONSUME, remove the batch from the kill ring once it is
pasted."
  (interactive "P")
  (tabularium--ensure-writable "paste")
  (unless tabularium--kill-ring
    (user-error "Kill ring is empty"))
  ;; Left in the ring until pasted, so that a batch the table refuses is
  ;; kept.
  (let* ((batch (tabularium--peek-kill-ring))
         (batch-type (tabularium--kill-ring-batch-type batch)))
    (if (eq batch-type 'columns)
        (tabularium--paste-column-batch
         batch consume
         (or (and (derived-mode-p 'tabularium-view-mode)
                  (tabularium--column-name-at-point))
             'last))
      (tabularium--paste-batch batch nil nil consume))))

(defun tabularium--paste-batch (batch &optional at-end before consumed)
  "Paste BATCH of rows into the open table.
In a table ordered by hand, the rows go before row BEFORE, the row at
point by default, or after the last when AT-END is non-nil or there is
no row to go before.  Elsewhere rows are ordered by their data, and the
pasted rows take the places their data gives them.

A row pasted into the table it came from keeps its key when no row
holds it, as when it was cut; otherwise its key is a new one.  A key of
text, or of several columns, is the row's data and is kept as it is.
With CONSUMED non-nil, the batch leaves the kill ring once its rows
are in, and undoing the paste puts it back."
  (tabularium--ensure-db)
  (let* ((schema (plist-get batch :schema))
         (rows (plist-get batch :rows))
         (current-schema (tabularium--current-table))
         (primary-name (tabularium--primary-key-name)))
    ;; A batch from another database carries that database's columns,
    ;; which the target table lacks: map by name, and say what does
    ;; not survive.
    (unless (equal schema current-schema)
      (let* ((known (cons primary-name (tabularium--stored-column-names-as-symbols)))
             (present (delete-dups (mapcan (lambda (e) (mapcar #'car e))
                                           (copy-tree rows))))
             (matched (cl-remove-if-not (lambda (c) (memq c known)) present))
             (dropped (cl-remove-if (lambda (c) (memq c known)) present)))
        (unless (cl-remove primary-name matched)
          (user-error
           "Cannot paste from `%s': no column here matches (%s)"
           schema (mapconcat #'symbol-name present ", ")))
        (unless (y-or-n-p
                 (tabularium--prompt "Paste %d row%s from `%s' into `%s'%s? "
                                     (length rows) (if (= 1 (length rows)) "" "s")
                                     schema current-schema
                                     (if dropped
                                         (format ", skipping %d unmatched column%s (%s)"
                                                 (length dropped)
                                                 (if (= 1 (length dropped)) "" "s")
                                                 (mapconcat #'symbol-name dropped ", "))
                                       "")))
          (user-error "Paste canceled"))
        (setq rows
              (mapcar (lambda (e)
                        (cl-remove-if-not (lambda (cell) (memq (car cell) known))
                                          e))
                      rows))))
    (let* ((order (tabularium--schema-order-column))
           (before (and order (not at-end)
                        (or before (tabularium--id-at-point))))
           (num-to-paste (length rows))
           (keep-keys (and (tabularium--assigned-key-p)
                           (equal schema current-schema)))
           (ops '())
           (ids '()))
      (tabularium-db-with-transaction tabularium--db
        (let* ((grouped (tabularium--order-group-columns))
               (group (and before (tabularium--order-group-of-row before)))
               ;; In a table ordered within groups, only the rows of the
               ;; group at point are placed there; any other goes after
               ;; the last of its own.
               (here-p (lambda (row)
                         (or (not grouped)
                             (and group
                                  (tabularium--order-same-group-p
                                   group (tabularium--order-group-of row))))))
               (slots (and order
                           (if grouped
                               (and group
                                    (tabularium--order-slots
                                     (cl-count-if here-p rows) before nil group))
                             (tabularium--order-slots num-to-paste before))))
               (places (car slots)))
          ;; The renumbering first, so that undoing the paste undoes it
          ;; last.
          (setq ops (reverse (cdr slots)))
          (dolist (row rows)
            (let ((data (copy-alist row)))
              ;; Its old place says nothing of where it goes now.
              (when (and order (not (funcall here-p row)))
                (setq data (assq-delete-all order data)))
              (when (and (tabularium--assigned-key-p)
                         (not (and keep-keys
                                   (tabularium-edit--key-free-p
                                    (alist-get primary-name data)))))
                (setq data (assq-delete-all primary-name data)))
              (pcase-let ((`(,id . ,written)
                           (tabularium--reporting-constraints
                             (tabularium--insert-row
                              data (and (funcall here-p row) (pop places))))))
                (push id ids)
                (push (list :type 'insert :row id :data written) ops)))))
        (setq ops (nreverse ops))
        (if consumed
            ;; Consumed: undoing it puts the batch back in the kill ring.
            (tabularium--undo-push (list :type 'paste
                                         :ops ops
                                         :batch batch))
          (tabularium--undo-push (list :type 'yank :ops ops))))
      (when consumed
        (setq tabularium--kill-ring (delq batch tabularium--kill-ring)))
      (setq ids (nreverse ids))
      (tabularium--invalidate-data-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((col (tabularium--column-name-at-point)))
          (revert-buffer)
          (tabularium--view-goto-position (car ids) col)))
      (message "%s %d %s%s"
               (if consumed "Pasted" "Yanked")
               num-to-paste
               (if (= 1 num-to-paste) "row" "rows")
               (cond ((and before (not at-end)) (format " before #%s" before))
                     (order " at the end")
                     (t (format " as %s" (tabularium-edit--id-span ids))))))))

(defun tabularium-edit--key-free-p (key)
  "Return non-nil when KEY is the key of no row of the open table."
  (and (not (tabularium--blank-p key))
       (null (tabularium-db-query
              tabularium--db
              (format "SELECT 1 FROM %s WHERE %s = ? LIMIT 1"
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (tabularium-db-sql-name (tabularium--primary-key-name)))
              (list key)))))

(defun tabularium-edit--id-span (ids)
  "Describe IDS, the keys of rows just made, for a message."
  (cond ((null (cdr ids)) (format "#%s" (car ids)))
        ((null (cddr ids)) (format "#%s and #%s" (car ids) (cadr ids)))
        (t (format "#%s to #%s" (car ids) (car (last ids))))))

(defun tabularium-view-paste-append (&optional consume)
  "Paste the most recent kill ring batch at end of table.
With prefix arg CONSUME, remove the batch from the kill ring once it is
pasted."
  (interactive "P")
  (tabularium--ensure-writable "paste rows")
  (unless tabularium--kill-ring
    (user-error "Kill ring is empty"))
  (let* ((batch (tabularium--peek-kill-ring))
         (batch-type (tabularium--kill-ring-batch-type batch)))
    (if (eq batch-type 'columns)
        (tabularium--paste-column-batch batch consume 'last)
      (tabularium--paste-batch batch t nil consume))))

(defun tabularium-view-duplicate (&optional use-alt-method)
  "Duplicate row at point or all marked rows.
With prefix argument USE-ALT-METHOD, use the alternative entry method.
Clears marks after duplicating.  Undoable."
  (interactive "P")
  (tabularium--ensure-writable "duplicate rows")
  (let ((ids (or (and tabularium--marked-rows
                      (tabularium--sorted-ids tabularium--marked-rows))
                 (when-let* ((id (tabularium--id-at-point))) (list id)))))
    (unless ids
      (user-error "No row at point"))
    (if (= 1 (length ids))
        (progn
          (tabularium--duplicate-with-method (car ids) use-alt-method)
          (setq tabularium--marked-rows nil)
          (tabularium--view-update-mark-display))
      (when (y-or-n-p (format "Duplicate %d rows? " (length ids)))
        (let ((primary-name (tabularium--primary-key-name))
              (ops '()))
          (tabularium-db-with-transaction tabularium--db
            (dolist (id ids)
              (let ((data (tabularium--get-row-by-id id)))
                (when data
                  ;; A new key for a copy of a numbered row; a key of
                  ;; text is the row's data, and a copy of it a clash.
                  (when (tabularium--assigned-key-p)
                    (setq data (assq-delete-all primary-name data)))
                  (pcase-let ((`(,new-id . ,written)
                               (tabularium--reporting-constraints
                                 (tabularium--insert-row data))))
                    (push (list :type 'insert :row new-id :data written) ops))))))
          (tabularium--undo-push (list :type 'multi :ops (nreverse ops)))
          (setq tabularium--marked-rows nil)
          (tabularium--invalidate-data-cache)
          (revert-buffer)
          (tabularium--view-update-mark-display)
          (message "Duplicated %d rows" (length ids)))))))

;;; ** 2.2 Hand Order of Rows

(defun tabularium-edit--read-hand-position (prompt &optional group)
  "Read a position in the open table's hand order with PROMPT.
Returns the position, from 1 to one past the last row: of GROUP, in a
table ordered within groups."
  (let* ((count (length (tabularium--hand-order nil group)))
         (n (read-number prompt)))
    (unless (and (integerp n) (<= 1 n (1+ count)))
      (user-error "Position %s is outside the %s (1 to %d)"
                  n (if group "group" "table") (1+ count)))
    n))

(defun tabularium-edit--order-group-of-rows (ids)
  "Return the one group of the hand order the rows IDS fall in.
Nil for a table ordered as a whole.  Signals when they fall in more
than one: a position counts the rows of one group."
  (when (tabularium--order-group-columns)
    (let ((group (tabularium--order-group-of-row (car ids))))
      (dolist (id (cdr ids))
        (unless (tabularium--order-same-group-p
                 group (tabularium--order-group-of-row id))
          (user-error "The rows differ in %s, within which they are ordered"
                      (tabularium--and-list
                       (mapcar (lambda (g) (format-message "`%s'" (tabularium--column-label g)))
                               (tabularium--order-group-columns))))))
      group)))

(defun tabularium-view-move (to-position)
  "Move row at point or all marked rows to TO-POSITION in the hand order.
Available in a table ordered by hand, one declaring `:order-column'.
TO-POSITION counts rows in that order from 1, the moved rows left out;
past the last row, they go at the end.  Only the order column is
written, and the keys stay as they are.  Clears marks after moving.
Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "move rows")
     (tabularium--require-hand-order "move rows")
     (let* ((count (if tabularium--marked-rows
                       (length tabularium--marked-rows)
                     1))
            (group (tabularium-edit--order-group-of-rows
                    (or tabularium--marked-rows
                        (list (or (tabularium--id-at-point)
                                  (user-error "No row at point"))))))
            (prompt (if (> count 1)
                        (format "Move %d marked rows to position: " count)
                      "Move row to position: ")))
       (list (tabularium-edit--read-hand-position prompt group)))))
  (tabularium--ensure-db)
  (tabularium--ensure-writable "move rows")
  (tabularium--require-hand-order "move rows")
  (let* ((ids (or (and tabularium--marked-rows
                       (copy-sequence tabularium--marked-rows))
                  (when-let* ((id (tabularium--id-at-point))) (list id)))))
    (unless ids
      (user-error "No row at point"))
    ;; In the order they stand now, which is the order they keep; in a
    ;; table ordered within groups, among the rows of their group.
    (let* ((group (tabularium-edit--order-group-of-rows ids))
           (ordered (tabularium--hand-order nil group))
           (moving (cl-remove-if-not (lambda (r) (member (car r) ids)) ordered))
           (rest (cl-remove-if (lambda (r) (member (car r) ids)) ordered))
           (before (car (nth (1- to-position) rest)))
           (col (tabularium--column-name-at-point))
           (ops '()))
      (tabularium-db-with-transaction tabularium--db
        (let ((slots (tabularium--order-slots (length moving) before ids group)))
          (setq ops (cdr slots))
          (cl-loop for row in moving
                   for value in (car slots)
                   unless (equal (cadr row) value)
                   do (setq ops (append ops (list (tabularium--order-set
                                                   (car row) (cadr row) value)))))))
      (when ops
        (tabularium--undo-push (list :type 'multi :ops ops
                                     :what (format "move %d %s"
                                                   (length moving)
                                                   (if (cdr moving) "rows" "row")))))
      (when tabularium--marked-rows
        (setq tabularium--marked-rows nil))
      (tabularium--invalidate-data-cache)
      (revert-buffer)
      (tabularium--view-update-mark-display)
      (tabularium--view-goto-position (car (car moving)) col)
      (message "Moved %d %s to position %d"
               (length moving)
               (if (cdr moving) "rows" "row")
               (min to-position (1+ (length rest)))))))

(defun tabularium-view-insert (&optional before)
  "Open a form for a new row placed before the row at point.
Available in a table ordered by hand, one declaring `:order-column':
the new row is given an order value between that row and the one above
it, renumbering only the order column when no gap is left.  With a
prefix argument, ask for the position the new row is to take.

BEFORE is the id of the row the new row goes before, or nil to place
it after the last."
  (interactive
   (progn
     (tabularium--ensure-writable "insert a row")
     (tabularium--require-hand-order "insert a row at a position")
     (list (if current-prefix-arg
               (let ((group (tabularium--order-group-of-row
                             (tabularium--id-at-point))))
                 (car (nth (1- (tabularium-edit--read-hand-position
                                "Insert new row at position: " group))
                           (tabularium--hand-order nil group))))
             (tabularium--id-at-point)))))
  (tabularium--ensure-writable "insert a row")
  (tabularium--require-hand-order "insert a row at a position")
  (tabularium--ensure-db)
  (tabularium--form-open-new-form before))

(defun tabularium-edit--ids-in-display-order (ids)
  "Return IDS in the order their rows are shown, those not shown last.
Keys follow the order rows were entered in; the view follows its sort."
  (let ((shown (save-excursion
                 (goto-char (point-min))
                 (let ((out '()))
                   (while (not (eobp))
                     (when-let* ((id (tabulated-list-get-id)))
                       (when (member id ids) (push id out)))
                     (forward-line 1))
                   (nreverse out)))))
    (append shown
            (sort (cl-remove-if (lambda (id) (member id shown)) (copy-sequence ids))
                  (lambda (a b) (string< (format "%s" a) (format "%s" b)))))))

(defun tabularium-edit--topmost-of-ids (ids)
  "Return whichever of IDS is displayed highest in the current buffer.
Row order follows the active sort, which may be descending or
multi-key, so the smallest id is not reliably the top row.  Returns nil
when none of IDS is on screen."
  (save-excursion
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (let ((id (tabulated-list-get-id)))
          (when (memq id ids)
            (throw 'found id)))
        (forward-line 1))
      nil)))

(defun tabularium-view-swap (id1 id2)
  "Swap the places of two rows, ID1 and ID2, in the hand order.
Available in a table ordered by hand, one declaring `:order-column':
the two rows exchange their order values, and their keys stay as they
are.  If exactly 2 rows are marked, swap them.  If >2 rows are marked,
suggest using move instead.  Otherwise swap the row at point with
another.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "swap rows")
     (tabularium--require-hand-order "swap rows")
     (cond
      ((and tabularium--marked-rows
            (> (length tabularium--marked-rows) 2))
       (user-error "Cannot swap more than two rows; `tabularium-view-move' reorders several"))
      ((and tabularium--marked-rows
            (= (length tabularium--marked-rows) 2))
       (let ((sorted (tabularium--sorted-ids tabularium--marked-rows)))
         (list (car sorted) (cadr sorted))))
      (t
       (let* ((first (or (tabularium--id-at-point)
                         (tabularium--read-row-id "First row ID: ")))
              (second (tabularium--read-row-id (format "Swap row %s with ID: " first))))
         (list first second))))))
  (tabularium--ensure-db)
  (tabularium--ensure-writable "swap rows")
  (tabularium--require-hand-order "swap rows")
  (when (equal id1 id2)
    (user-error "Cannot swap a row with itself"))
  (let* ((value-of (lambda (rows id) (cadr (assoc id rows))))
         (group (tabularium-edit--order-group-of-rows (list id1 id2)))
         (rows (tabularium--hand-order nil group))
         (ops '()))
    (unless (and (assoc id1 rows) (assoc id2 rows))
      (user-error "No row %s" (if (assoc id1 rows) id2 id1)))
    (tabularium-db-with-transaction tabularium--db
      ;; Two rows sharing a value, or without one, have no places to
      ;; exchange; the order column is renumbered first to give them some.
      (let ((v1 (funcall value-of rows id1))
            (v2 (funcall value-of rows id2)))
        (when (or (not (numberp v1)) (not (numberp v2)) (= v1 v2))
          (setq ops (cdr (tabularium--order-renumber rows)))
          (setq rows (tabularium--hand-order nil group))))
      (let ((v1 (funcall value-of rows id1))
            (v2 (funcall value-of rows id2)))
        (setq ops (append ops
                          (list (tabularium--order-set id1 v1 v2)
                                (tabularium--order-set id2 v2 v1))))))
    (tabularium--undo-push (list :type 'multi :ops ops
                                 :what (format "swap #%s and #%s" id1 id2)))
    (when tabularium--marked-rows
      (setq tabularium--marked-rows nil)
      (tabularium--view-update-mark-display))
    (tabularium--invalidate-data-cache)
    ;; Land on whichever of the two is displayed higher under the sort in
    ;; force, keeping the column.
    (let ((saved-col (tabularium--column-name-at-point)))
      (revert-buffer)
      (tabularium--view-goto-position
       (or (tabularium-edit--topmost-of-ids (list id1 id2)) id1)
       saved-col))
    (message "Swapped rows %s and %s" id1 id2)))

;;; ** 2.3 Deleting Rows

(defun tabularium-edit--composite-target-p (fk)
  "Return non-nil when FK points at a key of several columns."
  (let ((cols (plist-get fk :columns))
        (target (plist-get fk :target)))
    (and (consp cols) (consp target)
         (> (length cols) 1)
         (= (length cols) (length target)))))

(defun tabularium-edit--child-rows-sql (table column fk ids)
  "Return the query finding rows of TABLE whose COLUMN points at IDS via FK.

For an ordinary foreign key the ids *are* the key, so the match is a plain
`IN'.  For a foreign key over several columns they are `rowid's, which the
child knows nothing about---so the key values are read back out of
this table first and matched as a row value."
  (if (not (tabularium-edit--composite-target-p fk))
      (format "SELECT rowid, * FROM %s WHERE %s IN (%s)"
              (tabularium-db-sql-name table) (tabularium-db-sql-name column)
              (mapconcat (lambda (i)
                           (tabularium-db-sql-quote (format "%s" i)))
                         ids ", "))
    (let* ((cols (plist-get fk :columns))
           (target (plist-get fk :target))
           (mine (tabularium-db-sql-name (tabularium-schema-table)))
           (primary (tabularium-db-sql-name (tabularium--primary-key-name))))
      (format "SELECT rowid, * FROM %s WHERE (%s) IN (SELECT %s FROM %s WHERE %s IN (%s))"
              (tabularium-db-sql-name table)
              (tabularium-db-sql-names cols)
              (tabularium-db-sql-names target)
              mine primary
              (mapconcat (lambda (i)
                           (tabularium-db-sql-quote (format "%s" i)))
                         ids ", ")))))

(defun tabularium--child-rows (ids)
  "Return the rows in other schemata that point at IDS.

Each element is (TABLE COLUMN ACTION . ROWS), where ROWS are the
full rows so a cascade can be undone.  Only schemata sharing this
database file are consulted; a foreign key across files cannot be enforced
and is reported by the integrity check instead."
  (let ((me (tabularium--current-table))
        (file (tabularium--database-file))
        (primary (symbol-name (tabularium--primary-key-name)))
        out)
    (dolist (dep (tabularium-child-tables me))
      (let* ((child-name (car dep))
             (column-name (cadr dep))
             (fk (cddr dep))
             (child (tabularium--get-schema child-name))
             (cfile (and child (plist-get child :file))))
        (when (and child cfile file
                   (equal (file-truename (expand-file-name cfile))
                          (file-truename file))
                   ;; Only foreign keys pointing at the key being
                   ;; deleted matter.  One over several columns points
                   ;; at the whole key, `primary' then being `rowid'.
                   (or (tabularium-edit--composite-target-p fk)
                       (equal (format "%s" (or (tabularium--fk-target fk)
                                               primary))
                              primary)))
          (let* ((table (tabularium-schema-table child))
                 (rows (ignore-errors
                         (tabularium-db-query
                          tabularium--db
                          (tabularium-edit--child-rows-sql
                           table column-name fk ids)))))
            (when rows
              (push (list child-name column-name
                          (tabularium--fk-action fk) rows)
                    out))))))
    (nreverse out)))

(defun tabularium--child-rows-deep (ids)
  "Return the rows deleting IDS would change, in every generation.

`tabularium--child-rows' finds the rows pointing at IDS.  But a
cascade removes a child, and SQLite then removes that child's own
cascading children, without a word---so snapshotting one generation
let undo restore a visit and its labs, and not the results hanging off
the labs.  Each generation that cascades is looked up the same way, as
the table it is.

No row is listed twice for the same action: two foreign keys reaching one row
would restore it twice, which fails on its key.  The same shape as
`tabularium--child-rows', so everything that reads one reads this,
plus a fifth element: the table whose rows each generation points at."
  (let* ((me (tabularium--current-table))
         (seen (make-hash-table :test 'equal))
         (frontier (list (cons me ids)))
         out)
    (dolist (id ids)
      (puthash (list me id 'cascade) t seen))
    (while frontier
      (let ((next (pop frontier)))
        (dolist (c (tabularium--in-schema (car next)
                     (tabularium--child-rows (cdr next))))
          (let* ((child (car c))
                 (action (nth 2 c))
                 (fresh (cl-remove-if
                         (lambda (row)
                           (let ((k (list child
                                          (tabularium-edit--row-id-of child row)
                                          action)))
                             (prog1 (gethash k seen) (puthash k t seen))))
                         (nth 3 c))))
            (when fresh
              ;; Fifth, the table these rows point at: past the first
              ;; generation it is not the one being deleted from.
              (push (list child (nth 1 c) action fresh (car next)) out)
              ;; Only a cascade goes further: a row set to null is still
              ;; there, and a restricted one stops the delete outright.
              (when (eq action 'cascade)
                (setq frontier
                      (append frontier
                              (list (cons child
                                          (mapcar (lambda (r)
                                                    (tabularium-edit--row-id-of child r))
                                                  fresh)))))))))))
    ;; A row this delete removes is not also cleared by it, as in a table
    ;; that refers to itself.
    (delq nil
          (mapcar (lambda (c)
                    (if (not (eq (nth 2 c) 'set-null))
                        c
                      (let ((kept (cl-remove-if
                                   (lambda (row)
                                     (gethash (list (car c)
                                                    (tabularium-edit--row-id-of (car c) row)
                                                    'cascade)
                                              seen))
                                   (nth 3 c))))
                        (when kept
                          (list (car c) (nth 1 c) 'set-null kept (nth 4 c))))))
                  (nreverse out)))))

(defun tabularium--check-delete-policy (ids children)
  "Signal when deleting IDS would violate a `restrict' foreign key.
CHILDREN is what `tabularium--child-rows-deep' returned, whose
fifth element names the table each row points at.  The condition is
`tabularium-row-has-children', whose `:children' are the tables that
refuse, each with the number of its rows that do, as (TABLE . COUNT)."
  (let ((restricting (cl-remove-if-not (lambda (c) (eq (nth 2 c) 'restrict))
                                       children)))
    (when restricting
      (let* ((c (car restricting))
             (n (length (nth 3 c)))
             (at (nth 4 c)))
        ;; A row further down points at a row the cascade would remove,
        ;; not at this one.
        (tabularium--refuse
         'tabularium-row-has-children
         (list :table (tabularium--current-table) :row ids
               :children (let ((counts '()))
                           (dolist (r restricting (nreverse counts))
                             (cl-incf (alist-get (car r) counts 0 nil #'equal)
                                      (length (nth 3 r))))))
         "%d row%s in `%s' still refer%s to %s; delete %s first"
         n (if (= 1 n) "" "s")
         (car c)
         (if (= 1 n) "s" "")
         (if (or (null at) (equal at (tabularium--current-table)))
             "the rows being deleted"
           (format-message "rows in `%s' that this would delete" at))
         (if (= 1 n) "it" "them"))))))

(defun tabularium--delete-prompt (ids children)
  "Return the confirmation prompt for deleting IDS.
Names what will happen to CHILDREN, so a cascade is agreed to rather
than discovered."
  (let* ((groups
          ;; One clause per table and action, however many foreign keys
          ;; reach it.
          (let (acc)
            (dolist (c children)
              (unless (eq (nth 2 c) 'restrict)
                (let ((k (cons (car c) (nth 2 c))))
                  (setf (alist-get k acc nil nil #'equal)
                        (+ (length (nth 3 c))
                           (alist-get k acc 0 nil #'equal))))))
            (nreverse acc)))
         (clauses
          (mapcar
           (lambda (g)
             ;; Curled here: this whole string arrives as an argument,
             ;; and `tabularium--prompt' substitutes the template only.
             (format-message "%s %d in `%s'"
                             (pcase (cdar g)
                               ('cascade "deleting")
                               ;; Not "orphaning": `t o' calls a row an orphan
                               ;; when its foreign key names nothing, and an
                               ;; empty one names nothing on purpose.
                               ('set-null "clearing")
                               (_ "leaving"))
                             (cdr g)
                             (tabularium-table-label (caar g))))
           groups))
         ;; Past three tables the question gives a count, as the rest of
         ;; the package does, and the last clause takes an "and".
         (shown (tabularium--first-three clauses))
         (extra (mapconcat
                 (lambda (c) (concat ", " c))
                 ;; Counted by what came in, not by what is shown: three
                 ;; clauses and a count of one more is four either way.
                 (if (> (length clauses) 3)
                     (append (butlast shown)
                             (list (concat "and " (car (last shown)))))
                   shown)
                 "")))
    (format "Delete %d %s%s? "
            (length ids)
            (if (= 1 (length ids)) "row" "rows")
            extra)))

(defun tabularium-edit--row-id-of (name row)
  "Return the id of ROW, a row of schema NAME read with its rowid first.

The rowid itself for a table keyed on several columns; otherwise the
key's value, found by its position---not the first column, which is
the key only when the key happens to be declared first."
  (let ((key (tabularium--key-name-of name)))
    (if (eq key 'rowid)
        (car row)
      (let ((columns (cl-remove-if #'tabularium--computed-column-p
                                   (plist-get (tabularium--get-schema name)
                                              :columns))))
        (nth (cl-position key columns :key (lambda (f) (plist-get f :name)))
             (cdr row))))))

(defun tabularium-edit--snapshot-dependents (children)
  "Return undo operations restoring CHILDREN, before the delete reaches them.

Covers both actions that change a child: `cascade' removes it and
`set-null' empties its child key.  Each operation records which in
`:via', so the undo message can say how the rows were connected to the
delete.

SQLite performs the cascade itself and reports nothing, so the rows
have to be read while they still exist.  Without this an undo would
restore the parent and leave its children gone for good---the one
outcome a referential action is supposed to prevent."
  (let (ops)
    (dolist (c children)
      (let* ((name (car c))
             (action (nth 2 c))
             (child (tabularium--get-schema name))
             (columns (cl-remove-if #'tabularium--computed-column-p
                                    (plist-get child :columns)))
             (names (mapcar (lambda (f) (plist-get f :name)) columns))
             ;; Every column the foreign key spans: a foreign key over
             ;; several columns is nulled in all of them, not only
             ;; where it is declared.
             (fk (tabularium-column-fk
                  (cl-find-if (lambda (f) (eq (plist-get f :name) (nth 1 c)))
                              columns)))
             (spanned (or (and fk (consp (plist-get fk :columns))
                               (plist-get fk :columns))
                          (list (nth 1 c)))))
        (dolist (row (nth 3 c))
          ;; `tabularium--child-rows' puts the rowid first, so that a
          ;; child keyed on several columns can still be named.
          (let ((data (cl-mapcar #'cons names (cdr row)))
                (id (tabularium-edit--row-id-of name row)))
            (pcase action
              ('cascade
               (push (list :type 'delete :schema name :row id :data data
                           :via action)
                     ops))
              ;; Not deleted, but changed: SQLite nulls the foreign key
              ;; unreported, so undo restores it.
              ('set-null
               (dolist (col spanned)
                 (push (list :type 'update :schema name :row id
                             :column col :old (alist-get col data) :new nil
                             :via action)
                       ops))))))))
    (nreverse ops)))

(defun tabularium--delete-rows (ids children)
  "Delete the rows IDS of the open schema, recording how to undo it.

CHILDREN is what `tabularium--child-rows' found for IDS.  The rows
the delete reaches in them are snapshotted first, and a delete that
reached other tables is recorded in every one of them, so it can be
undone from any.  Returns the operation recorded.

Apart from `tabularium-view-delete' so that it can be tested whole:
the question and the redisplay are the command\'s, the history is this."
  (let ((ops '()))
    (tabularium-db-with-transaction tabularium--db
      ;; Cascading rows are snapshotted before the parent goes, so
      ;; that undo can put them back: SQLite deletes them unreported.
      (dolist (op (tabularium-edit--snapshot-dependents children))
        (push op ops))
      (dolist (id ids)
        ;; A row already gone---a stale mark---is skipped: recorded,
        ;; its undo would insert an empty row.
        (when-let* ((data (tabularium--get-row-by-id id)))
          ;; Named explicitly: undone from a child table, an op with
          ;; no `:schema' would be restored into *that* table.
          (push (list :type 'delete :row id :data data
                      :schema (tabularium--current-table))
                ops)
          (tabularium-db-delete tabularium--db
                                (tabularium-schema-table)
                                (tabularium--primary-key-name)
                                id)))
      (when ops
        (let* ((op (tabularium--as-one-operation (nreverse ops)))
               (tables (delete-dups
                        (cons (tabularium--current-table)
                              (delq nil (mapcar (lambda (o) (plist-get o :schema))
                                                (plist-get op :ops)))))))
          (if (cdr tables)
              ;; It reached other tables, so it is theirs too.
              (let ((shared (append (list :shared (cl-incf tabularium--shared-op-counter)
                                          :tables tables)
                                    op)))
                (tabularium--record-shared shared)
                shared)
            (tabularium--undo-push op)
            op))))))

(defun tabularium-view-delete ()
  "Delete row at point or all marked rows.
Clears marks after deleting.  Undoable."
  (interactive)
  (tabularium--ensure-writable "delete rows")
  (let ((ids (or (and tabularium--marked-rows
                      (tabularium--sorted-ids tabularium--marked-rows))
                 (when-let* ((id (tabularium--id-at-point))) (list id)))))
    (unless ids
      (user-error "No row at point"))
    ;; Counted before the question, so that the answer says what happens
    ;; to them.
    (let ((children (tabularium--child-rows-deep ids)))
      (tabularium--check-delete-policy ids children)
      (when (yes-or-no-p (tabularium--delete-prompt ids children))
        (tabularium-db-with-transaction tabularium--db
          (tabularium--delete-rows ids children)
          (setq tabularium--marked-rows nil))
        (tabularium--invalidate-data-cache)
        ;; Point stays on the same visual row, as in Dired, clamped to the
        ;; last data row.
        (let ((saved-line (line-number-at-pos))
              (saved-col (tabularium--column-name-at-point)))
          (revert-buffer)
          (goto-char (point-min))
          (forward-line (1- saved-line))
          (when (or (eobp)
                    (null (tabulated-list-get-id)))
            (goto-char (point-max))
            (forward-line -1)
            (beginning-of-line))
          (when saved-col
            (tabularium--view-goto-column saved-col)))
        (tabularium--view-update-mark-display)
        (message "Deleted %d %s"
                 (length ids)
                 (if (= 1 (length ids)) "row" "rows"))))))

;;; ** 2.4 Frozen Rows

(defface tabularium-frozen-row
  '((((class color) (background dark))
     :background "#1e2a3a" :extend t)
    (((class color) (background light))
     :background "#eaf2ff" :extend t)
    (t :inherit highlight :extend t))
  "Face for frozen rows in `tabularium-view-mode'.
It shades the whole line, beneath the faces of its cells, so that a
highlighted cell keeps its highlight; a frozen row that is also marked
is shown in the marked face."
  :group 'tabularium-faces)

(defun tabularium--view-update-frozen-display ()
  "Shade the frozen rows of the view in `tabularium-frozen-row'.
As the zebra stripes are, the shade is appended to the text of the line,
its newline included, so that it yields to the faces the cells already
have: a highlighted cell of a frozen row keeps its highlight.  The shade
of an earlier call is removed first."
  (with-silent-modifications
    (let ((pos (point-min)))
      (while (setq pos (text-property-not-all pos (point-max)
                                              'tabularium-frozen-shade nil))
        (let ((shade (get-text-property pos 'tabularium-frozen-shade))
              (end (next-single-property-change pos 'tabularium-frozen-shade
                                                nil (point-max))))
          (tabularium--map-face-runs
           pos end (lambda (value) (tabularium--face-without value shade)))
          (remove-list-of-text-properties pos end '(tabularium-frozen-shade))
          (setq pos end))))
    (when tabularium--frozen-ids
      ;; A face of its own, recognized by identity when it is removed.
      (let ((shade (list :inherit 'tabularium-frozen-row)))
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (when-let* ((id (tabulated-list-get-id)))
              (when (member id tabularium--frozen-ids)
                (let ((start (line-beginning-position))
                      (end (min (point-max) (1+ (line-end-position)))))
                  (tabularium--append-face start end shade)
                  (put-text-property start end 'tabularium-frozen-shade shade))))
            (forward-line 1)))))))

(defun tabularium-view-freeze ()
  "Freeze rows to the top of the view.
With rows marked, freezes all marked rows and clears the marks;
otherwise freezes the row at point.  Mirrors the marked-or-at-point
behavior of the registry's action commands.  Undoable."
  (interactive)
  (tabularium--undo-push (list :type 'freeze-change
                               :old-frozen (copy-sequence tabularium--frozen-ids)))
  (if tabularium--marked-rows
      (let ((count 0))
        ;; Appended, not pushed, since `tabularium--frozen-ids' is
        ;; drawn in order.  Marked ids are sorted, so that a batch
        ;; reads in table order.
        (dolist (id (tabularium--sorted-ids tabularium--marked-rows))
          (unless (member id tabularium--frozen-ids)
            (setq tabularium--frozen-ids
                  (append tabularium--frozen-ids (list id)))
            (cl-incf count)))
        (setq tabularium--marked-rows nil)
        (tabularium--view-update-mark-display)
        (revert-buffer)
        (message "Froze %d marked %s (%d frozen in all)"
                 count (if (= count 1) "row" "rows")
                 (length tabularium--frozen-ids)))
    (when-let* ((id (tabularium--id-at-point)))
      (if (member id tabularium--frozen-ids)
          (message "Row #%s is already frozen" id)
        (setq tabularium--frozen-ids
              (append tabularium--frozen-ids (list id)))
        (revert-buffer)
        (message "Froze row #%s (%d frozen)"
                 id (length tabularium--frozen-ids))))))

(defun tabularium-view-unfreeze ()
  "Unfreeze rows.
With rows marked, unfreezes all marked rows and clears the marks;
otherwise unfreezes the row at point.  Mirrors the marked-or-at-point
behavior of the registry's action commands.  Use
`tabularium-view-unfreeze-all' to clear every frozen row at once.
Undoable."
  (interactive)
  (tabularium--undo-push (list :type 'freeze-change
                               :old-frozen (copy-sequence tabularium--frozen-ids)))
  (if tabularium--marked-rows
      (let ((count 0))
        (dolist (id tabularium--marked-rows)
          (when (member id tabularium--frozen-ids)
            (setq tabularium--frozen-ids (delete id tabularium--frozen-ids))
            (cl-incf count)))
        (setq tabularium--marked-rows nil)
        (tabularium--view-update-mark-display)
        (revert-buffer)
        (message "Unfroze %d marked %s (%d still frozen)"
                 count (if (= count 1) "row" "rows")
                 (length tabularium--frozen-ids)))
    (when-let* ((id (tabularium--id-at-point)))
      (if (member id tabularium--frozen-ids)
          (progn
            (setq tabularium--frozen-ids (delete id tabularium--frozen-ids))
            (revert-buffer)
            (message "Unfroze row #%s (%d still frozen)"
                     id (length tabularium--frozen-ids)))
        (message "Row #%s is not frozen" id)))))

(defun tabularium-view-unfreeze-all ()
  "Unfreeze all frozen rows.  Undoable."
  (interactive)
  (if (null tabularium--frozen-ids)
      (message "No frozen rows")
    (tabularium--undo-push (list :type 'freeze-change
                                 :old-frozen (copy-sequence tabularium--frozen-ids)))
    (let ((count (length tabularium--frozen-ids)))
      (setq tabularium--frozen-ids nil)
      (revert-buffer)
      (message "Unfroze all %d rows" count))))

;;; * 3 Column Operations

;;; ** 3.1 Columns at Point

(defun tabularium--leading-columns ()
  "Return how many columns lead the view before its first data column.
The freeze indicator, while rows are frozen, and the ordinal, when the
schema asks for one."
  (+ (if tabularium--frozen-ids 1 0)
     (if (tabularium--schema-ordinal) 1 0)))

(defun tabularium--visible-column-names ()
  "Return the names of the data columns, in the order of the view."
  (mapcar (lambda (f) (plist-get f :name))
          (tabularium--view-ordered-visible-columns)))

(defun tabularium-edit--ordinal-at-point-p ()
  "Return non-nil when point is on the view's ordinal column."
  (and (derived-mode-p 'tabularium-view-mode)
       (tabularium--schema-ordinal)
       (eql (tabularium--current-column-index)
            (if tabularium--frozen-ids 1 0))))

(defun tabularium--refuse-ordinal-at-point (what)
  "Signal when point is on the ordinal, which cannot be WHAT.
The ordinal is the position of a row in the view as it is shown, not a
column of the table."
  (when (tabularium-edit--ordinal-at-point-p)
    (user-error "The ordinal numbers the rows as shown, and cannot be %s" what)))

(defun tabularium--column-name-at-point ()
  "Return the column name (symbol) at point in view mode, or nil.
Nil on the columns that lead the data: the freeze indicator and the
ordinal."
  (when (derived-mode-p 'tabularium-view-mode)
    (when-let* ((idx (tabularium--current-column-index)))
      ;; The columns as the view draws them, and past those that lead.
      (let ((visible (tabularium--visible-column-names))
            (adjusted-idx (- idx (tabularium--leading-columns))))
        (when (and (>= adjusted-idx 0) (< adjusted-idx (length visible)))
          (nth adjusted-idx visible))))))

(defun tabularium--current-column-index ()
  "Get the index of the column at point.
Column boundaries are computed from `tabularium--view-column-start-position'
so that this and `tabularium--view-move-to-column' agree exactly:
column I owns the half-open span from its own start position up to
the next column's start position (its content plus the trailing
separator), and the final column owns everything from its start
onward.  Point sitting on a column's start position therefore
always reads back as that column---not the previous one."
  (when (derived-mode-p 'tabularium-view-mode)
    (let* ((col (current-column))
           (ncols (length tabulated-list-format))
           (idx (1- ncols)))
      (cl-block scan
        (cl-loop for i from 0 below ncols
                 for start = (tabularium--view-column-start-position i)
                 for next = (if (< (1+ i) ncols)
                                (tabularium--view-column-start-position (1+ i))
                              most-positive-fixnum)
                 when (and (>= col start) (< col next))
                 do (setq idx i) (cl-return-from scan)))
      (when (< col (tabularium--view-column-start-position 0))
        (setq idx 0))
      idx)))

;;; ** 3.2 Column Order

(defun tabularium-view-reorder-columns ()
  "Interactively reorder columns."
  (interactive)
  (let* ((columns (tabularium--schema-columns))
         (current-order (or tabularium--column-order
                            (mapcar (lambda (f) (plist-get f :name)) columns)))
         (new-order '())
         (remaining (copy-sequence current-order)))
    (while remaining
      (let* ((choices (mapcar #'symbol-name remaining))
             (choice (tabularium--complete-column
                      (format "Column %d (of %d): "
                              (1+ (length new-order))
                              (length current-order))
                      choices nil t nil nil (car choices))))
        (push (intern choice) new-order)
        (setq remaining (delete (intern choice) remaining))))
    (tabularium--undo-push (list :type 'view-reorder
                                 :old-order tabularium--column-order))
    (setq tabularium--column-order (nreverse new-order))
    (revert-buffer)
    (message "Columns reordered")))

(defun tabularium-edit--move-column-by (step)
  "Move the column at point STEP places among the columns shown.
STEP is -1 for left and 1 for right.  The column changes places with its
visible neighbor, wherever the hidden columns are."
  (let* ((col (or (tabularium--column-name-at-point)
                  (user-error "No column at point")))
         (visible (tabularium--visible-column-names))
         (pos (cl-position col visible))
         (to (+ pos step))
         (neighbor (and (>= to 0) (nth to visible))))
    (when neighbor
      (let* ((prev-order tabularium--column-order)
             (saved-id (tabulated-list-get-id))
             (order (copy-sequence
                     (or tabularium--column-order
                         (mapcar (lambda (f) (plist-get f :name))
                                 (tabularium--schema-columns)))))
             (i (cl-position col order))
             (j (cl-position neighbor order)))
        (setf (nth i order) neighbor
              (nth j order) col)
        (setq tabularium--column-order order)
        (tabularium--undo-push (list :type 'view-reorder :old-order prev-order))
        (revert-buffer)
        ;; Follow the column so repeated moves keep working on it.
        (tabularium--view-goto-position saved-id col)))))

(defun tabularium-view-move-column-left ()
  "Move the current column one position left.
This reorders the buffer's display only (not the schema) and is
undoable."
  (interactive)
  (tabularium-edit--move-column-by -1))

(defun tabularium-view-move-column-right ()
  "Move the current column one position right.
This reorders the buffer's display only (not the schema) and is
undoable."
  (interactive)
  (tabularium-edit--move-column-by 1))

(defun tabularium-view-reset-column-order ()
  "Reset columns to schema-defined order.
Reorders the buffer's display only (not the schema).  Undoable."
  (interactive)
  (tabularium--undo-push (list :type 'view-reorder
                               :old-order tabularium--column-order))
  (setq tabularium--column-order nil)
  (revert-buffer)
  (message "Column order reset to default"))

(defun tabularium-view-column-move (selected target)
  "Move SELECTED columns (a list of symbols) to follow TARGET.
TARGET nil means move to the end.  TARGET `__first__' means move
to the beginning (after the primary key column).  After rather than
before: the column named is the one the moved ones come to follow.
This reorders the schema and saves.  Undoable."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (primary (tabularium--primary-key-name))
          (all-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
          (movable (cl-remove-if
                    (lambda (f) (eq (plist-get f :name) primary))
                    columns))
          (movable-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) movable))
          (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                           (let ((col (tabularium--column-name-at-point)))
                             (when (and col (not (eq col primary)))
                               col))))
          (sel-candidates (append (when at-point-name
                                    (list (format "<<POINT>> %s"
                                                  (symbol-name at-point-name))))
                                  movable-names))
          (selected (tabularium--complete-columns
                     "Move columns [comma-separated]: " sel-candidates nil t nil nil
                     (when at-point-name
                       (format "<<POINT>> %s" (symbol-name at-point-name)))))
          (sel-syms (mapcar (lambda (s)
                              (if (string-prefix-p "<<POINT>> " s)
                                  at-point-name
                                (intern s)))
                            selected))
          (sel-syms (delete-dups sel-syms))
          (sel-names (mapcar #'symbol-name sel-syms))
          (remaining (cl-remove-if (lambda (n) (member n sel-names)) all-names))
          (tgt-at-point (when (and at-point-name
                                   (not (memq at-point-name sel-syms))
                                   (member (symbol-name at-point-name) remaining))
                          at-point-name))
          (tgt-candidates (append (when tgt-at-point
                                    (list (format "<<POINT>> %s"
                                                  (symbol-name tgt-at-point))))
                                  (list "<<FIRST>>" "<<LAST>>")
                                  remaining))
          (tgt-default (if tgt-at-point
                           (format "<<POINT>> %s" (symbol-name tgt-at-point))
                         "<<FIRST>>"))
          (target-choice (tabularium--complete-column "Move after: " tgt-candidates nil t
                                                      nil nil tgt-default))
          (after-col (cond
                      ((string= target-choice "<<FIRST>>") '__first__)
                      ((string= target-choice "<<LAST>>") nil)
                      ((string-prefix-p "<<POINT>> " target-choice) tgt-at-point)
                      (t (intern target-choice)))))
     (list sel-syms after-col)))
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         ;; The table's columns, and the ones being moved, under names
         ;; of their own.
         (columns (plist-get plist :columns))
         (old-order (mapcar (lambda (f) (plist-get f :name)) columns))
         (primary (tabularium--primary-key-name))
         (selected (if (listp selected) selected (list selected)))
         (remaining (cl-remove-if (lambda (f)
                                    (member (plist-get f :name) selected))
                                  columns))
         (moved-columns (cl-remove-if-not (lambda (f)
                                            (member (plist-get f :name) selected))
                                          columns))
         (pos (cond
               ((eq target '__first__)
                (1+ (or (cl-position-if
                         (lambda (f) (eq (plist-get f :name) primary))
                         remaining)
                        0)))
               ((null target) (length remaining))
               (t (let ((at (cl-position-if
                             (lambda (f) (eq (plist-get f :name) target))
                             remaining)))
                    (if at (1+ at) (length remaining))))))
         (new-columns (append (seq-take remaining pos)
                              moved-columns
                              (seq-drop remaining pos))))
    (setf (cdr schema) (plist-put plist :columns new-columns))
    (tabularium--save-schema-to-file schema-name)
    (tabularium--undo-push
     (list :type 'reorder-columns :old-order old-order))
    (tabularium--invalidate-cache)
    (setq tabularium--column-order nil)
    (when (derived-mode-p 'tabularium-view-mode)
      (let ((saved-id (tabulated-list-get-id)))
        (revert-buffer)
        (tabularium--view-goto-position saved-id (car selected))))
    (message "Moved %d column%s" (length selected)
             (if (= 1 (length selected)) "" "s"))))

(defun tabularium-view-column-swap (col-a col-b)
  "Swap positions of columns COL-A and COL-B in the schema.
Undoable."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (all-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
          (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                           (tabularium--column-name-at-point)))
          (first-candidates (append (when at-point-name
                                      (list (format "<<POINT>> %s" (symbol-name at-point-name))))
                                    all-names))
          (first-choice (tabularium--complete-column
                         "Swap column: " first-candidates nil t))
          (first (if (string-prefix-p "<<POINT>> " first-choice)
                     at-point-name
                   (intern first-choice)))
          (rest (cl-remove (symbol-name first) all-names :test #'string=))
          (second (intern (tabularium--complete-column
                           (tabularium--prompt "Swap `%s' with: "
                                               (tabularium--column-label first))
                           rest nil t))))
     (list first second)))
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (columns (plist-get plist :columns))
         (old-order (mapcar (lambda (f) (plist-get f :name)) columns))
         (idx-a (cl-position-if (lambda (f) (eq (plist-get f :name) col-a)) columns))
         (idx-b (cl-position-if (lambda (f) (eq (plist-get f :name) col-b)) columns)))
    (unless (and idx-a idx-b)
      (user-error "Column not found"))
    (let ((column-a (nth idx-a columns))
          (new-columns (copy-sequence columns)))
      (setf (nth idx-a new-columns) (nth idx-b columns))
      (setf (nth idx-b new-columns) column-a)
      (setf (cdr schema) (plist-put plist :columns new-columns))
      (tabularium--save-schema-to-file schema-name)
      (tabularium--undo-push
       (list :type 'reorder-columns :old-order old-order))
      (tabularium--invalidate-cache)
      (setq tabularium--column-order nil)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id)))
          (revert-buffer)
          (tabularium--view-goto-position saved-id col-a)))
      (message "Swapped columns `%s' and `%s'" col-a col-b))))

;;; ** 3.3 Adding and Deleting Columns

(defvar tabularium-edit--shorthand-column-history nil
  "Minibuffer history for shorthand specifications of a single column.")

(defun tabularium-edit--parse-shorthand-column (spec)
  "Parse SPEC, one shorthand token, into a single column plist.
SPEC has the same `NAME:TYPE[:FLAG...]' shape as one token of
`tabularium--parse-shorthand', and the same flags: required (req),
long, and a pipe-separated choice list.  The `primary' flag is
rejected---a table has one primary key, settled when it was created,
and a column added later cannot become it.

Signals a `user-error' for an empty name, a missing or unknown type,
an unknown flag, or more than one token."
  (let ((tokens (split-string spec nil t)))
    (unless tokens
      (user-error "Shorthand: empty specification"))
    (when (cdr tokens)
      (user-error "Shorthand: one column at a time, not %d"
                  (length tokens)))
    (let* ((columns (tabularium--parse-shorthand (car tokens)))
           ;; `tabularium--parse-shorthand' prepends a row_id primary
           ;; when the spec declares none, which is right for a new
           ;; table and wrong here; the real column is the last one.
           (column (car (last columns))))
      (when (plist-get column :pk)
        (user-error
         "Shorthand: a column added to an existing table cannot be the primary key"))
      column)))

(defun tabularium-edit--read-new-column (columns)
  "Read one new column definition, by wizard or by shorthand.
COLUMNS is the current column list, used for numbering and to check
the new name against.  Offers the full wizard first, since it is the
one that explains itself; the shorthand is there for when the shape
of the column is already known.

Returns a column plist, or signals `user-error' if canceled."
  (let ((how (tabularium--read-action
              "Define column"
              '((?w "Wizard" "Build the column by questions, one property at a time.")
                (?s "Shorthand" "Write the column on one line, as name:type:flag.")))))
    (if (equal how "Shorthand")
        (let ((column (tabularium-edit--parse-shorthand-column
                       (read-string
                        "Column [name:type:flag...]: " nil
                        'tabularium-edit--shorthand-column-history))))
          (when (tabularium--column-by-name (plist-get column :name))
            (user-error "Column `%s' already exists" (plist-get column :name)))
          column)
      (or (tabularium--wizard-read-column (1+ (length columns)) columns)
          (user-error "Canceled")))))

;;;###autoload (autoload 'tabularium-view-column-add "tabularium" nil t)
(defun tabularium-view-column-add (name type prompt &optional default after-column column-plist)
  "Add a new column NAME with TYPE and PROMPT to the current table.
TYPE should be one of: text, integer, number, date, time, datetime,
choice, boolean.  DEFAULT, if given, is the column's default value.
AFTER-COLUMN is the column name (symbol) to insert after; the symbol
`__first__' means insert after the primary key column; nil means append.
COLUMN-PLIST, when non-nil, is a complete column definition (as produced
by the schema wizard) and supersedes NAME/TYPE/PROMPT/DEFAULT; it may
carry :choice, :boolean-pair, :complete, :required, :width, :long, and
a computed placeholder, all of which are persisted to the schema.

Interactively this always appends the new column at the end of the
table (use `tabularium-view-column-insert' to place a column at a
chosen position) and first asks how to define the column: the wizard
walks the full column-definition decision tree of the schema wizard,
validating any default against the column type, while the shorthand
takes a single `name:type:flag...' token.
This modifies both the database and the schema.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "add a column")
     (let* ((columns (tabularium--schema-columns))
            (fp (tabularium-edit--read-new-column columns)))
       (list (plist-get fp :name) (plist-get fp :type) (plist-get fp :label)
             (plist-get fp :default) nil fp))))
  (tabularium--ensure-writable "add a column")
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (primary (tabularium--primary-key-name))
         ;; A full wizard plist supersedes the scalar arguments.
         (new-column (if column-plist
                         (copy-sequence column-plist)
                       (let ((f (list :name name :type type :label prompt
                                      :complete (if (eq type 'text) 'historical nil))))
                         (when default (setq f (plist-put f :default default)))
                         f)))
         (col-name (plist-get new-column :name))
         (col-type (plist-get new-column :type))
         (col-default (plist-get new-column :default))
         (col-label (or (plist-get new-column :label) prompt ""))
         (sql-type (tabularium-db-sql-type tabularium--db col-type))
         ;; Only literal defaults become a SQL DEFAULT, which
         ;; back-fills existing rows; symbolic and function defaults
         ;; are applied by the form.  Quoted as a value.
         (sql-default-p (or (numberp col-default)
                            (and (stringp col-default)
                                 (not (string-empty-p col-default)))))
         (default-clause (if sql-default-p
                             (format " DEFAULT %s"
                                     (tabularium-db-sql-quote col-default))
                           ""))
         (width (or (plist-get new-column :width)
                    (max (length col-label)
                         (if sql-default-p (length (format "%s" col-default)) 10)
                         10))))
    (setq new-column (plist-put new-column :width width))
    ;; A computed column has no stored column, since a stored one
    ;; would shadow its formula.
    (unless (tabularium--computed-column-p new-column)
      (tabularium-db-execute tabularium--db
                             (format "ALTER TABLE %s ADD COLUMN %s %s%s"
                                     (tabularium-db-sql-name (tabularium-schema-table))
                                     (tabularium-db-sql-name col-name) sql-type
                                     default-clause)
                             nil)
      ;; SQLite applies a DEFAULT only to rows inserted afterward, so
      ;; the rows already there are filled in.
      (when sql-default-p
        (tabularium-db-execute tabularium--db
                               (format "UPDATE %s SET %s = %s WHERE %s IS NULL"
                                       (tabularium-db-sql-name (tabularium-schema-table))
                                       (tabularium-db-sql-name col-name)
                                       (tabularium-db-sql-quote col-default)
                                       (tabularium-db-sql-name col-name))
                               nil)))
    (let* ((schema (assoc schema-name tabularium-schemata))
           (plist (cdr schema))
           (columns (plist-get plist :columns)))
      (cond
       ((eq after-column '__first__)
        (let ((pk-pos (or (cl-position-if
                           (lambda (f) (eq (plist-get f :name) primary))
                           columns)
                          0)))
          (setq columns (append (seq-take columns (1+ pk-pos))
                                (list new-column)
                                (seq-drop columns (1+ pk-pos))))))
       (after-column
        (let ((pos (cl-position-if
                    (lambda (f) (eq (plist-get f :name) after-column))
                    columns)))
          (if pos
              (setq columns (append (seq-take columns (1+ pos))
                                    (list new-column)
                                    (seq-drop columns (1+ pos))))
            (setq columns (append columns (list new-column))))))
       (t
        (setq columns (append columns (list new-column)))))
      (setf (cdr schema) (plist-put plist :columns columns))
      (tabularium--save-schema-to-file schema-name)
      (tabularium--undo-push
       (list :type 'add-column :column col-name :column-plist new-column)))
    (tabularium--invalidate-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (let ((saved-id (tabulated-list-get-id)))
        (revert-buffer)
        (tabularium--view-goto-position saved-id col-name)))
    (message "Added column `%s' (%s)%s" (tabularium--column-label col-name) col-type
             (cond ((eq after-column '__first__)
                    (format-message " after `%s'" (tabularium--column-label primary)))
                   (after-column (format-message " after `%s'"
                                                 (tabularium--column-label after-column)))
                   (t " at end")))))

(defun tabularium-view-column-insert (name type prompt &optional default before-column column-plist)
  "Insert a new empty column NAME with TYPE and PROMPT before BEFORE-COLUMN.
DEFAULT, if given, is the column's default value.  COLUMN-PLIST, when
non-nil, is a complete column definition (as from the schema wizard) and
supersedes NAME/TYPE/PROMPT/DEFAULT.
Like `tabularium-view-column-add' but inserts before rather than
after, offering the same choice between the full column-definition
wizard and a one-line shorthand."
  (interactive
   (progn
     (tabularium--ensure-writable "insert a column")
     (let* ((columns (tabularium--schema-columns))
            (fp (tabularium-edit--read-new-column columns))
            (col-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
            (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                             (tabularium--column-name-at-point)))
            (candidates (append (when at-point-name
                                  (list (format "<<POINT>> %s"
                                                (symbol-name at-point-name))))
                                (list "<<FIRST>>" "<<LAST>>")
                                col-names))
            (pos-default (if at-point-name
                             (format "<<POINT>> %s" (symbol-name at-point-name))
                           "<<FIRST>>"))
            (choice (tabularium--complete-column
                     "Insert before: " candidates nil t nil nil pos-default))
            (before (cond
                     ((string= choice "<<FIRST>>") '__first__)
                     ((string= choice "<<LAST>>") nil)
                     ((string-prefix-p "<<POINT>> " choice) at-point-name)
                     (t (intern choice)))))
       (list (plist-get fp :name) (plist-get fp :type) (plist-get fp :label)
             (plist-get fp :default) before fp))))
  (cond
   ((null before-column)
    (tabularium-view-column-add name type prompt default nil column-plist))
   ((eq before-column '__first__)
    (tabularium-view-column-add name type prompt default '__first__ column-plist))
   (t
    (let* ((columns (tabularium--schema-columns))
           (pos (cl-position-if
                 (lambda (f) (eq (plist-get f :name) before-column))
                 columns))
           (after (when (and pos (> pos 0))
                    (plist-get (nth (1- pos) columns) :name))))
      (if (or (null pos) (= pos 0))
          (tabularium-view-column-add name type prompt default '__first__ column-plist)
        (tabularium-view-column-add name type prompt default after column-plist))))))

(defun tabularium-edit--computed-dependents (names)
  "Return the computed columns that reference any column in NAMES.
NAMES is a list of column-name symbols.  A SQL-expression computed
column is searched textually for each name as a whole word; an elisp
one is searched through its printed form, which catches the usual
lookup of a column in the row with `alist-get'.  Neither is a parser,
so this errs toward reporting a dependency that is not there rather
than missing one that is---a false warning costs a keystroke, a missed
one costs the column."
  (let ((out '()))
    (dolist (f (tabularium--schema-columns))
      ;; The written form, not the compiled one: a formula names its
      ;; columns as symbols, and that is what a dependency scan reads.
      (let ((computation (plist-get f :computed)))
        (when computation
          (let ((text (if (stringp computation)
                          computation
                        (prin1-to-string computation))))
            (when (cl-some
                   (lambda (n)
                     (string-match-p
                      (format "\\_<%s\\_>" (regexp-quote (symbol-name n)))
                      text))
                   names)
              (push f out))))))
    (nreverse out)))

(defun tabularium-edit--confirm-computed-dependents (names)
  "Ask for confirmation when a computed column depends on one of NAMES.
Signal a `user-error' when the answer is negative.  A computed column
whose formula reads a deleted column fails at its next evaluation, and
the error then raised names neither column; the question therefore
lists the computed columns that depend on NAMES, those among NAMES
excepted."
  (let ((dependents (cl-remove-if
                     (lambda (f) (memq (plist-get f :name) names))
                     (tabularium-edit--computed-dependents names))))
    (when dependents
      (unless (yes-or-no-p
               (format "%s %s %s dependent computed column%s %s.  Proceed with the deletion? "
                       (if (= 1 (length names)) "Column" "Columns")
                       (mapconcat #'tabularium--column-label names ", ")
                       (if (= 1 (length names)) "has" "have")
                       (if (= 1 (length dependents)) "" "s")
                       (mapconcat #'tabularium--column-label dependents ", ")))
        (user-error "Canceled")))))

(defun tabularium-view-column-delete (names)
  "Delete one or more columns NAMES from the current table.
NAMES is a list of column name symbols.
This removes the columns and all their data from the database.
The primary key column cannot be deleted.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "delete a column")
     (let* ((columns (tabularium--schema-columns))
            (primary (tabularium--primary-key-name))
            (deletable (cl-remove-if
                        (lambda (f) (eq (plist-get f :name) primary))
                        columns))
            (choices (mapcar (lambda (f) (symbol-name (plist-get f :name))) deletable))
            (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                             (let ((col (tabularium--column-name-at-point)))
                               (when (and col (not (eq col primary)))
                                 col))))
            (candidates (append (when at-point-name
                                  (list (format "<<POINT>> %s"
                                                (symbol-name at-point-name))))
                                choices))
            (selected (tabularium--complete-columns
                       "Delete columns [comma-separated]: " candidates nil t nil nil
                       (when at-point-name
                         (format "<<POINT>> %s" (symbol-name at-point-name)))))
            (resolved (mapcar (lambda (s)
                                (if (string-prefix-p "<<POINT>> " s)
                                    at-point-name
                                  (intern s)))
                              selected)))
       (list (delete-dups resolved)))))
  (tabularium--ensure-writable "delete a column")
  (tabularium--ensure-db)
  (let* ((primary-name (tabularium--primary-key-name))
         ;; The visible order before the deletion, to find the column
         ;; point lands on.
         (pre-visible
          (when (derived-mode-p 'tabularium-view-mode)
            (mapcar (lambda (f) (plist-get f :name))
                    (cl-remove-if-not #'tabularium--view-column-visible-p
                                      (tabularium--schema-columns))))))
    (dolist (name names)
      (when (eq name primary-name)
        (user-error "Cannot delete the primary-key column")))
    ;; A join or pivot reading one of these would break with it, and so
    ;; would a foreign key pointing at it, displaying it, or scoped by it.
    (tabularium--refuse-derived-reads names)
    (tabularium--refuse-fk-reads names)
    (tabularium-edit--confirm-computed-dependents names)
    (unless (yes-or-no-p (format "Delete %d column%s and all %s data? "
                                 (length names)
                                 (if (= 1 (length names)) "" "s")
                                 (if (= 1 (length names)) "its" "their")))
      (user-error "Canceled"))
    (let ((ops (mapcar #'tabularium--delete-column names)))
      (tabularium--undo-push
       (if (cdr ops)
           (list :type 'multi :ops ops)
         (car ops))))
    (tabularium--invalidate-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (let* ((saved-id (tabulated-list-get-id))
             (saved-col (tabularium--column-name-at-point))
             (fallback-col
              (when (and pre-visible (member saved-col names))
                (let ((found-deleted nil)
                      (result nil))
                  (dolist (col pre-visible)
                    (if (member col names)
                        (setq found-deleted t)
                      (when (and found-deleted (not result))
                        (setq result col))))
                  (unless result
                    (let ((prev nil))
                      (dolist (col pre-visible)
                        (if (member col names)
                            (unless result (setq result prev))
                          (setq prev col)))))
                  result))))
        (revert-buffer)
        (tabularium--view-goto-position saved-id
                                        (if (member saved-col names)
                                            fallback-col
                                          saved-col))))
    (message "Deleted %d column%s" (length names)
             (if (= 1 (length names)) "" "s"))))

;;; ** 3.4 Copying and Pasting Columns

(defun tabularium-view-column-copy (columns)
  "Copy COLUMNS to the kill ring.
The batch holds the definition of each column and, for a stored column,
its values keyed by row; a computed column is copied as its definition
alone."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (all-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
          (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                           (tabularium--column-name-at-point)))
          (candidates (append (when at-point-name
                                (list (format "<<POINT>> %s"
                                              (symbol-name at-point-name))))
                              all-names))
          (selected (tabularium--complete-columns
                     "Copy columns [comma-separated]: " candidates nil t nil nil
                     (when at-point-name
                       (format "<<POINT>> %s" (symbol-name at-point-name)))))
          (resolved (mapcar (lambda (s)
                              (if (string-prefix-p "<<POINT>> " s)
                                  at-point-name
                                (intern s)))
                            selected)))
     (list (delete-dups resolved))))
  (tabularium--ensure-db)
  (let ((rows '()))
    (dolist (col columns)
      (let* ((column-plist (tabularium--column-by-name col))
             (name-str (symbol-name col))
             (primary-str (symbol-name (tabularium--primary-key-name)))
             ;; A computed column holds no values of its own, and the
             ;; table has no column of its name to read: its definition
             ;; is the whole of what is copied.
             (found (unless (tabularium--computed-column-p column-plist)
                      (tabularium-db-query
                       tabularium--db
                       (format "SELECT %s, %s FROM %s WHERE %s IS NOT NULL AND %s != ''"
                               (tabularium-db-sql-name primary-str)
                               (tabularium-db-sql-name name-str)
                               (tabularium-db-sql-name (tabularium-schema-table))
                               (tabularium-db-sql-name name-str)
                               (tabularium-db-sql-name name-str))
                       nil)))
             (col-data (mapcar (lambda (row) (cons (car row) (cadr row))) found)))
        (push (list :column col :column-plist (copy-sequence column-plist) :data col-data)
              rows)))
    (tabularium--add-to-kill-ring (tabularium--current-table)
                                  (nreverse rows) 'columns)
    (message "Copied %d column%s to the kill ring"
             (length columns) (if (= 1 (length columns)) "" "s"))))

(defun tabularium-edit--unique-column-label (label columns)
  "Return LABEL, or LABEL<2> and upward where one of COLUMNS bears it.
A label that carries a number already is renumbered, not given two."
  (let* ((shown (mapcar (lambda (c) (or (plist-get c :label)
                                        (symbol-name (plist-get c :name))))
                        columns))
         (base (if (string-match "\\`\\(.*\\)<\\([0-9]+\\)>\\'" label)
                   (match-string 1 label)
                 label)))
    (if (not (member label shown))
        label
      (let ((n 2))
        (while (member (format "%s<%d>" base n) shown)
          (setq n (1+ n)))
        (format "%s<%d>" base n)))))

(defun tabularium-edit--read-column-source (prompt)
  "Read a column of the open table for PROMPT, the one at point offered.
Returns its name, a symbol."
  (let* ((names (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                        (tabularium--schema-columns)))
         (at (and (derived-mode-p 'tabularium-view-mode)
                  (tabularium--column-name-at-point)))
         (choice (tabularium--complete-column
                  prompt (if at (cons (format "<<POINT>> %s" at) names) names)
                  nil t nil nil (and at (format "<<POINT>> %s" at)))))
    (if (string-prefix-p "<<POINT>> " choice) at (intern choice))))

(defun tabularium-edit--read-new-column-name (source)
  "Read the name of a copy of column SOURCE, the next free one offered.
Returns it as a symbol, checked: a column name in the SQL sense, and not
one the table has."
  (let* ((names (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                        (tabularium--schema-columns)))
         (answer (string-trim
                  (read-string (tabularium--prompt "Copy `%s' to: "
                                                   (tabularium--column-label source))
                               (tabularium--next-free-name
                                (symbol-name source)
                                (lambda (c) (member c names)))))))
    (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" answer)
      (user-error "`%s' is not a column name; use letters, digits, and underscores"
                  answer))
    (when (member answer names)
      (user-error "`%s' already names a column of this table" answer))
    (intern answer)))

(defun tabularium-edit--read-column-place (prompt default)
  "Read the place of a new column, for PROMPT, DEFAULT offered first.
Returns the column it follows, `__first__' for the place after the key,
or nil for the end."
  (let* ((names (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                        (tabularium--schema-columns)))
         (choice (tabularium--complete-column
                  prompt (append (list "<<FIRST>>" "<<LAST>>") names)
                  nil t nil nil (and default (symbol-name default)))))
    (cond ((equal choice "<<FIRST>>") '__first__)
          ((equal choice "<<LAST>>") nil)
          (t (intern choice)))))

(defun tabularium-view-column-duplicate (source new-name after copy-values)
  "Copy column SOURCE as NEW-NAME, placed after column AFTER.
The copy takes SOURCE's definition---type, constraints, foreign key,
formula---under SOURCE's label numbered on; with COPY-VALUES, its
values as well.  A computed column's copy computes its own.  AFTER is
a column name, `__first__' for the place after the key, or nil for
the end.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "duplicate columns")
     (let* ((source (tabularium-edit--read-column-source "Duplicate column: "))
            (new (tabularium-edit--read-new-column-name source))
            (after (tabularium-edit--read-column-place "Insert after: " source))
            (copy (and (not (tabularium--computed-column-p
                             (tabularium--column-by-name source)))
                       (y-or-n-p "Copy the values as well? "))))
       (list source new after copy))))
  (tabularium--ensure-writable "duplicate columns")
  (tabularium--ensure-db)
  (let* ((columns (tabularium--schema-columns))
         (column (or (tabularium--column-by-name source)
                     (user-error "No column named `%s'" source)))
         (copy (copy-sequence column)))
    (when (tabularium--column-by-name new-name)
      (user-error "`%s' already names a column of this table" new-name))
    ;; The table keeps one key; the copy is a column like any other.
    (cl-remf copy :pk)
    (cl-remf copy :auto-primary)
    (setq copy (plist-put copy :name new-name))
    (setq copy (plist-put copy :label
                          (tabularium-edit--unique-column-label
                           (or (plist-get column :label) (symbol-name source))
                           columns)))
    (tabularium-view-column-add new-name (plist-get copy :type)
                                (plist-get copy :label) nil after copy)
    (when (and copy-values (not (tabularium--computed-column-p column)))
      (tabularium-db-execute tabularium--db
                             (format "UPDATE %s SET %s = %s"
                                     (tabularium-db-sql-name (tabularium-schema-table))
                                     (tabularium-db-sql-name new-name)
                                     (tabularium-db-sql-name source))
                             nil)
      (tabularium--invalidate-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id)))
          (revert-buffer)
          (tabularium--view-goto-position saved-id new-name))))
    (message "Duplicated column `%s' as `%s'%s"
             (tabularium--column-label source) (tabularium--column-label new-name)
             (if (and copy-values (not (tabularium--computed-column-p column)))
                 ", with its values" ""))))

(defun tabularium-view-column-duplicate-data (source new-name after)
  "Copy the values of column SOURCE into a new text column NEW-NAME.
Only the values are copied, as the table shows them: computed values as
computed, keys as stored.  The copy has no type, foreign key, formula, or
constraint of its own.  It is placed after column AFTER, as for
`tabularium-view-column-duplicate'.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "copy a column's values")
     (let* ((source (tabularium-edit--read-column-source "Copy the values of column: "))
            (new (tabularium-edit--read-new-column-name source))
            (after (tabularium-edit--read-column-place "Insert after: " source)))
       (list source new after))))
  (tabularium--ensure-writable "copy a column's values")
  (tabularium--ensure-db)
  (let* ((columns (tabularium--schema-columns))
         (column (or (tabularium--column-by-name source)
                     (user-error "No column named `%s'" source)))
         (table (tabularium-schema-table))
         ;; Read before the column exists, in one order for both.
         (rowids (mapcar #'car (tabularium-db-query
                                tabularium--db
                                (format "SELECT rowid FROM %s ORDER BY rowid"
                                        (tabularium-db-sql-name table)))))
         (values (mapcar #'car (tabularium--export-compute-rows
                                (list column) "" "rowid"))))
    (when (tabularium--column-by-name new-name)
      (user-error "`%s' already names a column of this table" new-name))
    (tabularium-view-column-add
     new-name 'text nil nil after
     (list :name new-name :type 'text
           :label (tabularium-edit--unique-column-label
                   (or (plist-get column :label) (symbol-name source))
                   columns)))
    (tabularium-db-with-transaction tabularium--db
      (cl-loop for rowid in rowids
               for value in values
               do (tabularium-db-execute
                   tabularium--db
                   (format "UPDATE %s SET %s = ? WHERE rowid = ?"
                           (tabularium-db-sql-name table) (tabularium-db-sql-name new-name))
                   (list (and value (format "%s" value)) rowid))))
    (tabularium--invalidate-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (let ((saved-id (tabulated-list-get-id)))
        (revert-buffer)
        (tabularium--view-goto-position saved-id new-name)))
    (message "Copied the values of `%s' to `%s', as text"
             (tabularium--column-label source) (tabularium--column-label new-name))))

(defun tabularium-view-column-cut (columns)
  "Cut COLUMNS: copy to kill ring then delete from schema/database.
The primary key column cannot be cut.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "cut columns")
     (let* ((columns (tabularium--schema-columns))
            (primary (tabularium--primary-key-name))
            (deletable (cl-remove-if
                        (lambda (f) (eq (plist-get f :name) primary))
                        columns))
            (choices (mapcar (lambda (f) (symbol-name (plist-get f :name))) deletable))
            (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                             (let ((col (tabularium--column-name-at-point)))
                               (when (and col (not (eq col primary)))
                                 col))))
            (candidates (append (when at-point-name
                                  (list (format "<<POINT>> %s"
                                                (symbol-name at-point-name))))
                                choices))
            (selected (tabularium--complete-columns
                       "Cut columns [comma-separated]: " candidates nil t nil nil
                       (when at-point-name
                         (format "<<POINT>> %s" (symbol-name at-point-name)))))
            (resolved (mapcar (lambda (s)
                                (if (string-prefix-p "<<POINT>> " s)
                                    at-point-name
                                  (intern s)))
                              selected)))
       (list (delete-dups resolved)))))
  (tabularium--ensure-writable "cut columns")
  (tabularium--ensure-db)
  ;; A cut is a deletion that keeps a copy: what a deletion refuses, and
  ;; what it asks, a cut does too, and before anything is copied.
  (let ((primary-name (tabularium--primary-key-name)))
    (dolist (name columns)
      (when (eq name primary-name)
        (user-error "Cannot cut the primary-key column"))))
  (tabularium--refuse-derived-reads columns)
  (tabularium--refuse-fk-reads columns)
  (tabularium-edit--confirm-computed-dependents columns)
  ;; The visible order and point's position before the cut, while the
  ;; schema still has the columns.
  (let ((pre-visible
         (when (derived-mode-p 'tabularium-view-mode)
           (mapcar (lambda (f) (plist-get f :name))
                   (cl-remove-if-not #'tabularium--view-column-visible-p
                                     (tabularium--schema-columns)))))
        (pre-id (when (derived-mode-p 'tabularium-view-mode)
                  (tabulated-list-get-id)))
        (pre-col (when (derived-mode-p 'tabularium-view-mode)
                   (tabularium--column-name-at-point))))
    ;; Copied first, then deleted as a deletion does, so that the schema
    ;; lets go of whatever named the column.
    (tabularium-view-column-copy columns)
    (let ((ops (mapcar #'tabularium--delete-column columns)))
      (tabularium--undo-push
       (if (cdr ops)
           (list :type 'multi :ops ops)
         (car ops))))
    (tabularium--invalidate-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (let* ((cut-at-point (and pre-col (member pre-col columns)))
             (pos (and cut-at-point (cl-position pre-col pre-visible)))
             (fallback-col
              (when pos
                (or (cl-find-if (lambda (c) (not (member c columns)))
                                (reverse (seq-take pre-visible pos)))
                    (cl-find-if (lambda (c) (not (member c columns)))
                                (seq-drop pre-visible (1+ pos)))))))
        (revert-buffer)
        (tabularium--view-goto-position pre-id
                                        (if cut-at-point fallback-col pre-col))))
    (message "Cut %d column%s" (length columns)
             (if (= 1 (length columns)) "" "s"))))

(defun tabularium-edit--unique-column-name (base-name)
  "Return a unique column name symbol based on BASE-NAME.
Suffixes `_2', `_3' ... as every other duplicate in the package does."
  (intern (tabularium--next-free-name
           (symbol-name base-name)
           (lambda (c) (tabularium--column-by-name (intern c))))))

(defun tabularium--paste-column-batch (batch &optional consumed position)
  "Paste a column BATCH from the kill ring.
With CONSUMED non-nil, the batch leaves the kill ring once its columns
are in, and undoing the paste puts it back.
POSITION may be a column name symbol (paste before that column), the
symbol `__first__' (paste after the primary key), or `last' or nil
\(append at the end)."
  (tabularium--ensure-db)
  ;; What is being pasted, and what the table already has, under names
  ;; of their own.
  (let* ((pasted (plist-get batch :columns))
         (schema-name (tabularium--current-table))
         (primary (tabularium--primary-key-name))
         (columns (tabularium--schema-columns))
         (dropped 0)
         (before-column
          (cond
           ((eq position 'last) nil)
           ((eq position '__first__) '__first__)
           (t position)))
         (after-column
          (cond
           ((null before-column) nil)
           ((eq before-column '__first__) '__first__)
           (t (let ((pos (cl-position-if
                          (lambda (f) (eq (plist-get f :name) before-column))
                          columns)))
                (if (or (null pos) (<= pos 0))
                    '__first__
                  (plist-get (nth (1- pos) columns) :name))))))
         (ops '())
         (renamed '()))
    ;; Values are restored by row id, so any naming a row this table
    ;; lacks match nothing, which is said, since a donor with more
    ;; rows loses data.
    (let ((present (make-hash-table :test 'equal)))
      (dolist (r (tabularium-db-query
                  tabularium--db
                  (format "SELECT %s FROM %s" (tabularium-db-sql-name primary)
                          (tabularium-db-sql-name (tabularium-schema-table)))))
        (puthash (car r) t present))
      (dolist (col pasted)
        (dolist (pair (plist-get col :data))
          (unless (gethash (car pair) present)
            (cl-incf dropped)))))
    (dolist (col pasted)
      (let* ((orig-name (plist-get col :column))
             (name (tabularium-edit--unique-column-name orig-name))
             (column-plist (copy-sequence (plist-get col :column-plist)))
             (col-data (plist-get col :data))
             (name-str (symbol-name name))
             (sql-type (tabularium-db-sql-type
                        tabularium--db (plist-get column-plist :type)))
             (primary-str (symbol-name primary)))
        (unless (eq orig-name name)
          (push (cons orig-name name) renamed))
        (setq column-plist (plist-put column-plist :name name))
        ;; A computed column joins the schema only.  A stored column of
        ;; its name would be read in place of the formula.
        (unless (tabularium--computed-column-p column-plist)
          (tabularium-db-execute tabularium--db
                                 (format "ALTER TABLE %s ADD COLUMN %s %s"
                                         (tabularium-db-sql-name (tabularium-schema-table))
                                         (tabularium-db-sql-name name-str) sql-type)
                                 nil)
          ;; Batched: one commit for the whole column.
          (tabularium-db-with-transaction tabularium--db
            (dolist (pair col-data)
              (tabularium-db-execute
               tabularium--db
               (format "UPDATE %s SET %s = ? WHERE %s = ?"
                       (tabularium-db-sql-name (tabularium-schema-table))
                       (tabularium-db-sql-name name-str)
                       (tabularium-db-sql-name primary-str))
               (list (cdr pair) (car pair))))))
        (let* ((schema (assoc schema-name tabularium-schemata))
               (plist (cdr schema))
               (cur-columns (plist-get plist :columns))
               (pos (cond
                     ((eq after-column '__first__)
                      (1+ (or (cl-position-if
                               (lambda (f) (eq (plist-get f :name) primary))
                               cur-columns)
                              0)))
                     (after-column
                      (1+ (or (cl-position-if
                               (lambda (f) (eq (plist-get f :name) after-column))
                               cur-columns)
                              (length cur-columns))))
                     (t (length cur-columns))))
               (new-columns (append (seq-take cur-columns pos)
                                    (list column-plist)
                                    (seq-drop cur-columns pos))))
          (setf (cdr schema) (plist-put plist :columns new-columns))
          (setq after-column name))
        (push (list :type 'add-column :column name :column-plist column-plist) ops)))
    (tabularium--save-schema-to-file schema-name)
    ;; As a paste when the batch left the ring, so that undoing it puts
    ;; the batch back.
    (setq ops (nreverse ops))
    (tabularium--undo-push
     (cond (consumed (list :type 'paste :ops ops :batch batch))
           ((= 1 (length ops)) (car ops))
           (t (list :type 'multi :ops ops))))
    (when consumed
      (setq tabularium--kill-ring (delq batch tabularium--kill-ring)))
    (tabularium--invalidate-cache)
    (let ((first-name (when ops (plist-get (car ops) :column))))
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id)))
          (revert-buffer)
          (when first-name
            (tabularium--view-goto-position saved-id first-name)))))
    (let ((msg (format "Pasted %d column%s"
                       (length pasted)
                       (if (= 1 (length pasted)) "" "s"))))
      (when (> dropped 0)
        (setq msg (concat msg
                          (format "; %d value%s had no matching row here"
                                  dropped (if (= 1 dropped) "" "s")))))
      (when renamed
        (setq msg (concat msg " ("
                          (mapconcat (lambda (pair)
                                       (format "%s → %s" (car pair) (cdr pair)))
                                     (nreverse renamed) ", ")
                          ")")))
      (message "%s" msg))))

(defun tabularium-view-column-paste ()
  "Paste columns from the kill ring before a chosen column.
The target defaults to the column at point; `__first__' (shown as
<<FIRST>>) places the columns after the primary key and
<<LAST>> appends.  Errors unless the latest batch of the kill ring
is a set of columns.  The column-oriented counterpart to
`tabularium-view-paste'.  Undoable."
  (interactive)
  (tabularium--ensure-writable "paste columns")
  (let ((batch (tabularium--peek-kill-ring)))
    (unless batch
      (user-error "Kill ring is empty"))
    (unless (eq (tabularium--kill-ring-batch-type batch) 'columns)
      (user-error "The most recent kill-ring batch is rows, not columns"))
    (let* ((columns (tabularium--schema-columns))
           (col-names (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
           (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                            (tabularium--column-name-at-point)))
           (candidates (append (when at-point-name
                                 (list (format "<<POINT>> %s"
                                               (symbol-name at-point-name))))
                               (list "<<FIRST>>" "<<LAST>>")
                               col-names))
           (pos-default (if at-point-name
                            (format "<<POINT>> %s" (symbol-name at-point-name))
                          "<<LAST>>"))
           (choice (tabularium--complete-column "Paste columns before: "
                                                candidates nil t nil nil pos-default))
           (before (cond
                    ((string= choice "<<FIRST>>") '__first__)
                    ((string= choice "<<LAST>>") 'last)
                    ((string-prefix-p "<<POINT>> " choice) at-point-name)
                    (t (intern choice)))))
      (tabularium--paste-column-batch batch nil before))))

(defun tabularium-view-column-paste-append ()
  "Append columns from the kill ring at the end of the table.
Errors unless the latest batch of the kill ring is a set of columns.
The column-oriented counterpart to `tabularium-view-paste-append'.
Undoable."
  (interactive)
  (tabularium--ensure-writable "paste columns")
  (let ((batch (tabularium--peek-kill-ring)))
    (unless batch
      (user-error "Kill ring is empty"))
    (unless (eq (tabularium--kill-ring-batch-type batch) 'columns)
      (user-error "The most recent kill-ring batch is rows, not columns"))
    (tabularium--paste-column-batch batch nil 'last)))

;;; ** 3.5 Column Properties

(defun tabularium-view-column-formula (name formula)
  "Set or change the formula of computed column NAME.
Interactively, offers the computed columns with a `<<POINT>>' sentinel
for the one at point, then reads FORMULA with the column's current one
offered for editing.  An empty answer leaves the column uncomputed,
which is how a formula is removed.

The parallel of `tabularium-view-column-edit' for the one property that
command cannot usefully re-ask: editing a column from scratch would mean
retyping a formula to change a single operator.  Undoable."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (computed (cl-remove-if-not #'tabularium--computed-column-p columns))
          (at-point (and (derived-mode-p 'tabularium-view-mode)
                         (tabularium--column-name-at-point)))
          (at-point-computed
           (and at-point
                (cl-find-if (lambda (f) (eq (plist-get f :name) at-point))
                            computed)))
          (choices (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                           computed)))
     (unless computed
       (user-error "This table has no computed columns"))
     (let* ((picked (tabularium--complete-column
                     "Formula for column: "
                     (if at-point-computed (cons "<<POINT>>" choices) choices)
                     nil t nil nil
                     (if at-point-computed "<<POINT>>" (car choices))))
            (col (if (equal picked "<<POINT>>") at-point (intern picked)))
            (column (tabularium--column-by-name col)))
       (list col
             (tabularium--wizard-read-formula
              (format "Formula for %s: " col)
              (tabularium--wizard-formula-of column)
              (plist-get column :type))))))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (columns (plist-get plist :columns))
         (column (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns)))
    (unless column
      (user-error "No such column: %s" name))
    (let* ((old (plist-get column :computed))
           (new-column (plist-put (copy-sequence column) :computed
                                  (and formula
                                       (list 'tabularium-compute formula)))))
      (tabularium--undo-push
       (list :type 'formula-change :column name :old-computed old))
      (setf (cdr schema)
            (plist-put plist :columns
                       (mapcar (lambda (f)
                                 (if (eq (plist-get f :name) name) new-column f))
                               columns)))
      (tabularium--save-schema-to-file schema-name)
      (tabularium--invalidate-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id))
              (saved-col (tabularium--column-name-at-point)))
          (revert-buffer)
          (tabularium--view-goto-position saved-id saved-col)))
      (message "%s formula for `%s'"
               (if formula "Set" "Removed") name))))

;;;###autoload (autoload 'tabularium-view-column-relabel "tabularium" nil t)
(defun tabularium-view-column-relabel (name label)
  "Set the display heading of column NAME to LABEL.
Changes only the `:label' the column header shows.  The column's
identifier, its data, and anything referring to it by name are left
alone---use `tabularium-view-column-rename' to change the identifier
itself, which is the heavier operation because views, highlight rules,
and computed expressions all have to follow it.

An empty LABEL restores the default heading, the title-cased
identifier.  Undoable."
  (interactive
   (let* ((columns (tabularium--schema-columns))
          (choices (mapcar (lambda (f) (symbol-name (plist-get f :name))) columns))
          (at-point (when (derived-mode-p 'tabularium-view-mode)
                      (tabularium--column-name-at-point)))
          (name (intern (tabularium--complete-column
                         "Relabel column: " choices nil t nil nil
                         (when at-point (symbol-name at-point)))))
          (column (tabularium--column-by-name name))
          (current (or (plist-get column :label)
                       (tabularium--wizard-titlecase (symbol-name name)))))
     (list name (read-string (tabularium--prompt "Label for `%s': "
                                                   (tabularium--column-label name))
                                current))))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (columns (plist-get plist :columns))
         (column (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns)))
    (unless column
      (user-error "No such column: %s" name))
    (let* ((old-label (plist-get column :label))
           (new-label (if (string-empty-p (string-trim label))
                          (tabularium--wizard-titlecase (symbol-name name))
                        label))
           (new-column (plist-put (copy-sequence column) :label new-label))
           (new-columns (mapcar (lambda (f)
                                  (if (eq (plist-get f :name) name) new-column f))
                                columns)))
      (tabularium--undo-push
       (list :type 'relabel-column :column name :old-label old-label))
      (setf (cdr schema) (plist-put plist :columns new-columns))
      (tabularium--save-schema-to-file schema-name)
      (tabularium--invalidate-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id))
              (saved-col (tabularium--column-name-at-point)))
          (revert-buffer)
          (tabularium--view-goto-position saved-id saved-col)))
      (message "Relabeled `%s' as `%s'" (or old-label name) new-label))))

(defun tabularium-view-column-decimals (name places)
  "Show number column NAME with PLACES decimal places, or as stored if nil.
Display only: the stored value keeps every digit it has.  Kept in the
schema file, as the column's width is; a pivot keeps it through
changes to its spec, as it keeps a label."
  (interactive
   (let* ((numbers (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                           (cl-remove-if-not
                            (lambda (c) (memq (plist-get c :type) '(number integer)))
                            (tabularium--schema-columns))))
          (_ (unless numbers (user-error "This table has no number column")))
          (at (and (derived-mode-p 'tabularium-view-mode)
                   (tabularium--column-name-at-point)))
          (name (intern (tabularium--complete-column
                         "Decimal places for column: " numbers nil t nil nil
                         (and at (member (symbol-name at) numbers) (symbol-name at)))))
          (current (plist-get (tabularium--column-by-name name) :decimals))
          (answer (string-trim
                   (read-string (tabularium--prompt
                                 "Decimal places for `%s' [empty to show as stored]: "
                                 (tabularium--column-label name))
                                (and current (number-to-string current))))))
     (list name (cond ((string-empty-p answer) nil)
                      ((string-match-p "\\`[0-9]+\\'" answer) (string-to-number answer))
                      (t (user-error "`%s' is not a number of decimal places" answer))))))
  (let* ((schema-name (tabularium--current-table))
         (schema (assoc schema-name tabularium-schemata))
         (plist (cdr schema))
         (columns (plist-get plist :columns))
         (column (cl-find-if (lambda (f) (eq (plist-get f :name) name)) columns)))
    (unless column
      (user-error "No such column: %s" name))
    (let ((new-column (if places
                          (plist-put (copy-sequence column) :decimals places)
                        (let ((c (copy-sequence column)))
                          (cl-remf c :decimals)
                          c))))
      (setf (cdr schema)
            (plist-put plist :columns
                       (mapcar (lambda (f) (if (eq (plist-get f :name) name) new-column f))
                               columns)))
      (tabularium--save-schema-to-file schema-name)
      (tabularium--invalidate-cache)
      (when (derived-mode-p 'tabularium-view-mode)
        (let ((saved-id (tabulated-list-get-id))
              (saved-col (tabularium--column-name-at-point)))
          (revert-buffer)
          (tabularium--view-goto-position saved-id saved-col)))
      (if places
          (message "`%s' shows %d decimal place%s" name places (if (= 1 places) "" "s"))
        (message "`%s' shows its values as stored" name)))))

;;;###autoload (autoload 'tabularium-view-column-relabel-at-point "tabularium" nil t)
(defun tabularium-view-column-relabel-at-point (name label)
  "Set the display heading of column NAME, the one at point, to LABEL.
`tabularium-view-column-relabel' asks which column; this takes the one
point is in, so relabeling the column in view takes one question."
  (interactive
   (let* ((name (or (and (derived-mode-p 'tabularium-view-mode)
                         (tabularium--column-name-at-point))
                    (user-error "Point is not in a column")))
          (column (tabularium--column-by-name name))
          (current (or (plist-get column :label)
                       (tabularium--wizard-titlecase (symbol-name name)))))
     (list name (read-string (tabularium--prompt "Label for `%s': "
                                                   (tabularium--column-label name))
                                current))))
  (tabularium-view-column-relabel name label))

(defun tabularium-view-column-edit (edits)
  "Edit properties of one or more columns.
EDITS is a list of plists, each with :old-name (the current column
symbol) and :new-column (a complete replacement column plist as produced
by the schema wizard in edit mode).  Interactively, each selected
column is walked through the wizard's full column-definition decision
tree with its current values pre-filled.  Modifies the columns in both
the database and the schema.  Undoable."
  (interactive
   (progn
     (tabularium--ensure-writable "edit a column")
     (let* ((columns (tabularium--schema-columns))
            (primary (tabularium--primary-key-name))
            (editable (cl-remove-if
                       (lambda (f) (eq (plist-get f :name) primary))
                       columns))
            (choices (mapcar (lambda (f) (symbol-name (plist-get f :name))) editable))
            (at-point-name (when (derived-mode-p 'tabularium-view-mode)
                             (let ((col (tabularium--column-name-at-point)))
                               (when (and col (not (eq col primary)))
                                 col))))
            (candidates (append (when at-point-name
                                  (list (format "<<POINT>> %s"
                                                (symbol-name at-point-name))))
                                choices))
            (selected (tabularium--complete-columns
                       "Edit columns [comma-separated]: " candidates nil t nil nil
                       (when at-point-name
                         (format "<<POINT>> %s" (symbol-name at-point-name)))))
            (sel-syms (delete-dups
                       (mapcar (lambda (s)
                                 (if (string-prefix-p "<<POINT>> " s)
                                     at-point-name
                                   (intern s)))
                               selected)))
            ;; A nil result, the label cleared, leaves that column as it
            ;; was.
            (edit-list
             (delq nil
                   (mapcar
                    (lambda (old-sym)
                      (let* ((column (tabularium--column-by-name old-sym))
                             (idx (1+ (or (cl-position-if
                                           (lambda (f) (eq (plist-get f :name) old-sym))
                                           columns)
                                          0)))
                             (siblings (cl-remove-if
                                        (lambda (f) (eq (plist-get f :name) old-sym))
                                        columns))
                             (new-column (tabularium--wizard-read-column
                                          idx siblings column)))
                        (and new-column
                             (list :old-name old-sym :new-column new-column))))
                    sel-syms))))
       (list edit-list))))
  (tabularium--ensure-db)
  (let* ((schema-name (tabularium--current-table))
         (ops '())
         (changes '()))
    (dolist (edit edits)
      (let* ((old-name (plist-get edit :old-name))
             (new-column (copy-sequence (plist-get edit :new-column)))
             (new-name (plist-get new-column :name))
             (schema (assoc schema-name tabularium-schemata))
             (plist (cdr schema))
             (cur-columns (plist-get plist :columns))
             (column (cl-find-if (lambda (f) (eq (plist-get f :name) old-name))
                                 cur-columns))
             (old-column-plist (copy-sequence column))
             (old-default (and column (plist-get column :default)))
             (new-default (plist-get new-column :default))
             (changed nil)
             (filled-ids nil))
        (unless column
          (user-error "Column `%s' not found" old-name))
        (unless (eq old-name new-name)
          (when (cl-find-if (lambda (f) (eq (plist-get f :name) new-name))
                            cur-columns)
            (user-error "Column `%s' already exists" new-name))
          (tabularium--refuse-derived-reads (list old-name))
          (tabularium-db-execute
           tabularium--db
           (format "ALTER TABLE %s RENAME COLUMN %s TO %s"
                   (tabularium-db-sql-name (tabularium-schema-table))
                   (tabularium-db-sql-name old-name) (tabularium-db-sql-name new-name))
           nil)
          ;; And what names it: the sort, the order column, and foreign keys.
          (dolist (other (tabularium--rename-column-references
                          schema-name old-name new-name))
            (tabularium--save-schema-to-file other))
          (push (format "%s → %s" old-name new-name) changed))
        (unless (equal (plist-get column :label) (plist-get new-column :label))
          (push (format-message "label=`%s'" (plist-get new-column :label)) changed))
        (unless (eq (plist-get column :type) (plist-get new-column :type))
          (push (format "type=%s" (plist-get new-column :type)) changed))
        (unless (equal (tabularium--declared-choices column)
                       (tabularium--declared-choices new-column))
          (push (format "choices=%s"
                        (mapconcat (lambda (c) (format "%s" c))
                                   (tabularium--declared-choices new-column) "|"))
                changed))
        (unless (plist-get new-column :width)
          (setq new-column
                (plist-put new-column :width
                           (max (length (or (plist-get new-column :label) ""))
                                (if (and new-default (not (symbolp new-default)))
                                    (length (format "%s" new-default))
                                  10)
                                10))))
        (unless (equal new-default old-default)
          (cond
           ((and new-default (not (symbolp new-default)))
            (let* ((col-name-str (tabularium-db-sql-name new-name))
                   (primary-str (tabularium-db-sql-name (tabularium--primary-key-name)))
                   ;; The blank rows are recorded before they are filled,
                   ;; for undo.
                   (blank-rows (tabularium-db-query
                                tabularium--db
                                (format "SELECT %s FROM %s WHERE %s IS NULL OR %s = ''"
                                        primary-str
                                        (tabularium-db-sql-name (tabularium-schema-table))
                                        col-name-str col-name-str)
                                nil)))
              (setq filled-ids (mapcar #'car blank-rows))
              (when filled-ids
                (tabularium-db-execute
                 tabularium--db
                 (format "UPDATE %s SET %s = ? WHERE %s IS NULL OR %s = ''"
                         (tabularium-db-sql-name (tabularium-schema-table)) col-name-str
                         col-name-str col-name-str)
                 (list (format "%s" new-default))))
              (push (if filled-ids
                        (format-message "default=`%s' (filled %d blanks)"
                                        new-default (length filled-ids))
                      (format-message "default=`%s'" new-default))
                    changed)))
           (new-default
            (push (format "default=%s" new-default) changed))
           (t
            (push "default=''" changed))))
        (setq cur-columns
              (mapcar (lambda (f)
                        (if (eq (plist-get f :name) old-name) new-column f))
                      (plist-get (cdr schema) :columns)))
        (setf (cdr schema) (plist-put (cdr schema) :columns cur-columns))
        (push (list :type 'edit-column
                    :old-column-plist old-column-plist
                    :new-name new-name
                    :filled-ids filled-ids)
              ops)
        (when changed
          (push (format "%s: %s" old-name (string-join (nreverse changed) ", "))
                changes))))
    (tabularium--save-schema-to-file schema-name)
    ;; And the table, which holds a column to the choices it was made
    ;; with until it is rebuilt.
    (tabularium--sync-choice-checks schema-name)
    (tabularium--undo-push
     (if (= 1 (length ops))
         (car ops)
       (list :type 'multi :ops (nreverse ops))))
    (tabularium--invalidate-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (let ((saved-id (tabulated-list-get-id))
            (first-new (plist-get (car edits) :new-column)))
        (revert-buffer)
        (tabularium--view-goto-position
         saved-id (or (plist-get first-new :name)
                      (plist-get (car edits) :old-name)))))
    (if changes
        (message "Edited: %s" (string-join (nreverse changes) "; "))
      (message "No changes made"))))

;;; * 4 Fill Operations

;;; ** 4.1 Filling Blanks

(defun tabularium-edit--find-blank-range-down (column-name)
  "Find consecutive blank row IDs downward from point for COLUMN-NAME.
Returns a list of row IDs where COLUMN-NAME is blank (nil or empty),
starting from the current row and stopping at the first filled row."
  (let ((ids '())
        (column-sym (intern column-name)))
    (save-excursion
      (while (and (not (eobp))
                  (when-let* ((id (tabulated-list-get-id)))
                    (let* ((row (tabularium--get-row-by-id id))
                           (val (alist-get column-sym row)))
                      (when (or (null val) (string-empty-p (format "%s" val)))
                        (push id ids)
                        t))))
        (forward-line 1)))
    (nreverse ids)))

(defun tabularium-edit--find-blank-range-up (column-name)
  "Find consecutive blank row IDs upward from point for COLUMN-NAME.
Returns a list of row IDs (in top-to-bottom order) where COLUMN-NAME
is blank, starting from the current row and stopping at the first
filled row."
  (let ((ids '())
        (column-sym (intern column-name)))
    (save-excursion
      (while (and (not (bobp))
                  (when-let* ((id (tabulated-list-get-id)))
                    (let* ((row (tabularium--get-row-by-id id))
                           (val (alist-get column-sym row)))
                      (when (or (null val) (string-empty-p (format "%s" val)))
                        (push id ids)
                        t))))
        (forward-line -1)))
    ids))

(defun tabularium-edit--fill-source-choice (column-name)
  "Prompt for fill source: copy from a row or type a value directly.
COLUMN-NAME is the column being filled.  Returns the chosen value.
Select <<ROW>> to copy from a specific row; select an existing value
from the list; or type any new value directly.
For `:choice' columns, the candidate list is restricted to the
column's allowed choices and selection is enforced."
  (let* ((choices (tabularium--column-choices column-name))
         (existing (if choices choices
                     (tabularium--get-historical-values column-name 20)))
         (candidates (cons "<<ROW>>" existing))
         (require-match (if choices t nil))
         (choice (completing-read (tabularium--prompt "Fill `%s' with: "
                                                      (tabularium--column-label column-name))
                                  (tabularium--mark-sentinels candidates)
                                  nil require-match nil nil "<<ROW>>")))
    (cond
     ((string= choice "<<ROW>>")
      (let* ((default-id (tabularium--id-at-point))
             (source-id (tabularium--read-row-id "Source row ID: " default-id))
             (row (tabularium--get-row-by-id source-id)))
        (alist-get (intern column-name) row)))
     (t choice))))

(defun tabularium-edit--fill-execute (column source-value &optional direction)
  "Execute fill: set COLUMN to SOURCE-VALUE.
When marks are set, fills marked rows (prompting to overwrite non-blank cells).
When no marks are set, fills blank cells from point in DIRECTION
\(`down' or `up', default `down').  Undoable.
Errors with a clear message when COLUMN is a `:choice' column and
SOURCE-VALUE is not among the allowed choices.  A row the value does
not fit, through the scope of a foreign key, is skipped and counted."
  (tabularium-edit--refuse-unwritable (intern column))
  (unless (tabularium--column-accepts-value-p column source-value)
    (let ((choices (tabularium--column-choices column)))
      (tabularium--refuse 'tabularium-invalid-value
                          (list :table (tabularium--current-table)
                                :column (intern column) :value source-value
                                :reason 'choice)
                          "Cannot fill `%s' with `%s': allowed choices are %s"
                          (tabularium--column-label column) source-value
                          (mapconcat (lambda (c) (format-message "`%s'" c))
                                     choices ", "))))
  (let* ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0)))
         (column-sym (intern column))
         (ids (if has-marks
                  (copy-sequence tabularium--marked-rows)
                (if (eq direction 'up)
                    (tabularium-edit--find-blank-range-up column)
                  (tabularium-edit--find-blank-range-down column)))))
    (unless ids
      (user-error "No blank cells to fill from point"))
    (let ((ops '())
          (filled 0)
          (skipped 0))
      (when has-marks
        (let* ((non-blank (cl-remove-if
                           (lambda (id)
                             (let* ((rec (tabularium--get-row-by-id id))
                                    (val (alist-get column-sym rec)))
                               (or (null val) (string-empty-p (format "%s" val)))))
                           ids))
               (overwrite (and non-blank
                               (yes-or-no-p
                                (format "%d of %d marked rows have values.  Overwrite? "
                                        (length non-blank) (length ids))))))
          (unless overwrite
            (setq ids (cl-remove-if
                       (lambda (id)
                         (let* ((rec (tabularium--get-row-by-id id))
                                (val (alist-get column-sym rec)))
                           (and val (not (string-empty-p (format "%s" val))))))
                       ids)))))
      (tabularium-db-with-transaction tabularium--db
        (dolist (id ids)
          (let* ((row (tabularium--get-row-by-id id))
                 (old-value (alist-get column-sym row)))
            (unless (equal old-value source-value)
              (if (tabularium--cell-write-refusal id column-sym source-value)
                  (cl-incf skipped)
                ;; A row filled into another group of the hand order
                ;; goes after the last of it.
                (let ((changes (tabularium--order-regrouped
                                row (list (cons column-sym source-value)))))
                  (dolist (c changes)
                    (push (list :type 'update :row id :column (car c)
                                :old (alist-get (car c) row) :new (cdr c))
                          ops))
                  (tabularium-db-update tabularium--db (tabularium-schema-table)
                                        (tabularium--write-ready changes)
                                        (tabularium--primary-key-name) id))
                (cl-incf filled))))))
      (when ops
        (tabularium--undo-push (if (= 1 (length ops))
                                   (car ops)
                                 (list :type 'multi :ops (nreverse ops)))))
      (tabularium--invalidate-data-cache)
      (when has-marks
        (setq tabularium--marked-rows nil)
        (tabularium--view-update-mark-display))
      ;; `revert-buffer' leaves point at the top, so the row and
      ;; column are captured first and restored after, for every fill
      ;; command.
      (let ((saved-id (tabulated-list-get-id))
            (saved-col (tabularium--column-name-at-point)))
        (revert-buffer)
        (tabularium--view-goto-position saved-id saved-col))
      (message "Filled %d row%s%s" filled (if (= filled 1) "" "s")
               (tabularium-edit--skipped-for-scope skipped)))))

(defun tabularium-edit--refuse-fixed-key (column)
  "Signal when COLUMN is the open table's assigned key.
The commands that write a column across rows refuse it outright: a
key does not change once its row has it."
  (when (tabularium--fixed-key-p column)
    (tabularium--refuse 'tabularium-invalid-value
                        (list :table (tabularium--current-table)
                              :column column :reason 'key)
                        "`%s' is the key of its rows, which does not change"
                        (tabularium--column-label column))))

(defun tabularium-edit--refuse-unwritable (column)
  "Signal when COLUMN, a symbol, takes no value from the fill commands.
A computed column stores nothing, and the open table's assigned key
does not change once its row has it."
  (let ((plist (tabularium--column-by-name column)))
    (when (and plist (tabularium--computed-column-p plist))
      (tabularium--refuse 'tabularium-invalid-value
                          (list :table (tabularium--current-table)
                                :column column :reason 'computed)
                          "`%s' is computed, and takes no value"
                          (tabularium--column-label column))))
  (tabularium-edit--refuse-fixed-key column))

(defun tabularium-edit--skipped-for-scope (n)
  "Describe N rows skipped because the value written did not fit a scope."
  (if (> n 0)
      (format ", skipped %d (outside the scope of a foreign key)" n)
    ""))

(defun tabularium-view-fill-backward ()
  "Fill backward from point: propagate a value into blank cells above.
Uses the current column.  If the cell at point is non-blank, fills
consecutive blank cells above with its value.  If the cell at point
is blank, finds the nearest non-blank value below and fills from
point upward.  With marks, fills the marked rows instead.  The
mirror of `tabularium-view-fill-forward'.  Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (id (tabularium--id-at-point))
         (row (when id (tabularium--get-row-by-id id)))
         (cell-val (when row (alist-get col-name row)))
         (cell-blank (or (null cell-val)
                         (string-empty-p (format "%s" cell-val))))
         (fill-value
          (if (not cell-blank)
              (format "%s" cell-val)
            (save-excursion
              (let ((found nil))
                (while (and (not found) (zerop (forward-line 1)))
                  (when-let* ((rid (tabulated-list-get-id)))
                    (let* ((rec (tabularium--get-row-by-id rid))
                           (val (alist-get col-name rec)))
                      (when (and val (not (string-empty-p (format "%s" val))))
                        (setq found (format "%s" val))))))
                found)))))
    (unless fill-value
      (user-error "No value found below to fill from"))
    (unless cell-blank
      (forward-line -1))
    (tabularium-edit--fill-execute column fill-value 'up)))

(defun tabularium-view-fill-forward ()
  "Fill forward from point: propagate a value into blank cells below.
Uses the current column.  If the cell at point is non-blank, fills
consecutive blank cells below with its value.  If the cell at point
is blank, finds the nearest non-blank value above and fills from
point downward.  With marks, fills the marked rows instead.
Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (id (tabularium--id-at-point))
         (row (when id (tabularium--get-row-by-id id)))
         (cell-val (when row (alist-get col-name row)))
         (cell-blank (or (null cell-val)
                         (string-empty-p (format "%s" cell-val))))
         (fill-value
          (if (not cell-blank)
              (format "%s" cell-val)
            (save-excursion
              (let ((found nil))
                (while (and (not found) (zerop (forward-line -1)))
                  (when-let* ((rid (tabulated-list-get-id)))
                    (let* ((rec (tabularium--get-row-by-id rid))
                           (val (alist-get col-name rec)))
                      (when (and val (not (string-empty-p (format "%s" val))))
                        (setq found (format "%s" val))))))
                found)))))
    (unless fill-value
      (user-error "No value found above to fill from"))
    (unless cell-blank
      (forward-line 1))
    (tabularium-edit--fill-execute column fill-value 'down)))

(defun tabularium-view-fill-down (column source-value)
  "Fill COLUMN downward with SOURCE-VALUE from point.
Undoable.  When called interactively, offers choice of copying
from a row, entering manually, or picking from existing values."
  (interactive
   (progn
     (tabularium--ensure-writable "fill a column")
     (let* ((column (tabularium--complete-column
                     "Fill down column: "
                     (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                             (tabularium--schema-columns))
                     nil t))
            (value (tabularium-edit--fill-source-choice column)))
       (list column value))))
  (tabularium-edit--fill-execute column source-value 'down))

(defun tabularium-view-fill-up (column source-value)
  "Fill COLUMN upward with SOURCE-VALUE from point.
Undoable.  When called interactively, offers choice of copying
from a row, entering manually, or picking from existing values."
  (interactive
   (progn
     (tabularium--ensure-writable "fill a column")
     (let* ((column (tabularium--complete-column
                     "Fill up column: "
                     (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                             (tabularium--schema-columns))
                     nil t))
            (value (tabularium-edit--fill-source-choice column)))
       (list column value))))
  (tabularium-edit--fill-execute column source-value 'up))

(defun tabularium-view-fill-down-to-point ()
  "Fill the blank gap that ends at point, downward from a source above.
Scans upward to find the nearest non-blank cell in the current column,
then fills every blank cell from that source down to point (inclusive)
with that value.  The fill direction is downward; point is the bottom
of the filled range.  Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (fill-value
          (save-excursion
            (let ((found nil))
              (while (and (not found) (zerop (forward-line -1)))
                (when-let* ((rid (tabulated-list-get-id)))
                  (let* ((rec (tabularium--get-row-by-id rid))
                         (val (alist-get col-name rec)))
                    (when (and val (not (string-empty-p (format "%s" val))))
                      (setq found (format "%s" val))))))
              found))))
    (unless fill-value
      (user-error "No value found above to fill from"))
    (tabularium-edit--fill-execute column fill-value 'up)))

(defun tabularium-view-fill-up-to-point ()
  "Fill the blank gap beginning at point, upward from a source below.
Scans downward to find the nearest non-blank cell in the current column,
then fills every blank cell from that source up to point (inclusive)
with that value.  The fill direction is upward; point is the top of
the filled range.  Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (fill-value
          (save-excursion
            (let ((found nil))
              (while (and (not found) (zerop (forward-line 1)))
                (when-let* ((rid (tabulated-list-get-id)))
                  (let* ((rec (tabularium--get-row-by-id rid))
                         (val (alist-get col-name rec)))
                    (when (and val (not (string-empty-p (format "%s" val))))
                      (setq found (format "%s" val))))))
              found))))
    (unless fill-value
      (user-error "No value found below to fill from"))
    (tabularium-edit--fill-execute column fill-value 'down)))

;;; ** 4.2 Series

(defun tabularium-edit--fill-series-read-args ()
  "Read COLUMN, START, and INCREMENT for a fill-series command.
Returns a list (COLUMN START INCREMENT) for the interactive spec of
the fill-series commands.  START may be copied from a row, picked
from existing values, or entered directly."
  (let* ((fillable-types '(integer number date))
         (column (tabularium--complete-column
                  "Fill series in column: "
                  (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                          (cl-remove-if-not
                           (lambda (f) (and (memq (plist-get f :type) fillable-types)
                                            (not (tabularium--computed-column-p f))))
                           (tabularium--schema-columns)))
                  nil t))
         (column-def (cl-find-if (lambda (f) (string= (symbol-name (plist-get f :name)) column))
                                 (tabularium--schema-columns)))
         (column-type (plist-get column-def :type))
         (existing (tabularium--get-historical-values column 20))
         (has-data (and existing (car existing)
                        (not (string-empty-p (format "%s" (car existing)))))))
    (if (eq column-type 'date)
        (let* ((today (format-time-string tabularium-date-format))
               (source-choices (append (when has-data '("<<ROW>>"))
                                       (mapcar (lambda (v) (format "%s" v)) existing)))
               (choice (completing-read (tabularium--prompt "Start date for `%s': "
                                                            (tabularium--column-label column))
                                        (tabularium--mark-sentinels source-choices)
                                        nil nil nil nil
                                        (if has-data "<<ROW>>" today)))
               (start (cond
                       ((string= choice "<<ROW>>")
                        (let* ((default-id (tabularium--id-at-point))
                               (source-id (tabularium--read-row-id "Source row ID: " default-id))
                               (row (tabularium--get-row-by-id source-id)))
                          (format "%s" (alist-get (intern column) row))))
                       (t (if (string-empty-p choice) today choice))))
               (increment (read-number "Increment [days]: " 1)))
          (list column start increment))
      (let* ((source-choices (append (when has-data '("<<ROW>>"))
                                     (mapcar (lambda (v) (format "%s" v)) existing)))
             (choice (completing-read (tabularium--prompt "Start value for `%s': "
                                                          (tabularium--column-label column))
                                      (tabularium--mark-sentinels source-choices)
                                      nil nil nil nil nil))
             (start (cond
                     ((string= choice "<<ROW>>")
                      (let* ((default-id (tabularium--id-at-point))
                             (source-id (tabularium--read-row-id "Source row ID: " default-id))
                             (row (tabularium--get-row-by-id source-id))
                             (val (alist-get (intern column) row)))
                        (if (numberp val) val
                          (string-to-number (format "%s" val)))))
                     ((or (null choice) (string-empty-p choice))
                      (read-number "Start value: " 1))
                     (t (string-to-number choice))))
             (increment (read-number "Increment: " 1)))
        (list column start increment)))))

(defun tabularium-edit--fill-series-fill (column start increment direction)
  "Fill COLUMN with a series from point in DIRECTION (`down' or `up').
START is the value at point; successive cells away from point in
DIRECTION step by INCREMENT.  For date columns START is a date string
and INCREMENT a number of days.  With marks, fills the marked rows in
the order they are shown.  Undoable."
  (tabularium-edit--refuse-unwritable (intern column))
  (let* ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0)))
         (column-def (cl-find-if (lambda (f) (string= (symbol-name (plist-get f :name)) column))
                                 (tabularium--schema-columns)))
         (column-type (plist-get column-def :type))
         (is-date (eq column-type 'date))
         (column-sym (intern column))
         (ids (cond
               (has-marks
                (tabularium-edit--ids-in-display-order tabularium--marked-rows))
               ((eq direction 'up)
                (reverse (tabularium-edit--find-blank-range-up column)))
               (t
                (tabularium-edit--find-blank-range-down column))))
         ;; For dates, the start date as a time in universal time, so that
         ;; a daylight-saving change neither repeats nor skips a date.
         (date-time (when is-date
                      (let ((parsed (parse-time-string start)))
                        (encode-time (list (or (nth 0 parsed) 0)
                                           (or (nth 1 parsed) 0)
                                           (or (nth 2 parsed) 0)
                                           (or (nth 3 parsed) 1)
                                           (or (nth 4 parsed) 1)
                                           (or (nth 5 parsed) 2000)
                                           nil nil t))))))
    (unless ids
      (user-error "No blank cells to fill from point"))
    (when has-marks
      (let* ((non-blank (cl-remove-if
                         (lambda (id)
                           (let* ((rec (tabularium--get-row-by-id id))
                                  (val (alist-get column-sym rec)))
                             (or (null val) (string-empty-p (format "%s" val)))))
                         ids))
             (overwrite (and non-blank
                             (yes-or-no-p
                              (format "%d of %d marked rows have values.  Overwrite? "
                                      (length non-blank) (length ids))))))
        (unless overwrite
          (setq ids (cl-remove-if
                     (lambda (id)
                       (let* ((rec (tabularium--get-row-by-id id))
                              (val (alist-get column-sym rec)))
                         (and val (not (string-empty-p (format "%s" val))))))
                     ids)))))
    (let ((count (length ids))
          (preview (if is-date
                       (let ((d2 (time-add date-time (days-to-time increment)))
                             (d3 (time-add date-time (days-to-time (* 2 increment)))))
                         (format "%s, %s, %s…"
                                 start
                                 (format-time-string tabularium-date-format d2 t)
                                 (format-time-string tabularium-date-format d3 t)))
                     (format "%s, %s, %s…"
                             start (+ start increment) (+ start (* 2 increment))))))
      (when (y-or-n-p (tabularium--prompt "Fill `%s' with series %s for %d rows? "
                                          (tabularium--column-label column) preview count))
        (let ((ops '())
              (current-val (if is-date date-time start)))
          (tabularium-db-with-transaction tabularium--db
            (dolist (id ids)
              (let* ((row (tabularium--get-row-by-id id))
                     (old-value (alist-get column-sym row))
                     (new-value (if is-date
                                    (format-time-string tabularium-date-format current-val t)
                                  current-val)))
                (push (list :type 'update :row id :column column-sym
                            :old old-value :new new-value)
                      ops)
                (tabularium-db-update tabularium--db (tabularium-schema-table)
                                      (list (cons column-sym new-value))
                                      (tabularium--primary-key-name) id)
                (setq current-val (if is-date
                                      (time-add current-val (days-to-time increment))
                                    (+ current-val increment))))))
          (when ops
            (tabularium--undo-push (list :type 'multi :ops (nreverse ops)))))
        (tabularium--invalidate-data-cache)
        (when has-marks
          (setq tabularium--marked-rows nil)
          (tabularium--view-update-mark-display))
        (revert-buffer)
        (message "Filled series in %d rows" count)))))

(defun tabularium-view-fill-series (column start increment)
  "Fill COLUMN downward with a series starting at START with INCREMENT.
For numeric columns (integer, number), START and INCREMENT are numbers.
For date columns, START is a date string and INCREMENT is a number of days.
The mirror of `tabularium-view-fill-series-up'.  Undoable."
  (interactive (tabularium-edit--fill-series-read-args))
  (tabularium-edit--fill-series-fill column start increment 'down))

(defun tabularium-view-fill-series-up (column start increment)
  "Fill COLUMN upward with a series starting at START with INCREMENT.
Like `tabularium-view-fill-series' but fills the blank run above
point; START is the value at point and successive cells upward step
by INCREMENT.  Undoable."
  (interactive (tabularium-edit--fill-series-read-args))
  (tabularium-edit--fill-series-fill column start increment 'up))

;;; ** 4.3 Runs of a Value

(defun tabularium-edit--fill-run-ids (col-name direction)
  "Return row IDs of the same-value run from point in DIRECTION.
DIRECTION is `down' or `up'.  The run is the maximal block of
consecutive rows (starting at point and moving in DIRECTION) whose
COL-NAME value equals the value at point.  With marked rows active,
returns those instead (DIRECTION is ignored)."
  (let ((has-marks (and tabularium--marked-rows
                        (> (length tabularium--marked-rows) 0))))
    (if has-marks
        (copy-sequence tabularium--marked-rows)
      (let* ((current-id (or (tabulated-list-get-id)
                             (user-error "No row at point")))
             (start-rec (tabularium--get-row-by-id current-id))
             (ref-val (format "%s" (or (alist-get col-name start-rec) "")))
             (run '()))
        (save-excursion
          (if (eq direction 'up)
              ;; Read before the `bobp' check, so that a first row at
              ;; `point-min' is not skipped.
              (cl-block bwd
                (while t
                  (when-let* ((id (tabulated-list-get-id)))
                    (let* ((rec (tabularium--get-row-by-id id))
                           (val (format "%s" (or (alist-get col-name rec) ""))))
                      (if (string= val ref-val)
                          (push id run)
                        (cl-return-from bwd))))
                  (when (bobp) (cl-return-from bwd))
                  (forward-line -1)))
            (cl-block fwd
              (while t
                (when-let* ((id (tabulated-list-get-id)))
                  (let* ((rec (tabularium--get-row-by-id id))
                         (val (format "%s" (or (alist-get col-name rec) ""))))
                    (if (string= val ref-val)
                        (push id run)
                      (cl-return-from fwd))))
                (when (eobp) (cl-return-from fwd))
                (forward-line 1)
                (when (eobp) (cl-return-from fwd))))))
        (when (or (null run)
                  (and (= 1 (length run)) (string-empty-p ref-val)))
          (user-error "No matching cells from point"))
        run))))

(defun tabularium-view-fill-delete ()
  "Delete a same-value run in the current column downward from point.
Scans downward through consecutive cells that share the value at
point and clears them all.  With marks, clears the current column in
marked rows instead.  The mirror of `tabularium-view-fill-delete-up'.
Undoable."
  (interactive)
  (let ((col-name (or (tabularium--column-name-at-point)
                      (user-error "No column at point"))))
    (tabularium-edit--fill-clear (tabularium-edit--fill-run-ids col-name 'down) col-name)))

(defun tabularium-view-fill-delete-up ()
  "Delete a same-value run in the current column upward from point.
Scans upward through consecutive cells that share the value at point
and clears them all.  With marks, clears the current column in marked
rows instead.  Undoable."
  (interactive)
  (let ((col-name (or (tabularium--column-name-at-point)
                      (user-error "No column at point"))))
    (tabularium-edit--fill-clear (tabularium-edit--fill-run-ids col-name 'up) col-name)))

(defun tabularium-view-fill-replace ()
  "Replace a same-value run in the current column downward from point.
Scans downward through consecutive cells that share the value at
point and sets them all to a prompted replacement value.  With marks,
replaces the current column in marked rows instead.  The mirror of
`tabularium-view-fill-replace-up'.  Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (ids (progn (tabularium-edit--refuse-unwritable col-name)
                     (tabularium-edit--fill-run-ids col-name 'down)))
         (value (tabularium-edit--fill-source-choice column)))
    (tabularium-edit--fill-set-rows ids col-name value "Replace" "Replaced")))

(defun tabularium-view-fill-replace-up ()
  "Replace a same-value run in the current column upward from point.
Scans upward through consecutive cells that share the value at point
and sets them all to a prompted replacement value.  With marks,
replaces the current column in marked rows instead.  Undoable."
  (interactive)
  (let* ((col-name (or (tabularium--column-name-at-point)
                       (user-error "No column at point")))
         (column (symbol-name col-name))
         (ids (progn (tabularium-edit--refuse-unwritable col-name)
                     (tabularium-edit--fill-run-ids col-name 'up)))
         (value (tabularium-edit--fill-source-choice column)))
    (tabularium-edit--fill-set-rows ids col-name value "Replace" "Replaced")))

;;; ** 4.4 Clearing Cells

(defun tabularium-edit--fill-clear-rows (target-id direction)
  "Return the row IDs to clear for a fill-clear command.
TARGET-ID is the far endpoint of the range measured from point, and
DIRECTION is `down' or `up'.  The row at point is always part of the
range: the two fill-clear commands differ in which way they run, not
in whether they include the row at point---which matches the
rest of the fill family, where lowercase works downward and uppercase
upward.  With marked rows active, returns those and ignores both
arguments.

The range is the rows shown between the two, whatever their keys: the
keys follow the order rows were entered in, and the view the order of
its sort."
  (let ((has-marks (and tabularium--marked-rows
                        (> (length tabularium--marked-rows) 0)))
        (point-id (tabulated-list-get-id)))
    (if has-marks
        (copy-sequence tabularium--marked-rows)
      (let* ((start-id (or point-id (user-error "No row at point")))
             (shown (save-excursion
                      (goto-char (point-min))
                      (let ((ids '()))
                        (while (not (eobp))
                          (when-let* ((id (tabulated-list-get-id)))
                            (push id ids))
                          (forward-line 1))
                        (nreverse ids))))
             (from (cl-position start-id shown :test #'equal))
             (to (or (cl-position target-id shown :test #'equal)
                     (user-error "Row %s is not shown" target-id))))
        ;; A target on the wrong side of point would silently clear
        ;; nothing, or clear the opposite way; say so instead.
        (when (and (eq direction 'down) (< to from))
          (user-error "Row %s is above the current row; clear upward to reach it"
                      target-id))
        (when (and (eq direction 'up) (> to from))
          (user-error "Row %s is below the current row; clear downward to reach it"
                      target-id))
        (cl-subseq shown (min from to) (1+ (max from to)))))))

(defun tabularium-edit--fill-clear (ids col-name)
  "Blank COL-NAME in the rows whose IDs are in IDS.  Undoable.
Shared worker for the fill-clear commands."
  (let* ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0))))
    (tabularium-edit--refuse-unwritable col-name)
    (when-let* ((plist (tabularium--column-by-name col-name)))
      (when (tabularium--column-required-p plist)
        (tabularium--refuse 'tabularium-missing-value
                            (list :table (tabularium--current-table)
                                  :column col-name :reason 'required)
                            "`%s' cannot be empty" (tabularium--column-label col-name))))
    (when (yes-or-no-p (tabularium--prompt "Clear `%s' in %d rows? "
                                           (tabularium--column-label col-name) (length ids)))
      (let ((ops '())
            (cleared 0)
            (skipped 0))
        (tabularium-db-with-transaction tabularium--db
          (dolist (id ids)
            (let* ((row (tabularium--get-row-by-id id))
                   (old-value (alist-get col-name row))
                   ;; A foreign key cleared is NULL, which looks up no parent.
                   (blank (cdr (car (tabularium--write-ready
                                     (list (cons col-name "")))))))
              (when (and old-value (not (string-empty-p (format "%s" old-value))))
                (if (tabularium--cell-write-refusal id col-name blank)
                    (cl-incf skipped)
                  (let ((changes (tabularium--order-regrouped
                                  row (list (cons col-name blank)))))
                    (dolist (c changes)
                      (push (list :type 'update :row id :column (car c)
                                  :old (alist-get (car c) row) :new (cdr c))
                            ops))
                    (tabularium-db-update tabularium--db (tabularium-schema-table)
                                          changes
                                          (tabularium--primary-key-name) id))
                  (cl-incf cleared))))))
        (when ops
          (tabularium--undo-push (if (= 1 (length ops))
                                     (car ops)
                                   (list :type 'multi :ops (nreverse ops)))))
        (tabularium--invalidate-data-cache)
        (when has-marks
          (setq tabularium--marked-rows nil)
          (tabularium--view-update-mark-display))
        (revert-buffer)
        (message "Cleared %d row%s%s" cleared (if (= cleared 1) "" "s")
                 (tabularium-edit--skipped-for-scope skipped))))))

(defun tabularium-edit--fill-set-rows (ids col-name value prompt-verb done-verb)
  "Set COL-NAME to VALUE in the rows whose IDs are in IDS.  Undoable.
PROMPT-VERB (e.g., \"Replace\") heads the confirmation prompt and
DONE-VERB (e.g., \"Replaced\") the result message.  Cells already
holding VALUE are skipped.  With marked rows active, marks are
cleared afterward.  Shared worker for the fill-replace commands."
  (let* ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0)))
         (value-str (format "%s" value)))
    (tabularium-edit--refuse-unwritable col-name)
    (when (yes-or-no-p (tabularium--prompt "%s `%s' in %d rows? " prompt-verb
                                           (tabularium--column-label col-name) (length ids)))
      (let ((ops '())
            (changed 0)
            (skipped 0))
        (tabularium-db-with-transaction tabularium--db
          (dolist (id ids)
            (let* ((row (tabularium--get-row-by-id id))
                   (old-value (alist-get col-name row))
                   (old-str (if old-value (format "%s" old-value) "")))
              (unless (string= old-str value-str)
                (if (tabularium--cell-write-refusal id col-name value)
                    (cl-incf skipped)
                  (let ((changes (tabularium--order-regrouped
                                  row (list (cons col-name value)))))
                    (dolist (c changes)
                      (push (list :type 'update :row id :column (car c)
                                  :old (alist-get (car c) row) :new (cdr c))
                            ops))
                    (tabularium-db-update tabularium--db (tabularium-schema-table)
                                          (tabularium--write-ready changes)
                                          (tabularium--primary-key-name) id))
                  (cl-incf changed))))))
        (when ops
          (tabularium--undo-push (if (= 1 (length ops))
                                     (car ops)
                                   (list :type 'multi :ops (nreverse ops)))))
        (tabularium--invalidate-data-cache)
        (when has-marks
          (setq tabularium--marked-rows nil)
          (tabularium--view-update-mark-display))
        (revert-buffer)
        (message "%s %d row%s%s" done-verb changed (if (= changed 1) "" "s")
                 (tabularium-edit--skipped-for-scope skipped))))))

(defun tabularium-view-fill-clear (target-id)
  "Clear the current column downward from point through TARGET-ID.
Prompts for a row ID below point, then blanks every cell in the current
column from the row at point down to and including that row.  With
marks, clears the current column in marked rows instead.  Undoable.

The upward counterpart is `tabularium-view-fill-clear-to-point'.  The
two differ in direction only---both include the row at point---which
is the same convention the rest of the fill commands follow."
  (interactive
   (let ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0))))
     (if has-marks
         (list nil)
       (list (tabularium--read-row-id
              "Clear the current column down to row ID: "
              (tabulated-list-get-id))))))
  (let ((col-name (or (tabularium--column-name-at-point)
                      (user-error "No column at point"))))
    (tabularium-edit--fill-clear
     (tabularium-edit--fill-clear-rows target-id 'down) col-name)))

(defun tabularium-view-fill-clear-to-point (target-id)
  "Clear the current column upward from point through TARGET-ID.
Prompts for a row ID above point, then blanks every cell in the current
column from the row at point up to and including that row.  With marks,
clears the current column in marked rows instead.  Undoable.

The downward counterpart is `tabularium-view-fill-clear'."
  (interactive
   (let ((has-marks (and tabularium--marked-rows
                         (> (length tabularium--marked-rows) 0))))
     (if has-marks
         (list nil)
       (list (tabularium--read-row-id
              "Clear the current column up to row ID: "
              (tabulated-list-get-id))))))
  (let ((col-name (or (tabularium--column-name-at-point)
                      (user-error "No column at point"))))
    (tabularium-edit--fill-clear
     (tabularium-edit--fill-clear-rows target-id 'up) col-name)))

;;; * 5 Provide

(provide 'tabularium-edit)

;;; tabularium-edit.el ends here
