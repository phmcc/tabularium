;;; tabularium-menu.el --- Transient and hydra menus for Tabularium  -*- lexical-binding: t; no-byte-compile: t; -*-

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

;; Menus for Tabularium, in two systems: `transient', included within
;; Emacs, and `hydra', installed separately.  The two have the same
;; menus, columns, and keys.  The main menu reaches the commands that
;; begin and govern a session, with submenus for creation, import,
;; export, the schema, counts, and aggregates; the view's menu holds
;; the view's keys, with a submenu for each prefix of them.  In every
;; submenu, `q' returns to the menu from which it was opened.
;;
;; Nothing in Tabularium loads this module; it is loaded by requiring
;; it.  Once it is loaded, the transient menus are used unless
;; `tabularium-menu-system' was set otherwise first:
;;
;;   (require 'tabularium-menu)                  ; transient
;;   (setq tabularium-menu-system 'hydra)        ; or hydra, if installed
;;
;; SPC in the view then opens the view's menu, and a key bound to
;; `tabularium-menu-binding' opens the main menu:
;;
;;   (keymap-global-set "C-c t" tabularium-menu-binding)
;;
;; Without this module, both are prefixes of bare keymaps instead,
;; `tabularium-view-command-map' and `tabularium-command-map', whose
;; keys `which-key' lists.
;;
;; The file has `no-byte-compile: t': the hydra macros expand only when
;; hydra is present, so the file is loaded as source.

;;; Code:

;;; * 0 Prerequisites

(require 'seq)
(require 'tabularium)

;;; * 1 State Shown in the Menus

(defun tabularium-menu--table-label ()
  "Return the label of the table the menu acts on, or nil.
The table of the view the menu is opened from, or else the open one."
  (when-let* ((name (ignore-errors (tabularium--current-table)))
              ((ignore-errors (tabularium--get-schema name))))
    (or (ignore-errors (tabularium-table-label name)) name)))

(defun tabularium-menu--table-info ()
  "Return the table a menu acts on, for its heading.
For the menus of a view, and those acting on the open table."
  (format "Table: %s" (or (tabularium-menu--table-label) "<none>")))

(defun tabularium-menu--db-info ()
  "Return the database and table a menu acts on, for its heading.
For the menus acting on the database as a whole: its name, as the
registry shows it, and the label of its open table."
  (let* ((name (ignore-errors (tabularium--current-table)))
         (schema (and name (ignore-errors (tabularium--get-schema name))))
         (file (plist-get schema :file)))
    (if (null schema)
        "Database: <none>"
      (format "Database: %s   Table: %s"
              (or (and file (ignore-errors (tabularium-database-label file)))
                  (and file (file-name-base file))
                  (plist-get (plist-get schema :connection) :database)
                  name)
              (tabularium-menu--table-label)))))

(defun tabularium-menu--view-stats ()
  "Return view stats string for hydra display."
  (format "Marked: %d  Frozen: %d"
          (length tabularium--marked-rows)
          (length tabularium--frozen-ids)))

(defun tabularium-menu--filter-info ()
  "Return filter info for hydra display."
  (let ((desc (tabularium--filter-description)))
    (if desc
        (format "Filter: %s" desc)
      "Filter: none")))

(defun tabularium-menu--sort-info ()
  "Return sort info for hydra display."
  (format "Sort: %s" (or (tabularium--sort-description) "default")))

;;; * 2 Hydra

;;; ** 2.1 Main Menu

(when (require 'hydra nil t)

  (defvar tabularium-menu--hydra-parent nil
    "The body of the hydra that opened the export or the schema hydra.
Both are opened from the main menu and from the view's, and
`tabularium-menu--hydra-back' returns from them to the one of the two
that opened them last.")

  (defun tabularium-menu--hydra-back ()
    "Return to the menu that opened the export or the schema hydra."
    (interactive)
    (funcall (or tabularium-menu--hydra-parent #'tabularium-hydra/body)))

  (defhydra tabularium-hydra (:color blue :hint nil
                              :body-pre (setq tabularium-menu--hydra-parent
                                              #'tabularium-hydra/body))
    "
┌────────────┐
│ Tabularium │  %s(tabularium-menu--db-info)
└────────────┘
  Database              Row                   Browse/Query            External                Schema
 ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
  [_o_] Open              [_N_] New (form)          [_v_] View all            [_i_] Import…             [_._] Schema…
  [_O_] Open + View       [_P_] Prompt              [_/_] Fuzzy find          [_e_] Export…             [_=_] Reload
  [_x_] Close             [_Q_] Quick               [_l_] Last match          [_R_] Register
  [_X_] Close all                                 [_#_] Count…
  [_C_] Create…                                   [_%_] Aggregate…
  [_r_] Registry
  [_$_] Rename
  [_?_] Describe
  [_m_] Manual
 ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("q" nil)
    ("o" tabularium-database-open)
    ("O" tabularium-database-open-and-view)
    ("x" tabularium-database-close)
    ("X" tabularium-database-close-all)
    ("C" tabularium-create-hydra/body)
    ("r" tabularium-registry)
    ("$" tabularium-database-rename)
    ("?" tabularium-database-describe)
    ("=" tabularium-schema-reload)
    ("." tabularium-schema-hydra/body)
    ("N" tabularium-entry-form)
    ("P" tabularium-entry-prompt)
    ("Q" tabularium-entry-quick)
    ("v" tabularium-view)
    ("/" tabularium-row-find)
    ("l" tabularium-row-find-latest)
    ("m" tabularium-manual)
    ("#" tabularium-count-hydra/body)
    ("%" tabularium-aggregate-hydra/body)
    ("i" tabularium-import-hydra/body)
    ("e" tabularium-export-hydra/body)
    ("R" tabularium-database-register))

  ;; Import sub-hydra: the import prefix of the command map
  (defhydra tabularium-import-hydra (:color blue :hint nil)
    "
┌────────┐
│ Import │  %s(tabularium-menu--db-info)
└────────┘
  Main                    Org
 ────────────────────────────────────────────────────────────────────────────────
  [_i_] Wizard              [_O_] Org table
  [_N_] New database        [_o_] Table at point
  [_A_] Active database     [_|_] By name
  [_a_] Append table
  [_p_] Preview schema
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("i" tabularium-import)
    ("N" tabularium-import-new)
    ("A" tabularium-import-active)
    ("a" tabularium-import-append)
    ("p" tabularium-import-preview-schema)
    ("O" tabularium-import-org)
    ("o" tabularium-import-org-table-at-point)
    ("|" tabularium-import-org-select-table)
    ("q" tabularium-hydra/body :color blue))

  ;; Export sub-hydra: four scopes
  (defhydra tabularium-export-hydra (:color blue :hint nil)
    "
┌────────┐
│ Export │  %s(tabularium-menu--table-info)
└────────┘
  Main
 ────────────────────────────────────────────────────────────────────────────────
  [_e_] Wizard
  [_a_] All
  [_v_] Visible
  [_*_] Marked rows
  [_r_] Range
  [_c_] Copy to clipboard
  [_t_] One table
  [_T_] Multiple tables
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("e" tabularium-export)
    ("*" tabularium-export-marked)
    ("a" tabularium-export-all)
    ("v" tabularium-export-visible)
    ("c" tabularium-export-to-clipboard)
    ("t" tabularium-export-table)
    ("T" tabularium-export-multiple)
    ("r" tabularium-export-range)
    ("q" tabularium-menu--hydra-back :color blue))

  ;; Create sub-hydra: four wizard variants
  (defhydra tabularium-create-hydra (:color blue :hint nil)
    "
┌────────┐
│ Create │
└────────┘
  Main                    Source
 ────────────────────────────────────────────────────────────────────────────────
  [_C_] Wizard              [_H_] Header row
  [_S_] Shorthand           [_._] Schema file
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("C" tabularium-database-create)
    ("S" tabularium-database-create-shorthand)
    ("H" tabularium-database-create-from-header)
    ("." tabularium-database-create-from-schema-file)
    ("q" tabularium-hydra/body :color blue))

  ;; Schema sub-hydra
  (defhydra tabularium-schema-hydra (:color blue :hint nil)
    "
┌────────┐
│ Schema │  %s(tabularium-menu--db-info)
└────────┘
  Edit                    View
 ────────────────────────────────────────────────────────────────────────────────
  [_._] Edit source         [_v_] View
  [_+_] Add column          [_=_] Reload
  [_l_] Relabel at point    [_w_] Switch
  [_L_] Relabel column      [_$_] Relabel database
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("." tabularium-schema-edit)
    ("v" tabularium-schema-view)
    ("=" tabularium-schema-reload)
    ("w" tabularium-database-switch)
    ("+" tabularium-view-column-add)
    ("$" tabularium-database-relabel)
    ("l" tabularium-view-column-relabel-at-point)
    ("L" tabularium-view-column-relabel)
    ;; Opened from the main menu and from the view's, to which q returns.
    ("q" tabularium-menu--hydra-back :color blue))

  ;; Aggregate statistics sub-hydra
  (defhydra tabularium-aggregate-hydra (:color blue :hint nil)
    "
┌───────────┐
│ Aggregate │  %s(tabularium-menu--table-info)
└───────────┘
  Summarize               Visible                Miscellaneous
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Sum                 [_S_] Sum                [_%_] Column summary
  [_d_] Mean ± SD           [_D_] Mean ± SD
  [_i_] Median [IQR]        [_I_] Median [IQR]
  [_m_] Min / Max           [_M_] Min / Max
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("s" tabularium-aggregate-sum)
    ("d" tabularium-aggregate-mean-sd)
    ("i" tabularium-aggregate-median-iqr)
    ("m" tabularium-aggregate-min-max)
    ("S" tabularium-aggregate-visible-sum)
    ("D" tabularium-aggregate-visible-mean-sd)
    ("I" tabularium-aggregate-visible-median-iqr)
    ("M" tabularium-aggregate-visible-min-max)
    ("%" tabularium-aggregate-column-summary)
    ("q" tabularium-hydra/body :color blue))

  (defhydra tabularium-count-hydra (:color blue :hint nil)
    "
┌───────┐
│ Count │  %s(tabularium-menu--table-info)
└───────┘
  All                   Visible rows           Tally
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Substring         [_S_] Substring          [_a_] All
  [_e_] Exact             [_E_] Exact              [_#_] Visible
  [_r_] Regexp            [_R_] Regexp             [_*_] Marked
  [_n_] Numeric           [_N_] Numeric
  [_t_] Datetime          [_T_] Datetime
  [_u_] Unique            [_U_] Unique
  [_d_] Duplicate         [_D_] Duplicate
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("s" tabularium-count-substring)
    ("S" tabularium-count-visible-substring)
    ("e" tabularium-count-exact)
    ("E" tabularium-count-visible-exact)
    ("r" tabularium-count-regexp)
    ("R" tabularium-count-visible-regexp)
    ("n" tabularium-count-numeric)
    ("N" tabularium-count-visible-numeric)
    ("t" tabularium-count-datetime)
    ("T" tabularium-count-visible-datetime)
    ("u" tabularium-count-unique)
    ("U" tabularium-count-visible-unique)
    ("d" tabularium-count-duplicate)
    ("D" tabularium-count-visible-duplicate)
    ("a" tabularium-count-tally)
    ("#" tabularium-count-visible-tally)
    ("*" tabularium-view-count-marked)
    ("q" tabularium-hydra/body :color blue)))

;;; ** 2.2 View Mode

(when (require 'hydra nil t)

  (defhydra tabularium-view-hydra (:color pink :hint nil
                                   :body-pre (setq tabularium-menu--hydra-parent
                                                   #'tabularium-view-hydra/body))
    "
┌─────────────────┐
│ Tabularium View │  %s(tabularium-menu--table-info)   %s(tabularium-menu--view-stats)
└─────────────────┘
  %s(tabularium-menu--filter-info)   %s(tabularium-menu--sort-info)   View: %s(or tabularium--current-view \"<none>\")

  Navigate                Modify                  Mark                      View                      Miscellaneous
 ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
  [_p_/_n_] Row ↑/↓           [_N_] New row             [_m_] Mark row              [_f_] Filter…               [_%_] Aggregate…
  [_S-TAB_/_TAB_] Cell ←/→    [_P_] Prompt entry        [_u_] Unmark row            [_v_] Views…                [_#_] Count…
  [_[_/_]_] Line ←/→          [_Q_] Quick entry         [_U_] Unmark all            [_c_] Columns…              [_C-/_] Undo
  [_{_/_}_] Top/Bottom ↑/↓    [_I_] Insert              [_t_] Tables…               [_s_] Sort…                 [_C-?_] Redo
  [_M-{_/_M-}_] Jump ↑/↓      [_E_] Edit                [_a_] Action                [_z_] Freeze…               [_y_] Kill ring
  [_M-[_/_M-]_] Jump ←/→      [_+_] Duplicate           [_*_] Mark menu…            [_w_] Widen
  [_g_/_=_] Refresh           [_D_] Delete              [_h_] Highlight…            [_~_] Auxiliary
  [_/_] Fuzzy find          [_X_/_C_] Cut/Copy
  [_RET_] Form              [_V_/_A_] Paste/Append
  [_'_] Goto…               [_M_/_W_] Move/Swap
  [_l_] Children            [_R_] Replace…
  [_L_] Parent              [_F_] Fill…

 ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit   [_o_] Open   [_O_] Open + View   [_i_] Import…      [_e_] Export…      [_$_] Rename   [_._] Schema…  [_?_] Describe   [_r_] Registry
"
    ("q" nil :color blue)
    ("n" next-line)
    ("p" previous-line)
    ("{" tabularium-view-first-row)
    ("}" tabularium-view-last-row)
    ("[" tabularium-view-beginning-of-line)
    ("]" tabularium-view-end-of-line)
    ("S-TAB" tabularium-view-backward-cell)
    ("TAB" tabularium-view-forward-cell)
    ("M-n" tabularium-view-cell-jump-down)
    ("M-p" tabularium-view-cell-jump-up)
    ("M-]" tabularium-view-cell-jump-forward)
    ("M-[" tabularium-view-cell-jump-backward)
    ("M-}" tabularium-view-cell-jump-down)
    ("M-{" tabularium-view-cell-jump-up)
    ("M-<down>" tabularium-view-cell-jump-down)
    ("M-<up>" tabularium-view-cell-jump-up)
    ("M-<right>" tabularium-view-cell-jump-forward)
    ("M-<left>" tabularium-view-cell-jump-backward)
    ("C-<down>" tabularium-view-scroll-row-down)
    ("C-<up>" tabularium-view-scroll-row-up)
    ("C-<right>" tabularium-view-scroll-column-right)
    ("C-<left>" tabularium-view-scroll-column-left)
    ("C-S-<down>" tabularium-view-page-down)
    ("C-S-<up>" tabularium-view-page-up)
    ("C-S-<right>" tabularium-view-scroll-page-right)
    ("C-S-<left>" tabularium-view-scroll-page-left)
    ("g" tabularium-view-refresh)
    ("=" tabularium-view-refresh)
    ("'" tabularium-view-goto-hydra/body :color blue)
    ("RET" tabularium-view-open-form :color blue)
    ("/" tabularium-row-find :color blue)
    ("w" tabularium-view-widen)
    ("~" tabularium-view-toggle-auxiliary-columns)
    ;; Alternative navigation keys, unlisted
    ("M-<" tabularium-view-first-row)
    ("M->" tabularium-view-last-row)
    ("<backtab>" tabularium-view-backward-cell)
    ("M-f" tabularium-view-forward-cell)
    ("M-b" tabularium-view-backward-cell)
    ("C-S-/" tabularium-table-redo)
    ("M-_" tabularium-table-redo)
    ("N" tabularium-entry-form :color blue)
    ("P" tabularium-entry-prompt :color blue)
    ("Q" tabularium-entry-quick :color blue)
    ("I" tabularium-view-insert :color blue)
    ("E" tabularium-view-edit :color blue)
    ("D" tabularium-view-delete :color blue)
    ("+" tabularium-view-duplicate :color blue)
    ("C" tabularium-view-copy)
    ("V" tabularium-view-paste)
    ("A" tabularium-view-paste-append)
    ("X" tabularium-view-cut)
    ("y" tabularium-kill-ring-view :color blue)
    ("M" tabularium-view-move :color blue)
    ("W" tabularium-view-swap :color blue)
    ("F" tabularium-view-fill-hydra/body :color blue)
    ("R" tabularium-view-replace-hydra/body :color blue)
    ("m" tabularium-view-mark)
    ("u" tabularium-view-unmark)
    ("U" tabularium-view-unmark-all)
    ("a" tabularium-view-action :color blue)
    ("*" tabularium-view-mark-hydra/body :color blue)
    ("t" tabularium-table-hydra/body :color blue)
    ("l" tabularium-view-children :color blue)
    ("L" tabularium-view-parent :color blue)
    ("h" tabularium-view-highlight-hydra/body :color blue)
    ("f" tabularium-view-filter-hydra/body :color blue)
    ("v" tabularium-view-views-hydra/body :color blue)
    ("c" tabularium-view-columns-hydra/body :color blue)
    ("s" tabularium-view-sort-hydra/body :color blue)
    ("z" tabularium-view-freeze-hydra/body :color blue)
    ("%" tabularium-view-aggregate-hydra/body :color blue)
    ("#" tabularium-view-count-hydra/body :color blue)
    ("." tabularium-schema-hydra/body :color blue)
    ("C-/" tabularium-table-undo)
    ("C-_" tabularium-table-undo)
    ("C-?" tabularium-table-redo)
    ("o" tabularium-database-open :color blue)
    ("r" tabularium-registry :color blue)
    ("O" tabularium-database-open-and-view :color blue)
    ("i" tabularium-view-import-hydra/body :color blue)
    ("e" tabularium-export-hydra/body :color blue)
    ("$" tabularium-database-rename :color blue)
    ("?" tabularium-database-describe :color blue))

  ;; Import sub-hydra (view mode): its import prefix, without Org tables
  (defhydra tabularium-view-import-hydra (:color blue :hint nil)
    "
┌────────┐
│ Import │  %s(tabularium-menu--db-info)
└────────┘
  Main
 ────────────────────────────────────────────────────────────────────────────────
  [_i_] Wizard
  [_N_] New database
  [_A_] Active database
  [_a_] Append table
  [_p_] Preview schema
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("i" tabularium-import)
    ("N" tabularium-import-new)
    ("A" tabularium-import-active)
    ("a" tabularium-import-append)
    ("p" tabularium-import-preview-schema)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Replace sub-hydra (view mode)
  (defhydra tabularium-view-replace-hydra (:color blue :hint nil)
    "
┌─────────┐
│ Replace │  %s(tabularium-menu--table-info)
└─────────┘
  All rows                Visible only              Other
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Substring           [_S_] Substring             [_p_] Pattern (all)
  [_e_] Exact               [_E_] Exact                 [_c_] Case toggle
  [_r_] Regexp              [_R_] Regexp
  [_/_] Query-Replace       [_?_] Query-Replace
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("s" tabularium-replace-substring)
    ("e" tabularium-replace-exact)
    ("/" tabularium-replace-query)
    ("r" tabularium-replace-regexp)
    ("p" tabularium-replace-pattern)
    ("S" tabularium-replace-visible-substring)
    ("E" tabularium-replace-visible-exact)
    ("?" tabularium-replace-visible-query)
    ("R" tabularium-replace-visible-regexp)
    ("c" tabularium-view-toggle-case-sensitive)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Mark sub-hydra
  (defhydra tabularium-view-mark-hydra (:color blue :hint nil)
    "
┌──────┐
│ Mark │  %s(tabularium-menu--table-info)   Marked: %s(length tabularium--marked-rows)
└──────┘
  Main                    Other
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Substring           [_*_] Toggle marks
  [_e_] Exact               [_a_] Action
  [_r_] Regexp              [_#_] Count marked
  [_p_] Pattern
  [_n_] Rows (range)
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("*" tabularium-view-toggle-marks)
    ("s" tabularium-view-mark-matching)
    ("e" tabularium-view-mark-exact)
    ("r" tabularium-view-mark-regexp)
    ("n" tabularium-view-mark-range)
    ("p" tabularium-view-mark-pattern)
    ("a" tabularium-view-action :color blue)
    ("#" tabularium-view-count-marked)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Table sub-hydra
  (defhydra tabularium-table-hydra (:color blue :hint nil)
    "
┌────────┐
│ Tables │  %s(tabularium-menu--db-info)
└────────┘
  Navigate            Create              Modify              Inspect
 ────────────────────────────────────────────────────────────────────────────────
  [_t_] Switch to…      [_N_] New table       [_$_] Relabel table   [_l_] List tables
  [_[_] Previous        [_+_] Duplicate       [_`_] Reorder tables  [_?_] Describe table
  [_]_] Next            [___] Copy as text    [_k_] Set follow key  [_S_] Describe SQL
  [_{_] First           [_J_] New join        [_B_] Rebuild         [_=_] Check tables
  [_}_] Last            [_P_] New pivot       [_D_] Delete table    [_o_] Check orphans
  [_'_] Follow key on                                           [_O_] Repair orphans
  [_\"_] Follow key back
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("t" tabularium-table-switch)
    ("[" tabularium-table-previous)
    ("]" tabularium-table-next)
    ("{" tabularium-table-first)
    ("}" tabularium-table-last)
    ;; Not shown: the same steps on the keys a list and a form use.
    ("p" tabularium-table-previous)
    ("n" tabularium-table-next)
    ("<backtab>" tabularium-table-previous)
    ("TAB" tabularium-table-next)
    ("'" tabularium-table-follow-key-next)
    ("\"" tabularium-table-follow-key-previous)
    ("N" tabularium-table-new)
    ("+" tabularium-table-duplicate)
    ("_" tabularium-table-duplicate-data)
    ("J" tabularium-join-new)
    ("P" tabularium-pivot-new)
    ("$" tabularium-table-relabel)
    ("`" tabularium-table-reorder)
    ("k" tabularium-table-set-follow-key)
    ("B" tabularium-table-rebuild)
    ("D" tabularium-table-delete)
    ("l" tabularium-table-list)
    ("?" tabularium-table-describe)
    ("S" tabularium-table-describe-sql)
    ("=" tabularium-table-check)
    ("o" tabularium-table-check-integrity)
    ("O" tabularium-table-repair-orphans)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Filter sub-hydra
  (defhydra tabularium-view-filter-hydra (:color blue :hint nil)
    "
┌────────┐
│ Filter │  %s(tabularium-menu--table-info)   %s(tabularium-menu--filter-info)
└────────┘
  Row                     Column                  Rules
 ────────────────────────────────────────────────────────────────────────────────
  [_f_] At point            [_c_] By value            [_a_] Add rule…
  [_s_] Substring                                   [_l_] Rule list
  [_e_] Exact                                       [_y_] Cycle connective
  [_r_] Regexp                                      [_x_] Remove
  [_n_] Numeric                                     [_X_] Remove all
  [_t_] Datetime
  [_u_] Unique
  [_d_] Duplicate
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("a" tabularium-view-filter-add)
    ("f" tabularium-view-filter-at-point)
    ("s" tabularium-view-filter-substring)
    ("e" tabularium-view-filter-exact)
    ("n" tabularium-view-filter-numeric)
    ("r" tabularium-view-filter-regexp)
    ("t" tabularium-view-filter-datetime)
    ("u" tabularium-view-filter-unique)
    ("d" tabularium-view-filter-duplicates)
    ("c" tabularium-view-filter-column)
    ("l" tabularium-view-filter-buffer)
    ("y" tabularium-view-filter-cycle-connective)
    ("x" tabularium-view-filter-remove)
    ("X" tabularium-view-filter-remove-all)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Sort sub-hydra
  (defhydra tabularium-view-sort-hydra (:color blue :hint nil)
    "
┌──────┐
│ Sort │  %s(tabularium-menu--table-info)   %s(tabularium-menu--sort-info)
└──────┘
  Main                    Manage
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Reverse             [_a_] Add rule…
  [_`_] By index            [_l_] Rule list
                          [_y_] Cycle order
                          [_x_] Remove
                          [_X_] Remove all
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("a" tabularium-view-sort-add)
    ("s" tabularium-view-sort-reverse)
    ("`" tabularium-view-sort-index)
    ("y" tabularium-view-sort-cycle)
    ("x" tabularium-view-sort-remove)
    ("X" tabularium-view-sort-remove-all)
    ("l" tabularium-view-sort-buffer)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Fill sub-hydra
  (defhydra tabularium-view-fill-hydra (:color blue :hint nil)
    "
┌──────┐
│ Fill │  %s(tabularium-menu--table-info)
└──────┘
  Fill                    Edit
 ────────────────────────────────────────────────────────────────────────────────
  [_f_/_F_] Context ↓/↑   [_d_/_D_] Delete ↓/↑
  [_n_/_p_] Prompt ↓/↑    [_r_/_R_] Replace ↓/↑
  [_._/_,_] To point ↓/↑  [_x_/_X_] Clear to row ↓/↑
  [_s_/_S_] Series ↓/↑
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("f" tabularium-view-fill-forward)
    ("F" tabularium-view-fill-backward)
    ("n" tabularium-view-fill-down)
    ("p" tabularium-view-fill-up)
    ("." tabularium-view-fill-down-to-point)
    ("," tabularium-view-fill-up-to-point)
    ("s" tabularium-view-fill-series)
    ("S" tabularium-view-fill-series-up)
    ("d" tabularium-view-fill-delete)
    ("D" tabularium-view-fill-delete-up)
    ("r" tabularium-view-fill-replace)
    ("R" tabularium-view-fill-replace-up)
    ("x" tabularium-view-fill-clear)
    ("X" tabularium-view-fill-clear-to-point)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Highlight sub-hydra
  (defhydra tabularium-view-highlight-hydra (:color blue :hint nil)
    "
┌───────────┐
│ Highlight │  %s(tabularium-menu--table-info)
└───────────┘
  Row                     Column                  Rules
 ────────────────────────────────────────────────────────────────────────────────
  [_h_] At point            [_c_] At point            [_a_] Add rule…
  [_s_] Substring           [_C_] Columns…            [_l_] Rule list
  [_e_] Exact                                       [_x_] Remove
  [_r_] Regexp                                      [_X_] Expunge
  [_n_] Numeric                                     [_._] Save one
  [_t_] Datetime                                    [_>_] Save all
  [_u_] Unique
  [_d_] Duplicate
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("h" tabularium-view-highlight-rows)
    ("c" tabularium-view-highlight-column)
    ("C" tabularium-view-highlight-columns)
    ("a" tabularium-view-highlight-add)
    ("s" tabularium-view-highlight-substring)
    ("e" tabularium-view-highlight-exact)
    ("t" tabularium-view-highlight-datetime)
    ("u" tabularium-view-highlight-unique)
    ("n" tabularium-view-highlight-numeric)
    ("d" tabularium-view-highlight-duplicates)
    ("r" tabularium-view-highlight-regexp)
    ("l" tabularium-view-highlight-buffer)
    ("x" tabularium-view-highlight-remove)
    ("X" tabularium-view-highlight-expunge)
    ("." tabularium-view-highlight-save)
    (">" tabularium-view-highlight-save-all)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Freeze sub-hydra
  (defhydra tabularium-view-freeze-hydra (:color blue :hint nil)
    "
┌────────┐
│ Freeze │  %s(tabularium-menu--table-info)
└────────┘
  Main
 ────────────────────────────────────────────────────────────────────────────────
  [_z_] Freeze rows
  [_u_/_x_] Unfreeze rows
  [_U_/_X_] Unfreeze all
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("z" tabularium-view-freeze)
    ("u" tabularium-view-unfreeze)
    ("x" tabularium-view-unfreeze)
    ("U" tabularium-view-unfreeze-all)
    ("X" tabularium-view-unfreeze-all)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Columns sub-hydra
  (defhydra tabularium-view-columns-hydra (:color blue :hint nil)
    "
┌─────────┐
│ Columns │  %s(tabularium-menu--table-info)
└─────────┘
  Visibility              Ordering                  Schema
 ────────────────────────────────────────────────────────────────────────────────
  [_t_] Toggle              [_r_] Reorder               [_N_] New
  [_h_] Hide                [_<_] Move left             [_I_] Insert
  [_s_] Show                [_>_] Move right            [_D_] Delete
  [_o_] Show only           [_=_] Reset order           [_E_] Edit
  [_a_] Show all            [_M_/_W_] Move/Swap           [_+_] Duplicate
  [_/_] Select by pattern                             [_$_] Rename
  [_~_] Show auxiliary                                [_l_/_L_] Relabel here/any
                                                    [_._] Decimal places
                                                    [_F_] Formula
                                                    [_X_/_C_] Cut/Copy
                                                    [_V_/_A_] Paste/Append
                                                    [___] Copy as text
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("/" tabularium-view-select-columns)
    ("t" tabularium-view-toggle-column)
    ("h" tabularium-view-hide-columns)
    ("s" tabularium-view-show-columns)
    ("o" tabularium-view-show-only-columns)
    ("a" tabularium-view-show-all-columns)
    ("~" tabularium-view-toggle-auxiliary-columns)
    ("r" tabularium-view-reorder-columns)
    ("<" tabularium-view-move-column-left)
    (">" tabularium-view-move-column-right)
    ("=" tabularium-view-reset-column-order)
    ("M" tabularium-view-column-move)
    ("W" tabularium-view-column-swap)
    ("N" tabularium-view-column-add)
    ("I" tabularium-view-column-insert)
    ("D" tabularium-view-column-delete)
    ("E" tabularium-view-column-edit)
    ("$" tabularium-view-column-rename)
    ("l" tabularium-view-column-relabel-at-point)
    ("." tabularium-view-column-decimals)
    ("L" tabularium-view-column-relabel)
    ("F" tabularium-view-column-formula)
    ("+" tabularium-view-column-duplicate)
    ("_" tabularium-view-column-duplicate-data)
    ("C" tabularium-view-column-copy)
    ("X" tabularium-view-column-cut)
    ("V" tabularium-view-column-paste)
    ("A" tabularium-view-column-paste-append)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Goto sub-hydra
  (defhydra tabularium-view-goto-hydra (:color blue :hint nil)
    "
┌──────┐
│ Goto │  %s(tabularium-menu--table-info)
└──────┘
  Main
 ────────────────────────────────────────────────────────────────────────────────
  [_'_] Row by ID
  [_r_] Row by number
  [_c_] Column
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("'" tabularium-view-goto-id)
    ("r" tabularium-view-goto-row)
    ("c" tabularium-view-goto-column)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Count sub-hydra (view mode)
  (defhydra tabularium-view-count-hydra (:color blue :hint nil)
    "
┌───────┐
│ Count │  %s(tabularium-menu--table-info)
└───────┘
  All                   Visible rows           Tally
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Substring         [_S_] Substring          [_a_] All
  [_e_] Exact             [_E_] Exact              [_#_] Visible
  [_r_] Regexp            [_R_] Regexp             [_*_] Marked
  [_n_] Numeric           [_N_] Numeric
  [_t_] Datetime          [_T_] Datetime
  [_u_] Unique            [_U_] Unique
  [_d_] Duplicate         [_D_] Duplicate
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("s" tabularium-count-substring)
    ("S" tabularium-count-visible-substring)
    ("e" tabularium-count-exact)
    ("E" tabularium-count-visible-exact)
    ("r" tabularium-count-regexp)
    ("R" tabularium-count-visible-regexp)
    ("n" tabularium-count-numeric)
    ("N" tabularium-count-visible-numeric)
    ("t" tabularium-count-datetime)
    ("T" tabularium-count-visible-datetime)
    ("u" tabularium-count-unique)
    ("U" tabularium-count-visible-unique)
    ("d" tabularium-count-duplicate)
    ("D" tabularium-count-visible-duplicate)
    ("a" tabularium-count-tally)
    ("#" tabularium-count-visible-tally)
    ("*" tabularium-view-count-marked)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Aggregate statistics sub-hydra (view mode)
  (defhydra tabularium-view-aggregate-hydra (:color blue :hint nil)
    "
┌───────────┐
│ Aggregate │  %s(tabularium-menu--table-info)
└───────────┘
  Summarize               Visible                Miscellaneous
 ────────────────────────────────────────────────────────────────────────────────
  [_s_] Sum                 [_S_] Sum                [_%_] Column summary
  [_d_] Mean ± SD           [_D_] Mean ± SD
  [_i_] Median [IQR]        [_I_] Median [IQR]
  [_m_] Min / Max           [_M_] Min / Max
 ────────────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("s" tabularium-aggregate-sum)
    ("d" tabularium-aggregate-mean-sd)
    ("i" tabularium-aggregate-median-iqr)
    ("m" tabularium-aggregate-min-max)
    ("S" tabularium-aggregate-visible-sum)
    ("D" tabularium-aggregate-visible-mean-sd)
    ("I" tabularium-aggregate-visible-median-iqr)
    ("M" tabularium-aggregate-visible-min-max)
    ("%" tabularium-aggregate-column-summary)
    ("q" tabularium-view-hydra/body :color blue))

  ;; Views sub-hydra (saved views + expansion)
  (defhydra tabularium-view-views-hydra (:color blue :hint nil)
    "
┌───────┐
│ Views │  %s(tabularium-menu--table-info)   View: %s(or tabularium--current-view \"<none>\")
└───────┘
  Presets                 Save / Reset            Expand                  Display
 ───────────────────────────────────────────────────────────────────────────
  [_v_] Load view           [_._] Save current        [_>_] Show more           [_R_] Read-only
  [_0_] Default             [_x_] Clear view          [_+_] All in view         [_z_] Zebra stripes
  [_1_-_9_] Preset            [_X_] Expunge saved       [_a_] All                 [_k_] Key column
                                                  [_r_] Range               [_#_] Dimensions
                                                  [_=_] Reset
 ───────────────────────────────────────────────────────────────────────────
  [_q_] Quit
"
    ("v" tabularium-view-load)
    ("0" tabularium-view-default)
    ("1" tabularium-view-1)
    ("2" tabularium-view-2)
    ("3" tabularium-view-3)
    ("4" tabularium-view-4)
    ("5" tabularium-view-5)
    ("6" tabularium-view-6)
    ("7" tabularium-view-7)
    ("8" tabularium-view-8)
    ("9" tabularium-view-9)
    ("." tabularium-view-save)
    ("x" tabularium-view-clear)
    ("X" tabularium-view-expunge)
    (">" tabularium-view-show-more)
    ("+" tabularium-view-show-all-in-view)
    ("a" tabularium-view-show-all)
    ("r" tabularium-view-show-range)
    ("=" tabularium-view-reset-limit)
    ("#" tabularium-count-visible-tally)
    ("R" tabularium-table-toggle-read-only)
    ("z" tabularium-view-toggle-stripes)
    ("k" tabularium-view-toggle-key-highlight)
    ("q" tabularium-view-hydra/body :color blue)))

;;; * 3 Transient

(when (require 'transient nil t)

  (defun tabularium--transient-heading (title &rest parts)
    "Return TITLE and the non-empty strings of PARTS as a menu heading.
A blank line follows it, setting the heading off from the columns."
    (concat (mapconcat #'identity
                       (cons (propertize title 'face 'transient-heading)
                             (seq-remove (lambda (p) (or (null p) (string-empty-p p)))
                                         parts))
                       "   ")
            "\n")))

;;; ** 3.1 Main Menu

(when (require 'transient nil t)

  (transient-define-prefix tabularium-transient ()
    "Tabularium main menu."
    [:description (lambda () (tabularium--transient-heading "Tabularium" (format "%s" (tabularium-menu--db-info))))
                  ["Database"
                   ("o" "Open" tabularium-database-open)
                   ("O" "Open + View" tabularium-database-open-and-view)
                   ("x" "Close" tabularium-database-close)
                   ("X" "Close all" tabularium-database-close-all)
                   ("C" "Create…" tabularium-create-transient)
                   ("r" "Registry" tabularium-registry)
                   ("$" "Rename" tabularium-database-rename)
                   ("?" "Describe" tabularium-database-describe)
                   ("m" "Manual" tabularium-manual)]
                  ["Row"
                   ("N" "New (form)" tabularium-entry-form)
                   ("P" "Prompt" tabularium-entry-prompt)
                   ("Q" "Quick" tabularium-entry-quick)]
                  ["Browse/Query"
                   ("v" "View all" tabularium-view)
                   ("/" "Fuzzy find" tabularium-row-find)
                   ("l" "Last match" tabularium-row-find-latest)
                   ("#" "Count…" tabularium-count-transient)
                   ("%" "Aggregate…" tabularium-aggregate-transient)]
                  ["External"
                   ("i" "Import…" tabularium-import-transient)
                   ("e" "Export…" tabularium-export-transient)
                   ("R" "Register" tabularium-database-register)]
                  ["Schema"
                   ("." "Schema…" tabularium-schema-transient)
                   ("=" "Reload" tabularium-schema-reload)]]
    [("q" "Quit" transient-quit-one)])

  (transient-define-prefix tabularium-import-transient ()
    "Tabularium import menu."
    [:description (lambda () (tabularium--transient-heading "Import" (tabularium-menu--db-info)))
                  ["Main"
                   ("i" "Wizard" tabularium-import)
                   ("N" "New database" tabularium-import-new)
                   ("A" "Active database" tabularium-import-active)
                   ("a" "Append table" tabularium-import-append)
                   ("p" "Preview schema" tabularium-import-preview-schema)]
                  ["Org"
                   ("O" "Org table" tabularium-import-org)
                   ("o" "Table at point" tabularium-import-org-table-at-point)
                   ("|" "By name" tabularium-import-org-select-table)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-export-transient ()
    "Tabularium export menu."
    [:description (lambda () (tabularium--transient-heading "Export" (tabularium-menu--table-info)))
                  ["Main"
                   ("e" "Wizard" tabularium-export)
                   ("a" "All" tabularium-export-all)
                   ("v" "Visible" tabularium-export-visible)
                   ("*" "Marked rows" tabularium-export-marked)
                   ("r" "Range" tabularium-export-range)
                   ("c" "Copy to clipboard" tabularium-export-to-clipboard)
                   ("t" "One table" tabularium-export-table)
                   ("T" "Multiple tables" tabularium-export-multiple)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-create-transient ()
    "Tabularium database creation menu."
    [:description (lambda () (tabularium--transient-heading "Create"))
                  ["Main"
                   ("C" "Wizard" tabularium-database-create)
                   ("S" "Shorthand" tabularium-database-create-shorthand)]
                  ["Source"
                   ("H" "Header row" tabularium-database-create-from-header)
                   ("." "Schema file" tabularium-database-create-from-schema-file)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-schema-transient ()
    "Tabularium schema editing menu."
    [:description (lambda () (tabularium--transient-heading "Schema" (format "%s" (tabularium-menu--db-info))))
                  ["Edit"
                   ("." "Edit source" tabularium-schema-edit)
                   ("+" "Add column" tabularium-view-column-add)
                   ("l" "Relabel at point" tabularium-view-column-relabel-at-point)
                   ("L" "Relabel column" tabularium-view-column-relabel)]
                  ["View"
                   ("v" "View" tabularium-schema-view)
                   ("=" "Reload" tabularium-schema-reload)
                   ("w" "Switch" tabularium-database-switch)
                   ("$" "Relabel database" tabularium-database-relabel)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-aggregate-transient ()
    "Tabularium aggregate statistics menu."
    [:description (lambda () (tabularium--transient-heading "Aggregate" (format "%s" (tabularium-menu--table-info))))
                  ["Summarize"
                   ("s" "Sum" tabularium-aggregate-sum)
                   ("d" "Mean ± SD" tabularium-aggregate-mean-sd)
                   ("i" "Median [IQR]" tabularium-aggregate-median-iqr)
                   ("m" "Min / Max" tabularium-aggregate-min-max)]
                  ["Visible"
                   ("S" "Sum" tabularium-aggregate-visible-sum)
                   ("D" "Mean ± SD" tabularium-aggregate-visible-mean-sd)
                   ("I" "Median [IQR]" tabularium-aggregate-visible-median-iqr)
                   ("M" "Min / Max" tabularium-aggregate-visible-min-max)]
                  ["Miscellaneous"
                   ("%" "Column summary" tabularium-aggregate-column-summary)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-count-transient ()
    "Tabularium count menu."
    [:description (lambda () (tabularium--transient-heading "Count" (format "%s" (tabularium-menu--table-info))))
                  ["All"
                   ("s" "Substring" tabularium-count-substring)
                   ("e" "Exact" tabularium-count-exact)
                   ("r" "Regexp" tabularium-count-regexp)
                   ("n" "Numeric" tabularium-count-numeric)
                   ("t" "Datetime" tabularium-count-datetime)
                   ("u" "Unique" tabularium-count-unique)
                   ("d" "Duplicate" tabularium-count-duplicate)]
                  ["Visible rows"
                   ("S" "Substring" tabularium-count-visible-substring)
                   ("E" "Exact" tabularium-count-visible-exact)
                   ("R" "Regexp" tabularium-count-visible-regexp)
                   ("N" "Numeric" tabularium-count-visible-numeric)
                   ("T" "Datetime" tabularium-count-visible-datetime)
                   ("U" "Unique" tabularium-count-visible-unique)
                   ("D" "Duplicate" tabularium-count-visible-duplicate)]
                  ["Tally"
                   ("a" "All" tabularium-count-tally)
                   ("#" "Visible" tabularium-count-visible-tally)
                   ("*" "Marked" tabularium-view-count-marked)]]
    [("q" "Back" transient-quit-one)]))

;;; ** 3.2 View Mode

(when (require 'transient nil t)

  (transient-define-prefix tabularium-view-transient ()
    "Tabularium view mode menu."
    [:description (lambda () (tabularium--transient-heading "Tabularium View" (format "%s" (tabularium-menu--table-info)) (format "%s" (tabularium-menu--view-stats)) (format "%s" (tabularium-menu--filter-info)) (format "%s" (tabularium-menu--sort-info)) (concat "View: " (format "%s" (or tabularium--current-view "<none>")))))
                  ["Navigate"
                   ("p" "Row ↑" previous-line :transient t)
                   ("n" "Row ↓" next-line :transient t)
                   ;; Shown as the hydra shows it; the key a terminal or a
                   ;; window system sends for it, <backtab>, is bound below.
                   ("S-TAB" "Cell ←" tabularium-view-backward-cell :transient t)
                   ("TAB" "Cell →" tabularium-view-forward-cell :transient t)
                   ("[" "Line ←" tabularium-view-beginning-of-line :transient t)
                   ("]" "Line →" tabularium-view-end-of-line :transient t)
                   ("{" "Top/Bottom ↑" tabularium-view-first-row :transient t)
                   ("}" "Top/Bottom ↓" tabularium-view-last-row :transient t)
                   ("M-{" "Jump ↑" tabularium-view-cell-jump-up :transient t)
                   ("M-}" "Jump ↓" tabularium-view-cell-jump-down :transient t)
                   ("M-[" "Jump ←" tabularium-view-cell-jump-backward :transient t)
                   ("M-]" "Jump →" tabularium-view-cell-jump-forward :transient t)
                   ("g" "Refresh" tabularium-view-refresh :transient t)
                   ("=" "Refresh" tabularium-view-refresh :transient t)
                   ("/" "Fuzzy find" tabularium-row-find)
                   ("RET" "Form" tabularium-view-open-form)
                   ("'" "Goto…" tabularium-view-goto-transient)
                   ("l" "Children" tabularium-view-children)
                   ("L" "Parent" tabularium-view-parent)]
                  ["Modify"
                   ("N" "New row" tabularium-entry-form)
                   ("P" "Prompt entry" tabularium-entry-prompt)
                   ("Q" "Quick entry" tabularium-entry-quick)
                   ("I" "Insert" tabularium-view-insert)
                   ("E" "Edit" tabularium-view-edit)
                   ("+" "Duplicate" tabularium-view-duplicate)
                   ("D" "Delete" tabularium-view-delete)
                   ("X" "Cut" tabularium-view-cut :transient t)
                   ("C" "Copy" tabularium-view-copy :transient t)
                   ("V" "Paste" tabularium-view-paste :transient t)
                   ("A" "Append" tabularium-view-paste-append :transient t)
                   ("M" "Move" tabularium-view-move)
                   ("W" "Swap" tabularium-view-swap)
                   ("R" "Replace…" tabularium-view-replace-transient)
                   ("F" "Fill…" tabularium-view-fill-transient)]
                  ["Mark"
                   ("m" "Mark row" tabularium-view-mark :transient t)
                   ("u" "Unmark row" tabularium-view-unmark :transient t)
                   ("U" "Unmark all" tabularium-view-unmark-all :transient t)
                   ("t" "Tables…" tabularium-table-transient)
                   ("a" "Action" tabularium-view-action)
                   ("*" "Mark menu…" tabularium-view-mark-transient)
                   ("h" "Highlight…" tabularium-view-highlight-transient)]
                  ["View"
                   ("f" "Filter…" tabularium-view-filter-transient)
                   ("v" "Views…" tabularium-view-views-transient)
                   ("c" "Columns…" tabularium-view-columns-transient)
                   ("s" "Sort…" tabularium-view-sort-transient)
                   ("z" "Freeze…" tabularium-view-freeze-transient)
                   ("w" "Widen" tabularium-view-widen :transient t)
                   ("~" "Auxiliary" tabularium-view-toggle-auxiliary-columns :transient t)]
                  ["Miscellaneous"
                   ("%" "Aggregate…" tabularium-view-aggregate-transient)
                   ("#" "Count…" tabularium-view-count-transient)
                   ("C-/" "Undo" tabularium-table-undo :transient t)
                   ("C-?" "Redo" tabularium-table-redo :transient t)
                   ("y" "Kill ring" tabularium-kill-ring-view)]
                  ["Database"
                   ("o" "Open" tabularium-database-open)
                   ("O" "Open + View" tabularium-database-open-and-view)
                   ("i" "Import…" tabularium-view-import-transient)
                   ("e" "Export…" tabularium-export-transient)
                   ("$" "Rename" tabularium-database-rename)
                   ("." "Schema…" tabularium-schema-transient)
                   ("?" "Describe" tabularium-database-describe)
                   ("r" "Registry" tabularium-registry)]]
    ;; Bound and not shown, as the hydra's unlisted heads are.
    [:hide always
           ("M-n" "Jump ↓" tabularium-view-cell-jump-down :transient t)
           ("M-p" "Jump ↑" tabularium-view-cell-jump-up :transient t)
           ("M-<down>" "Jump ↓" tabularium-view-cell-jump-down :transient t)
           ("M-<up>" "Jump ↑" tabularium-view-cell-jump-up :transient t)
           ("M-<right>" "Jump →" tabularium-view-cell-jump-forward :transient t)
           ("M-<left>" "Jump ←" tabularium-view-cell-jump-backward :transient t)
           ("C-<down>" "Scroll ↓" tabularium-view-scroll-row-down :transient t)
           ("C-<up>" "Scroll ↑" tabularium-view-scroll-row-up :transient t)
           ("C-<right>" "Scroll →" tabularium-view-scroll-column-right :transient t)
           ("C-<left>" "Scroll ←" tabularium-view-scroll-column-left :transient t)
           ("C-S-<down>" "Page ↓" tabularium-view-page-down :transient t)
           ("C-S-<up>" "Page ↑" tabularium-view-page-up :transient t)
           ("C-S-<right>" "Page →" tabularium-view-scroll-page-right :transient t)
           ("C-S-<left>" "Page ←" tabularium-view-scroll-page-left :transient t)
           ("M-<" "Top" tabularium-view-first-row :transient t)
           ("M->" "Bottom" tabularium-view-last-row :transient t)
           ("M-f" "Cell →" tabularium-view-forward-cell :transient t)
           ("M-b" "Cell ←" tabularium-view-backward-cell :transient t)
           ("<backtab>" "Cell ←" tabularium-view-backward-cell :transient t)
           ("C-_" "Undo" tabularium-table-undo :transient t)
           ("C-S-/" "Redo" tabularium-table-redo :transient t)
           ("M-_" "Redo" tabularium-table-redo :transient t)]
    ;; Below the columns, as in every other menu, not beside them.
    [("q" "Quit" transient-quit-one)])

  (transient-define-prefix tabularium-view-import-transient ()
    "Tabularium import menu of the view."
    [:description (lambda () (tabularium--transient-heading "Import" (tabularium-menu--db-info)))
                  ["Main"
                   ("i" "Wizard" tabularium-import)
                   ("N" "New database" tabularium-import-new)
                   ("A" "Active database" tabularium-import-active)
                   ("a" "Append table" tabularium-import-append)
                   ("p" "Preview schema" tabularium-import-preview-schema)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-replace-transient ()
    "Tabularium replace menu."
    [:description (lambda () (tabularium--transient-heading "Replace" (format "%s" (tabularium-menu--table-info))))
                  ["All rows"
                   ("s" "Substring" tabularium-replace-substring)
                   ("e" "Exact" tabularium-replace-exact)
                   ("r" "Regexp" tabularium-replace-regexp)
                   ("/" "Query-Replace" tabularium-replace-query)]
                  ["Visible only"
                   ("S" "Substring" tabularium-replace-visible-substring)
                   ("E" "Exact" tabularium-replace-visible-exact)
                   ("R" "Regexp" tabularium-replace-visible-regexp)
                   ("?" "Query-Replace" tabularium-replace-visible-query)]
                  ["Other"
                   ("p" "Pattern (all)" tabularium-replace-pattern)
                   ("c" "Case toggle" tabularium-view-toggle-case-sensitive)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-mark-transient ()
    "Tabularium mark menu."
    [:description (lambda () (tabularium--transient-heading "Mark" (format "%s" (tabularium-menu--table-info)) (concat "Marked: " (format "%s" (length tabularium--marked-rows)))))
                  ["Main"
                   ("s" "Substring" tabularium-view-mark-matching)
                   ("e" "Exact" tabularium-view-mark-exact)
                   ("r" "Regexp" tabularium-view-mark-regexp)
                   ("p" "Pattern" tabularium-view-mark-pattern)
                   ("n" "Rows (range)" tabularium-view-mark-range)]
                  ["Other"
                   ("*" "Toggle marks" tabularium-view-toggle-marks)
                   ("a" "Action" tabularium-view-action)
                   ("#" "Count marked" tabularium-view-count-marked)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-table-transient ()
    "Tabularium table menu."
    [:description (lambda () (tabularium--transient-heading "Tables" (format "%s" (tabularium-menu--db-info))))
                  ["Navigate"
                   ("t" "Switch to…" tabularium-table-switch)
                   ("[" "Previous" tabularium-table-previous)
                   ("]" "Next" tabularium-table-next)
                   ("{" "First" tabularium-table-first)
                   ("}" "Last" tabularium-table-last)
                   ("'" "Follow key on" tabularium-table-follow-key-next)
                   ("\"" "Follow key back" tabularium-table-follow-key-previous)]
                  ["Create"
                   ("N" "New table" tabularium-table-new)
                   ("+" "Duplicate" tabularium-table-duplicate)
                   ("_" "Copy as text" tabularium-table-duplicate-data)
                   ("J" "New join" tabularium-join-new)
                   ("P" "New pivot" tabularium-pivot-new)]
                  ["Modify"
                   ("$" "Relabel table" tabularium-table-relabel)
                   ("`" "Reorder tables" tabularium-table-reorder)
                   ("k" "Set follow key" tabularium-table-set-follow-key)
                   ("B" "Rebuild" tabularium-table-rebuild)
                   ("D" "Delete table" tabularium-table-delete)]
                  ["Inspect"
                   ("l" "List tables" tabularium-table-list)
                   ("?" "Describe table" tabularium-table-describe)
                   ("S" "Describe SQL" tabularium-table-describe-sql)
                   ("=" "Check tables" tabularium-table-check)
                   ("o" "Check orphans" tabularium-table-check-integrity)
                   ("O" "Repair orphans" tabularium-table-repair-orphans)]]
    ;; Bound and not shown, as the hydra's hidden heads are: a transient
    ;; lists a command once, under the key it shows.
    [:hide always
           ("p" "Previous" tabularium-table-previous)
           ("n" "Next" tabularium-table-next)
           ("<backtab>" "Previous" tabularium-table-previous)
           ("TAB" "Next" tabularium-table-next)]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-filter-transient ()
    "Tabularium filter menu."
    [:description (lambda () (tabularium--transient-heading "Filter" (format "%s" (tabularium-menu--table-info)) (format "%s" (tabularium-menu--filter-info))))
                  ["Row"
                   ("f" "At point" tabularium-view-filter-at-point)
                   ("s" "Substring" tabularium-view-filter-substring)
                   ("e" "Exact" tabularium-view-filter-exact)
                   ("r" "Regexp" tabularium-view-filter-regexp)
                   ("n" "Numeric" tabularium-view-filter-numeric)
                   ("t" "Datetime" tabularium-view-filter-datetime)
                   ("u" "Unique" tabularium-view-filter-unique)
                   ("d" "Duplicate" tabularium-view-filter-duplicates)]
                  ["Column"
                   ("c" "By value" tabularium-view-filter-column)]
                  ["Rules"
                   ("a" "Add rule…" tabularium-view-filter-add)
                   ("l" "Rule list" tabularium-view-filter-buffer)
                   ("y" "Cycle connective" tabularium-view-filter-cycle-connective)
                   ("x" "Remove" tabularium-view-filter-remove)
                   ("X" "Remove all" tabularium-view-filter-remove-all)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-sort-transient ()
    "Tabularium sort menu."
    [:description (lambda () (tabularium--transient-heading "Sort" (format "%s" (tabularium-menu--table-info)) (format "%s" (tabularium-menu--sort-info))))
                  ["Main"
                   ("s" "Reverse" tabularium-view-sort-reverse)
                   ("`" "By index" tabularium-view-sort-index)]
                  ["Manage"
                   ("a" "Add rule…" tabularium-view-sort-add)
                   ("l" "Rule list" tabularium-view-sort-buffer)
                   ("y" "Cycle order" tabularium-view-sort-cycle)
                   ("x" "Remove" tabularium-view-sort-remove)
                   ("X" "Remove all" tabularium-view-sort-remove-all)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-fill-transient ()
    "Tabularium fill menu."
    [:description (lambda () (tabularium--transient-heading "Fill" (format "%s" (tabularium-menu--table-info))))
                  ["Fill"
                   ("f" "Context ↓" tabularium-view-fill-forward)
                   ("F" "Context ↑" tabularium-view-fill-backward)
                   ("n" "Prompt ↓" tabularium-view-fill-down)
                   ("p" "Prompt ↑" tabularium-view-fill-up)
                   ("." "To point ↓" tabularium-view-fill-down-to-point)
                   ("," "To point ↑" tabularium-view-fill-up-to-point)
                   ("s" "Series ↓" tabularium-view-fill-series)
                   ("S" "Series ↑" tabularium-view-fill-series-up)]
                  ["Edit"
                   ("d" "Delete ↓" tabularium-view-fill-delete)
                   ("D" "Delete ↑" tabularium-view-fill-delete-up)
                   ("r" "Replace ↓" tabularium-view-fill-replace)
                   ("R" "Replace ↑" tabularium-view-fill-replace-up)
                   ("x" "Clear to row ↓" tabularium-view-fill-clear)
                   ("X" "Clear to row ↑" tabularium-view-fill-clear-to-point)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-highlight-transient ()
    "Tabularium highlight menu."
    [:description (lambda () (tabularium--transient-heading "Highlight" (format "%s" (tabularium-menu--table-info))))
                  ["Row"
                   ("h" "At point" tabularium-view-highlight-rows)
                   ("s" "Substring" tabularium-view-highlight-substring)
                   ("e" "Exact" tabularium-view-highlight-exact)
                   ("r" "Regexp" tabularium-view-highlight-regexp)
                   ("n" "Numeric" tabularium-view-highlight-numeric)
                   ("t" "Datetime" tabularium-view-highlight-datetime)
                   ("u" "Unique" tabularium-view-highlight-unique)
                   ("d" "Duplicate" tabularium-view-highlight-duplicates)]
                  ["Column"
                   ("c" "At point" tabularium-view-highlight-column)
                   ("C" "Columns…" tabularium-view-highlight-columns)]
                  ["Rules"
                   ("a" "Add rule…" tabularium-view-highlight-add)
                   ("l" "Rule list" tabularium-view-highlight-buffer)
                   ("x" "Remove" tabularium-view-highlight-remove)
                   ("X" "Expunge" tabularium-view-highlight-expunge)
                   ("." "Save one" tabularium-view-highlight-save)
                   (">" "Save all" tabularium-view-highlight-save-all)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-freeze-transient ()
    "Tabularium freeze menu."
    [:description (lambda () (tabularium--transient-heading "Freeze" (format "%s" (tabularium-menu--table-info))))
                  ["Main"
                   ("z" "Freeze rows" tabularium-view-freeze)
                   ("u" "Unfreeze rows" tabularium-view-unfreeze)
                   ("U" "Unfreeze all" tabularium-view-unfreeze-all)]]
    ;; The same commands on the keys that remove elsewhere, bound and
    ;; not shown, as the hydra shows them beside these.
    [:hide always
           ("x" "Unfreeze rows" tabularium-view-unfreeze)
           ("X" "Unfreeze all" tabularium-view-unfreeze-all)]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-columns-transient ()
    "Tabularium columns menu."
    [:description (lambda () (tabularium--transient-heading "Columns" (format "%s" (tabularium-menu--table-info))))
                  ["Visibility"
                   ("t" "Toggle" tabularium-view-toggle-column)
                   ("h" "Hide" tabularium-view-hide-columns)
                   ("s" "Show" tabularium-view-show-columns)
                   ("o" "Show only" tabularium-view-show-only-columns)
                   ("a" "Show all" tabularium-view-show-all-columns)
                   ("/" "Select by pattern" tabularium-view-select-columns)
                   ("~" "Show auxiliary" tabularium-view-toggle-auxiliary-columns)]
                  ["Ordering"
                   ("r" "Reorder" tabularium-view-reorder-columns)
                   ("<" "Move left" tabularium-view-move-column-left)
                   (">" "Move right" tabularium-view-move-column-right)
                   ("=" "Reset order" tabularium-view-reset-column-order)
                   ("M" "Move" tabularium-view-column-move)
                   ("W" "Swap" tabularium-view-column-swap)]
                  ["Schema"
                   ("N" "New" tabularium-view-column-add)
                   ("I" "Insert" tabularium-view-column-insert)
                   ("D" "Delete" tabularium-view-column-delete)
                   ("E" "Edit" tabularium-view-column-edit)
                   ("+" "Duplicate" tabularium-view-column-duplicate)
                   ("$" "Rename" tabularium-view-column-rename)
                   ("l" "Relabel here" tabularium-view-column-relabel-at-point)
                   ("L" "Relabel any" tabularium-view-column-relabel)
                   ("." "Decimal places" tabularium-view-column-decimals)
                   ("F" "Formula" tabularium-view-column-formula)
                   ("X" "Cut" tabularium-view-column-cut)
                   ("C" "Copy" tabularium-view-column-copy)
                   ("V" "Paste" tabularium-view-column-paste)
                   ("A" "Append" tabularium-view-column-paste-append)]
                  ["Other"
                   ("_" "Copy as text" tabularium-view-column-duplicate-data)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-goto-transient ()
    "Tabularium goto menu."
    [:description (lambda () (tabularium--transient-heading "Goto" (format "%s" (tabularium-menu--table-info))))
                  ["Main"
                   ("'" "Row by ID" tabularium-view-goto-id)
                   ("r" "Row by number" tabularium-view-goto-row)
                   ("c" "Column" tabularium-view-goto-column)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-count-transient ()
    "Tabularium count menu, view mode variant."
    [:description (lambda () (tabularium--transient-heading "Count" (format "%s" (tabularium-menu--table-info))))
                  ["All"
                   ("s" "Substring" tabularium-count-substring)
                   ("e" "Exact" tabularium-count-exact)
                   ("r" "Regexp" tabularium-count-regexp)
                   ("n" "Numeric" tabularium-count-numeric)
                   ("t" "Datetime" tabularium-count-datetime)
                   ("u" "Unique" tabularium-count-unique)
                   ("d" "Duplicate" tabularium-count-duplicate)]
                  ["Visible rows"
                   ("S" "Substring" tabularium-count-visible-substring)
                   ("E" "Exact" tabularium-count-visible-exact)
                   ("R" "Regexp" tabularium-count-visible-regexp)
                   ("N" "Numeric" tabularium-count-visible-numeric)
                   ("T" "Datetime" tabularium-count-visible-datetime)
                   ("U" "Unique" tabularium-count-visible-unique)
                   ("D" "Duplicate" tabularium-count-visible-duplicate)]
                  ["Tally"
                   ("a" "All" tabularium-count-tally)
                   ("#" "Visible" tabularium-count-visible-tally)
                   ("*" "Marked" tabularium-view-count-marked)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-aggregate-transient ()
    "Tabularium aggregate statistics menu, view mode variant."
    [:description (lambda () (tabularium--transient-heading "Aggregate" (format "%s" (tabularium-menu--table-info))))
                  ["Summarize"
                   ("s" "Sum" tabularium-aggregate-sum)
                   ("d" "Mean ± SD" tabularium-aggregate-mean-sd)
                   ("i" "Median [IQR]" tabularium-aggregate-median-iqr)
                   ("m" "Min / Max" tabularium-aggregate-min-max)]
                  ["Visible"
                   ("S" "Sum" tabularium-aggregate-visible-sum)
                   ("D" "Mean ± SD" tabularium-aggregate-visible-mean-sd)
                   ("I" "Median [IQR]" tabularium-aggregate-visible-median-iqr)
                   ("M" "Min / Max" tabularium-aggregate-visible-min-max)]
                  ["Miscellaneous"
                   ("%" "Column summary" tabularium-aggregate-column-summary)]]
    [("q" "Back" transient-quit-one)])

  (transient-define-prefix tabularium-view-views-transient ()
    "Tabularium views menu."
    [:description (lambda () (tabularium--transient-heading "Views" (format "%s" (tabularium-menu--table-info)) (concat "View: " (format "%s" (or tabularium--current-view "<none>")))))
                  ["Presets"
                   ("v" "Load view" tabularium-view-load)
                   ("0" "Default" tabularium-view-default)
                   ("1" "Preset 1" tabularium-view-1)
                   ("2" "Preset 2" tabularium-view-2)
                   ("3" "Preset 3" tabularium-view-3)
                   ("4" "Preset 4" tabularium-view-4)
                   ("5" "Preset 5" tabularium-view-5)
                   ("6" "Preset 6" tabularium-view-6)
                   ("7" "Preset 7" tabularium-view-7)
                   ("8" "Preset 8" tabularium-view-8)
                   ("9" "Preset 9" tabularium-view-9)]
                  ["Save/Reset"
                   ("." "Save current" tabularium-view-save)
                   ("x" "Clear view" tabularium-view-clear)
                   ("X" "Expunge saved" tabularium-view-expunge)
                   ("=" "Reset" tabularium-view-reset-limit)]
                  ["Expand"
                   (">" "Show more" tabularium-view-show-more)
                   ("+" "All in view" tabularium-view-show-all-in-view)
                   ("a" "All" tabularium-view-show-all)
                   ("r" "Range" tabularium-view-show-range)]
                  ["Display"
                   ("R" "Read-only" tabularium-table-toggle-read-only)
                   ("z" "Zebra stripes" tabularium-view-toggle-stripes)
                   ("k" "Key column" tabularium-view-toggle-key-highlight)
                   ("#" "Dimensions" tabularium-count-visible-tally)]]
    [("q" "Back" transient-quit-one)])

  nil)

(when (and (eq tabularium-menu-system 'none)
           (not (get 'tabularium-menu-system 'saved-value))
           (not (get 'tabularium-menu-system 'customized-value)))
  (setq tabularium-menu-system 'transient))

;;; * 4 Provide

(provide 'tabularium-menu)

;;; tabularium-menu.el ends here
