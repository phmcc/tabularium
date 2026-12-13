;;; tabularium.el --- Manage structured data in SQL  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Paul H. McClelland

;; Author: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Maintainer: Paul H. McClelland <paulhmcclelland@protonmail.com>
;; Version: 0.8.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: data, tools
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

;; Tabularium manages structured data within Emacs, keeping it in SQL
;; databases (SQLite by default).  The name comes from the Latin
;; Tabularium, the official records archive of ancient Rome.
;;
;; Features:
;; - Schemata declared in Emacs Lisp, with typed columns, defaults,
;;   choices, validation, keys, and foreign keys between tables
;; - Entry by a form for each row, by prompts, or by quick entry, with
;;   completion drawn from previous values, vocabularies, or related columns
;; - A view of each table with sorting, filtering, highlighting, frozen
;;   rows, marks, fills, find and replace, undo and redo
;; - Computed columns, joins, and pivot tables, computed by SQL views
;; - Import from CSV, TSV, and Org tables; export to CSV and TSV
;; - Backends for SQLite and, optionally, PostgreSQL
;;
;; The package is divided into modules, which this file loads together,
;; each after the modules it requires:
;;
;;   `tabularium-db'            the backend interface and its SQL helpers
;;   `tabularium-db-sqlite'     the SQLite backend
;;   `tabularium-core'          options, internal variables, shared macros,
;;                              the connection, and tables and foreign keys
;;   `tabularium-compute'       computed columns and their formula language
;;   `tabularium-details'       hint lines, boxes, and details buffers
;;   `tabularium-schema'        schemata, schema files, and table commands
;;   `tabularium-complete'      completion of values, and autofill
;;   `tabularium-wizard'        creating and copying databases
;;   `tabularium-undo'          undo and redo, and the kill ring of rows
;;   `tabularium-registry'      the registry, and opening and closing
;;   `tabularium-import'        import and export
;;   `tabularium-entry'         the form, prompted entry, and quick entry
;;   `tabularium-join'          joins
;;   `tabularium-pivot'         pivot tables
;;   `tabularium-edit'          operations on rows and columns, and sorting
;;   `tabularium-filter'        filter rules, and find and replace
;;   `tabularium-aggregate'     counts and aggregates
;;   `tabularium-highlight'     highlight rules
;;   `tabularium-view'          the table view, its keymap, and saved views
;;   `tabularium-api'           the interface other packages build on, which
;;                              the manual documents under "Extending
;;                              Tabularium"
;;
;; Four modules load only when asked for:
;;
;;   `tabularium-menu'          transient and hydra menus, by requiring it
;;   `tabularium-modeline'      a mode-line indicator, by requiring it
;;   `tabularium-db-postgresql' a PostgreSQL backend, by requiring it
;;   `tabularium-examples'      the manual's example databases, by the
;;                              commands this file autoloads
;;
;; This file also holds the menu commands, `tabularium-menu-binding',
;; and the bare command maps.  The manual, `(info "tabularium")' or
;; `tabularium-manual', documents the package in full.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'subr-x)

;; Each module requires the ones beneath it; loading them here, in the
;; order of the sections they were written in, loads the whole package.
(require 'tabularium-db)
(require 'tabularium-db-sqlite)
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
(require 'tabularium-join)
(require 'tabularium-pivot)
(require 'tabularium-edit)
(require 'tabularium-filter)
(require 'tabularium-aggregate)
(require 'tabularium-highlight)
(require 'tabularium-view)
(require 'tabularium-api)

;; Defined in which-key, part of Emacs from version 30.
(declare-function which-key-show-keymap "which-key" (keymap &optional no-paging))

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-command-map)

;;; * 1 Module Autoloads

;; The commands of optional modules that may be called before the module
;; is loaded, each loading its module when first called.

;; The mode-line indicator, in `tabularium-modeline'.  The cookies exceed
;; 80 columns, since an autoload cookie is a single line.
;;;###autoload (autoload 'tabularium-modeline-mode "tabularium-modeline" "Toggle the Tabularium indicator in the mode line." t)
;;;###autoload (autoload 'tabularium-modeline-setup "tabularium-modeline" "Set up the Tabularium segment for the mode-line package MODELINE." t)

;; The example databases of the manual, in `tabularium-examples', opened
;; and closed by name before anything else is loaded.
;;;###autoload
(autoload 'tabularium-examples-open "tabularium-examples"
  "Set the user's databases aside and work with the example databases." t)
;;;###autoload
(autoload 'tabularium-examples-close "tabularium-examples"
  "Close the example databases and return to the user's own." t)
;;;###autoload
(autoload 'tabularium-examples-build "tabularium-examples"
  "Build the example databases of the manual in a directory." t)

;;; * 2 Menu Entry Points

;; These wrapper functions provide stable entry points for keybindings.
;; They work regardless of whether hydra/transient has loaded yet.

(defun tabularium--dispatch-menu (hydra-fn transient-fn keymap-symbol)
  "Open the menu of `tabularium-menu-system', or KEYMAP-SYMBOL's keymap.
HYDRA-FN and TRANSIENT-FN open the menu of each system.  Both are
defined by `tabularium-menu', which is not loaded here: the menu system
is the user's to choose, and its module the user's to require.

With no menu, the keymap is made active for the next key, as a prefix
would be.  A command cannot be a prefix, so `which-key', which lists the
keys of a real prefix by itself, is asked to list these when it is on;
it lists them without reading the key, which the keymap then takes."
  (pcase tabularium-menu-system
    ('hydra
     (if (fboundp hydra-fn) (funcall hydra-fn)
       (user-error "Hydra menus need `tabularium-menu' required and hydra installed")))
    ('transient
     (if (fboundp transient-fn) (funcall transient-fn)
       (user-error "Transient menus need `tabularium-menu' required")))
    (_ (set-transient-map (symbol-value keymap-symbol))
       (unless (and (bound-and-true-p which-key-mode)
                    (fboundp 'which-key-show-keymap)
                    (condition-case nil
                        (progn (which-key-show-keymap keymap-symbol t) t)
                      (error nil)))
         (message "Tabularium:")))))

;;;###autoload
(defvar tabularium-menu-binding
  '(menu-item "" nil
              :filter (lambda (_)
                        (if (and (fboundp 'tabularium--menu-active-p)
                                 (tabularium--menu-active-p))
                            #'tabularium-menu
                          tabularium-command-map)))
  "A key binding for the main menu, as a prefix or a menu.
Bound to a key, as with (keymap-global-set \"C-c t\"
tabularium-menu-binding), the key opens the hydra or transient menu
when `tabularium-menu-system' names one whose module is loaded, and is
otherwise the prefix of `tabularium-command-map', whose keys a package
such as `which-key' then lists.  It is decided each time the key is
read, so it follows the setting however it was made.")

;;;###autoload
(defun tabularium-menu ()
  "Open the Tabularium menu, or the keys of `tabularium-command-map'.
Bound to a key, `tabularium-menu-binding' is better: with no menu in
use it makes the key a true prefix, which `which-key' can list."
  (interactive)
  (tabularium--dispatch-menu 'tabularium-hydra/body 'tabularium-transient
                             'tabularium-command-map))

;;;###autoload
(defun tabularium-view-menu ()
  "Open the view's menu, or the keys of `tabularium-view-command-map'."
  (interactive)
  (tabularium--dispatch-menu 'tabularium-view-hydra/body 'tabularium-view-transient
                             'tabularium-view-command-map))

;;;###autoload
(defun tabularium-manual ()
  "Open the Tabularium manual in Info."
  (interactive)
  (info "tabularium"))

;;;###autoload
(defun tabularium-customize ()
  "Open the Customize buffer for Tabularium."
  (interactive)
  (customize-group 'tabularium))

(defun tabularium--format-file-size (bytes)
  "Format BYTES as a human-readable size string."
  (cond
   ((null bytes) "—")
   ((< bytes 1024) (format "%d B" bytes))
   ((< bytes (* 1024 1024)) (format "%.1f KB" (/ bytes 1024.0)))
   ((< bytes (* 1024 1024 1024)) (format "%.1f MB" (/ bytes (* 1024.0 1024.0))))
   (t (format "%.2f GB" (/ bytes (* 1024.0 1024.0 1024.0))))))

(defun tabularium--describe-database-info (&optional schema-name)
  "Return an alist of database metadata.
With no argument, describes the currently open database.  With
SCHEMA-NAME, describes that schema instead---its schema file is
loaded if not already in memory, but no database connection is
opened.  In that case the row count is only available if a live
connection to SCHEMA-NAME happens to already exist; otherwise it
is reported as nil (the caller renders this as a dash).

Keys: name, backend, file, size, modified, row-count, columns."
  (let* ((name (or schema-name tabularium--open-table))
         (_ (unless name (user-error "No database open")))
         (schema (or (tabularium--get-schema name)
                     ;; Not in memory---try to load the schema file via
                     ;; the registry without opening a connection.
                     (let ((row (tabularium--registry-find-database name)))
                       (when (and row (plist-get row :schema-file))
                         (tabularium--registry-load-schema-file
                          (expand-file-name (plist-get row :schema-file))))
                       (tabularium--get-schema name))))
         (_ (unless schema
              (user-error "No schema found for `%s'" name)))
         (columns (plist-get schema :columns))
         (backend (or (plist-get schema :backend) 'sqlite))
         (file (plist-get schema :file))
         (expanded-file (and file (expand-file-name file)))
         (file-attrs (and expanded-file (file-exists-p expanded-file)
                          (file-attributes expanded-file)))
         (size (and file-attrs (file-attribute-size file-attrs)))
         (mtime (and file-attrs (file-attribute-modification-time file-attrs)))
         ;; Row count needs a live connection.  Use the current
         ;; connection only when it belongs to the schema being
         ;; described; otherwise leave it nil (rendered as a dash).
         (row-count
          (when (and tabularium--db
                     (equal name tabularium--open-table))
            (condition-case nil
                (caar (tabularium-db-query
                       tabularium--db
                       (format "SELECT COUNT(*) FROM %s"
                               (tabularium-db-sql-name (tabularium-schema-table)))))
              (error nil)))))
    `((name       . ,name)
      (backend    . ,backend)
      (file       . ,file)
      (size       . ,size)
      (modified   . ,mtime)
      (row-count  . ,row-count)
      (columns     . ,columns))))

;;;###autoload
(defun tabularium-database-describe (&optional schema-name)
  "Display a summary of a Tabularium database.
With no argument, describes the currently open database.  With
SCHEMA-NAME (interactively, the prefix-less default is the open
database; from the registry, the database at point), describes
that schema without opening a connection---file metadata and the
schema are read from disk, and the row count is shown only if a
live connection already exists.

Shows backend type, file location and size, row count, and the
list of schema columns with their types and constraints.  The
display follows the same `tabularium--make-box-header'/`-footer'
convention used by the registry and the form."
  (interactive)
  (let* ((info (tabularium--describe-database-info schema-name))
         (name (alist-get 'name info))
         (backend (alist-get 'backend info))
         (file (alist-get 'file info))
         (size (alist-get 'size info))
         (mtime (alist-get 'modified info))
         (row-count (alist-get 'row-count info))
         (columns (alist-get 'columns info))
         ;; The header names the database; the table shown gets a line of
         ;; its own below.
         (db-label (or (ignore-errors
                         (tabularium-database-label
                          (tabularium--database-file) nil name))
                       name))
         (title (format "Database: %s (%s)" db-label backend))
         (buf (tabularium--kept-buffer "*Tabularium Database Details*"
                                       'tabularium-details-mode t)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (tabularium-details-mode)
        (setq tabularium--details-render
              (let ((here (ignore-errors (tabularium--current-table))))
                (lambda ()
                  (tabularium--in-schema here
                    (tabularium-database-describe schema-name)))))
        (tabularium--details-begin title)
        (tabularium--details-section "General")
        (let ((tables (ignore-errors (tabularium-sibling-tables t))))
          (when tables
            ;; A table a line: a database of a dozen ran off the box.
            (tabularium--details-field "Tables" tables)))
        (when file
          (tabularium--details-field "File" (abbreviate-file-name file)))
        (when size
          (tabularium--details-field "Size" (tabularium--format-file-size size)))
        (when mtime
          (tabularium--details-field "Modified"
                                     (format-time-string "%Y-%m-%d %H:%M:%S" mtime)))
        ;; Which table the schema below describes.  It belongs beside
        ;; that schema, not up with the database's own facts.
        (tabularium--details-field
         "Active table:"
         (let ((n (tabularium--current-table))
               (r (ignore-errors (tabularium-schema-table))))
           (cond ((null r) "-")
                 ((equal n r) n)
                 (t (format "%s [%s]" n r)))))
        (tabularium--details-section
         (format "Current schema (%d column%s)"
                 (length columns) (if (= 1 (length columns)) "" "s")))
        (let ((max-name (apply #'max 8 (mapcar (lambda (f)
                                                 (length (symbol-name (plist-get f :name))))
                                               columns)))
              (max-label (min 20 (apply #'max 5 (mapcar (lambda (f)
                                                          (string-width
                                                           (or (plist-get f :label) "")))
                                                        columns))))
              (max-type 8))
          (dolist (column columns)
            (let* ((fname (symbol-name (plist-get column :name)))
                   (ftype (plist-get column :type))
                   (primary (plist-get column :pk))
                   (required (plist-get column :required))
                   (computed (plist-get column :computed))
                   (auxiliary (plist-get column :aux))
                   (long (plist-get column :long))
                   (flags (delq nil
                                (list (and primary "pk")
                                      (and required "required")
                                      (and computed "computed")
                                      (and auxiliary "auxiliary")
                                      (and long "long-edit")))))
              (insert (format "  %s  %s  %s  %s\n"
                              (propertize (format (format "%%-%ds" max-name) fname)
                                          'face 'font-lock-variable-name-face)
                              (format (format "%%-%ds" max-label)
                                      (tabularium--details-fit
                                       (or (plist-get column :label) "") max-label))
                              (propertize (format (format "%%-%ds" max-type)
                                                  (if ftype (symbol-name ftype) "—"))
                                          'face 'font-lock-type-face)
                              (if flags
                                  (propertize (string-join flags ", ")
                                              'face 'font-lock-comment-face)
                                ""))))))
        (tabularium--details-section "Statistics")
        (insert (format "  %-12s%s\n"
                        (propertize "Total rows:" 'face 'font-lock-keyword-face)
                        (if row-count
                            (format "%d" row-count)
                          (concat "—  "
                                  (propertize "(open the database to count rows)"
                                              'face 'shadow)))))
        (tabularium--details-end)
        (goto-char (point-min))))
    (tabularium--pop-to-buffer buf)))

(defun tabularium--read-database-to-reload ()
  "Read the database whose schema file is to be loaded again.
Offered among the databases of the registry, by label, with that of the
table last open as the default.  Return the key of its registry row."
  (let* ((table (tabularium--registry-completion-table))
         (_ (unless tabularium--registry-completion-keys
              (user-error "No database is registered")))
         (here (and tabularium--open-table
                    (ignore-errors (tabularium--database-file))))
         ;; The database of the table last open, offered under its
         ;; label as every database is.
         (default (car (cl-find-if
                        (lambda (pair)
                          (let ((row (tabularium--registry-find-database (cdr pair))))
                            (and here row (plist-get row :file)
                                 (tabularium--same-file-p (plist-get row :file) here))))
                        tabularium--registry-completion-keys))))
    (tabularium--registry-completion-key
     (completing-read (if default
                          (tabularium--prompt "Reload the schema of database [%s]: "
                                              default)
                        "Reload the schema of database: ")
                      table nil t nil nil default))))

(defun tabularium--reload-database-schema (name)
  "Load the schema file of database NAME again, and open the database.

For a schema file mended by hand after it failed to load.  A database
whose schema would not load cannot be opened, so there is no table to
reload it from; this reaches it from outside.  A file that still does
not load is reported with its error, and nothing is opened."
  (tabularium--registry-ensure-loaded)
  (let* ((row (or (tabularium--registry-find-database name)
                  (user-error "No database named `%s'" name)))
         (db-file (plist-get row :file))
         (schema-file (or (plist-get row :schema-file)
                          (tabularium--registry-schema-file-for-db db-file)))
         ;; What the file declared before, set aside so a table deleted
         ;; from it is gone after, and put back if it no longer loads.
         (previous (and db-file
                        (cl-remove-if-not
                         (lambda (e)
                           (and (plist-get (cdr e) :file)
                                (tabularium--same-file-p (plist-get (cdr e) :file)
                                                         db-file)))
                         tabularium-schemata))))
    (unless (and schema-file (file-exists-p schema-file))
      (user-error "`%s' has no schema file to reload" name))
    ;; Another database loaded under the same names lets them go first:
    ;; read over them, its tables would name this file while their
    ;; connections stayed open on the other.
    (tabularium--registry-release-names row)
    (setq tabularium--registry-last-schema-error nil)
    (setq tabularium-schemata (cl-set-difference tabularium-schemata previous :test #'eq))
    (unless (tabularium--registry-load-schema-file schema-file)
      ;; A file that failed partway declared some of its tables again;
      ;; the ones it held before stand in for those too.
      (setq tabularium-schemata
            (append (cl-remove-if (lambda (e) (assoc (car e) previous))
                                  tabularium-schemata)
                    previous))
      (user-error "%s does not load: %s"
                  (abbreviate-file-name schema-file)
                  (or (cdr tabularium--registry-last-schema-error)
                      "it declares no schema")))
    (tabularium-database-open-and-view (tabularium--registry-table-to-open name))))

;;; * 3 Command Map

;; Prefix keymaps for use outside a view, without `hydra' or `transient'.
;; Each sub-prefix binds exactly the keys of the view's prefix of the same
;; letter, so a key means one thing wherever it is pressed.  A user who
;; wants them binds `tabularium-command-map' to a prefix key, e.g.:
;;
;;   (keymap-global-set "C-c t" tabularium-command-map)

;;;###autoload
(defvar tabularium-schema-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "$") #'tabularium-database-relabel)
    (define-key map (kbd ".") #'tabularium-schema-edit)
    (define-key map (kbd "v") #'tabularium-schema-view)
    (define-key map (kbd "=") #'tabularium-schema-reload)
    (define-key map (kbd "w") #'tabularium-database-switch)
    (define-key map (kbd "l") #'tabularium-view-column-relabel-at-point)
    (define-key map (kbd "L") #'tabularium-view-column-relabel)
    (define-key map (kbd "+") #'tabularium-view-column-add)
    map)
  "Prefix keymap for Tabularium schema commands.
The keys of the view's schema prefix, and a prefix of
`tabularium-command-map'.")

;;;###autoload
(defvar tabularium-count-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "s") #'tabularium-count-substring)
    (define-key map (kbd "S") #'tabularium-count-visible-substring)
    (define-key map (kbd "e") #'tabularium-count-exact)
    (define-key map (kbd "E") #'tabularium-count-visible-exact)
    (define-key map (kbd "r") #'tabularium-count-regexp)
    (define-key map (kbd "R") #'tabularium-count-visible-regexp)
    (define-key map (kbd "n") #'tabularium-count-numeric)
    (define-key map (kbd "N") #'tabularium-count-visible-numeric)
    (define-key map (kbd "t") #'tabularium-count-datetime)
    (define-key map (kbd "T") #'tabularium-count-visible-datetime)
    (define-key map (kbd "u") #'tabularium-count-unique)
    (define-key map (kbd "U") #'tabularium-count-visible-unique)
    (define-key map (kbd "d") #'tabularium-count-duplicate)
    (define-key map (kbd "D") #'tabularium-count-visible-duplicate)
    (define-key map (kbd "a") #'tabularium-count-tally)
    (define-key map (kbd "#") #'tabularium-count-visible-tally)
    (define-key map (kbd "*") #'tabularium-view-count-marked)
    map)
  "Prefix keymap for Tabularium counting commands.
The keys of the view's count prefix, and a prefix of
`tabularium-command-map'.")

;;;###autoload
(defvar tabularium-aggregate-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "s") #'tabularium-aggregate-sum)
    (define-key map (kbd "S") #'tabularium-aggregate-visible-sum)
    (define-key map (kbd "m") #'tabularium-aggregate-min-max)
    (define-key map (kbd "M") #'tabularium-aggregate-visible-min-max)
    (define-key map (kbd "d") #'tabularium-aggregate-mean-sd)
    (define-key map (kbd "D") #'tabularium-aggregate-visible-mean-sd)
    (define-key map (kbd "i") #'tabularium-aggregate-median-iqr)
    (define-key map (kbd "I") #'tabularium-aggregate-visible-median-iqr)
    (define-key map (kbd "%") #'tabularium-aggregate-column-summary)
    map)
  "Prefix keymap for Tabularium aggregate commands.
The keys of the view's aggregate prefix, and a prefix of
`tabularium-command-map'.")

;;;###autoload
(defvar tabularium-create-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map "C" #'tabularium-database-create)
    (define-key map "S" #'tabularium-database-create-shorthand)
    (define-key map "H" #'tabularium-database-create-from-header)
    (define-key map "." #'tabularium-database-create-from-schema-file)
    map)
  "Prefix keymap for Tabularium database-creation commands.
Mirrors the create menu of `tabularium-menu', and is a prefix of
`tabularium-command-map'.")

;;;###autoload
(defvar tabularium-export-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "T") #'tabularium-export-multiple)
    (define-key map (kbd "t") #'tabularium-export-table)
    (define-key map (kbd "e") #'tabularium-export)
    (define-key map (kbd "*") #'tabularium-export-marked)
    (define-key map (kbd "a") #'tabularium-export-all)
    (define-key map (kbd "v") #'tabularium-export-visible)
    (define-key map (kbd "c") #'tabularium-export-to-clipboard)
    (define-key map (kbd "r") #'tabularium-export-range)
    map)
  "Prefix keymap for Tabularium export commands.
The keys of the view's export prefix, and a prefix of
`tabularium-command-map'.")

;;;###autoload
(defvar tabularium-import-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "i") #'tabularium-import)
    (define-key map (kbd "N") #'tabularium-import-new)
    (define-key map (kbd "A") #'tabularium-import-active)
    (define-key map (kbd "a") #'tabularium-import-append)
    (define-key map (kbd "p") #'tabularium-import-preview-schema)
    ;; An Org table is imported from its own buffer, never from a view.
    (define-key map (kbd "O") #'tabularium-import-org)
    (define-key map (kbd "o") #'tabularium-import-org-table-at-point)
    (define-key map (kbd "|") #'tabularium-import-org-select-table)
    map)
  "Prefix keymap for Tabularium import commands.
A prefix of `tabularium-command-map'.  It binds the keys of the view's
import prefix, and those of the import of an Org table besides.")

;;;###autoload
(defvar tabularium-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map "o" #'tabularium-database-open)
    (define-key map "O" #'tabularium-database-open-and-view)
    (define-key map "x" #'tabularium-database-close)
    (define-key map "X" #'tabularium-database-close-all)
    (define-key map "r" #'tabularium-registry)
    (define-key map "$" #'tabularium-database-rename)
    (define-key map "R" #'tabularium-database-register)
    (define-key map "N" #'tabularium-entry-form)
    (define-key map "P" #'tabularium-entry-prompt)
    (define-key map "Q" #'tabularium-entry-quick)
    (define-key map "v" #'tabularium-view)
    (define-key map "/" #'tabularium-row-find)
    (define-key map "l" #'tabularium-row-find-latest)
    (define-key map "?" #'tabularium-database-describe)
    (define-key map "=" #'tabularium-schema-reload)
    (define-key map "m" #'tabularium-manual)
    (define-key map "e" tabularium-export-command-map)
    (define-key map "i" tabularium-import-command-map)
    (define-key map "C" tabularium-create-command-map)
    (define-key map "." tabularium-schema-command-map)
    (define-key map "#" tabularium-count-command-map)
    (define-key map "%" tabularium-aggregate-command-map)
    map)
  "Prefix keymap exposing top-level Tabularium commands.
Bind this map to a prefix key to reach the main commands without
`tabularium-menu' (and so without `hydra' or `transient').  Its
sub-prefixes are the export, import, create, schema, count, and
aggregate command maps, each binding the keys of the view's prefix of
the same letter.

The prefix it is bound to is the user's choice, made with
`keymap-global-set' or `global-set-key'.")

(tabularium--record-shipped-keymaps)

;;; * 4 Provide

(provide 'tabularium)

;;; tabularium.el ends here
