;;; tabularium-examples.el --- Build the example databases of the manual  -*- lexical-binding: t; -*-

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

;; Two example databases are distributed with the package, in the
;; directory examples/ of its source, as schema files and rows in
;; tab-separated files; the manual draws its examples and figures from
;; them:
;;
;;   Household Expenses   one table of expenses, as in the first session
;;   Operations Log       cases, procedures, specimens, complications,
;;                        patients, and surgeons, with a join and a pivot
;;
;; Every patient, surgeon, and record in the operations log is
;; fictitious.  To visit them for a time, one's own databases and
;; registry set aside and then restored:
;;
;;   M-x tabularium-examples-open RET
;;   ...
;;   M-x tabularium-examples-close RET
;;
;; Opening them closes every open database and puts a registry of the
;; examples' own in place of the user's, building the examples in it
;; when they are absent; closing them puts back the
;; registry and the settings that were in force.  Neither touches the
;; user's databases, schema files, or registry file.  To build them
;; instead among one's own databases, recorded in one's own registry:
;;
;;   M-x tabularium-examples-build RET
;;
;; or, without the registry, from a shell in the source directory:
;;
;;   make examples EXAMPLES=~/tabularium-examples
;;
;; The file builds the databases through the public interface alone,
;; and may serve as an example of its use.
;;
;; Nothing in Tabularium requires this module; it is loaded by its
;; commands, which `tabularium' autoloads.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'tabularium)

;;; * 1 Schema Files and Rows

(defconst tabularium-examples--directory
  (let* ((source (or (locate-library "tabularium-examples.el" t)
                     load-file-name buffer-file-name))
         (lisp (and source (file-name-directory (file-truename source)))))
    (and lisp
         (cl-find-if (lambda (dir)
                       (file-exists-p (expand-file-name "operations_log.schema.el" dir)))
                     (list (expand-file-name "../examples/" lisp)
                           (expand-file-name "examples/" lisp)))))
  "The directory of the example schema files and their rows, or nil.
The directory examples/ beside lisp/ in the source, or beside this
file where an archive placed the package's files together, found
from this file, a link to it followed; nil where the package was
installed without it.")

(defun tabularium-examples--source (file)
  "Return the file name of FILE among the example schema files and rows.
Signal when the package was installed without them."
  (unless tabularium-examples--directory
    (user-error "The example databases were not installed with Tabularium; \
they are in examples/ of its repository"))
  (expand-file-name file tabularium-examples--directory))

(defconst tabularium-examples--databases
  '(("Household Expenses" "household_expenses" ("expenses" . "household_expenses.tsv"))
    ("Operations Log" "operations_log"
     ("surgeons" . "operations_log/surgeons.tsv")
     ("patients" . "operations_log/patients.tsv")
     ("cases" . "operations_log/cases.tsv")
     ("procedures" . "operations_log/procedures.tsv")
     ("specimens" . "operations_log/specimens.tsv")
     ("complications" . "operations_log/complications.tsv")))
  "The example databases: (NAME STEM (TABLE . ROWS)...).
STEM names the schema file and the database file.  The tables are
filled in the order given, each parent before its children.")

(defun tabularium-examples--read-rows (file)
  "Return the rows of the tab-separated FILE as alists of its header.
An empty field is absent from its row, and \\n in a field is a newline."
  (with-temp-buffer
    (insert-file-contents file)
    (let* ((lines (split-string (buffer-string) "\n" t))
           (header (mapcar #'intern (split-string (car lines) "\t"))))
      (mapcar (lambda (line)
                (delq nil
                      (cl-mapcar (lambda (column value)
                                   (unless (string-empty-p value)
                                     (cons column
                                           (replace-regexp-in-string
                                            "\\\\n" "\n" value t t))))
                                 header (split-string line "\t"))))
              (cdr lines)))))

(defun tabularium-examples--write-schema (stem directory)
  "Copy the schema file of STEM into DIRECTORY, its tables in DIRECTORY.
Return the copy's file name."
  (let ((source (tabularium-examples--source (concat stem ".schema.el")))
        (copy (expand-file-name (concat stem ".schema.el") directory))
        (db (abbreviate-file-name
             (expand-file-name (concat stem ".db") directory))))
    (with-temp-file copy
      (insert-file-contents source)
      (goto-char (point-min))
      (while (re-search-forward "^\\([ \t]*:file \\)\"[^\"]*\"" nil t)
        (replace-match (format "\\1%S" db) t nil)))
    copy))

(defun tabularium-examples--quietly (function &rest args)
  "Call FUNCTION with ARGS without its messages."
  (let ((inhibit-message t)
        (message-log-max nil))
    (apply function args)))

(defun tabularium-examples--tables (stem)
  "Return the names of the tables the schema file of STEM declares."
  (with-temp-buffer
    (insert-file-contents (tabularium-examples--source (concat stem ".schema.el")))
    (let ((names '()))
      (while (re-search-forward "(tabularium-define-schema \"\\([^\"]+\\)\"" nil t)
        (push (match-string 1) names))
      (nreverse names))))

;;; * 2 Building the Databases

(defun tabularium-examples-build (directory &optional unregistered)
  "Build the example databases of the manual in DIRECTORY.
Each database is written with its schema file, filled with its rows
through the public interface of `tabularium-api', and listed in the
registry under its name, unless UNREGISTERED; it is left closed.  A
database already in DIRECTORY is replaced, after confirmation when
called interactively.  A table of the examples that another loaded
database declares under the same name is refused, since a table is
known by its name across every database."
  (interactive
   (list (read-directory-name "Build the examples in: "
                              (expand-file-name "~/tabularium-examples/"))))
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let ((db-of (lambda (e) (expand-file-name (concat (nth 1 e) ".db") directory))))
    (dolist (example tabularium-examples--databases)
      (dolist (name (tabularium-examples--tables (nth 1 example)))
        (when-let* (((tabularium-get-schema name))
                    (other (tabularium-schema-database name))
                    ((not (file-equal-p other (funcall db-of example)))))
          (user-error "`%s' is a table of %s; close that database before building the examples"
                      name (abbreviate-file-name other)))))
    (let ((present (cl-remove-if-not (lambda (e) (file-exists-p (funcall db-of e)))
                                     tabularium-examples--databases)))
      (when (and present (called-interactively-p 'any)
                 (not (yes-or-no-p (format "Replace %s in %s? "
                                           (mapconcat #'car present " and ")
                                           (abbreviate-file-name directory)))))
        (user-error "Nothing built")))
    (make-directory directory t)
    (dolist (example tabularium-examples--databases)
      (let ((db (funcall db-of example))
            (first (car (nth 2 example))))
        ;; An earlier build of this database, open or loaded, is closed
        ;; and forgotten before its file is replaced.
        (tabularium-examples--quietly #'tabularium-close-database db)
        (dolist (suffix '("" "-journal" "-wal" "-shm"))
          (when (file-exists-p (concat db suffix))
            (delete-file (concat db suffix))))
        (tabularium-load-schema-file
         (tabularium-examples--write-schema (nth 1 example) directory))
        (dolist (table (nthcdr 2 example))
          (tabularium-with-table (car table)
            (tabularium-db-with-transaction (tabularium-connection)
              (dolist (row (tabularium-examples--read-rows
                            (tabularium-examples--source (cdr table))))
                (tabularium-insert-row (car table) row)))))
        (unless unregistered
          (tabularium-registry-add-database db first)
          (tabularium-set-database-label db (car example)))
        ;; Left closed, its rows not to be undone one by one.
        (tabularium-examples--quietly #'tabularium-close-database db))))
  (message "Built %s in %s"
           (mapconcat #'car tabularium-examples--databases " and ")
           (abbreviate-file-name directory)))

;;; * 3 Opening and Closing

(defvar tabularium-examples-saved-variables
  '(tabularium-registry-file
    tabularium-menu-system)
  "Variables set back on closing the examples to their values on opening.
The registry file is replaced on opening; the others are those the
screenshots of the manual may call for changing, such as the menu
system of the two figures of menus.")

(defvar tabularium-examples--saved nil
  "The state put aside by `tabularium-examples-open', or nil outside it.
A plist: :values, an alist of the variables of
`tabularium-examples-saved-variables' and their values, and :directory,
where the examples are.")

(defun tabularium-examples-open (directory &optional rebuild)
  "Set the user's databases aside and work with the examples in DIRECTORY.
Every open database is closed, and the registry becomes that of the
examples, the file `registry.eld' in DIRECTORY, which lists the two
example databases and nothing else.  The examples are built there when
they are absent, or with REBUILD, interactively a prefix argument,
anew, which undoes whatever was changed in them.  The registry is then
shown.  The user's registry file, databases, and schema files are left
as they are, and `tabularium-examples-close' returns to them, setting
back the variables of `tabularium-examples-saved-variables'."
  (interactive
   (list (read-directory-name "Examples in: "
                              (expand-file-name "~/tabularium-examples/"))
         current-prefix-arg))
  (when tabularium-examples--saved
    (user-error "The example databases are open; `tabularium-examples-close' closes them"))
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let ((values (mapcar (lambda (var) (cons var (symbol-value var)))
                        (cl-remove-if-not #'boundp tabularium-examples-saved-variables))))
    (tabularium-examples--quietly #'tabularium-database-close-all)
    (setq tabularium-examples--saved (list :values values :directory directory))
    (condition-case err
        (progn
          ;; The registry is read from its new file when next wanted.
          (setq tabularium-registry-file (expand-file-name "registry.eld" directory))
          (when (or rebuild
                    (not (file-exists-p tabularium-registry-file))
                    (cl-some (lambda (e)
                               (not (file-exists-p
                                     (expand-file-name (concat (nth 1 e) ".db")
                                                       directory))))
                             tabularium-examples--databases))
            (when (file-exists-p tabularium-registry-file)
              (delete-file tabularium-registry-file))
            (tabularium-examples-build directory)))
      (error
       (tabularium-examples-close)
       (signal (car err) (cdr err)))))
  (when (called-interactively-p 'any)
    (tabularium-registry))
  (message "Example databases of %s open; `tabularium-examples-close' closes them"
           (abbreviate-file-name directory)))

(defun tabularium-examples-close ()
  "Close the examples and return to the user's databases.
The examples are closed, and the registry and the variables of
`tabularium-examples-saved-variables' are set back to what they were
when `tabularium-examples-open' set them aside.  The examples stay in
their directory, to be opened again as they were left."
  (interactive)
  (unless tabularium-examples--saved
    (user-error "The example databases are not open"))
  (tabularium-examples--quietly #'tabularium-database-close-all)
  (let ((directory (plist-get tabularium-examples--saved :directory)))
    (dolist (pair (plist-get tabularium-examples--saved :values))
      (set (car pair) (cdr pair)))
    (setq tabularium-examples--saved nil)
    ;; Found by its mode, as the package finds its buffers.
    (when-let* ((buf (cl-find-if (lambda (buffer)
                                   (eq (buffer-local-value 'major-mode buffer)
                                       'tabularium-registry-mode))
                                 (buffer-list))))
      (if (get-buffer-window buf t)
          (with-current-buffer buf (revert-buffer))
        (kill-buffer buf)))
    (message "Closed the example databases of %s" (abbreviate-file-name directory))))

;;; * 4 Provide

(provide 'tabularium-examples)

;;; tabularium-examples.el ends here
