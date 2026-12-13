;;; tabularium-registry.el --- The registry of Tabularium databases  -*- lexical-binding: t; -*-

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

;; The registry of known databases: where their schema files are,
;; how they are loaded, the registry buffer and its operations on
;; whole databases, opening and closing a database, and preparing
;; databases to be synchronized between machines.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'pp)
(require 'seq)
(require 'subr-x)
(require 'tabularium-db)
(require 'tabularium-core)
(require 'tabularium-compute)
(require 'tabularium-details)
(require 'tabularium-schema)
(require 'tabularium-complete)
(require 'tabularium-wizard)
(require 'tabularium-undo)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--confirm-overwrite "tabularium-import")
(declare-function tabularium--unique-label "tabularium-pivot")
(declare-function tabularium--update-mode-name "tabularium-filter")
(declare-function tabularium--view-buffer "tabularium-view")
(declare-function tabularium--view-buffer-name "tabularium-view")
(declare-function tabularium-derived-p "tabularium-pivot")
(declare-function tabularium-database-describe "tabularium")
(declare-function tabularium-export "tabularium-import")
(declare-function tabularium-import "tabularium-import")
(declare-function tabularium--import-schema-file-default "tabularium-import")
(declare-function tabularium--join-view-name "tabularium-join")
(declare-function tabularium-join-p "tabularium-join")
(declare-function tabularium--pivot-view-name "tabularium-pivot")
(declare-function tabularium-pivot-p "tabularium-pivot")
(declare-function tabularium-view "tabularium-view")
(declare-function tabularium--view-remember "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined further down this file, and used before that: declared here so
;; that a compile of this file alone binds and reads them dynamically.
(defvar tabularium-registry-mode-map)

;;; * 1 The Registry

;;; ** 1.1 Schema File Paths

(defun tabularium--registry-schema-file-for-db (db-file)
  "Return the schema file path for DB-FILE.
For `/path/to/mydata.db', returns `/path/to/mydata.schema.el'."
  (let ((base (file-name-sans-extension (expand-file-name db-file))))
    (concat base tabularium-schema-file-suffix)))

(defun tabularium-registry--schema-file-exists-p (db-file)
  "Return non-nil if a schema file exists for DB-FILE."
  (file-exists-p (tabularium--registry-schema-file-for-db db-file)))

;;; ** 1.2 Persistence

(defun tabularium--registry-ensure-loaded ()
  "Load registry from disk if not already loaded."
  (unless tabularium--registry-loaded
    (tabularium-registry--load)))

(defun tabularium-registry--load ()
  "Load the registry from `tabularium-registry-file'.
Normalizes paths to use ~/ for portability.  A file that is missing,
empty, or holds no list of rows is an empty registry."
  (setq tabularium--registry-list nil)
  (when (and tabularium-registry-file (file-exists-p tabularium-registry-file))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents tabularium-registry-file)
          (forward-comment (buffer-size))
          (unless (eobp)
            (let ((data (read (current-buffer))))
              (setq tabularium--registry-list
                    (and (proper-list-p data) (seq-filter #'consp data))))))
      (error
       (message "Tabularium: Error loading registry: %s" (error-message-string err))
       (setq tabularium--registry-list nil))))
  ;; Abbreviated, so that the registry holds on another machine.
  (dolist (row tabularium--registry-list)
    (when-let* ((f (plist-get row :file)))
      (plist-put row :file (abbreviate-file-name f)))
    (when-let* ((sf (plist-get row :schema-file)))
      (plist-put row :schema-file (abbreviate-file-name sf))))
  (setq tabularium--registry-loaded t))

(defun tabularium-registry--save ()
  "Save the registry to `tabularium-registry-file'.
Abbreviates all file paths to use ~/ for portability across machines.
Nothing is written in batch mode, when the option is nil, or when the
file holds the registry already, and a failure to write is a message."
  (when (and tabularium-registry-file (not noninteractive))
    (let* ((print-length nil)
           (print-level nil)
           (portable-list
            (mapcar (lambda (row)
                      (let ((e (copy-sequence row)))
                        (when (plist-get e :file)
                          (plist-put e :file
                                     (abbreviate-file-name (plist-get e :file))))
                        (when (plist-get e :schema-file)
                          (plist-put e :schema-file
                                     (abbreviate-file-name (plist-get e :schema-file))))
                        e))
                    tabularium--registry-list))
           (text (concat ";;; Tabularium database registry  "
                         "-*- mode: lisp-data; coding: utf-8 -*-\n"
                         ";; This file is auto-generated.\n\n"
                         (pp-to-string portable-list))))
      (unless (equal text (ignore-errors
                            (with-temp-buffer
                              (insert-file-contents tabularium-registry-file)
                              (buffer-string))))
        (with-demoted-errors "Tabularium could not save the registry: %S"
          (make-directory (file-name-directory
                           (expand-file-name tabularium-registry-file))
                          t)
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file tabularium-registry-file
              (insert text))))))))

;;; ** 1.3 Registry Rows

(defun tabularium--registry-find-database (name-or-file)
  "Find registered database by NAME-OR-FILE."
  (cl-find-if (lambda (row)
                (or (equal (plist-get row :name) name-or-file)
                    (equal (plist-get row :file) name-or-file)
                    (and (plist-get row :file)
                         (equal (expand-file-name (plist-get row :file))
                                (expand-file-name name-or-file)))))
              tabularium--registry-list))

(defun tabularium-registry--row-of-file (file)
  "Return the registry row of the database FILE, or nil.
The files are compared as files, so that an abbreviated name and a
symbolic link name the database as its full name does."
  (cl-find-if (lambda (row)
                (tabularium--same-file-p (plist-get row :file) file))
              tabularium--registry-list))

(defun tabularium-registry--row-to-open (name)
  "Return the registry row of the database that opening NAME opens, or nil.
NAME is a table of a loaded schema, a name a database is registered
under, or a database file.  A loaded table opens the database its
schema names, and is found by that file: a table is known by its name
across every database, and the registry may list another database
under the same name, as one whose schema is a copy of this one's.  Any
other NAME is found as `tabularium--registry-find-database' finds it."
  (let ((file (plist-get (tabularium--get-schema name) :file)))
    (if file
        (tabularium-registry--row-of-file file)
      (tabularium--registry-find-database name))))

(defcustom tabularium-database-labels nil
  "Labels of databases, as an alist of (FILE . LABEL).

The registry lists databases, and a database of several tables has
no label of its own: without one, a clinic of four tables would be
listed under the name of a single table, such as \"patients\".  Set
here, or with `tabularium-database-relabel'.

Unset, a single-table database shows that table's name (which is what
it is), and a multi-table one shows its filename stem."
  :type '(alist :key-type (file :tag "Database") :value-type (string :tag "Label"))
  :group 'tabularium-database)

(defun tabularium--registry-add (row)
  "Add or update ROW in the registry.
A row is a database, and is found by its file.  Another database
registered under the same name, as one whose schema is a copy of this
one's, keeps its own row; only a row of that name whose file is not
recorded, or no longer exists, is taken to be this database, moved.
ROW without a file updates the row of its name."
  (tabularium--registry-ensure-loaded)
  (let* ((name (plist-get row :name))
         (file (plist-get row :file))
         ;; Found by file first: by name, a database registered under the
         ;; name of another took its row.
         (existing (if file
                       (or (tabularium-registry--row-of-file file)
                           (and name
                                (cl-find-if
                                 (lambda (e)
                                   (let ((f (plist-get e :file)))
                                     (and (equal (plist-get e :name) name)
                                          (or (null f)
                                              (not (file-exists-p
                                                    (expand-file-name f)))))))
                                 tabularium--registry-list)))
                     (and name (tabularium--registry-find-database name)))))
    (if existing
        (progn
          (plist-put existing :last-used (float-time))
          (when (plist-get row :file)
            (plist-put existing :file (plist-get row :file)))
          (when (plist-get row :schema-file)
            (plist-put existing :schema-file (plist-get row :schema-file))))
      (push row tabularium--registry-list))
    ;; The label, from wherever it is known: an import records it before
    ;; any table exists.
    (let ((target (or existing row))
          (label (and file
                      (cdr (cl-find-if
                            (lambda (e)
                              (ignore-errors
                                (equal (file-truename (expand-file-name (car e)))
                                       (file-truename (expand-file-name file)))))
                            tabularium-database-labels)))))
      (when (and target label (not (plist-get target :db-label)))
        (plist-put target :db-label label)))
    (when (> (length tabularium--registry-list) tabularium-registry-max-recent)
      (setq tabularium--registry-list
            (seq-take (seq-sort-by (lambda (e) (or (plist-get e :last-used) 0))
                                   #'>
                                   tabularium--registry-list)
                      tabularium-registry-max-recent)))
    (tabularium-registry--save)))

(defun tabularium--registry-remove (name-or-file)
  "Remove row matching NAME-OR-FILE from registry and from memory.
The completion list merges the registry with `tabularium-schemata',
so dropping the registered database alone left the database still offered:
choosing it then opened whatever the stale schema pointed at, and only
that failure finally cleared it from the list."
  (tabularium--registry-ensure-loaded)
  (let* ((matches (lambda (file name)
                    (or (equal name name-or-file)
                        (equal file name-or-file)
                        (and file
                             (equal (expand-file-name file)
                                    (expand-file-name name-or-file))))))
         (gone (cl-remove-if-not
                (lambda (e) (funcall matches (plist-get e :file)
                                     (plist-get e :name)))
                tabularium--registry-list)))
    (setq tabularium--registry-list
          (cl-remove-if (lambda (e) (funcall matches (plist-get e :file)
                                             (plist-get e :name)))
                        tabularium--registry-list))
    ;; Drop the loaded schema too, by whichever name the row carried
    ;; and by the argument itself, which may be the schema name.
    (dolist (name (cons name-or-file
                        (mapcar (lambda (e) (plist-get e :name)) gone)))
      (when (and name (stringp name))
        (setq tabularium-schemata (assoc-delete-all name tabularium-schemata))
        (when (equal tabularium--open-table name)
          (setq tabularium--open-table nil)))))
  (tabularium-registry--save))

;;; ** 1.4 Schema File Loading

(defvar tabularium--registry-last-schema-error nil
  "The last schema file that failed to load, and why.
A cons of (FILE . MESSAGE).  Kept so the command that asked for the
schema can say what went wrong: an error inside the file and a missing
file both leave nothing loaded, and telling them apart is the
difference between \"edit line 12\" and \"create a database\".")

(defun tabularium--registry-load-schema-file (schema-file)
  "Load SCHEMA-FILE and register its schema.
Returns the schema name if successful, nil otherwise."
  (when (file-exists-p schema-file)
    (let ((before (mapcar #'car tabularium-schemata)))
      (condition-case err
          (progn
            (load schema-file nil t)
            (push schema-file tabularium--registry-loaded-schemata)
            ;; Compared before and after: schemata are appended, so the
            ;; head of the list is the oldest.
            (let ((added (cl-remove-if (lambda (n) (member n before))
                                       (mapcar #'car tabularium-schemata))))
              (or (car added)
                  ;; Nothing new: the file redefined a schema already
                  ;; known, so find it by the database it names.
                  (car (cl-find-if
                        (lambda (e)
                          (equal (tabularium--registry-schema-file-for-db
                                  (plist-get (cdr e) :file))
                                 schema-file))
                        tabularium-schemata)))))
        (error
         ;; Recorded rather than only messaged, since the caller's
         ;; next message would overwrite it and hide the error in the
         ;; schema file.
         (setq tabularium--registry-last-schema-error
               (cons schema-file (error-message-string err)))
         nil)))))

(cl-defun tabularium--registry-ensure-schema-loaded (db-file &optional wanted)
  "Ensure the schema for DB-FILE is loaded, returning its name or nil.

WANTED names the schema being opened.  With several schemata on one
file---which is what parent and child tables are---looking up by file alone
returns whichever was declared first, so opening the third table of a
database silently opened the first.  When WANTED is given and loaded,
it is returned unchanged."
  (let ((schema-file (tabularium--registry-schema-file-for-db db-file)))
    ;; Loaded even when WANTED is known: one schema file declares
    ;; every table of a database, and its siblings would be left
    ;; unloaded.
    (when (and (file-exists-p schema-file)
               (not (member schema-file tabularium--registry-loaded-schemata)))
      (tabularium--registry-load-schema-file schema-file))
    (when (and wanted (assoc wanted tabularium-schemata))
      (cl-return-from tabularium--registry-ensure-schema-loaded wanted))
    (cond
     ((and (file-exists-p schema-file)
           (not (member schema-file tabularium--registry-loaded-schemata)))
      (tabularium--registry-load-schema-file schema-file))
     (t
      (car (cl-find-if (lambda (s)
                         (equal (expand-file-name (plist-get (cdr s) :file))
                                (expand-file-name db-file)))
                       tabularium-schemata))))))

;;; * 2 Tables and Their Labels

(defun tabularium--table-order-for (file)
  "Return the configured table order for FILE, or nil."
  (when file
    (cdr (cl-find-if (lambda (e)
                       (equal (file-truename (expand-file-name (car e)))
                              (file-truename file)))
                     tabularium-table-order))))

(defun tabularium-default-table-for (file)
  "Return the table to open first for FILE.
The configured default, else the head of the configured order, else
nil---and the caller falls back to whatever was declared first."
  (when file
    (or (cdr (cl-find-if (lambda (e)
                           (equal (file-truename (expand-file-name (car e)))
                                  (file-truename file)))
                         tabularium-default-table))
        (car (tabularium--table-order-for file)))))

;;;###autoload (autoload 'tabularium-table-toggle-read-only "tabularium" nil t)
(defun tabularium-table-toggle-read-only ()
  "Turn `:read-only' on or off for the current table.

Set on the schema rather than the file, so it is the *table* that is
protected and the rest of the database stays writable.  A view is
read-only whatever this says: SQLite will not take a write to one, and
the schema property cannot make it."
  (interactive)
  (tabularium--ensure-db)
  ;; A join is a view, and SQLite refuses a write to one whatever the
  ;; schema says.
  (when (tabularium-join-p)
    (user-error "`%s' is a read-only join; duplicate table to modify"
                (tabularium-table-label (tabularium--current-table))))
  (when (tabularium-pivot-p)
    (user-error "`%s' is a read-only pivot; duplicate table to modify"
                (tabularium-table-label (tabularium--current-table))))
  (let* ((key (tabularium--current-table))
         (plist (tabularium--get-schema key))
         (now (plist-get plist :read-only)))
    (setcdr (assoc key tabularium-schemata)
            (plist-put (copy-sequence plist) :read-only (not now)))
    ;; The lighter says so: a table that refuses every write in silence is
    ;; worse than one that says it will.
    (when (derived-mode-p 'tabularium-view-mode)
      (tabularium--update-mode-name))
    (message "`%s' is now %s"
             (tabularium-table-label key)
             (if now "writable" "read-only"))))

;;; ** 2.1 Labels

(defun tabularium--record-database-label (file name)
  "Record NAME as the label of the database at FILE.

Written to the registry as well as held in memory.  The in-memory
alist is a `defcustom', so it lasts only as long as the session unless
the user saves it---and a label typed during an import is not
something anyone expects to have to save.  The registry is where facts
about a database already persist."
  (when (and file name (not (string-empty-p name)))
    (setq tabularium-database-labels
          (cons (cons file name)
                (cl-remove-if (lambda (e)
                                (equal (file-truename (expand-file-name (car e)))
                                       (file-truename file)))
                              tabularium-database-labels)))
    (dolist (e (cl-remove-if-not
                (lambda (e)
                  (let ((f (plist-get e :file)))
                    (and f (equal (ignore-errors
                                    (file-truename (expand-file-name f)))
                                  (ignore-errors
                                    (file-truename (expand-file-name file)))))))
                (copy-sequence tabularium--registry-list)))
      (plist-put e :db-label name))
    (tabularium-registry--save)))

;;;###autoload (autoload 'tabularium-database-label "tabularium")
(defun tabularium-database-label (file &optional tables registered)
  "Return the label of the database at FILE.

TABLES are the schemata declared on it; REGISTERED is the name the
registry recorded, which is what a database is called before its
schema file has been loaded.  Preferring it is what stops a database
reading as its filename stem on a fresh session and correcting itself
only once opened."
  (when file
    (let ((names (or tables (tabularium--registry-schemata-for-file file))))
      (or (cdr (cl-find-if
                (lambda (e)
                  (equal (file-truename (expand-file-name (car e)))
                         (file-truename file)))
                tabularium-database-labels))
          ;; What the registry remembers, which survives a restart.
          (plist-get (cl-find-if
                      (lambda (e)
                        (let ((f (plist-get e :file)))
                          (and f (equal (ignore-errors
                                          (file-truename (expand-file-name f)))
                                        (ignore-errors
                                          (file-truename
                                           (expand-file-name file)))))))
                      tabularium--registry-list)
                     :db-label)
          ;; The label the registry recorded, whatever the shape of
          ;; the database.  For a single-table database it is the
          ;; table's name.
          registered
          (and (= 1 (length names)) (car names))
          (file-name-base file)))))

(defun tabularium--database-label-of (schema-name)
  "Return the database label for SCHEMA-NAME, or the name itself.
Messages about switching are about databases; naming the table gives
the user a word they did not choose and may not recognize."
  (or (and schema-name
           (let* ((row (tabularium-registry--row-to-open schema-name))
                  ;; The registry first: a database listed there need
                  ;; not have its schema loaded, and the schema gives
                  ;; nil for a file it does not hold.
                  (file (or (plist-get row :file)
                            (plist-get (tabularium--get-schema schema-name)
                                       :file))))
             (and file
                  (tabularium-database-label file nil
                                             (plist-get row :name)))))
      schema-name))

(defun tabularium-table-label (name)
  "Return the label of the table NAME, which may not be NAME itself.

The alist that holds schemata is keyed by name, so two databases
cannot both hold one called `patients'---the second becomes
`patients_2', and a fifth import `patients_5'.  That suffix is
bookkeeping: it says how many databases have been made, which is not
something anyone asked about.

So the internal name stays unique across the package and `:label'
carries what the table is called in its own database---the same word
a column uses for the same thing, since a plist's keywords are scoped
by the plist they are in and there is nothing to collide with, where
`patients' collides with nothing.  Everything the user reads goes through here."
  (when name
    (or (plist-get (tabularium--get-schema name) :label)
        name)))

;;;###autoload (autoload 'tabularium-table-relabel "tabularium" nil t)
(defun tabularium-table-relabel (name label &optional new-name)
  "Give table NAME the label LABEL; an empty one clears it.
With NEW-NAME, its internal name becomes that as well, as
`tabularium-registry--rename-table' renames it.

The label is what the table is called in its database, which its
internal name may not be: two databases cannot both hold a table named
`patients', so the second is named `patients_2' and labeled `patients'
all the same.  Asked which table first, the one open offered."
  (interactive
   (let* ((name (tabularium--complete-table "Relabel table: " (tabularium-sibling-tables t)
                                            nil t nil nil (tabularium--current-table)))
          (shown (tabularium-table-label name))
          (label (read-string (tabularium--prompt "Label for `%s': " shown) shown))
          (new-name (and (y-or-n-p (format-message "Rename its internal name `%s' as well? " name))
                         (let ((suggested (tabularium-registry--suggested-table-name name (string-trim label))))
                           (string-trim
                            (read-string (tabularium--prompt "Internal name for `%s' [%s]: "
                                                             name suggested)
                                         nil nil suggested))))))
     (list name label (and new-name (not (equal new-name name)) new-name))))
  (let* ((plist (or (tabularium--get-schema name)
                    (user-error "No table named `%s'" name)))
         (label (string-trim label))
         (others (cl-remove name (tabularium--registry-schemata-for-file
                                  (plist-get plist :file))
                            :test #'equal)))
    ;; Two tables of one database shown alike could not be told apart
    ;; in a list, however their names differ.
    (when (member label (mapcar #'tabularium-table-label others))
      (user-error "`%s' already labels another table of this database" label))
    ;; An empty label is none: the table is shown by its internal name again.
    (setcdr (assoc name tabularium-schemata)
            (plist-put (copy-sequence plist) :label
                       (unless (string-empty-p label) label)))
    (when new-name
      (setq name (tabularium-registry--rename-table name new-name)))
    ;; Kept in the schema file, as a column's label is, so that it
    ;; survives a reload.
    (tabularium--save-schema-to-file name)
    (let ((buf (tabularium--view-buffer name)))
      (when buf
        (with-current-buffer buf
          (rename-buffer (tabularium--view-buffer-name name) t))))
    (tabularium--registry-refresh-if-visible)
    (when (derived-mode-p 'tabularium-view-mode)
      (tabularium-view))
    (message (if new-name "Table relabeled and renamed `%s [%s]'" "Table relabeled `%s [%s]'")
             (tabularium-table-label name) name)))

;;;###autoload (autoload 'tabularium-database-relabel "tabularium" nil t)
(defun tabularium-database-relabel (label)
  "Give the current database the label LABEL in the registry."
  (interactive
   (let ((file (tabularium--database-file)))
     (list (read-string
            (format "Label for %s: " (file-name-nondirectory file))
            (tabularium-database-label file)))))
  (let ((file (tabularium--database-file)))
    ;; Through the recorder, which writes the registry too, so that
    ;; the label survives a restart.
    (tabularium--record-database-label file label)
    (tabularium--registry-refresh-if-visible)
    (message "Database relabeled `%s'" label)))

;;; ** 2.2 Renaming Tables

(defun tabularium-registry--suggested-table-name (key label)
  "Return an internal name for table KEY to take from LABEL, its label.
Written as an identifier is: lowercase, with underscores for spaces.
A join or pivot keeps the prefix that says what it is, and the mark
at the head of its label is left out."
  (let* ((plain (replace-regexp-in-string "\\`\\[[JP]] " "" (or label "")))
         (slug (tabularium--wizard-slugify plain))
         (prefix (and (string-match "\\`\\(pivot_\\|join_[il]_\\)" key)
                      (match-string 1 key))))
    (if (string-empty-p slug) key (concat (or prefix "") slug))))

(defun tabularium-registry--rename-table (old new)
  "Rename the internal name of table OLD to NEW, and everything naming it.

The foreign keys, joins, pivots, and formulae of its database that name it
follow it, as do its place in the table order, the registry, and any
view open on it.  A table whose relation is called what it is keyed
is renamed in the database as well, so the two stay one name; a join
or pivot has its view built again under the new one.  Its undo
history goes, since what it records names the table as it was."
  (let* ((plist (or (tabularium--get-schema old)
                    (user-error "No table named `%s'" old)))
         (file (plist-get plist :file))
         (names (tabularium--registry-schemata-for-file file))
         (map (list (cons old new)))
         (relation (tabularium-schema-table plist))
         (derived (tabularium-derived-p plist))
         (order (tabularium--declared-table-order file)))
    (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" new)
      (user-error "`%s' is not an internal name; use letters, digits, and underscores" new))
    (when (assoc new tabularium-schemata)
      (user-error "`%s' already names a table" new))
    ;; The relation first: if SQLite refuses, nothing else has changed.
    (tabularium--in-schema old
      (tabularium--ensure-db)
      (cond (derived
             (ignore-errors
               (tabularium-db-execute tabularium--db
                                      (format "DROP VIEW IF EXISTS %s"
                                              (tabularium-db-sql-name relation)))))
            ((equal relation old)
             (when (tabularium-db-query
                    tabularium--db "SELECT 1 FROM sqlite_master WHERE name = ?" (list new))
               (user-error "The database already holds a relation named `%s'" new))
             (tabularium-db-execute tabularium--db
                                    (format "ALTER TABLE %s RENAME TO %s"
                                            (tabularium-db-sql-name old)
                                            (tabularium-db-sql-name new))))))
    ;; Every table of the database, with what named OLD renamed.  Read
    ;; before the key changes: whether a pivot's source is a join is
    ;; asked of the source by the name it still has.
    (dolist (n names)
      (let* ((p (tabularium--get-schema n))
             (join (plist-get p :join))
             (pivot (plist-get p :pivot))
             (copy (copy-sequence p)))
        (setq copy (plist-put copy :columns
                              (tabularium--save-as-columns
                               (plist-get p :columns) map
                               (or join (and pivot (tabularium-join-p
                                                    (plist-get pivot :source)))))))
        (when join
          (setq copy (plist-put copy :join
                                (mapcar (lambda (e)
                                          (plist-put (copy-sequence e) :table
                                                     (tabularium--save-as-rename
                                                      (plist-get e :table) map)))
                                        join))))
        (when pivot
          (setq copy (plist-put copy :pivot (tabularium--save-as-pivot pivot map))))
        (when (equal (plist-get p :copy-of) old)
          (setq copy (plist-put copy :copy-of new)))
        (when (equal n old)
          (setq copy (plist-put copy :table
                                (cond (join (tabularium--join-view-name new))
                                      (pivot (tabularium--pivot-view-name new))
                                      ((equal relation old) new)
                                      (t relation)))))
        (setcdr (assoc n tabularium-schemata) copy)))
    (setcar (assoc old tabularium-schemata) new)
    (when order
      (apply #'tabularium-define-table-order
             (mapcar (lambda (n) (tabularium--save-as-rename n map)) order)))
    (tabularium--follow-renamed-key old new)
    (tabularium--save-schema-to-file new)
    new))

(defun tabularium--follow-renamed-key (old new)
  "Move what names table OLD outside its schema file to NEW.

The registry, the caches, any buffer showing it, and the open schema.
Its undo history goes rather than follows, since what it records names
the table as it was.  For a rename made here and for one made in the
schema file by hand, which reaches the database later."
  (tabularium--registry-ensure-loaded)
  (dolist (row tabularium--registry-list)
    (when (equal (plist-get row :name) old)
      (plist-put row :name new)))
  (tabularium-registry--save)
  (let ((sources (gethash old tabularium--schema-source-files)))
    (remhash old tabularium--schema-source-files)
    ;; A table renamed by hand was declared under its new name, and
    ;; already knows the file it came from.
    (when (and sources (not (gethash new tabularium--schema-source-files)))
      (puthash new sources tabularium--schema-source-files)))
  (remhash old tabularium--undo-ring)
  (remhash old tabularium--redo-ring)
  (clrhash tabularium--completion-cache)
  (clrhash tabularium--paired-column-cache)
  (clrhash tabularium--computed-cache)
  (dolist (buf (buffer-list))
    (when (equal (buffer-local-value 'tabularium--buffer-table buf) old)
      (with-current-buffer buf
        (setq-local tabularium--buffer-table new)
        (when (derived-mode-p 'tabularium-view-mode)
          (rename-buffer (tabularium--view-buffer-name new) t)))))
  (when (equal tabularium--open-table old)
    (setq tabularium--open-table new))
  (tabularium--invalidate-cache))

;;; * 3 Completion Interface

(defun tabularium--registry-schemata-for-file (file)
  "Return the names of the schemata declared on FILE."
  (when file
    (let ((want (file-truename (expand-file-name file))))
      (delq nil
            (mapcar (lambda (e)
                      (let ((f (plist-get (cdr e) :file)))
                        (when (and f (equal (file-truename (expand-file-name f))
                                            want))
                          (car e))))
                    tabularium-schemata)))))

(defun tabularium-registry--all-databases ()
  "Get the list of known databases, one row per file.

Deduplicated by file, not by table.  A database with several tables is
one thing to open, not several: listing each table would put four rows
where the user has one database, and would let two tables of the same
name in different files collide in the completion list.

Which table opens is `tabularium-default-table', falling back to the
head of `tabularium-table-order' and then to whatever was declared
first.  Each row carries `:tables', the names declared on that file,
so the list can say how many there are."
  (tabularium--registry-ensure-loaded)
  (let ((result '())
        (seen (make-hash-table :test 'equal)))
    (cl-flet ((key (file) (and file (file-truename (expand-file-name file)))))
      (dolist (row (seq-sort-by (lambda (e) (or (plist-get e :last-used) 0))
                                #'>
                                tabularium--registry-list))
        (let* ((file (plist-get row :file))
               (k (key file)))
          (when (and file (not (gethash k seen)))
            (puthash k t seen)
            (push (plist-put (copy-sequence row) :tables
                             (tabularium--registry-schemata-for-file file))
                  result))))
      (dolist (schema tabularium-schemata)
        (let* ((file (plist-get (cdr schema) :file))
               (k (key file)))
          (when (and file (not (gethash k seen)))
            (puthash k t seen)
            (let ((tables (tabularium--registry-schemata-for-file file)))
              (push (list :name (or (tabularium-default-table-for file)
                                    (car tables)
                                    (car schema))
                          :file file
                          :tables tables
                          :schema-file (tabularium--registry-schema-file-for-db file))
                    result))))))
    (nreverse result)))

(defun tabularium-registry--format-last-used (timestamp)
  "Format TIMESTAMP as a relative time string."
  (if timestamp
      (let* ((diff (- (float-time) timestamp))
             (days (floor (/ diff 86400))))
        (cond
         ((< diff 3600) "< 1 hour ago")
         ((< diff 86400)
          (let ((h (floor (/ diff 3600))))
            (format "%d hour%s ago" h (if (= h 1) "" "s"))))
         ((= days 1) "yesterday")
         ((< days 7) (format "%d day%s ago" days (if (= days 1) "" "s")))
         ((< days 30)
          (let ((w (floor (/ days 7))))
            (format "%d week%s ago" w (if (= w 1) "" "s"))))
         (t (format-time-string "%Y-%m-%d" timestamp))))
    "never"))

(defvar tabularium--registry-completion-keys nil
  "Maps the label offered for each database back to its schema name.
Rebuilt by `tabularium--registry-completion-table'.")

(defun tabularium--registry-completion-key (answer)
  "Return the schema name ANSWER was offered for, or ANSWER itself."
  (or (cdr (assoc answer tabularium--registry-completion-keys))
      answer))

(defun tabularium-registry--annotation-function (candidate)
  "Annotation function for database CANDIDATE.

CANDIDATE is the label the completion table offered, which is not
always the name the row is keyed by---so it is mapped back before the
lookup.  Without that the annotation silently returned nothing for
every multi-table database, taking the path, the schema indicator, and
the last-used date with it."
  (when-let* ((row (tabularium--registry-find-database
                    (tabularium--registry-completion-key candidate))))
    (let* ((file (plist-get row :file))
           (last-used (plist-get row :last-used))
           (has-schema (and file (tabularium-registry--schema-file-exists-p file)))
           (parts '()))
      (when file
        (push (propertize (abbreviate-file-name file)
                          'face 'completions-annotations)
              parts))
      (push (propertize (if has-schema "[schema]" "[no schema]")
                        'face (if has-schema 'success 'warning))
            parts)
      (when last-used
        (push (propertize (tabularium-registry--format-last-used last-used)
                          'face 'font-lock-doc-face)
              parts))
      (when parts
        (concat "  " (string-join (nreverse parts) "  "))))))

(defun tabularium--registry-completion-table ()
  "Build the completion table for choosing a database.
Each database is offered under its label and mapped back to the key its
registry row is filed under, which is what the openers take."
  (let* ((databases (tabularium-registry--all-databases))
         (names (mapcar (lambda (e) (plist-get e :name)) databases))
         (pairs (mapcar (lambda (e)
                          (let* ((key (plist-get e :name))
                                 (file (plist-get e :file))
                                 (label (tabularium-database-label
                                         file (plist-get e :tables) key)))
                            ;; Two databases registered under one name
                            ;; are told apart, and opened, by their
                            ;; files.
                            (if (and file (> (cl-count key names :test #'equal) 1))
                                (cons (format "%s (%s)" label (abbreviate-file-name file))
                                      file)
                              (cons label key))))
                        databases))
         (labels (mapcar #'car pairs)))
    (setq tabularium--registry-completion-keys pairs)
    (lambda (string pred action)
      (if (eq action 'metadata)
          '(metadata
            (category . tabularium-database)
            (annotation-function . tabularium-registry--annotation-function))
        (complete-with-action action labels string pred)))))

(defun tabularium--registry-read-database (prompt)
  "Read a database with PROMPT, and return the table it opens on.
The open database is offered as the default, under its label as every
database is.  The answer is resolved by `tabularium--registry-table-to-open',
so a database chosen by name opens where its order begins, by whichever
command it is chosen."
  (let* ((table (tabularium--registry-completion-table))
         (here (and tabularium--open-table
                    (ignore-errors (tabularium--database-file))))
         (default (car (cl-find-if
                        (lambda (pair)
                          (let ((row (tabularium--registry-find-database (cdr pair))))
                            (and here row (plist-get row :file)
                                 (tabularium--same-file-p (plist-get row :file) here))))
                        tabularium--registry-completion-keys))))
    (tabularium--registry-table-to-open
     (tabularium--registry-completion-key
      (completing-read (if default
                           (tabularium--prompt (concat prompt " [%s]: ") default)
                         (concat prompt ": "))
                       table nil nil nil nil default)))))

;;; * 4 Registering and Renaming Databases

;;; ** 4.1 Registering

;;;###autoload (autoload 'tabularium-database-register "tabularium" nil t)
(defun tabularium-database-register (db-file)
  "Register an existing database DB-FILE.
Offers schema creation options if no schema file exists."
  (interactive
   (list (read-file-name "Database file: " nil nil t nil
                         (lambda (f) (or (file-directory-p f)
                                         (string-suffix-p ".db" f))))))
  ;; No uniquifying: the name is the one the schema file declares, and
  ;; another would name nothing.
  (let* ((db-file (expand-file-name db-file))
         (schema-file (tabularium--registry-schema-file-for-db db-file)))
    (unless (file-exists-p db-file)
      (user-error "Database file does not exist: %s" db-file))
    (when (file-directory-p db-file)
      (user-error "`%s' is a directory, not a database file"
                  (abbreviate-file-name db-file)))

    (unless (file-exists-p schema-file)
      (tabularium-registry--register-resolve-missing-schema db-file schema-file))

    (let ((schema-name (tabularium-registry--register-load-or-recover schema-file db-file)))
      (tabularium-registry--register-check-path-mismatch schema-name schema-file db-file)

      (tabularium--registry-add
       (list :name schema-name
             :file db-file
             :schema-file schema-file
             :last-used (float-time)))
      (message "Registered: %s" (tabularium-database-label db-file))
      (tabularium--registry-refresh-if-visible)
      ;; Offer to open, in one question: `tabularium-database-open' is told the
      ;; close is settled, so that it does not ask again.
      (when (y-or-n-p
             (if (and tabularium--open-table
                      (not (equal tabularium--open-table schema-name)))
                 (tabularium--prompt "Close `%s' and open `%s' now? "
                                     (tabularium--database-label-of
                                      tabularium--open-table)
                                     (tabularium--database-label-of schema-name))
               (tabularium--prompt "Open `%s' now? "
                                   (tabularium--database-label-of schema-name))))
        (let ((tabularium--switch-confirmed t))
          (tabularium-database-open schema-name))
        (tabularium-view)))))

(defun tabularium-registry--repoint (name file)
  "Row FILE as the database for NAME, in the registry and the schema."
  ;; The row is moved in place.  Handed to `tabularium--registry-add'
  ;; as a copy with the new file, it would be found by that file, and a
  ;; row whose file is still there would be left behind as another.
  (let ((row (tabularium-registry--row-to-open name)))
    (if row
        (progn (plist-put row :file file)
               (tabularium--registry-add row))
      (tabularium--registry-add (list :name name :file file))))
  (when-let* ((schema (assoc name tabularium-schemata)))
    (setcdr schema (plist-put (copy-sequence (cdr schema)) :file file)))
  (tabularium--registry-refresh-if-visible))

(defun tabularium-registry--register-columns-of (db-file)
  "Return (NAME . PRIMARYP) for each column of the main table in DB-FILE."
  (ignore-errors
    (let* ((conn (sqlite-open (expand-file-name db-file)))
           (tables (sqlite-select
                    conn "SELECT name FROM sqlite_master WHERE type = 'table' LIMIT 1"))
           (table (caar tables)))
      (prog1
          (when table
            (mapcar (lambda (r) (cons (nth 1 r) (not (zerop (or (nth 5 r) 0)))))
                    (sqlite-select conn (format "PRAGMA table_info(%s)"
                                                (tabularium-db-sql-name table)))))
        (sqlite-close conn)))))

(defun tabularium-registry--register-write-schema-by-hand (db-file schema-file)
  "Open a draft schema for DB-FILE, to be confirmed into SCHEMA-FILE.

The fourth way to get a schema, and the one the other three cannot
replace: auto-generate reads what SQLite happens to hold, the wizard
asks about columns one at a time, and neither lets a `:computed'
formula or a `:fk' be written where it is easiest to see
them---beside the columns they refer to.

The draft names the columns the database actually has, so the starting
point is right even when everything else is to be changed."
  (let* ((name (read-string "Database name: " (file-name-base db-file)))
         (cols (tabularium-registry--register-columns-of db-file))
         (text (concat
                (format "(tabularium-define-schema \"%s\"\n" name)
                (format "  :file \"%s\"\n" (abbreviate-file-name db-file))
                "  :columns\n  '("
                (if cols
                    (mapconcat (lambda (c)
                                 (format "(:name %s :type text%s)"
                                         (car c) (if (cdr c) " :pk t" "")))
                               cols "\n    ")
                  "(:name row_id :label \"_id\" :type integer :pk t :width 5)")
                "))\n")))
    (tabularium--schema-draft-buffer text schema-file db-file)
    nil))

(defun tabularium-registry--register-resolve-missing-schema (db-file schema-file)
  "Prompt the user to provide or create a schema for DB-FILE.
The resulting schema is written to SCHEMA-FILE."
  (let ((choice (completing-read
                 (format "No schema found at %s.  How to proceed? "
                         (file-name-nondirectory schema-file))
                 '("Auto-generate" "Locate" "Wizard" "Manual" "Skip")
                 nil t)))
    (cond
     ((string-prefix-p "Auto-generate" choice)
      (tabularium-registry--register-create-schema-from-db db-file schema-file))

     ((string-prefix-p "Locate" choice)
      (tabularium-registry--register-search-and-validate-schema db-file schema-file))

     ((string-prefix-p "Manual" choice)
      (tabularium-registry--register-write-schema-by-hand db-file schema-file))

     ((string-prefix-p "Wizard" choice)
      (let* ((name (read-string "Database name: "
                                (file-name-base db-file)))
             (columns (let ((tabularium--wizard-table-label name))
                        (tabularium--wizard-read-columns))))
        (when (null columns)
          (user-error "Cannot register a database with no columns"))
        (let ((content (tabularium--wizard-generate-schema-file
                        name db-file columns)))
          (with-temp-file schema-file
            (insert content)))
        (message "Created schema file: %s" schema-file)))

     (t (user-error "Registration canceled")))))

(defun tabularium-registry--resolve-missing-database (name file)
  "Offer to locate, create, or delete the database FILE for NAME.
Returns the path once it exists, or nil."
  (pcase (completing-read (tabularium--prompt "Database for `%s' %s: " name
                                              (if file
                                                  (format "is not at %s" (abbreviate-file-name file))
                                                "has no file recorded"))
                          '("Locate" "Create" "Delete" "Cancel")
                          nil t nil nil "Locate")
    ("Locate"
     (let ((new (expand-file-name
                 (read-file-name "Database file: "
                                 (and file (file-name-directory file))
                                 nil t))))
       (unless (file-exists-p new)
         (user-error "No file at %s" (abbreviate-file-name new)))
       (tabularium-registry--repoint name new)
       new))
    ("Create"
     (let ((new (expand-file-name
                 (read-file-name "Create database at: "
                                 (and file (file-name-directory file))
                                 (and file (file-name-nondirectory file))
                                 nil
                                 (and file (file-name-nondirectory file))))))
       (tabularium--confirm-overwrite new "A file of that name")
       (make-directory (file-name-directory new) t)
       ;; Created here, not promised: a path that does not exist would
       ;; send the caller back through this prompt.
       (unless (file-exists-p new)
         (let ((conn (sqlite-open new))) (sqlite-close conn)))
       (tabularium-registry--repoint name new)
       new))
    ("Delete"
     (tabularium--registry-remove name)
     (setq tabularium-schemata (assoc-delete-all name tabularium-schemata))
     (tabularium--registry-refresh-if-visible)
     (user-error "Deleted `%s' from the registry"
                 (tabularium--database-label-of name)))
    (_ (user-error "Canceled"))))

(defun tabularium-registry--register-search-and-validate-schema (db-file schema-file)
  "Prompt the user to locate a schema file and validate it against DB-FILE.
On success, copies the validated schema to SCHEMA-FILE."
  (let ((found-file (read-file-name "Locate schema file: "
                                    (file-name-directory db-file)
                                    nil t nil
                                    (lambda (f)
                                      (or (file-directory-p f)
                                          (string-suffix-p tabularium-schema-file-suffix f)
                                          (string-suffix-p ".el" f))))))
    (unless (file-exists-p found-file)
      (user-error "File not found: %s" found-file))

    (let ((result (tabularium-registry--register-validate-schema-against-db
                   found-file db-file)))
      (cond
       ((plist-get result :error)
        (user-error "Cannot read schema: %s" (plist-get result :error)))

       ((plist-get result :ok)
        (copy-file found-file schema-file t)
        (message "Schema validated and copied to %s" schema-file))

       (t
        (let ((missing (plist-get result :missing))
              (extra (plist-get result :extra)))
          (if (y-or-n-p
               (format (concat "Schema/database column mismatch:\n"
                               "%s%s"
                               "Use this schema despite the mismatch? ")
                       (if missing
                           (format "  Database columns not in the schema: %s\n"
                                   (string-join missing ", "))
                         "")
                       (if extra
                           (format "  Schema columns not in the database: %s\n"
                                   (string-join extra ", "))
                         "")))
              (progn
                (copy-file found-file schema-file t)
                (message "Schema copied to %s (with mismatches)" schema-file))
            (user-error "Registration canceled.  Schema is not compatible"))))))))

(defun tabularium-registry--register-load-or-recover (schema-file db-file)
  "Load SCHEMA-FILE for DB-FILE, offering recovery if it fails.
Return the schema name on success."
  (let ((schema-name (tabularium--registry-load-schema-file schema-file)))
    (if schema-name
        schema-name
      (let ((choice (completing-read
                     (format "Failed to load %s.  How to proceed? "
                             (file-name-nondirectory schema-file))
                     '("Recreate from database structure (auto-detect)"
                       "Search for a different schema file"
                       "Edit the schema file manually"
                       "Cancel")
                     nil t)))
        (cond
         ((string-prefix-p "Recreate" choice)
          (tabularium-registry--register-create-schema-from-db db-file schema-file)
          (or (tabularium--registry-load-schema-file schema-file)
              (user-error "Still unable to load schema from %s" schema-file)))

         ((string-prefix-p "Search" choice)
          (tabularium-registry--register-search-and-validate-schema db-file schema-file)
          (or (tabularium--registry-load-schema-file schema-file)
              (user-error "Still unable to load schema from %s" schema-file)))

         ((string-prefix-p "Edit" choice)
          (find-file schema-file)
          (user-error "Edit the schema file, then run `tabularium-database-register' again"))

         (t (user-error "Registration canceled")))))))

(defun tabularium-registry--register-check-path-mismatch (schema-name schema-file db-file)
  "Check SCHEMA-NAME's :file against DB-FILE, offering to fix it.
SCHEMA-FILE is where the schema was read from."
  (let* ((schema (assoc schema-name tabularium-schemata))
         (schema-db-file (and schema (plist-get (cdr schema) :file)))
         (schema-db-file-expanded
          (and schema-db-file (expand-file-name schema-db-file))))
    (when (and schema-db-file-expanded
               (not (equal schema-db-file-expanded db-file)))
      (if (y-or-n-p (format (concat "The schema's :file path does not match the database file:\n"
                                    "  In the schema: %s\n"
                                    "  Database file: %s\n"
                                    "Update schema file? ")
                            schema-db-file db-file))
          (progn
            (plist-put (cdr schema) :file db-file)
            (tabularium-db-update-schema-file-path schema-file db-file)
            (message "Updated schema file with correct path"))
        (message "Warning: schema path not updated")))))

(defun tabularium-registry--register-open-temp-db (db-file)
  "Open a temporary database connection to DB-FILE.
Returns the backend object.  Caller should close with
`tabularium-db-disconnect'."
  (let ((db (tabularium-db-create-backend 'sqlite)))
    (tabularium-db-connect db (list :file db-file))
    db))

(defun tabularium-registry--register-get-db-columns (db-file)
  "Return a list of column name strings in DB-FILE.
Opens a temporary connection, reads PRAGMA table_info, and closes it."
  (let* ((db (tabularium-registry--register-open-temp-db db-file))
         (tables (tabularium-db-query
                  db "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'"))
         (table-name (caar tables))
         (columns (when table-name
                    (tabularium-db-query db (format "PRAGMA table_info(%s)"
                                                    (tabularium-db-sql-name table-name))))))
    (tabularium-db-disconnect db)
    (mapcar (lambda (col) (nth 1 col)) columns)))

(defun tabularium-registry--register-validate-schema-against-db (schema-file db-file)
  "Validate that SCHEMA-FILE is compatible with DB-FILE.
The value is a plist (:ok BOOL :schema-name STR :missing LIST :extra
LIST), where :missing are DB columns absent from the schema and :extra
are schema columns absent from the database, or (:ok nil :error STR)
when the schema cannot be read."
  (let* ((db-columns (tabularium-registry--register-get-db-columns db-file))
         (schema-name nil)
         (schema-columns nil)
         (load-error nil))
    (let ((saved-schemata (copy-sequence tabularium-schemata)))
      (condition-case err
          (progn
            (load schema-file nil t)
            (let ((new (car (cl-set-difference tabularium-schemata saved-schemata
                                               :test #'equal))))
              (when new
                (setq schema-name (car new))
                (setq schema-columns
                      (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                              (plist-get (cdr new) :columns)))))
            (setq tabularium-schemata saved-schemata))
        (error
         (setq tabularium-schemata saved-schemata)
         (setq load-error (error-message-string err)))))
    (cond
     (load-error (list :ok nil :error load-error))
     ((null schema-columns)
      (list :ok nil :error "Could not extract columns from schema"))
     (t
      (let ((missing (cl-set-difference db-columns schema-columns :test #'string-equal))
            (extra (cl-set-difference schema-columns db-columns :test #'string-equal)))
        (list :ok (and (null missing) (null extra))
              :schema-name schema-name
              :missing missing
              :extra extra))))))

(defun tabularium-registry--register-create-schema-from-db (db-file schema-file)
  "Create a schema file for DB-FILE by reading its structure.
Writes the schema to SCHEMA-FILE."
  (let* ((db (tabularium-registry--register-open-temp-db db-file))
         (tables (tabularium-db-query db "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'"))
         ;; A database with no tables has no structure to read, so say
         ;; so and name the option that works on an empty file.
         (table-name (cond
                      ((null tables)
                       (ignore-errors (tabularium-db-disconnect db))
                       (user-error
                        "%s has no tables to read.  Write a schema with the wizard or by hand"
                        (file-name-nondirectory db-file)))
                      ((= (length tables) 1) (caar tables))
                      (t (completing-read "Table: "
                                          (mapcar #'car tables) nil t))))
         ;; What SQLite reports, and the fields built from it, under
         ;; two names so that neither shadows the other.
         (pragma (tabularium-db-query db (format "PRAGMA table_info(%s)"
                                                 (tabularium-db-sql-name table-name))))
         (schema-name (read-string "Database name: "
                                   (replace-regexp-in-string "-" " " (file-name-base db-file))))
         (columns '()))
    ;; PRAGMA table_info gives (cid name type notnull dflt_value pk).
    (dolist (col pragma)
      (let* ((col-name (nth 1 col))
             (col-type (downcase (or (nth 2 col) "text")))
             (is-pk (= (nth 5 col) 1))
             (tabularium-type (cond
                               ((string-match-p "int" col-type) 'integer)
                               ((string-match-p "real\\|float\\|double\\|numeric" col-type) 'number)
                               ((string-match-p "date" col-type) 'date)
                               (t 'text)))
             (column (list :name (intern col-name)
                           :type tabularium-type
                           :label (capitalize (replace-regexp-in-string "_" " " col-name)))))
        (when is-pk
          (setq column (plist-put column :pk t)))
        (push column columns)))
    (setq columns (nreverse columns))
    (tabularium-db-disconnect db)
    (let ((schema-content (tabularium--wizard-generate-schema-file schema-name db-file columns)))
      (with-temp-file schema-file
        (insert schema-content)))
    (message "Created schema from database structure: %s" schema-file)
    (when (y-or-n-p "Edit schema file to customize? ")
      (find-file schema-file))))

;;; ** 4.2 Renaming

;;;###autoload (autoload 'tabularium-database-rename "tabularium" nil t)
(defun tabularium-database-rename (old-name new-name)
  "Rename database from OLD-NAME to NEW-NAME.
Performs a coordinated rename across four locations: the in-memory
schema in `tabularium-schemata', the registered database, the schema
file on disk, and the SQLite database file on disk (plus any
SQLite WAL/SHM sidecar files).  Each rename is confirmed
interactively so the user can opt out of any individual step
while still completing the others.

If the database is currently open, its connection is closed first
to free file handles before the on-disk renames, and the view
buffer (if any) is renamed to match the new schema name.

Errors part-way through leave the state inconsistent; the in-memory
schema, registry, and disk are best kept in sync, so re-run the
command or edit the registry and schema file by hand if a step
fails."
  (interactive
   (let* ((old (tabularium--registry-completion-key
                (completing-read "Rename database: "
                                 (tabularium--registry-completion-table)
                                 nil t)))
          (new (read-string (tabularium--prompt "Rename `%s' to: " old) old)))
     (list old new)))
  (when (equal old-name new-name)
    (user-error "The new name is the current one; nothing was renamed"))
  (when (assoc new-name tabularium-schemata)
    (user-error "A table named `%s' already exists" new-name))
  (let* ((row (tabularium--registry-find-database old-name))
         (_ (unless row
              (user-error "No registered database for `%s'" old-name)))
         (old-db-file (and row (plist-get row :file)
                           (expand-file-name (plist-get row :file))))
         (old-schema-file (and row (plist-get row :schema-file)
                               (expand-file-name
                                (plist-get row :schema-file))))
         (slug (tabularium-registry--rename-make-slug new-name))
         (_ (when (string-empty-p slug)
              (user-error
               "New name `%s' has no filesystem-safe characters" new-name)))
         (new-db-file (and old-db-file
                           (expand-file-name
                            (concat slug ".db")
                            (file-name-directory old-db-file))))
         (new-schema-file (and old-schema-file
                               (expand-file-name
                                (concat slug tabularium-schema-file-suffix)
                                (file-name-directory old-schema-file))))
         (was-open (equal tabularium--open-table old-name))
         (rename-db-p (and new-db-file
                           (not (equal old-db-file new-db-file))
                           (y-or-n-p
                            (format "Rename database file to %s? "
                                    (file-name-nondirectory new-db-file)))))
         (rename-schema-p (and old-schema-file
                               (file-exists-p old-schema-file)
                               new-schema-file
                               (not (equal old-schema-file new-schema-file))
                               (y-or-n-p
                                (format "Rename schema file to %s? "
                                        (file-name-nondirectory
                                         new-schema-file)))))
         ;; Renaming the schema file without updating its contents would
         ;; leave the file's embedded :file and `tabularium-define-schema'
         ;; arguments stale, so the rename implies a content update.
         (update-schema-contents-p
          (or rename-schema-p
              (and old-schema-file (file-exists-p old-schema-file)
                   (y-or-n-p
                    "Update schema file contents (name, :file, headers)? "))))
         (effective-db-file (if rename-db-p new-db-file old-db-file))
         (effective-schema-file (if rename-schema-p new-schema-file
                                  old-schema-file)))
    (when (and rename-db-p (file-exists-p new-db-file))
      (user-error "Target database file already exists: %s" new-db-file))
    (when (and rename-schema-p (file-exists-p new-schema-file))
      (user-error "Target schema file already exists: %s" new-schema-file))

    ;; The connection closes first, so that the file is free to move.
    (when was-open
      (tabularium-database-close))

    (when (and rename-db-p (file-exists-p old-db-file))
      (rename-file old-db-file new-db-file)
      (dolist (suffix '("-wal" "-shm" "-journal"))
        (let ((old-side (concat old-db-file suffix))
              (new-side (concat new-db-file suffix)))
          (when (file-exists-p old-side)
            (rename-file old-side new-side)))))

    ;; The contents first, at the old path, so that a failed rename leaves
    ;; nothing stale.
    (when update-schema-contents-p
      (tabularium-registry--rename-update-schema-file-contents
       old-schema-file old-name new-name
       (and rename-db-p effective-db-file)
       slug))
    (when rename-schema-p
      (rename-file old-schema-file new-schema-file))

    (let ((schema (assoc old-name tabularium-schemata)))
      (when schema
        (setcar schema new-name)
        (when rename-db-p
          (plist-put (cdr schema) :file effective-db-file))))

    (when (equal tabularium--open-table old-name)
      (setq tabularium--open-table new-name))

    ;; By :name, the key the registry finds a database by.
    (let ((reg-row (tabularium--registry-find-database old-name)))
      (when reg-row
        (plist-put reg-row :name new-name)
        (plist-put reg-row :file (abbreviate-file-name effective-db-file))
        (when effective-schema-file
          (plist-put reg-row :schema-file
                     (abbreviate-file-name effective-schema-file)))))
    (tabularium-registry--save)
    (tabularium--registry-refresh-if-visible)

    (let ((old-buf (tabularium--view-buffer old-name)))
      (when (buffer-live-p old-buf)
        (with-current-buffer old-buf
          (setq-local tabularium--buffer-table new-name)
          (rename-buffer (tabularium--view-buffer-name new-name) t))))

    (when was-open
      (tabularium-database-open new-name))

    (message "Renamed `%s' to `%s'" old-name new-name)))

(defun tabularium-registry--rename-make-slug (name)
  "Convert NAME to a filesystem-safe slug.
Lowercases NAME, replaces any run of non-alphanumeric characters
with a single hyphen, and trims leading/trailing hyphens.  Returns
the empty string if NAME contains no alphanumeric characters.

The implementation deliberately uses `[^a-z0-9]+' rather than an
enumerated character class---the previous form spelled out the
characters to strip and got the regexp-inside-character-class
escape rules wrong, so parentheses and brackets survived.
Matching the negation is both simpler and harder to get wrong."
  (let* ((lowered (downcase name))
         (replaced (replace-regexp-in-string "[^a-z0-9]+" "-" lowered))
         (trimmed (replace-regexp-in-string "\\`-\\|-\\'" "" replaced)))
    trimmed))

(defun tabularium-registry--rename-make-provide-symbol (slug)
  "Convert SLUG to a provide symbol name."
  (concat slug "-schema"))

(defun tabularium-registry--rename-update-schema-file-contents (schema-file _old-name new-name new-db-path slug)
  "Update SCHEMA-FILE contents with new name, db path, and provide statement.
OLD-NAME and NEW-NAME are the schema names.
NEW-DB-PATH is the new database path (or nil to leave unchanged).
SLUG is the filesystem-safe version of the name."
  (with-temp-buffer
    (insert-file-contents schema-file)
    (goto-char (point-min))

    (when (re-search-forward
           "(tabularium-define-schema\\s-+\"[^\"]*\""
           nil t)
      (replace-match (format "(tabularium-define-schema \"%s\"" new-name)))

    (when new-db-path
      (goto-char (point-min))
      (when (re-search-forward "^\\([ \t]*:file[ \t]+\\)\"[^\"]*\"" nil t)
        (replace-match (format "\\1\"%s\"" (abbreviate-file-name new-db-path)))))

    (goto-char (point-min))
    (when (re-search-forward "^;;; [^ ]+ --- " nil t)
      (beginning-of-line)
      (when (looking-at ";;; \\([^ ]+\\) ---")
        (replace-match (format ";;; %s.schema.el ---" slug))))

    (goto-char (point-min))
    (when (re-search-forward "(provide '\\([^)]+\\))" nil t)
      (replace-match (format "(provide '%s)"
                             (tabularium-registry--rename-make-provide-symbol slug))))

    (goto-char (point-min))
    (when (re-search-forward "^;;; .+ ends here" nil t)
      (replace-match (format ";;; %s.schema.el ends here" slug)))

    (write-region (point-min) (point-max) schema-file)
    t))

;;; * 5 Registry Buffer

;;; ** 5.1 Drawing the Registry

(defun tabularium-registry--shorten-path (path max-len)
  "Shorten PATH to fit within MAX-LEN characters.
It is abbreviated by `abbreviate-file-name' first, then truncated to
show ~/first/.../last/file."
  (let ((short (abbreviate-file-name path)))
    (if (<= (length short) max-len)
        short
      (let* ((filename (file-name-nondirectory short))
             (dir (file-name-directory short))
             (dir-parts (split-string (directory-file-name dir) "/" t))
             (home-prefix (if (string-prefix-p "~" short) "~/" "/")))
        (when (and (string-prefix-p "~" short) (> (length dir-parts) 0))
          (setq dir-parts (cdr dir-parts)))
        (let* ((first-folder (car dir-parts))
               (last-folder (car (last dir-parts)))
               (full-format (if (and first-folder last-folder
                                     (not (string= first-folder last-folder)))
                                (concat home-prefix first-folder "/.../" last-folder "/" filename)
                              (concat home-prefix (or last-folder "") "/.../" filename)))
               (simple-format (concat home-prefix ".../" (or last-folder "") "/" filename)))
          (cond
           ((<= (length full-format) max-len)
            full-format)
           ((<= (length simple-format) max-len)
            simple-format)
           (t
            (let* ((available (- max-len (length home-prefix) 4 (length last-folder) 1))  ; ".../" + "/"
                   (trunc-name (if (> available 8)
                                   (concat (substring filename 0 (- available 3)) "...")
                                 (substring filename 0 (min (length filename) 12)))))
              (concat home-prefix ".../" (or last-folder "") "/" trunc-name)))))))))

;; Buffer-local variables for registry navigation bounds
(defvar-local tabularium-registry--first-line nil
  "First line number containing a database row.")

(defvar-local tabularium-registry--last-line nil
  "Last line number containing a database row.")

(defvar tabularium-registry--marked-names nil
  "List of database names currently marked in the registry buffer.
Stored globally rather than buffer-locally because the registry
buffer is a singleton and `tabularium-registry-mode' (derived from
`special-mode') kills buffer-local variables every time the buffer
is rebuilt by `tabularium-registry'.  A global survives the
refresh so marks persist across `tabularium--registry-refresh-if-visible'.")

(defun tabularium-registry--render (buf)
  "Render the registry listing into BUF and enable `tabularium-registry-mode'.
Fills BUF with the current database list and key hints and sets
the navigation bounds, but neither displays nor selects it---
callers arrange display.  The open database, if any, is flagged
with a `+' in the mark column (a `*' for a marked row takes
precedence)."
  (let ((databases (tabularium-registry--all-databases)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (first-row-line nil)
            (last-row-line nil)
            ;; Layout: 1 indicator + 1 + 20 name + 1 + 2 DB + 1 + 1 S
            ;; + 1 = 31 with two spaces between columns, leaving 47 of
            ;; the 78 inner columns for the path.
            (max-path-len 47))
        (erase-buffer)
        (insert (tabularium--make-box-header "Tabularium Registry" 80 'heavy) "\n")
        (insert "\n")
        ;; `DB' is whether the database file is there; `S' counts its
        ;; schemata.
        (insert (format "  %-20s  %-2s  %-1s  %s\n" "Name" "DB" "S" "Path"))
        (insert (propertize (concat "  " (make-string 76 ?━) "\n") 'face 'shadow))
        (dolist (row databases)
          (let* ((name (plist-get row :name))
                 (file (plist-get row :file))
                 (missing (and file (not (file-exists-p file))))
                 (has-schema (and file (tabularium-registry--schema-file-exists-p file)))
                 ;; No "(missing)" tag, since the DB column answers
                 ;; that; the path is still faced as an error.
                 (display-path
                  (cond
                   ((null file) "-")
                   (missing
                    (propertize (tabularium-registry--shorten-path
                                 file max-path-len)
                                'face 'error))
                   (t (tabularium-registry--shorten-path file max-path-len))))
                 (marked (and name (member name tabularium-registry--marked-names)))
                 ;; Current when the open database is the row's file.
                 ;; `--schema-file' signals with nothing open, and a
                 ;; new path has no truename.
                 (open (let ((cur (ignore-errors (tabularium--database-file))))
                         (and file cur
                              (ignore-errors
                                (equal (file-truename (expand-file-name file))
                                       (file-truename cur))))))
                 (indicator (cond
                             (marked (propertize "*" 'face 'tabularium-marked))
                             (open (propertize "+" 'face 'tabularium-open-indicator))
                             (t " ")))
                 (start (point))
                 (line-num (line-number-at-pos start)))
            (unless first-row-line
              (setq first-row-line line-num))
            (setq last-row-line line-num)
            (insert (propertize
                     (format "%s %-20s  %-2s  %-1s  %s\n"
                             indicator
                             ;; With an ellipsis, as the other list
                             ;; buffers use, so that a cut name does
                             ;; not read as a whole one.
                             (truncate-string-to-width
                              (or (tabularium-database-label
                                   file (plist-get row :tables) name)
                                  name "?")
                              20 nil nil "…")
                             (if missing "N" "Y")
                             (number-to-string
                              (max (length (plist-get row :tables))
                                   (if has-schema 1 0)))
                             display-path)
                     'tabularium-db-name name
                     ;; The file too, since whether this row is the
                     ;; open database is a question about files.
                     'tabularium-db-file file))
            ;; The marked face is added over the row rather than set
            ;; on it, so that the face of the `+' indicator survives.
            (when marked
              (add-face-text-property start (point)
                                      'tabularium-marked))))
        (insert "\n")
        (insert (tabularium--make-box-footer 80 'heavy) "\n")
        (insert (format "  Total: %d databases\n" (length databases)))
        (insert "  " (propertize "+" 'face 'tabularium-open-indicator)
                " Active database   "
                (propertize "DB" 'face 'tabularium-open-indicator)
                " File present   "
                (propertize "S" 'face 'tabularium-open-indicator)
                " Schema count\n\n")
        (let ((map tabularium-registry-mode-map))
          (insert
           (tabularium--hint-line
            map
            '("Open + View" (tabularium-registry-open-and-view-at-point "RET")
              (tabularium-registry-open-and-view-at-point "O"))
            '("Open" (tabularium-registry-open-at-point "o"))
            '("View" (tabularium-registry-open-and-view-at-point "v"))
            '("New/Create" (tabularium-database-create "N")
              (tabularium-database-create "C"))
            '("Register" (tabularium-database-register "R")))
           (tabularium--hint-line
            map
            '("Schema" (tabularium-registry-edit-schema-at-point "."))
            '("Rename" (tabularium-registry-rename-at-point "$"))
            '("Duplicate" (tabularium-registry-duplicate-at-point "+"))
            '("Copy data" (tabularium-registry-duplicate-data-at-point "_"))
            '("Delete" (tabularium-registry-delete-at-point "D"))
            '("Expunge" (tabularium-registry-expunge-at-point "X")))
           (tabularium--hint-line
            map
            '("Mark" (tabularium-registry-mark "m"))
            '("Unmark all" (tabularium-registry-unmark-all "U"))
            '("Toggle" (tabularium-registry-toggle-marks "*"))
            '("Relocate" (tabularium-registry-relocate-at-point "!"))
            '("Close" (tabularium-database-close "x"))
            '("Action" (tabularium-registry-action "A")))
           (tabularium--hint-line
            map
            '("Import" (tabularium-import "i"))
            '("Export" (tabularium-registry-export-at-point "e"))
            '("Dired" (tabularium-registry-dired-at-point "/"))
            '("Describe" (tabularium-registry-describe-at-point "?")))
           (tabularium--hint-line
            map
            '("Quit" (quit-window "q"))
            '("Refresh" (tabularium-registry "g") (tabularium-registry "=")))))
        ;; The mode first, since it kills local variables.
        (tabularium-registry-mode)
        (setq tabularium-registry--first-line (or first-row-line 5))
        (setq tabularium-registry--last-line (or last-row-line 5))))))

(defun tabularium-registry--buffer (&optional create)
  "Return the registry buffer, or nil when there is none.
With CREATE, make it when there is none."
  (tabularium--kept-buffer "*Tabularium Registry*" 'tabularium-registry-mode
                           create))

(defun tabularium--registry-refresh-if-visible ()
  "Refresh the registry buffer if it exists, preserving cursor position."
  (when-let* ((buf (tabularium-registry--buffer)))
    (with-current-buffer buf
      (let ((line (line-number-at-pos)))
        (tabularium-registry--render buf)
        (goto-char (point-min))
        (forward-line (1- line))))))

(defun tabularium-registry--name-position (name)
  "Return the buffer position of the registry row for NAME, or nil.
Assumes the current buffer is the rendered registry."
  (when name
    (save-excursion
      (goto-char (point-min))
      (let (pos)
        (while (and (not pos) (not (eobp)))
          (when (equal name (get-text-property (line-beginning-position)
                                               'tabularium-db-name))
            (setq pos (line-beginning-position)))
          (forward-line 1))
        pos))))

(defun tabularium-registry--refresh-to-db (db-name)
  "Re-render the registry buffer (if open) and move point to DB-NAME.
Called after opening a database so the freshly opened row---now
sorted to the top by `:last-used'---is current and already under
point by the time the user returns to the registry, without
stealing focus from the current window.  Point is mirrored into
every window showing the buffer so a later mark does not jump."
  (when-let* ((buf (tabularium-registry--buffer)))
    (tabularium-registry--render buf)
    (with-current-buffer buf
      (let ((pos (or (tabularium-registry--name-position db-name)
                     (next-single-property-change (point-min)
                                                  'tabularium-db-name))))
        (when pos
          (goto-char pos)
          (dolist (win (get-buffer-window-list buf nil t))
            (set-window-point win pos)))))))

;;;###autoload (autoload 'tabularium-registry "tabularium" nil t)
(defun tabularium-registry ()
  "Display a buffer listing all known databases."
  (interactive)
  (let ((buf (tabularium-registry--buffer t)))
    (tabularium-registry--render buf)
    (switch-to-buffer buf)
    ;; After the buffer is shown, or redisplay resets point to the start.
    (goto-char (point-min))
    (let ((pos (next-single-property-change (point-min) 'tabularium-db-name)))
      (when pos (goto-char pos)))))

(defun tabularium-registry--name-at-point ()
  "Return the database name at point, or nil."
  (get-text-property (line-beginning-position) 'tabularium-db-name))

(defun tabularium-registry--file-at-point ()
  "Return the database file of the row at point, or nil."
  (get-text-property (line-beginning-position) 'tabularium-db-file))

(defun tabularium--list-step (n first last)
  "Move N lines within FIRST..LAST, wrapping at either end.
Wrapping rather than stopping, as the form does: a list read
top to bottom is read repeatedly, and stopping dead at the last line
means reaching for the other key to get back."
  (let* ((line (line-number-at-pos))
         (span (1+ (- last first)))
         (target (+ first (mod (+ (- line first) n) span))))
    (goto-char (point-min))
    (forward-line (1- target))))

(defun tabularium-registry-next-database ()
  "Move to the next row, wrapping at the end."
  (interactive)
  (tabularium--list-step 1
                         (or tabularium-registry--first-line 5)
                         (or tabularium-registry--last-line 5)))

(defun tabularium-registry-previous-database ()
  "Move to the previous row, wrapping at the start."
  (interactive)
  (tabularium--list-step -1
                         (or tabularium-registry--first-line 5)
                         (or tabularium-registry--last-line 5)))

(defvar tabularium-registry-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'tabularium-registry-open-and-view-at-point)
    (define-key map (kbd "O") #'tabularium-registry-open-and-view-at-point)
    (define-key map (kbd "o") #'tabularium-registry-open-at-point)
    (define-key map (kbd "v") #'tabularium-registry-open-and-view-at-point)
    (define-key map (kbd "C") #'tabularium-database-create)
    (define-key map (kbd "N") #'tabularium-database-create)
    (define-key map (kbd "R") #'tabularium-database-register)
    (define-key map (kbd "!") #'tabularium-registry-relocate-at-point)
    (define-key map (kbd "x") #'tabularium-database-close)
    (define-key map (kbd "$") #'tabularium-registry-rename-at-point)
    (define-key map (kbd "+") #'tabularium-registry-duplicate-at-point)
    (define-key map (kbd "_") #'tabularium-registry-duplicate-data-at-point)
    (define-key map (kbd "D") #'tabularium-registry-delete-at-point)
    (define-key map (kbd "X") #'tabularium-registry-expunge-at-point)
    (define-key map (kbd "m") #'tabularium-registry-mark)
    (define-key map (kbd "u") #'tabularium-registry-unmark)
    (define-key map (kbd "U") #'tabularium-registry-unmark-all)
    ;; `*' toggles marks here as it does in the view; `t' is free.
    (define-key map (kbd "*") #'tabularium-registry-toggle-marks)
    (define-key map (kbd "A") #'tabularium-registry-action)
    (define-key map (kbd ".") #'tabularium-registry-edit-schema-at-point)
    (define-key map (kbd "i") #'tabularium-import)
    (define-key map (kbd "e") #'tabularium-registry-export-at-point)
    (define-key map (kbd "?") #'tabularium-registry-describe-at-point)
    (define-key map (kbd "g") #'tabularium-registry)
    (define-key map (kbd "=") #'tabularium-registry)
    (define-key map (kbd "TAB") #'tabularium-registry-next-database)
    (define-key map (kbd "<backtab>") #'tabularium-registry-previous-database)
    (define-key map (kbd "n") #'tabularium-registry-next-database)
    (define-key map (kbd "p") #'tabularium-registry-previous-database)
    (define-key map (kbd "/") #'tabularium-registry-dired-at-point)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tabularium-registry-mode'.")

(define-derived-mode tabularium-registry-mode special-mode "Tabularium-Registry"
  "Mode for listing known databases."
  (setq-local revert-buffer-function (lambda (&rest _) (tabularium-registry))))

;;; ** 5.2 Relocating Databases

(defun tabularium-registry--relocate-database (name &optional reason)
  "Point registered database NAME at a different database file.
REASON, when given, opens the locate/create/delete prompt and says why
it is asked.  With REASON nil the row is repointed on request: if its
file is there, the file picker opens at once; a row with no file
recorded still gets the choice.

Returns the new path when the row was relocated, nil when it was
forgotten instead.  A moved file is caught here rather than handed to
SQLite, which would create an empty database at the old path."
  (let* ((row (tabularium--registry-find-database name))
         (old (and row (plist-get row :file))))
    (unless row
      (user-error "No registered database named `%s'" name))
    (pcase (if (and (not reason) old (file-exists-p old))
               ;; A healthy row the user asked to repoint is repointed,
               ;; not offered for removal.
               "Locate"
             (completing-read
              (or reason
                  (tabularium--prompt "Registered database `%s' has no file recorded: " name))
              '("Locate" "Create" "Delete" "Cancel")
              nil t nil nil "Locate"))
      ("Create"
       ;; Never there rather than moved away: there is nothing to find,
       ;; and making it is what keeping the row means.
       (let* ((dir (if old (file-name-directory old) default-directory))
              (new (expand-file-name
                    (read-file-name "Create database at: " dir
                                    (and old (file-name-nondirectory old))
                                    nil
                                    (and old (file-name-nondirectory old))))))
         (make-directory (file-name-directory new) t)
         ;; Created here, not merely promised: a path that does not
         ;; exist would send the caller back to the same prompt.
         (unless (file-exists-p new)
           (let ((conn (sqlite-open new)))
             (sqlite-close conn)))
         ;; Moved in place, as `tabularium-registry--repoint' moves a row.
         (plist-put row :file new)
         (tabularium--registry-add row)
         (message "Created `%s' at %s" name (abbreviate-file-name new))
         new))
      ("Locate"
       (let* ((dir (if old (file-name-directory old) default-directory))
              (base (and old (file-name-nondirectory old)))
              (new (expand-file-name
                    (read-file-name "Database file: " dir nil t base))))
         (unless (file-exists-p new)
           (user-error "No such file: %s" new))
         (let ((schema (tabularium--registry-schema-file-for-db new)))
           (unless (file-exists-p schema)
             (unless (y-or-n-p
                      (format "No schema file is beside %s.  Relocate the database without one? "
                              (file-name-nondirectory new)))
               (user-error "Canceled")))
           (plist-put row :file new)
           (tabularium-registry--save)
           ;; The schema file rows the database path too, so it has to
           ;; follow or the next open drifts back to the stale one.
           (when (file-exists-p schema)
             (tabularium-db-update-schema-file-path schema new))
           (message "Relocated `%s' to %s" name (abbreviate-file-name new))
           new)))
      ("Delete"
       (setq tabularium--registry-list
             (cl-remove-if (lambda (e) (equal (plist-get e :name) name))
                           tabularium--registry-list))
       (tabularium-registry--save)
       (message "Deleted `%s' from the registry; the file itself is unchanged"
                (tabularium--database-label-of name))
       nil)
      (_ (user-error "Canceled")))))

(defun tabularium-registry--ensure-file (name)
  "Return the existing database file for registered database NAME.
When the recorded path is gone, offers to relocate the row; signals
`user-error' when the user declines, so callers can simply proceed
on a non-nil return."
  (let* ((row (or (tabularium--registry-find-database name)
                  ;; A schema declared in a schema file has no
                  ;; registry row until it is opened once, yet it is
                  ;; listed, and it opens from here.
                  (when-let* ((schema (assoc name tabularium-schemata)))
                    (list :name name
                          :file (plist-get (cdr schema) :file)))))
         (file (and row (plist-get row :file))))
    (cond
     ((null row) (user-error "No registered database named `%s'" name))
     ((and file (file-exists-p file)) file)
     ;; Declared, but not yet created: `tabularium-database-open' offers
     ;; to create it, so nothing is relocated.
     ((and file (not (tabularium--registry-find-database name))) file)
     (t (or (tabularium-registry--relocate-database
             name
             (tabularium--prompt "Database `%s' is not at %s: " name
                                 (if file (abbreviate-file-name file) "any recorded path")))
            (user-error "Database `%s' not opened" name))))))

(defun tabularium-registry-relocate-at-point ()
  "Point the registered database at point at a different database file.
Useful when a database has been moved and the row should follow it,
without waiting to be prompted on the next open.  Works whether or not
the current path still resolves---repointing a row that is fine is
a legitimate thing to want."
  (interactive)
  (if-let* ((name (tabularium-registry--name-at-point)))
      (progn
        (tabularium-registry--relocate-database name)
        (tabularium--registry-refresh-if-visible))
    (user-error "No database at point")))

;;; ** 5.3 Opening from the Registry

(defun tabularium-registry--same-database-p (name)
  "Return non-nil when NAME is the database already open.

Compared by *file*: a registry row names a database and the open
schema names a table, so comparing names said \"not open\" for anything
whose label and table name differ---and asked to close and reopen the
very thing that was on screen.

Three places can say where NAME lives, and any of them may be empty:
the registry row at point, the row of the database NAME opens, and the
schema itself.  Taking whichever answers first is what makes the check
hold for a database opened from a schema file that was never
registered.  With a file on either side, the files decide: another
database may be registered under the name of a table of this one."
  (let ((theirs (or (ignore-errors (tabularium-registry--file-at-point))
                    (plist-get (tabularium-registry--row-to-open name) :file)
                    (plist-get (tabularium--get-schema name) :file)))
        (ours (or (ignore-errors (tabularium--database-file))
                  (plist-get (tabularium--get-schema
                              tabularium--open-table)
                             :file))))
    (if (and theirs ours)
        ;; Both files known, they decide, whatever the names say.
        (ignore-errors
          (equal (file-truename (expand-file-name theirs))
                 (file-truename (expand-file-name ours))))
      ;; A table of the database already open.  Said directly, because
      ;; being on a *different* table of it is the ordinary case and the
      ;; file comparison can come up empty.
      (and tabularium--open-table
           (member name (ignore-errors (tabularium-sibling-tables t)))
           t))))

(defun tabularium--registry-release-names (row)
  "Forget the database holding the name ROW is registered under, if another.
ROW is a registry row.  A table is known by its name across every
database, so that a database whose tables are named as those of
another, as when its schema is a copy of the other's, can be opened
only once the other is forgotten, as `tabularium-close-database'
forgets it; read again, its schema file would rename the other's
tables to this database while their connections stayed open.  The open
database is forgotten only once the user agrees to close it, unless the
caller has asked already.  Return the file of the database forgotten,
or nil."
  (let* ((file (plist-get row :file))
         (other (plist-get (tabularium--get-schema (plist-get row :name)) :file)))
    (when (and file other (not (tabularium--same-file-p file other)))
      (when (and tabularium--open-table
                 (not tabularium--switch-confirmed)
                 (tabularium--same-file-p
                  other (plist-get (tabularium--get-schema
                                    tabularium--open-table)
                                   :file)))
        (unless (y-or-n-p
                 (tabularium--prompt "Close `%s' and open `%s'? "
                                     (tabularium--database-label-of
                                      tabularium--open-table)
                                     (tabularium-database-label
                                      file nil (plist-get row :name))))
          (user-error "Canceled")))
      (tabularium--unload-database (expand-file-name other))
      other)))

(defun tabularium--registry-table-to-open (name)
  "Return the table to open for the database row NAME.

The configured default, or the head of the configured order, when the
file has one; NAME otherwise.  A row is registered under whichever
table the import happened to fill, which is not where the schema says
its database begins---so a database closed and opened again came back
on the reference list rather than on the first table of its order.

Resolved when the database is opened rather than when the registry is
listed: the row is shown under the name it was registered with, which
is the name the user chose.

NAME may be the file of a registered database, as the completion table
gives one registered under the name of another.  It is then opened as
though by the name it is registered under, once a database holding
that name has let it go; see `tabularium--registry-release-names'."
  (let* ((plist (tabularium--get-schema name))
         (row (tabularium-registry--row-to-open name))
         (file (or (plist-get plist :file) (plist-get row :file))))
    (when (and row (null plist))
      (tabularium--registry-release-names row)
      (setq name (plist-get row :name)
            plist (tabularium--get-schema name)))
    ;; The order is written in the schema file.  Not yet read, as in a
    ;; fresh session, it is read now: otherwise the database opened on
    ;; the table its row was registered under.
    (when (and file (null plist) (null (tabularium-default-table-for file)))
      (let ((schema-file (or (plist-get row :schema-file)
                             (tabularium--registry-schema-file-for-db file))))
        (when (and schema-file (file-exists-p schema-file))
          (ignore-errors (tabularium--registry-load-schema-file schema-file)))))
    (let ((wanted (and file (tabularium-default-table-for file))))
      (if (and wanted (tabularium--get-schema wanted)) wanted name))))

(cl-defun tabularium-registry-open-at-point ()
  "Open the database at point.
If another database is already open, prompt to close it first."
  (interactive)
  (if-let* ((db-name (tabularium-registry--name-at-point)))
      (let* ((file (tabularium-registry--file-at-point))
             ;; The row by its file, when it is registered: another
             ;; database may be registered, or loaded, under its name.
             (key (if (and file (tabularium-registry--row-of-file file))
                      file
                    db-name)))
        ;; Already open means already there.  Compared by file, since
        ;; the row names a database and the open schema names a table.
        (when (tabularium-registry--same-database-p db-name)
          (tabularium-view)
          (cl-return-from tabularium-registry-open-at-point))
        ;; Any database open is another, as the test above says, and is
        ;; closed first.
        (when tabularium--open-table
          (if (y-or-n-p (tabularium--prompt "Close `%s' and open `%s'? "
                                            (tabularium--database-label-of
                                             tabularium--open-table)
                                            (if file
                                                (tabularium-database-label file nil db-name)
                                              (tabularium--database-label-of db-name))))
              (tabularium-database-close)
            (user-error "Canceled")))
        ;; A registry path is a guess about where the file is now;
        ;; check before handing it to SQLite, which would otherwise
        ;; create an empty database at the stale location.
        (unless (and (equal key file) (file-exists-p (expand-file-name file)))
          (tabularium-registry--ensure-file db-name))
        (let ((table (tabularium--registry-table-to-open key)))
          (tabularium-database-open table)
          (message "Opened `%s'" (tabularium-table-label table))))
    (user-error "No database at point")))

(cl-defun tabularium-registry--open-at-point-and (action)
  "Open the database at point, then call ACTION.
Prompts before switching if another database is open."
  (if-let* ((db-name (tabularium-registry--name-at-point)))
      (progn
        ;; Already open means already there.  `RET' comes here rather
        ;; than to `tabularium-registry-open-at-point', so both check.
        (when (tabularium-registry--same-database-p db-name)
          (funcall action)
          (cl-return-from tabularium-registry--open-at-point-and))
        ;; Confirm the file is still where the registry says before
        ;; closing anything---otherwise a stale row costs the user
        ;; the database they already had open.
        (tabularium-registry--ensure-file db-name)
        (when (and tabularium--open-table
                   (not (string= tabularium--open-table db-name)))
          (if (y-or-n-p (tabularium--prompt "Close `%s' and open `%s'? "
                                            (tabularium--database-label-of
                                             tabularium--open-table)
                                            (tabularium--database-label-of db-name)))
              (progn
                (when-let* ((old-buf (tabularium--view-buffer tabularium--open-table)))
                  (kill-buffer old-buf))
                (tabularium-database-close))
            (user-error "Canceled")))
        (tabularium-database-open (tabularium--registry-table-to-open db-name))
        (funcall action))
    (user-error "No database at point")))

(defun tabularium-registry-open-and-view-at-point ()
  "Open the database at point and show the view buffer."
  (interactive)
  (tabularium-registry--open-at-point-and #'tabularium-view))

(defun tabularium-registry-dired-at-point ()
  "Visit the directory of the database at point in Dired, in a new window.
The other window is selected with point on the database file, so
its sidecar files (the schema, any WAL/SHM) are visible alongside
it."
  (interactive)
  (if-let* ((db-name (tabularium-registry--name-at-point)))
      (let* ((row (tabularium--registry-find-database db-name))
             (db-file (plist-get row :file)))
        (unless db-file
          (user-error "No file recorded for `%s'" db-name))
        (let ((expanded (expand-file-name db-file)))
          (unless (file-exists-p (file-name-directory expanded))
            (user-error "Directory does not exist: %s"
                        (file-name-directory expanded)))
          ;; `dired-jump' in the other window puts point on the file
          ;; itself when the file exists, otherwise just opens the dir.
          (if (file-exists-p expanded)
              (dired-jump-other-window expanded)
            (dired-other-window (file-name-directory expanded)))))
    (user-error "No database at point")))

(defun tabularium-registry-edit-schema-at-point ()
  "Edit the schema file for the database at point."
  (interactive)
  (if-let* ((db-name (tabularium-registry--name-at-point)))
      (let* ((row (tabularium--registry-find-database db-name))
             (db-file (plist-get row :file))
             (schema-file (and db-file (tabularium--registry-schema-file-for-db db-file))))
        (if (and schema-file (file-exists-p schema-file))
            (find-file schema-file)
          (user-error "Schema file not found for %s" db-name)))
    (user-error "No database at point")))

(defun tabularium-registry-describe-at-point ()
  "Show `tabularium-database-describe' for the database at point.
Describes the database without opening a connection---the schema
file and file metadata are read from disk.  The row count is
shown only if the database happens to already be open; otherwise
it appears as a dash.  This makes it a quick, side-effect-free way
to profile a database straight from the registry listing."
  (interactive)
  (let ((name (tabularium-registry--name-at-point)))
    (unless name
      (user-error "No database at point"))
    (tabularium-database-describe name)))

;;; ** 5.4 Batch Operations

(defun tabularium-registry--do-rename (names)
  "Rename each database in NAMES, prompting for each new name.
NAMES is a list of database names.  An empty response or a name
identical to the current one skips that database.  Per-database
errors are caught and reported so one failure does not abort the
rest.  Iterates a snapshot copy since `tabularium-database-rename'
mutates the registry as it runs.

Returns non-nil when a database was renamed."
  (let ((renamed nil))
    (dolist (name (copy-sequence names))
      (let ((new-name (read-string (tabularium--prompt "Rename `%s' to [empty to skip]: " name)
                                   name)))
        (unless (or (string-empty-p new-name) (equal new-name name))
          (condition-case err
              (progn (tabularium-database-rename name new-name)
                     (setq renamed t))
            (error (message "Skipped `%s': %s"
                            (tabularium--database-label-of name)
                            (error-message-string err)))))))
    renamed))

(defun tabularium--unique-database-label (name)
  "Return NAME, or NAME<2> and upward where a registered database bears it.
Numbered as a label is: a database name may hold spaces."
  (tabularium--registry-ensure-loaded)
  (let* ((shown (delq nil (mapcar (lambda (row)
                                    (and (plist-get row :file)
                                         (tabularium-database-label (plist-get row :file))))
                                  tabularium--registry-list)))
         (base (if (string-match "\\`\\(.*\\)<\\([0-9]+\\)>\\'" name)
                   (match-string 1 name)
                 name)))
    (if (not (member name shown))
        name
      (let ((n 2))
        (while (member (format "%s<%d>" base n) shown)
          (setq n (1+ n)))
        (format "%s<%d>" base n)))))

(defun tabularium-registry--copy-database-rows (from to)
  "Copy the rows of every table of database FROM into database TO.
TO holds the same tables under the same names, as
`tabularium-database-create-from-schema-file' makes them.  Foreign keys are
checked once every row is in, so the tables may be copied in any
order."
  (let ((plain (cl-remove-if #'tabularium-derived-p
                             (tabularium--registry-schemata-for-file to))))
    (when plain
      (tabularium--in-schema (car plain)
        (tabularium--ensure-db)
        (tabularium-db-execute
         tabularium--db
         (format "ATTACH DATABASE %s AS tabularium_source"
                 (tabularium-db-sql-quote (expand-file-name from)))
         nil)
        (unwind-protect
            (condition-case err
                (tabularium-db-with-transaction tabularium--db
                  (tabularium-db-execute tabularium--db
                                         "PRAGMA defer_foreign_keys = ON" nil)
                  (dolist (n plain)
                    (let* ((plist (tabularium--get-schema n))
                           (table (tabularium-schema-table plist))
                           (cols (tabularium-db-sql-names
                                  (mapcar (lambda (c) (plist-get c :name))
                                          (cl-remove-if #'tabularium--computed-column-p
                                                        (plist-get plist :columns))))))
                      (tabularium-db-execute
                       tabularium--db
                       (format "INSERT INTO %s (%s) SELECT %s FROM tabularium_source.%s"
                               (tabularium-db-sql-name table) cols cols
                               (tabularium-db-sql-name table))
                       nil))))
              (error
               (user-error "The copy is made, but its rows were not copied: %s"
                           (error-message-string err))))
          (tabularium-db-execute tabularium--db
                                 "DETACH DATABASE tabularium_source" nil))))))

(defun tabularium-registry--copy-database-as-text (from to)
  "Make database TO a copy of database FROM, as plain text tables.
Every table, join, and pivot of FROM becomes a table of TO holding what
it shows, as `tabularium--text-copy' makes it: its key numbered on
where taken, its label without the mark of a join or pivot.  TO is
given a schema file and FROM's table order.  Returns the keys, in
order."
  (tabularium--registry-ensure-loaded)
  (let* ((all (tabularium--registry-schemata-for-file from))
         (order (seq-filter (lambda (n) (member n all))
                            (tabularium--declared-table-order from)))
         (names (append order (seq-remove (lambda (n) (member n order)) all)))
         (taken (lambda (c)
                  (or (assoc c tabularium-schemata)
                      (cl-some (lambda (r) (equal (plist-get r :name) c))
                               tabularium--registry-list))))
         (keys '()))
    (dolist (n names)
      (let* ((copy (tabularium--text-copy n))
             (key (tabularium--next-free-name
                   (replace-regexp-in-string "\\`\\(?:pivot\\|join_[il]\\)_" "" n)
                   taken))
             (label (tabularium--unique-label
                     (replace-regexp-in-string
                      "\\`\\[[JP]] " "" (tabularium-table-label n))
                     to)))
        (tabularium--make-text-table key label copy to)
        (push key keys)))
    (setq keys (nreverse keys))
    (when keys
      (apply #'tabularium-define-table-order keys)
      (tabularium--save-schema-to-file (car keys)))
    keys))

(defun tabularium-registry--do-duplicate (names &optional text-only)
  "Duplicate each database in NAMES, asking each copy's name.
With TEXT-ONLY, each copy holds the data alone, as text, as
`tabularium-registry--copy-database-as-text' makes it; otherwise the copy is
the database's scaffold, and its rows follow if wanted.
NAMES are registry names.  An empty answer skips that database; one
with no schema file is skipped with a message; an error in one does
not stop the others.

Each copy is a database of its own, as
`tabularium-database-create-from-schema-file' makes it: a schema file
of its own beside a database file of its own, its tables keyed on from
the original's (`cases_2'), and the original left as it was.  The name
offered is the original's, numbered as a label is (`Case log (2)'),
and the file is named after it, in the original's directory unless
another was chosen.

Returns non-nil when a copy was made."
  (let* ((made nil)
         (custom-dir
          (when (and names
                     (y-or-n-p
                      "Place the duplicates in a custom directory? "))
            (file-name-as-directory
             (expand-file-name
              (read-directory-name "Directory for the duplicates: "))))))
    (dolist (name (copy-sequence names))
      (condition-case err
          (let* ((row (tabularium--registry-find-database name))
                 (source-schema (and row (plist-get row :schema-file)))
                 (source-db (and row (plist-get row :file))))
            (if (not source-schema)
                (message "Skipped `%s': no schema file"
                         (tabularium--database-label-of name))
              (let* ((shown (if source-db (tabularium-database-label source-db) name))
                     (new-shown (string-trim
                                 (read-string (tabularium--prompt
                                               (if text-only
                                                   "Copy the data of `%s' as [empty to skip]: "
                                                 "Duplicate `%s' as [empty to skip]: ")
                                               shown)
                                              (tabularium--unique-database-label shown)))))
                (unless (string-empty-p new-shown)
                  ;; The key the copy's first table takes: the original's,
                  ;; numbered on.  Read from the schema file, as the copy
                  ;; will read it, so the two agree on which table is first.
                  (tabularium--registry-load-schema-file (expand-file-name source-schema))
                  (let* ((primary (or (and source-db
                                           (car (tabularium--declared-table-order source-db)))
                                      name))
                         (key (tabularium--next-free-name
                               primary
                               (lambda (c)
                                 (or (assoc c tabularium-schemata)
                                     (cl-some (lambda (r) (equal (plist-get r :name) c))
                                              tabularium--registry-list)))))
                         (dir (or custom-dir
                                  (and source-db
                                       (file-name-directory (expand-file-name source-db)))
                                  (expand-file-name "~/")))
                         (slug (let ((sl (tabularium--wizard-filename-slug new-shown)))
                                 (if (string-empty-p sl) "database" sl)))
                         (db-file (expand-file-name
                                   (concat (tabularium--next-free-name
                                            slug
                                            (lambda (c)
                                              (file-exists-p
                                               (expand-file-name (concat c ".db") dir))))
                                           ".db")
                                   dir)))
                    (if text-only
                        (let ((keys (tabularium-registry--copy-database-as-text
                                     source-db db-file)))
                          (tabularium--registry-add
                           (list :name (car keys) :file db-file
                                 :schema-file (tabularium--import-schema-file-default db-file)
                                 :last-used (float-time))))
                      (tabularium-database-create-from-schema-file
                       (expand-file-name source-schema) key db-file)
                      (when (y-or-n-p (format-message "Copy the rows of `%s' as well? "
                                                      shown))
                        (tabularium-registry--copy-database-rows source-db db-file)))
                    ;; Shown by the name asked for, not by its first key.
                    (tabularium--record-database-label db-file new-shown)
                    (setq made t))))))
        (error (message "Skipped `%s': %s"
                        (tabularium--database-label-of name)
                        (error-message-string err)))))
    made))

(defun tabularium-registry--do-delete (names)
  "Delete each database in NAMES from the registry after one confirmation.
The database files are left on disk; this removes only the registry's
record of them.  NAMES is a list of database names.  Per-database
errors are caught."
  (let ((count (length names)))
    (when (y-or-n-p
           (if (= count 1)
               (tabularium--prompt
                "The files are kept on disk.  Delete `%s' from the registry? "
                (tabularium--database-label-of (car names)))
             (format "The files are kept on disk.  Delete %d database%s from the registry? "
                     count (if (= 1 count) "" "s"))))
      (dolist (name (copy-sequence names))
        (condition-case err
            (progn
              ;; Every schema on that file: forgetting a database is
              ;; forgetting all of it.
              (let* ((row (tabularium--registry-find-database name))
                     (file (and row (plist-get row :file))))
                (dolist (n (if file
                               (tabularium--registry-schemata-for-file file)
                             (list name)))
                  (tabularium--registry-remove n)
                  (setq tabularium-schemata
                        (assoc-delete-all n tabularium-schemata)))
                (when file
                  (dolist (e (cl-remove-if-not
                              (lambda (e)
                                (and (plist-get e :file)
                                     (equal (expand-file-name (plist-get e :file))
                                            (expand-file-name file))))
                              (copy-sequence tabularium--registry-list)))
                    (tabularium--registry-remove (plist-get e :name)))))
              (tabularium--registry-remove name)
              (setq tabularium-schemata
                    (assoc-delete-all name tabularium-schemata))
              (when (equal tabularium--open-table name)
                (setq tabularium--open-table nil
                      tabularium--db nil)))
          (error (message "Skipped `%s': %s"
                          (tabularium--database-label-of name)
                          (error-message-string err)))))
      (message "Deleted %d database%s" count (if (= 1 count) "" "s"))
      t)))

(defun tabularium-registry--do-expunge (names)
  "Expunge each database in NAMES after one confirmation.
The database file, schema file, and SQLite WAL/SHM/journal
sidecars are PERMANENTLY DELETED.  NAMES is a list of database
names.  Per-database errors are caught."
  (let ((count (length names)))
    (when (yes-or-no-p
           (if (= count 1)
               (tabularium--prompt
                "The database and schema files will be permanently deleted.  Expunge `%s'? "
                (tabularium--database-label-of (car names)))
             (format
              "The database and schema files will be permanently deleted.  Expunge %d database%s? "
              count (if (= 1 count) "" "s"))))
      (let ((deleted 0))
        (dolist (name (copy-sequence names))
          (condition-case err
              (let* ((row (tabularium--registry-find-database name))
                     (db-file (and row (plist-get row :file)))
                     (db-path (and db-file (expand-file-name db-file)))
                     (schema-file
                      (and db-path
                           (tabularium--registry-schema-file-for-db db-path)))
                     (files (delq nil
                                  (list
                                   (and db-path (file-exists-p db-path)
                                        db-path)
                                   (and schema-file
                                        (file-exists-p schema-file)
                                        schema-file)
                                   (and db-path
                                        (file-exists-p (concat db-path "-wal"))
                                        (concat db-path "-wal"))
                                   (and db-path
                                        (file-exists-p (concat db-path "-shm"))
                                        (concat db-path "-shm"))
                                   (and db-path
                                        (file-exists-p
                                         (concat db-path "-journal"))
                                        (concat db-path "-journal"))))))
                (when (equal tabularium--open-table name)
                  (tabularium-database-close))
                ;; Every connection on that file, not only the current
                ;; schema's: a handle held by another table keeps the
                ;; deleted file alive.
                (dolist (n (tabularium--registry-schemata-for-file db-path))
                  (ignore-errors (tabularium-db-close-connection n)))
                (ignore-errors (tabularium-db-close-connection name))
                (dolist (f files)
                  (delete-file f)
                  (cl-incf deleted))
                ;; Every schema on that file, not only the one named:
                ;; a database is deleted as one thing, all its tables
                ;; with it.
                (dolist (n (tabularium--registry-schemata-for-file db-path))
                  (tabularium--registry-remove n)
                  (setq tabularium-schemata
                        (assoc-delete-all n tabularium-schemata)))
                (dolist (e (cl-remove-if-not
                            (lambda (e)
                              (and db-path (plist-get e :file)
                                   (equal (expand-file-name (plist-get e :file))
                                          db-path)))
                            (copy-sequence tabularium--registry-list)))
                  (tabularium--registry-remove (plist-get e :name)))
                (tabularium--registry-remove name)
                (setq tabularium-schemata
                      (assoc-delete-all name tabularium-schemata)))
            (error (message "Skipped `%s': %s"
                            (tabularium--database-label-of name)
                            (error-message-string err)))))
        (message "Expunged %d database%s; %d file%s deleted"
                 count (if (= 1 count) "" "s") deleted (if (= 1 deleted) "" "s"))
        t))))

(defun tabularium-registry-rename-at-point ()
  "Rename databases from the registry.
Acts on the marked databases if any are marked, otherwise on the
database at point---the marked-or-at-point paradigm used by
`view-mode' row operations.  Each database is renamed via
`tabularium-database-rename' with its own interactive prompt for
the new name.  Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    ;; Marks are cleared only when something was done: a declined
    ;; confirmation leaves them.
    (when (tabularium-registry--do-rename names)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-registry-duplicate-at-point ()
  "Duplicate database schemata from the registry as new empty databases.
Acts on the marked databases if any are marked, otherwise on the
database at point.  Each duplicate delegates to
`tabularium-database-create-from-schema-file'---a \"Save As\" for
schemata that keeps the column definitions, saved views, conditional
formatting, default sort, and backend choice but starts with no
rows.  Each copy's name is asked for, offered numbered as a label is;
its file is named after it, and its tables are keyed on from the
original's, so the original keeps its tables and its registry row.
Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    ;; Marks are cleared only when something was done: a declined
    ;; confirmation leaves them.
    (when (tabularium-registry--do-duplicate names)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-registry-duplicate-data-at-point ()
  "Copy the marked databases, or the one at point, as plain text tables.
Each copy is a new database with a table for every table, join, and
pivot of the original, holding what it shows as text, with no foreign keys,
formulae, types, or constraints.  Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    (when (tabularium-registry--do-duplicate names t)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-registry-delete-at-point ()
  "Delete databases from the registry (files are not deleted).
Acts on the marked databases if any are marked, otherwise on the
database at point.  A single confirmation covers the whole set.
Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    ;; Marks are cleared only when something was done: a declined
    ;; confirmation leaves them.
    (when (tabularium-registry--do-delete names)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-registry-expunge-at-point ()
  "Expunge databases from the registry, deleting their files.
Acts on the marked databases if any are marked, otherwise on the
database at point.  The database file, schema file, and SQLite
WAL/SHM/journal sidecars are PERMANENTLY DELETED.  A single
confirmation covers the whole set.  Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    ;; Marks are cleared only when something was done: a declined
    ;; confirmation leaves them.
    (when (tabularium-registry--do-expunge names)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

(defun tabularium-registry--do-export (names)
  "Export each database in NAMES, prompting per database for format and file.
NAMES is a list of database names.  Each database is opened just
long enough to run `tabularium-export'; a database that was not
already open is closed again afterward, and the previously-current
database (if any) is reopened so the registry export leaves no
database unexpectedly open.  Per-database errors are caught.

Returns non-nil when a database was exported."
  (let ((prior tabularium--open-table)
        (exported nil))
    (dolist (name (copy-sequence names))
      (condition-case err
          (let ((was-open (equal tabularium--open-table name)))
            (unless was-open
              (tabularium-database-open name))
            (unwind-protect
                (progn (call-interactively #'tabularium-export)
                       (setq exported t))
              (unless was-open
                (tabularium-database-close))))
        (error (message "Skipped `%s': %s"
                        (tabularium--database-label-of name)
                        (error-message-string err)))))
    ;; Restore whatever database was current before the batch.
    (when (and prior (not (equal tabularium--open-table prior)))
      (condition-case nil
          (tabularium-database-open prior)
        (error nil)))
    exported))

(defun tabularium-registry-export-at-point ()
  "Export databases from the registry.
Acts on the marked databases if any are marked, otherwise on the
database at point---the marked-or-at-point paradigm used by
`view-mode' row operations.  Each database is opened just long
enough to run `tabularium-export' (which prompts for format and
output file), then closed again if it was not already open.
Marks are cleared once something is done."
  (interactive)
  (let ((names (tabularium-registry--targets)))
    ;; Marks are cleared only when something was done: a declined
    ;; confirmation leaves them.
    (when (tabularium-registry--do-export names)
      (setq tabularium-registry--marked-names nil))
    (tabularium--registry-refresh-if-visible)))

;;; ** 5.5 Marking

(defun tabularium-registry--advance-after-mark (first last)
  "Move to the next line within FIRST..LAST, stopping at LAST.

Deliberately different from `tabularium--list-step': navigating a list
wraps, because a list is read round and round, but marking down a list
is a single pass.  Jumping back to the top after the last row loses
the user's place in the middle of a selection."
  (when (< (line-number-at-pos) last)
    (tabularium--list-step 1 first last)))

(defun tabularium-registry-mark ()
  "Mark the database at point and move to the next row.
Marked databases are acted on together by
`tabularium-registry-action'."
  (interactive)
  (let ((name (tabularium-registry--name-at-point)))
    (unless name
      (user-error "No database at point"))
    (cl-pushnew name tabularium-registry--marked-names :test #'equal)
    (tabularium--registry-refresh-if-visible)
    (tabularium-registry--advance-after-mark (or tabularium-registry--first-line 5) (or tabularium-registry--last-line 5))))

(defun tabularium-registry-unmark ()
  "Unmark the database at point and move to the next row."
  (interactive)
  (let ((name (tabularium-registry--name-at-point)))
    (unless name
      (user-error "No database at point"))
    (setq tabularium-registry--marked-names
          (delete name tabularium-registry--marked-names))
    (tabularium--registry-refresh-if-visible)
    (tabularium-registry--advance-after-mark (or tabularium-registry--first-line 5) (or tabularium-registry--last-line 5))))

(defun tabularium-registry-unmark-all ()
  "Clear every mark in the registry buffer."
  (interactive)
  (setq tabularium-registry--marked-names nil)
  (tabularium--registry-refresh-if-visible)
  (message "Cleared all marks"))

(defun tabularium-registry-toggle-marks ()
  "Invert the mark of every database of the registry."
  (interactive)
  (let ((all (mapcar (lambda (e) (plist-get e :name))
                     (tabularium-registry--all-databases))))
    (setq tabularium-registry--marked-names
          (cl-remove-if (lambda (n)
                          (member n tabularium-registry--marked-names))
                        all))
    (tabularium--registry-refresh-if-visible)
    (let ((n (length tabularium-registry--marked-names)))
      (message "%d database%s now marked" n (if (= 1 n) "" "s")))))

(defun tabularium-registry--targets ()
  "Return the database names a registry action should operate on.
Follows the marked-or-at-point paradigm the row operations of the
view use: if any databases are marked, return the marked set
\(stale marks pruned); otherwise return a single-element list with
the database at point.  Signals a `user-error' if neither is
available.

The return value is always a fresh list safe to iterate even
while the registry mutates underneath \(callers still snapshot
with `copy-sequence' when the loop body renames or deletes)."
  (let* ((known (mapcar (lambda (e) (plist-get e :name))
                        (tabularium-registry--all-databases)))
         (live (cl-remove-if-not (lambda (n) (member n known))
                                 tabularium-registry--marked-names)))
    (setq tabularium-registry--marked-names live)
    (or (copy-sequence live)
        (when-let* ((at-point (tabularium-registry--name-at-point)))
          (list at-point))
        (user-error "No database marked or at point"))))

(defun tabularium-registry-action ()
  "Run a chosen batch operation on the marked databases or the one at point.
Prompts for the action---rename, duplicate, delete (forget), or
expunge---then applies it via the same workers the dedicated keys
use.  Acts on the marked set if any databases are marked, else on
the database at point.  This is the menu-driven entry point;
`tabularium-registry-rename-at-point', `tabularium-registry-duplicate-at-point',
`tabularium-registry-delete-at-point', and
`tabularium-registry-expunge-at-point' run the actions one by one.
Marks are cleared once something is done."
  (interactive)
  (let* ((names (tabularium-registry--targets))
         (count (length names))
         ;; Capitalized, as every prompt offering actions is; prompts
         ;; offering values are lowercase.  Downcased before
         ;; interning, for the dispatch below.
         (action (intern
                  (downcase
                   (completing-read
                    (format "Action on %d database%s: "
                            count (if (= 1 count) "" "s"))
                    '("Rename" "Duplicate" "Delete" "Expunge")
                    nil t)))))
    (pcase action
      ('rename (tabularium-registry--do-rename names))
      ('duplicate (tabularium-registry--do-duplicate names))
      ('delete (tabularium-registry--do-delete names))
      ('expunge (tabularium-registry--do-expunge names)))
    (setq tabularium-registry--marked-names nil)
    (tabularium--registry-refresh-if-visible)))

;;; * 6 Opening and Closing Databases

(defvar tabularium-registry--switching nil
  "Non-nil while moving between tables of one database.
`tabularium-database-close' stays quiet then: the switch message names the table
now open, and a close line for every step buried it.")

(defun tabularium--unload-database (file)
  "Unload the schemata of database FILE, closing it if it is open.
They are read again from its schema file when it is next opened, as in
a fresh session, and until then the names are free for another
database: a schema is known by its name across every database.  Only
what is loaded is unloaded; the database file and its schema file are
left as they are, and so is its row in the registry, which forgetting
the database removes.  Returns the names unloaded."
  (let* ((names (tabularium--registry-schemata-for-file file))
         ;; The files that declared them, read before they are
         ;; forgotten: it is files, not names, that the list of loaded
         ;; schema files holds.
         (sources (cons (tabularium--registry-schema-file-for-db file)
                        (mapcan (lambda (n)
                                  (copy-sequence
                                   (gethash n tabularium--schema-source-files)))
                                names))))
    (when (member tabularium--open-table names)
      (tabularium-database-close))
    (dolist (n names)
      (let ((buf (tabularium--view-buffer n)))
        (when buf (kill-buffer buf)))
      (ignore-errors (tabularium-db-close-connection n))
      (remhash n tabularium--undo-ring)
      (remhash n tabularium--redo-ring)
      (remhash n tabularium--schema-source-files))
    (tabularium--discard-views file)
    (setq tabularium-schemata
          (cl-remove-if (lambda (e) (member (car e) names)) tabularium-schemata))
    (setq tabularium-table-order
          (cl-remove-if (lambda (e) (tabularium--same-file-p (car e) file))
                        tabularium-table-order))
    ;; Left listed, the schema file would count as loaded, and not be read
    ;; again on the next open.
    (setq tabularium--registry-loaded-schemata
          (cl-remove-if (lambda (f)
                          (cl-some (lambda (s) (tabularium--same-file-p f s)) sources))
                        tabularium--registry-loaded-schemata))
    (tabularium--invalidate-cache)
    names))

;;;###autoload (autoload 'tabularium-database-close "tabularium" nil t)
(defun tabularium-database-close (&optional forget)
  "Close the current database.
Its connection is released, whichever of its tables hold it, and the
view buffers of its tables are discarded, so re-opening it starts from
the schema's default views rather than the views that were active when
it was closed.  Stepping to another table of the database closes this
one table only, and then its view is kept, for when it is opened again.

With FORGET, as when called as a command, its schemata are forgotten
too, and read again from its schema file when it is next opened: the
same schema file can then be imported into another database without
starting Emacs again."
  (interactive (list t))
  (when tabularium--open-table
    (let* ((name tabularium--open-table)
           (file (plist-get (tabularium--get-schema name) :file))
           ;; What is closed is the database, so it is the database that
           ;; is named, and named before its schemata are forgotten.
           (label (or (and file (ignore-errors (tabularium-database-label file)))
                      (tabularium-table-label name))))
      ;; The database as a whole, unless stepping to another of its
      ;; tables: a table of it still holding the connection kept the
      ;; file open, with its journal, after it was reported closed.
      (if tabularium-registry--switching
          (tabularium-db-close-connection name)
        (tabularium-db-close-connections-of name))
      (setq tabularium--db nil)
      (setq tabularium--open-table nil)
      (tabularium--invalidate-cache)
      ;; Discard the view buffer so its sort/filter/hidden state does
      ;; not survive a close → reopen; a live buffer would otherwise be
      ;; reused by `tabularium-view'.
      (when-let* ((buf (tabularium--view-buffer name)))
        ;; Kept for a step to another table of the database, so that
        ;; coming back finds it as it was left.
        (when tabularium-registry--switching
          (with-current-buffer buf (tabularium--view-remember)))
        (kill-buffer buf))
      ;; Kept only while the database stays open.  The views of its
      ;; other tables go too, since a view reconnects when refreshed.
      (unless (or tabularium-registry--switching (null file))
        (dolist (n (tabularium--registry-schemata-for-file file))
          (when-let* ((other (tabularium--view-buffer n)))
            (kill-buffer other)))
        (tabularium--discard-views file))
      (tabularium--registry-refresh-if-visible)
      ;; Quiet while stepping between tables, where the switch message
      ;; says which table is open.
      (unless tabularium-registry--switching
        (message "Closed `%s'" label))
      (when (and forget file)
        (tabularium--unload-database file)))))

;;;###autoload (autoload 'tabularium-database-close-all "tabularium" nil t)
(defun tabularium-database-close-all ()
  "Close every open database.
Each as `tabularium-database-close' closes one: its connection is released, the
view buffers of its tables are discarded, and its schemata are
forgotten until it is opened again.  A database with a view buffer
open counts as open, since the view reconnects when it is refreshed."
  (interactive)
  (let ((names '())
        (files '())
        (others '()))
    ;; The databases open: those holding a connection, and those shown.
    (maphash (lambda (name _key) (push name names)) tabularium--db-key-holders)
    (dolist (buf (buffer-list))
      (when (eq (buffer-local-value 'major-mode buf) 'tabularium-view-mode)
        (when-let* ((name (buffer-local-value 'tabularium--buffer-table buf)))
          (push name names))))
    (dolist (name (delete-dups names))
      (let ((file (plist-get (ignore-errors (tabularium--get-schema name)) :file)))
        (cond ((null file) (push name others))
              ((cl-some (lambda (f) (tabularium--same-file-p f file)) files))
              (t (push file files)))))
    (let ((count (max (+ (length files) (length others))
                      (hash-table-count tabularium--db-connections)))
          (only (or (car files) (car others))))
      (if (zerop count)
          (message "No database is open")
        (let ((label (and (= count 1) only
                          (or (and (car files)
                                   (ignore-errors (tabularium-database-label (car files))))
                              (tabularium-table-label only)))))
          (dolist (file files)
            (tabularium--unload-database file))
          ;; A database known by no file, as a server's is.
          (dolist (name others)
            (when-let* ((buf (tabularium--view-buffer name)))
              (kill-buffer buf))
            (tabularium-db-close-connection name))
          ;; And any connection no schema accounts for.
          (tabularium-db-close-all-connections)
          (setq tabularium--db nil)
          (setq tabularium--open-table nil)
          (tabularium--invalidate-cache)
          (tabularium--registry-refresh-if-visible)
          (if label
              (message "Closed `%s'" label)
            (message "Closed %d databases" count)))))))

(defun tabularium-registry--schema-load-failed (db-file)
  "Report why DB-FILE has no schema, and offer a way forward.

Three cases, and they want different answers.  The file has an error
in it: say so, name it, and offer to open it---the user wants to fix
line 12, not create a database.  The file is somewhere else: offer to
locate it.  There is no file at all: say that plainly.

Returns having either loaded a schema or told the user what to do."
  (let* ((expected (tabularium--registry-schema-file-for-db db-file))
         (failure tabularium--registry-last-schema-error)
         (broken (and failure (equal (car failure) expected))))
    (cond
     (broken
      (setq tabularium--registry-last-schema-error nil)
      (if (y-or-n-p
           (format "Schema %s has an error (%s).  Open it? "
                   (file-name-nondirectory expected) (cdr failure)))
          (progn (find-file expected)
                 (user-error "Fix the schema, then reopen with `%s'"
                             'tabularium-database-open))
        (user-error "Schema %s has an error: %s"
                    (abbreviate-file-name expected) (cdr failure))))
     ((not (file-exists-p expected))
      ;; The menu the import uses, so that one situation offers one
      ;; set of options, `Auto-generate' and `Wizard' among them.
      (tabularium-registry--register-resolve-missing-schema db-file expected))
     (t
      (user-error "Schema %s defines no database at %s"
                  (abbreviate-file-name expected)
                  (abbreviate-file-name db-file))))))

;;;###autoload (autoload 'tabularium-database-open "tabularium" nil t)
(defun tabularium-database-open (name)
  "Open database NAME, loading its schema file if present.
NAME is a table of a loaded schema, which opens the database that
schema names, whatever the registry lists under the same name; the
name a database is registered under; or the file of a registered
database."
  (interactive
   ;; By name, a database opens where its order begins; called with a
   ;; table, it opens that one.
   (list (tabularium--registry-read-database "Open database")))
  (tabularium--registry-ensure-loaded)
  ;; A name that is no table of a loaded schema is a database's registry
  ;; name, which need not be a table of its schema at all: it opens where
  ;; the database's order begins, as when it is chosen at the prompt.
  (unless (assoc name tabularium-schemata)
    (setq name (tabularium--registry-table-to-open name)))
  ;; Find the row by the file of a loaded table's schema: a name is
  ;; known across every database, and the registry may list another
  ;; under it.
  (let* ((row (tabularium-registry--row-to-open name))
         ;; Whether this is a step between tables of one database or a
         ;; move to another, worked out before anything changes.
         (same-database
          (let ((was (ignore-errors (tabularium--database-file)))
                (will (plist-get (tabularium--get-schema name) :file)))
            (and was will
                 (ignore-errors
                   (equal (file-truename (expand-file-name was))
                          (file-truename (expand-file-name will)))))))
         ;; Bound, not set, so that the flag ends with the step that wants
         ;; it.
         (tabularium-registry--switching same-database))
    (unless row
      (when-let* ((schema (assoc name tabularium-schemata)))
        (setq row (list :name name
                        :file (plist-get (cdr schema) :file)))))
    (unless row
      (user-error "Database `%s' not found.  Use `tabularium-database-create' to create one" name))
    ;; If the file has moved, offer to relocate it: SQLite would
    ;; create an empty database at the stale path.  A database being
    ;; created is absent by right.
    (when-let* ((recorded (and (not tabularium--creating-database)
                               (plist-get row :file))))
      (unless (file-exists-p recorded)
        (if (not (tabularium-registry--row-to-open name))
            ;; A schema declared in a file but never opened has no
            ;; database yet, and nothing has moved: create it, which
            ;; is what opening a declared schema means.
            (progn
              (unless (y-or-n-p
                       (tabularium--prompt "Create database `%s' at %s? "
                                           name (abbreviate-file-name recorded)))
                (user-error "Canceled"))
              (make-directory (file-name-directory (expand-file-name recorded)) t))
          (let ((resolved (tabularium-registry--resolve-missing-database name recorded)))
            (unless resolved
              (user-error "Database `%s' not opened" name))
            (setq row (tabularium-registry--row-to-open name))))))
    (let* ((db-file (plist-get row :file))
           ;; The table opened: the name asked for when it is a table,
           ;; else the configured default, the head of the configured
           ;; order, or the first declared.
           (wanted (if (assoc name tabularium-schemata)
                       name
                     (or (tabularium-default-table-for db-file) name)))
           (schema-name (tabularium--registry-ensure-schema-loaded
                         db-file wanted)))
      (unless schema-name
        (tabularium-registry--schema-load-failed db-file)
        (setq schema-name (tabularium--registry-ensure-schema-loaded db-file))
        (unless schema-name
          (user-error "No schema loaded for %s" (abbreviate-file-name db-file))))
      ;; Ask before closing the open connection, unless the caller has
      ;; asked already or the step is to another table of the same
      ;; database.
      (when (and tabularium--open-table
                 (not (equal schema-name tabularium--open-table)))
        (unless (or tabularium--switch-confirmed
                    same-database
                    (y-or-n-p
                     (tabularium--prompt "Close `%s' and open `%s'? "
                                         (tabularium--database-label-of
                                          tabularium--open-table)
                                         (tabularium--database-label-of schema-name))))
          (user-error "Canceled"))
        (tabularium-database-close))
      (setq tabularium--open-table schema-name)
      ;; `tabularium--current-table' prefers the buffer-local name
      ;; over the global one, so a stale local name would reach
      ;; another database.
      (kill-local-variable 'tabularium--buffer-table)
      (tabularium--ensure-db)
      (when tabularium-registry-auto-register-on-open
        (tabularium--registry-add
         (list :name schema-name
               :file db-file
               :schema-file (tabularium--registry-schema-file-for-db db-file)
               :last-used (float-time))))
      ;; The database line only when the database changes, not at every
      ;; step between its tables.
      (if same-database
          (message "Switched to table `%s'"
                   (tabularium-table-label schema-name))
        (message "Opened `%s' (%s)"
                 (tabularium-database-label db-file nil schema-name)
                 (abbreviate-file-name db-file)))
      ;; Re-render the registry (if open) so the just-opened row is
      ;; bumped to the top and selected before the user returns to it.
      (tabularium-registry--refresh-to-db schema-name))))

;;;###autoload (autoload 'tabularium-database-switch "tabularium" nil t)
(defun tabularium-database-switch ()
  "Open another database, chosen among those of the registry."
  (interactive)
  (let ((name (tabularium--registry-completion-key
               (completing-read "Switch to database: "
                                (tabularium--registry-completion-table)
                                nil t))))
    (tabularium-database-open name)))

;;; * 7 Provide

(provide 'tabularium-registry)

;;; tabularium-registry.el ends here
