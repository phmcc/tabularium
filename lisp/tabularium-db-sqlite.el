;;; tabularium-db-sqlite.el --- SQLite backend for Tabularium  -*- lexical-binding: t; -*-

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

;; The SQLite backend of Tabularium, through the SQLite support built
;; into Emacs 29 and later.  It is the default backend.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'eieio)
(require 'subr-x)
(require 'tabularium-db)

;;; * 1 Options and Class

(defcustom tabularium-db-sqlite-wal-mode nil
  "Whether SQLite databases keep a write-ahead log.
Nil keeps SQLite's rollback journal: every change is written into the
database file as it is saved, so the file alone holds the database at
every moment, and may be copied or synchronized between machines at
any time it is not being written.  Non-nil keeps recent changes in a
log beside the file, the `-wal' and `-shm' files, until they are
folded back into it; the file alone is then not the database while it
is open.  The log permits a reader and a writer at once, which one
Emacs does not need, and it does not work on a network file system.

The mode is set as each database is opened, and a database in the
other mode is converted then, when no other program has it open."
  :type 'boolean
  :group 'tabularium)

(defcustom tabularium-db-sqlite-checkpoint-on-close t
  "Whether to fold the write-ahead log into its file as a database closes.
With `tabularium-db-sqlite-wal-mode', so that the closed file alone
holds every change; without it there is no log to fold."
  :type 'boolean
  :group 'tabularium)

(defclass tabularium-db-sqlite (tabularium-db-backend)
  ((name :initform "SQLite")
   (file :initarg :file :initform nil :type (or null string)))
  "SQLite backend using Emacs 29+ built-in sqlite.el.")

;;; * 2 Methods

(cl-defmethod tabularium-db-fk-enable ((_backend tabularium-db-sqlite) conn)
  "Issue the SQLite foreign-key pragma on CONN."
  (when tabularium-db-foreign-keys
    (ignore-errors (sqlite-execute conn "PRAGMA foreign_keys = ON"))))

(cl-defmethod tabularium-db-relation-writable-p ((_backend tabularium-db-sqlite) conn name)
  "Return non-nil when NAME is a table rather than a view on CONN."
  (let ((type (ignore-errors
                (caar (sqlite-select
                       conn "SELECT type FROM sqlite_master WHERE name = ?"
                       (list name))))))
    ;; Unknown relations are treated as writable: the table may not have
    ;; been created yet, and refusing to write to it would prevent it
    ;; ever being created.
    (or (null type) (equal type "table"))))

(cl-defmethod tabularium-db-connect ((backend tabularium-db-sqlite) config)
  "Connect BACKEND to the SQLite database specified by :file in CONFIG."
  (unless (and (fboundp 'sqlite-available-p) (sqlite-available-p))
    (user-error "Tabularium requires Emacs compiled with SQLite support (--with-sqlite3)"))
  (let* ((file (expand-file-name (plist-get config :file)))
         (dir (file-name-directory file)))
    (unless (file-exists-p dir)
      (make-directory dir t))
    (let ((conn (sqlite-open file)))
      (unless conn
        (error "Failed to open SQLite database: %s" file))
      (oset backend file file)
      (oset backend connection conn)
      ;; The mode is kept in the file, so one opened in the other mode
      ;; is converted here.  Away from the log, the conversion waits
      ;; for no other program to hold the file.
      (ignore-errors
        (sqlite-select conn (if tabularium-db-sqlite-wal-mode
                                "PRAGMA journal_mode=WAL"
                              "PRAGMA journal_mode=DELETE")))
      (sqlite-execute conn "PRAGMA busy_timeout=5000")
      (tabularium-db-fk-enable backend conn)
      backend)))

(cl-defmethod tabularium-db-disconnect ((backend tabularium-db-sqlite))
  "Disconnect BACKEND from its SQLite database."
  (let ((conn (oref backend connection)))
    (when (and conn (sqlitep conn))
      (when tabularium-db-sqlite-checkpoint-on-close
        (ignore-errors
          (sqlite-execute conn "PRAGMA wal_checkpoint(TRUNCATE)")))
      (sqlite-close conn)
      (oset backend connection nil))))

(cl-defmethod tabularium-db-connected-p ((backend tabularium-db-sqlite))
  "Return non-nil if BACKEND's SQLite connection is active."
  (let ((conn (oref backend connection)))
    (and conn (sqlitep conn))))

(cl-defmethod tabularium-db-execute ((backend tabularium-db-sqlite) sql &optional params)
  "Execute SQL on BACKEND, with optional PARAMS."
  (let ((conn (oref backend connection)))
    (if params (sqlite-execute conn sql params) (sqlite-execute conn sql))))

(cl-defmethod tabularium-db-query ((backend tabularium-db-sqlite) sql &optional params)
  "Query BACKEND with SQL and optional PARAMS, returning rows."
  (let ((conn (oref backend connection)))
    (if params (sqlite-select conn sql params) (sqlite-select conn sql))))

(cl-defmethod tabularium-db-query-single ((backend tabularium-db-sqlite) sql &optional params)
  "Query BACKEND with SQL and optional PARAMS, returning the first row."
  (car (tabularium-db-query backend sql params)))

(cl-defmethod tabularium-db-query-scalar ((backend tabularium-db-sqlite) sql &optional params)
  "Query BACKEND with SQL and optional PARAMS, returning the first value."
  (caar (tabularium-db-query backend sql params)))

(cl-defmethod tabularium-db-table-exists-p ((backend tabularium-db-sqlite) table-name)
  "Return non-nil if TABLE-NAME exists in BACKEND's database."
  (not (null (tabularium-db-query
              backend
              "SELECT name FROM sqlite_master WHERE type='table' AND name=?"
              (list table-name)))))

(cl-defmethod tabularium-db-table-columns ((backend tabularium-db-sqlite) table-name)
  "Return column info for TABLE-NAME on BACKEND."
  (mapcar (lambda (row)
            (list :name (intern (nth 1 row))
                  :type (nth 2 row)
                  :notnull (= (nth 3 row) 1)
                  :default (nth 4 row)
                  :pk-key (= (nth 5 row) 1)))
          (tabularium-db-query backend (format "PRAGMA table_info(%s)"
                                               (tabularium-db-sql-name table-name)))))

(cl-defmethod tabularium-db-create-table ((backend tabularium-db-sqlite) table-name columns)
  "Create TABLE-NAME on BACKEND with COLUMNS."
  (let* ((col-defs
          (mapcar (lambda (col)
                    (let ((name (tabularium-db-sql-name (plist-get col :name)))
                          (type (plist-get col :sql-type))
                          (primary (plist-get col :pk))
                          (check (plist-get col :check))
                          (ref (plist-get col :references)))
                      (concat name " " type
                              (when (and primary (not (plist-get col :in-key)))
                                " PRIMARY KEY")
                              ;; A key SQLite assigns is never assigned
                              ;; again: without this, the key of a deleted
                              ;; last row went to the next row inserted.
                              (when (and primary (not (plist-get col :in-key))
                                         (equal type "INTEGER"))
                                " AUTOINCREMENT")
                              ;; An integer key of its own is never NULL, since
                              ;; SQLite assigns one; any other key column may
                              ;; be, which leaves the row unnamed.
                              (when (if primary
                                        (or (plist-get col :in-key)
                                            (not (equal type "INTEGER")))
                                      (plist-get col :required))
                                " NOT NULL")
                              (when (and (plist-get col :unique)
                                         (not primary))
                                " UNIQUE")
                              (when check (format " CHECK (%s)" check))
                              (when ref
                                (tabularium--references-clause ref)))))
                  columns))
         ;; A composite key is a table constraint, not a column one:
         ;; `PRIMARY KEY' beside a column means that column alone, and
         ;; two of them is a syntax error rather than a pair.
         (composite (cl-remove-if-not (lambda (c) (plist-get c :in-key)) columns))
         (extras
          (append
           (when (cdr composite)
             (list (format "PRIMARY KEY (%s)"
                           (tabularium-db-sql-names
                            (mapcar (lambda (c) (plist-get c :name)) composite)))))
           (delq nil
                 (mapcar (lambda (c)
                           (let ((ref (plist-get c :composite-ref)))
                             (when ref
                               (format "FOREIGN KEY (%s) REFERENCES %s(%s)%s"
                                       (tabularium-db-sql-names (plist-get ref :columns))
                                       (tabularium-db-sql-name (plist-get ref :table))
                                       (tabularium-db-sql-names (plist-get ref :target))
                                       (tabularium--db-actions-clause ref)))))
                         columns))))
         (sql (format "CREATE TABLE IF NOT EXISTS %s (%s)"
                      (tabularium-db-sql-name table-name)
                      (string-join (append col-defs extras) ", "))))
    (tabularium-db-execute backend sql)))

(cl-defmethod tabularium-db-create-index ((backend tabularium-db-sqlite) table-name columns
                                          &optional name)
  "Create on BACKEND the index NAME of TABLE-NAME on COLUMNS, if absent."
  (tabularium-db-execute
   backend
   (format "CREATE INDEX IF NOT EXISTS %s ON %s(%s)"
           (tabularium-db-sql-name
            (or name (format "tabularium_fk_%s_%s" table-name (string-join columns "_"))))
           (tabularium-db-sql-name table-name) (tabularium-db-sql-names columns))))

(cl-defmethod tabularium-db-drop-index ((backend tabularium-db-sqlite) name)
  "Drop from BACKEND, if it exists, the index NAME."
  (tabularium-db-execute backend (format "DROP INDEX IF EXISTS %s"
                                         (tabularium-db-sql-name name))))

(cl-defmethod tabularium-db-index-names ((backend tabularium-db-sqlite) table-name)
  "Return the names of the indices written for TABLE-NAME on BACKEND."
  (mapcar #'car
          (tabularium-db-query
           backend
           "SELECT name FROM sqlite_master
            WHERE type = 'index' AND tbl_name = ? AND sql IS NOT NULL"
           (list table-name))))

(cl-defmethod tabularium-db-insert ((backend tabularium-db-sqlite) table-name alist)
  "Insert a row into TABLE-NAME on BACKEND from ALIST."
  (let* ((columns (mapcar #'car alist))
         (values (mapcar #'cdr alist))
         (placeholders (mapconcat (lambda (_) "?") columns ", "))
         (column-names (tabularium-db-sql-names columns)))
    (sqlite-execute (oref backend connection)
                    (format "INSERT INTO %s (%s) VALUES (%s)"
                            (tabularium-db-sql-name table-name) column-names placeholders)
                    values)))

(cl-defmethod tabularium-db-update ((backend tabularium-db-sqlite) table-name alist where-column where-value)
  "Update TABLE-NAME on BACKEND from ALIST where WHERE-COLUMN = WHERE-VALUE."
  (when alist
    (let* ((set-clauses (mapconcat (lambda (pair)
                                     (format "%s = ?" (tabularium-db-sql-name (car pair))))
                                   alist ", "))
           (values (append (mapcar #'cdr alist) (list where-value))))
      (sqlite-execute (oref backend connection)
                      (format "UPDATE %s SET %s WHERE %s = ?"
                              (tabularium-db-sql-name table-name) set-clauses
                              (tabularium-db-sql-name where-column))
                      values))))

(cl-defmethod tabularium-db-delete ((backend tabularium-db-sqlite) table-name where-column where-value)
  "Delete from TABLE-NAME on BACKEND where WHERE-COLUMN = WHERE-VALUE."
  (sqlite-execute (oref backend connection)
                  (format "DELETE FROM %s WHERE %s = ?" (tabularium-db-sql-name table-name)
                          (tabularium-db-sql-name where-column))
                  (list where-value)))

(cl-defmethod tabularium-db-last-insert-id ((backend tabularium-db-sqlite))
  "Return the last inserted row ID for BACKEND."
  (caar (sqlite-select (oref backend connection) "SELECT last_insert_rowid()")))

(cl-defmethod tabularium-db-next-key ((backend tabularium-db-sqlite) table column)
  "Return one past the largest key TABLE on BACKEND has given out.
COLUMN is TABLE's key column.  The largest is that of the rows there
now or that recorded by `AUTOINCREMENT', whichever is greater, so the
key of a deleted row is not given out again."
  (let ((here (tabularium-db-query-scalar
               backend (format "SELECT COALESCE(MAX(%s), 0) + 1 FROM %s"
                               (tabularium-db-sql-name column)
                               (tabularium-db-sql-name table))))
        ;; Absent until some table of the file declares `AUTOINCREMENT'.
        (given (ignore-errors
                 (tabularium-db-query-scalar
                  backend "SELECT seq + 1 FROM sqlite_sequence WHERE name = ?"
                  (list table)))))
    (max (if (numberp here) here 1)
         (if (numberp given) given 1))))

(cl-defmethod tabularium-db-reuses-keys-p ((backend tabularium-db-sqlite) table)
  "Return non-nil if TABLE on BACKEND has an integer key that may be reused.
The key is not declared `AUTOINCREMENT', so SQLite may then give the key
of a deleted last row to the next row."
  (let ((sql (tabularium-db-query-scalar
              backend
              "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = ?"
              (list table))))
    (and (stringp sql)
         (let ((case-fold-search t))
           (and (string-match-p "\\_<INTEGER[[:space:]]+PRIMARY[[:space:]]+KEY\\_>" sql)
                (not (string-match-p "\\_<AUTOINCREMENT\\_>" sql)))))))

(cl-defmethod tabularium-db-identifier ((backend tabularium-db-sqlite))
  "Return BACKEND's database file path as its identifier."
  (oref backend file))

(cl-defmethod tabularium-db-sql-type ((_backend tabularium-db-sqlite) column-type)
  "Convert COLUMN-TYPE to SQLite type.
Dates, times, and datetimes are stored as TEXT in ISO 8601 form."
  (pcase column-type
    ('integer "INTEGER") ('number "REAL") (_ "TEXT")))

(cl-defmethod tabularium-db-begin-transaction ((backend tabularium-db-sqlite))
  "Begin a transaction on the SQLite BACKEND."
  (sqlite-transaction (oref backend connection)))

(cl-defmethod tabularium-db-commit-transaction ((backend tabularium-db-sqlite))
  "Commit the current transaction on the SQLite BACKEND."
  (sqlite-commit (oref backend connection)))

(cl-defmethod tabularium-db-rollback-transaction ((backend tabularium-db-sqlite))
  "Roll back the current transaction on the SQLite BACKEND."
  (sqlite-rollback (oref backend connection)))

(cl-defmethod tabularium-db-regexp-clause ((_backend tabularium-db-sqlite)
                                           _column _pattern
                                           &optional _case-sensitive)
  "Signal that SQLite cannot match regexps.
SQLite parses the REGEXP operator but ships no implementation for it;
supplying one requires registering a user function through the C API,
which Emacs' built-in SQLite support does not expose.  Pattern-based
selection is available as a highlight rule, which matches in Emacs."
  (user-error
   "SQLite has no REGEXP operator.  A regular-expression highlight rule matches in Emacs instead"))

;;; * 3 Registration

(tabularium-db-register-backend 'sqlite 'tabularium-db-sqlite)

;;; * 4 Provide

(provide 'tabularium-db-sqlite)

;;; tabularium-db-sqlite.el ends here
