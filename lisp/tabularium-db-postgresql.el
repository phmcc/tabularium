;;; tabularium-db-postgresql.el --- PostgreSQL backend for Tabularium  -*- lexical-binding: t; no-byte-compile: t; -*-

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

;; A PostgreSQL backend for Tabularium through emacsql-pg, for databases
;; shared among several users or machines.
;;
;; The backend is incomplete, and is not to be used for data: the rest
;; of the package still composes its SQL in the dialect of SQLite.  A
;; working backend is planned for v0.9.0 or a later release.
;;
;; Requires the emacsql and emacsql-pg packages, installed separately;
;; without them this module loads, but defines no backend.  It is
;; loaded on request, with (require 'tabularium-db-postgresql), and a
;; schema uses it with `:backend postgresql' and a `:connection' of
;; `:host', `:port', `:database', `:user', and `:password'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'eieio)
(require 'subr-x)
(require 'tabularium-db)

;; Defined in emacsql, which this module needs.
(declare-function emacsql "emacsql" (connection sql &rest args))
(declare-function emacsql-close "emacsql" (connection))
(declare-function emacsql-pg "emacsql-pg" (database &rest args))
(declare-function emacsql-live-p "emacsql" (connection))

;;; * 1 PostgreSQL Backend

;; Only define when emacsql-pg is available
(when (require 'emacsql-pg nil t)

  (defclass tabularium-db-postgresql (tabularium-db-backend)
    ((name :initform "PostgreSQL")
     (host :initarg :host :initform "localhost" :type string)
     (port :initarg :port :initform 5432 :type integer)
     (database :initarg :database :type string)
     (user :initarg :user :type string))
    "PostgreSQL backend using emacsql-pg.")

  (cl-defmethod tabularium-db-connect ((backend tabularium-db-postgresql) config)
    "Connect to PostgreSQL database."
    (let ((host (or (plist-get config :host) "localhost"))
          (port (or (plist-get config :port) 5432))
          (database (plist-get config :database))
          (user (plist-get config :user))
          (password (plist-get config :password)))
      (unless database
        (error "PostgreSQL backend requires :database in config"))
      (oset backend host host)
      (oset backend port port)
      (oset backend database database)
      (oset backend user user)
      (let ((conn (emacsql-pg database
                              :host host :port port
                              :user user :password password)))
        (oset backend connection conn)
        backend)))

  (cl-defmethod tabularium-db-disconnect ((backend tabularium-db-postgresql))
    "Disconnect from PostgreSQL database."
    (let ((conn (oref backend connection)))
      (when (and conn (emacsql-live-p conn))
        (emacsql-close conn)
        (oset backend connection nil))))

  (cl-defmethod tabularium-db-connected-p ((backend tabularium-db-postgresql))
    "Check if PostgreSQL connection is active."
    (let ((conn (oref backend connection)))
      (and conn (emacsql-live-p conn))))

  (cl-defmethod tabularium-db-execute ((backend tabularium-db-postgresql) sql &optional params)
    "Execute SQL on PostgreSQL."
    (let ((conn (oref backend connection)))
      (if params
          (apply #'emacsql conn (vector :raw sql) params)
        (emacsql conn (vector :raw sql)))))

  (cl-defmethod tabularium-db-query ((backend tabularium-db-postgresql) sql &optional params)
    "Query PostgreSQL, returning rows."
    (let ((conn (oref backend connection)))
      (if params
          (apply #'emacsql conn (vector :raw sql) params)
        (emacsql conn (vector :raw sql)))))

  (cl-defmethod tabularium-db-query-single ((backend tabularium-db-postgresql) sql &optional params)
    "Query PostgreSQL, returning first row."
    (car (tabularium-db-query backend sql params)))

  (cl-defmethod tabularium-db-query-scalar ((backend tabularium-db-postgresql) sql &optional params)
    "Query PostgreSQL, returning first value."
    (caar (tabularium-db-query backend sql params)))

  (cl-defmethod tabularium-db-table-exists-p ((backend tabularium-db-postgresql) table-name)
    "Check if TABLE-NAME exists in PostgreSQL."
    (not (null (emacsql (oref backend connection)
                        [:select [name]
                                 :from information_schema:tables
                                 :where (and (= table_schema "public")
                                             (= table_name $s1))]
                        table-name))))

  (cl-defmethod tabularium-db-table-columns ((backend tabularium-db-postgresql) table-name)
    "Get column info for PostgreSQL TABLE-NAME."
    (mapcar (lambda (row)
              (list :name (intern (nth 0 row))
                    :type (nth 1 row)
                    :notnull (string= (nth 2 row) "NO")
                    :default (nth 3 row)))
            (emacsql (oref backend connection)
                     [:select [column_name data_type is_nullable column_default]
                              :from information_schema:columns
                              :where (and (= table_schema "public")
                                          (= table_name $s1))
                              :order-by ordinal_position]
                     table-name)))

  (cl-defmethod tabularium-db-create-table ((backend tabularium-db-postgresql) table-name columns)
    "Create TABLE-NAME in PostgreSQL with COLUMNS."
    (let* ((col-defs
            (mapcar (lambda (col)
                      (let ((name (tabularium-db-sql-name (plist-get col :name)))
                            (type (plist-get col :sql-type))
                            (primary (plist-get col :pk)))
                        (concat name " " type
                                ;; Given out from a sequence, and never
                                ;; given out twice; one supplied by the
                                ;; caller is accepted too.
                                (when (and primary (equal type "INTEGER")
                                           (not (plist-get col :in-key)))
                                  " GENERATED BY DEFAULT AS IDENTITY")
                                (when primary " PRIMARY KEY"))))
                    columns))
           (sql (format "CREATE TABLE IF NOT EXISTS %s (%s,
                         created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
                         updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP)"
                        (tabularium-db-sql-name table-name)
                        (string-join col-defs ", "))))
      (emacsql (oref backend connection) (vector :raw sql))
      (ignore-errors
        (emacsql (oref backend connection)
                 [:raw "CREATE OR REPLACE FUNCTION update_timestamp()
                        RETURNS TRIGGER AS $$
                        BEGIN NEW.updated_at = CURRENT_TIMESTAMP; RETURN NEW; END;
                        $$ LANGUAGE plpgsql"])
        (emacsql (oref backend connection)
                 (vector :raw (format "CREATE TRIGGER %s
                                       BEFORE UPDATE ON %s
                                       FOR EACH ROW EXECUTE FUNCTION update_timestamp()"
                                      (tabularium-db-sql-name
                                       (format "%s_update_timestamp" table-name))
                                      (tabularium-db-sql-name table-name)))))))

  (cl-defmethod tabularium-db-regexp-clause ((_backend tabularium-db-postgresql)
                                             column pattern
                                             &optional case-sensitive)
    "Build a POSIX regexp match clause for COLUMN matching PATTERN.
PostgreSQL provides the regexp operators directly: \"~\" matches
case-sensitively and \"~*\" case-insensitively."
    (let ((col (if (symbolp column) (tabularium-db-sql-name column) column))
          (op (if case-sensitive "~" "~*")))
      (format "%s %s '%s'" col op
              (replace-regexp-in-string "'" "''" (format "%s" pattern)))))

  (cl-defmethod tabularium-db-create-index ((backend tabularium-db-postgresql) table-name columns
                                            &optional name)
    "Create the index NAME of PostgreSQL TABLE-NAME on COLUMNS, if absent."
    (ignore-errors
      (emacsql (oref backend connection)
               (vector :raw (format "CREATE INDEX IF NOT EXISTS %s ON %s(%s)"
                                    (tabularium-db-sql-name
                                     (or name (format "tabularium_fk_%s_%s"
                                                      table-name (string-join columns "_"))))
                                    (tabularium-db-sql-name table-name)
                                    (tabularium-db-sql-names columns))))))

  (cl-defmethod tabularium-db-drop-index ((backend tabularium-db-postgresql) name)
    "Drop, if it exists, the PostgreSQL index NAME."
    (ignore-errors
      (emacsql (oref backend connection)
               (vector :raw (format "DROP INDEX IF EXISTS %s"
                                    (tabularium-db-sql-name name))))))

  (cl-defmethod tabularium-db-index-names ((backend tabularium-db-postgresql) table-name)
    "Return the names of the indices of PostgreSQL TABLE-NAME."
    (mapcar (lambda (row) (format "%s" (car row)))
            (tabularium-db-query
             backend
             "SELECT indexname FROM pg_indexes WHERE tablename = $1
                AND indexname NOT IN (SELECT conname FROM pg_constraint)"
             (list table-name))))

  (cl-defmethod tabularium-db-insert ((backend tabularium-db-postgresql) table-name alist)
    "Insert row into PostgreSQL TABLE-NAME from ALIST."
    (let* ((columns (mapcar #'car alist))
           (values (mapcar #'cdr alist))
           (placeholders (cl-loop for i from 1 to (length columns)
                                  collect (format "$%d" i)))
           (column-names (tabularium-db-sql-names columns)))
      (apply #'emacsql (oref backend connection)
             (vector :raw (format "INSERT INTO %s (%s) VALUES (%s)"
                                  (tabularium-db-sql-name table-name) column-names
                                  (string-join placeholders ", ")))
             values)))

  (cl-defmethod tabularium-db-update ((backend tabularium-db-postgresql) table-name alist where-column where-value)
    "Update PostgreSQL TABLE-NAME with ALIST."
    (when alist
      (let* ((set-clauses (cl-loop for pair in alist for i from 1
                                   collect (format "%s = $%d"
                                                   (tabularium-db-sql-name (car pair)) i)))
             (where-idx (1+ (length alist)))
             (values (append (mapcar #'cdr alist) (list where-value))))
        (apply #'emacsql (oref backend connection)
               (vector :raw (format "UPDATE %s SET %s WHERE %s = $%d"
                                    (tabularium-db-sql-name table-name)
                                    (string-join set-clauses ", ")
                                    (tabularium-db-sql-name where-column) where-idx))
               values))))

  (cl-defmethod tabularium-db-delete ((backend tabularium-db-postgresql) table-name where-column where-value)
    "Delete from PostgreSQL TABLE-NAME."
    (emacsql (oref backend connection)
             (vector :raw (format "DELETE FROM %s WHERE %s = $1"
                                  (tabularium-db-sql-name table-name)
                                  (tabularium-db-sql-name where-column)))
             where-value))

  (cl-defmethod tabularium-db-last-insert-id ((_backend tabularium-db-postgresql))
    "Get last insert ID (requires RETURNING clause in PostgreSQL)."
    nil)

  (cl-defmethod tabularium-db-next-key ((backend tabularium-db-postgresql) table column)
    "Return one past the largest key TABLE has given out.
The largest of its rows and of its sequence; COLUMN is its key column."
    (let ((here (tabularium-db-query-scalar
                 backend (format "SELECT COALESCE(MAX(%s), 0) FROM %s"
                                 (tabularium-db-sql-name column)
                                 (tabularium-db-sql-name table))))
          (given (ignore-errors
                   (tabularium-db-query-scalar
                    backend
                    (format "SELECT COALESCE(pg_sequence_last_value(pg_get_serial_sequence(%s, %s)), 0)"
                            (tabularium-db-sql-quote (tabularium-db-sql-name table))
                            (tabularium-db-sql-quote column))))))
      (1+ (max (if (numberp here) here 0)
               (if (numberp given) given 0)))))

  (cl-defmethod tabularium-db-note-key ((backend tabularium-db-postgresql) table column key)
    "Advance the sequence of TABLE's COLUMN past KEY, which a caller supplied."
    (when (integerp key)
      (ignore-errors
        (emacsql (oref backend connection)
                 (vector :raw
                         (let ((sequence (format "pg_get_serial_sequence(%s, %s)"
                                                 ;; The table is read as a name,
                                                 ;; the column as it is spelled.
                                                 (tabularium-db-sql-quote
                                                  (tabularium-db-sql-name table))
                                                 (tabularium-db-sql-quote column))))
                           (format "SELECT setval(%s, GREATEST(%d, COALESCE(pg_sequence_last_value(%s), 0)))"
                                   sequence key sequence)))))))

  (cl-defmethod tabularium-db-identifier ((backend tabularium-db-postgresql))
    "Return connection identifier for PostgreSQL."
    (format "postgresql://%s:%d/%s"
            (oref backend host) (oref backend port) (oref backend database)))

  (cl-defmethod tabularium-db-sql-type ((_backend tabularium-db-postgresql) column-type)
    "Convert COLUMN-TYPE to PostgreSQL type."
    (pcase column-type
      ('integer "INTEGER")
      ('number "DOUBLE PRECISION")
      ('date "DATE")
      ('time "TIME")
      ('datetime "TIMESTAMP")
      (_ "TEXT")))

  (tabularium-db-register-backend 'postgresql 'tabularium-db-postgresql))

(unless (featurep 'emacsql-pg)
  (message "tabularium-db-postgresql: emacsql-pg not available; \
PostgreSQL backend disabled.  Install emacsql and emacsql-pg \
to enable."))

;;; * 2 Provide

(provide 'tabularium-db-postgresql)

;;; tabularium-db-postgresql.el ends here
