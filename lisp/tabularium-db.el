;;; tabularium-db.el --- Database backend interface for Tabularium  -*- lexical-binding: t; -*-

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

;; The backend interface of Tabularium: the generic functions every
;; backend implements, the base class they derive from, the registry
;; they enter themselves in, the connection manager, and the SQL helpers
;; they share.  Backends dispatch on the backend object, not the raw
;; connection.
;;
;; Implemented: SQLite in `tabularium-db-sqlite', loaded with the
;; package, and PostgreSQL in `tabularium-db-postgresql', loaded on
;; request.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'eieio)

;;; * 1 Backend Protocol

(cl-defgeneric tabularium-db-connect (backend config)
  "Connect BACKEND to a database described by CONFIG plist.")

(cl-defgeneric tabularium-db-disconnect (backend)
  "Disconnect BACKEND from its database.")

(cl-defgeneric tabularium-db-connected-p (backend)
  "Return non-nil if BACKEND has an active connection.")

(cl-defgeneric tabularium-db-execute (backend sql &optional params)
  "Execute SQL on BACKEND with optional PARAMS list.")

(cl-defgeneric tabularium-db-query (backend sql &optional params)
  "Execute the SQL query on BACKEND and return its rows, each a list.
PARAMS, when given, is the list of values bound to its placeholders.")

(cl-defgeneric tabularium-db-query-single (backend sql &optional params)
  "Execute SQL on BACKEND and return the first row, or nil.
PARAMS, when given, is the list of values bound to its placeholders.")

(cl-defgeneric tabularium-db-query-scalar (backend sql &optional params)
  "Execute SQL on BACKEND and return the first value, or nil.
PARAMS, when given, is the list of values bound to its placeholders.")

(cl-defgeneric tabularium-db-table-exists-p (backend table-name)
  "Return non-nil if TABLE-NAME exists in BACKEND's database.")

(cl-defgeneric tabularium-db-table-columns (backend table-name)
  "Return column info plists (:name :type) for TABLE-NAME on BACKEND.")

(cl-defgeneric tabularium-db-create-table (backend table-name columns)
  "Create TABLE-NAME in BACKEND with COLUMNS definition plists.")

(cl-defgeneric tabularium-db-create-index (backend table-name columns &optional name)
  "Create on BACKEND, unless it exists, the index of TABLE-NAME on COLUMNS.
COLUMNS is a list of column names, as strings.  The index is NAME, or
by default `tabularium_fk_' followed by TABLE-NAME and COLUMNS, joined
by underscores; see `tabularium--ensure-indices'.")

(cl-defgeneric tabularium-db-drop-index (backend name)
  "Drop from BACKEND, if it exists, the index NAME.")

(cl-defgeneric tabularium-db-index-names (backend table-name)
  "Return the names of the indices of TABLE-NAME on BACKEND, as strings.
Those written with `CREATE INDEX', not those the database makes for a
key or a unique column.")

(cl-defgeneric tabularium-db-insert (backend table-name alist)
  "Insert row into TABLE-NAME on BACKEND from ALIST of (column . value) pairs.")

(cl-defgeneric tabularium-db-update (backend table-name alist where-column where-value)
  "Update TABLE-NAME on BACKEND with ALIST where WHERE-COLUMN = WHERE-VALUE.")

(cl-defgeneric tabularium-db-delete (backend table-name where-column where-value)
  "Delete from TABLE-NAME on BACKEND where WHERE-COLUMN = WHERE-VALUE.")

(cl-defgeneric tabularium-db-last-insert-id (backend)
  "Return the last inserted row ID for BACKEND.")

(cl-defgeneric tabularium-db-next-key (backend table column)
  "Return the key the next row of TABLE on BACKEND is to be given.
COLUMN is TABLE's key column.  The default is one past the largest key
in TABLE.  A backend that remembers the keys it has given out answers
one past the largest of those as well, so that the key of a deleted
row is never given to another."
  (let ((next (tabularium-db-query-scalar
               backend (format "SELECT COALESCE(MAX(%s), 0) + 1 FROM %s"
                               (tabularium-db-sql-name column)
                               (tabularium-db-sql-name table)))))
    (if (numberp next) next 1)))

(cl-defgeneric tabularium-db-note-key (backend table column key)
  "Record that a row of TABLE on BACKEND was inserted with KEY in COLUMN.
For a backend that gives out keys from a sequence, which a key supplied
by the caller does not advance.  The default does nothing."
  (ignore backend table column key))

(cl-defgeneric tabularium-db-reuses-keys-p (backend table)
  "Return non-nil if TABLE on BACKEND may give a deleted row's key to a new row.
The default is nil: a backend that does so says so."
  (ignore backend table)
  nil)

(cl-defgeneric tabularium-db-identifier (backend)
  "Return a unique identifier string for BACKEND's connection.")

(cl-defgeneric tabularium-db-sql-type (backend column-type)
  "Convert Tabularium COLUMN-TYPE symbol to a SQL type string for BACKEND.")

(cl-defgeneric tabularium-db-backend-name (backend)
  "Return human-readable name of BACKEND.")

(cl-defgeneric tabularium-db-begin-transaction (backend)
  "Begin a database transaction on BACKEND.
Backends that do not support transactions leave this a no-op, in
which case statements simply auto-commit as before.")

(cl-defgeneric tabularium-db-commit-transaction (backend)
  "Commit the current transaction on BACKEND.")

(cl-defgeneric tabularium-db-rollback-transaction (backend)
  "Roll back the current transaction on BACKEND.")

;;; * 2 Backend Base Class

(defclass tabularium-db-backend ()
  ((name :initarg :name :initform "Unknown" :type string)
   (connection :initform nil))
  "Base class for Tabularium database backends."
  :abstract t)

(cl-defmethod tabularium-db-backend-name ((backend tabularium-db-backend))
  "Return the name of BACKEND."
  (oref backend name))

;; Transactions are a no-op by default, so a backend that has not
;; implemented them keeps its previous statement-at-a-time
;; auto-commit behavior with no change in semantics.  Backends that
;; support transactions (e.g. SQLite) override the three methods
;; below; `tabularium-db-with-transaction' then batches the writes.
(cl-defmethod tabularium-db-begin-transaction ((_backend tabularium-db-backend))
  "Default: no transaction support, so do nothing."
  nil)

(cl-defmethod tabularium-db-commit-transaction
  ((_backend tabularium-db-backend))
  "Default: no transaction support, so do nothing."
  nil)

(cl-defmethod tabularium-db-rollback-transaction
  ((_backend tabularium-db-backend))
  "Default: no transaction support, so do nothing."
  nil)

(defvar tabularium--in-transaction nil
  "Non-nil while a `tabularium-db-with-transaction' body is running.
Used to make the macro reentrant: a nested invocation runs its
body within the transaction already opened by the outer one,
rather than issuing a second BEGIN (which SQLite forbids).")

(defmacro tabularium-db-with-transaction (backend &rest body)
  "Run BODY inside a single transaction on BACKEND.
Commit when BODY returns normally; roll back and re-signal if BODY
errors, so a failed bulk operation leaves the database unchanged.
Reentrant: a nested use runs BODY within the enclosing
transaction.  On a backend without transaction support the three
transaction methods are no-ops, so BODY runs exactly as it would
have without this macro.  Returns BODY's value."
  (declare (indent 1) (debug (form body)))
  (let ((db (make-symbol "db"))
        (ok (make-symbol "ok")))
    `(let ((,db ,backend))
       (if tabularium--in-transaction
           (progn ,@body)
         (let ((,ok nil)
               (tabularium--in-transaction t))
           (tabularium-db-begin-transaction ,db)
           (unwind-protect
               (prog1 (progn ,@body)
                 (tabularium-db-commit-transaction ,db)
                 (setq ,ok t))
             (unless ,ok
               (ignore-errors (tabularium-db-rollback-transaction ,db)))))))))

;;; * 3 Foreign Keys

(defcustom tabularium-db-foreign-keys t
  "Whether to enforce foreign key constraints.
On SQLite this issues `PRAGMA foreign_keys = ON' at connection time.
The pragma is per-connection and is not stored in the database file,
so every REFERENCES clause and every ON DELETE action is inert until
it is issued---which is why this defaults on.

PostgreSQL enforces constraints unconditionally and ignores this."
  :type 'boolean
  :group 'tabularium-database)

(cl-defgeneric tabularium-db-fk-enable (backend conn)
  "Enable foreign key enforcement for CONN on BACKEND.
Called once at connect time, before any transaction: the pragma is a
no-op inside one."
  (ignore backend conn))

(cl-defgeneric tabularium-db-relation-writable-p (backend conn name)
  "Return non-nil when BACKEND can write to the relation NAME on CONN.
A schema may name a view, which reads like a table and refuses every
insert---so the commands that write are disabled rather than left to
fail at the backend."
  (ignore backend conn name)
  t)

(defun tabularium--db-actions-clause (ref)
  "Render REF's ON DELETE and ON UPDATE actions, or nothing."
  (concat
   (pcase (plist-get ref :on-delete)
     ('cascade " ON DELETE CASCADE")
     ('set-null " ON DELETE SET NULL")
     ('restrict " ON DELETE RESTRICT")
     (_ ""))
   (pcase (plist-get ref :on-update)
     ('cascade " ON UPDATE CASCADE")
     ('set-null " ON UPDATE SET NULL")
     ('restrict " ON UPDATE RESTRICT")
     (_ ""))))

(defun tabularium--references-clause (ref)
  "Render REF, a (:table :column :on-delete :on-update) plist, as SQL.
`no-action' emits no ON DELETE clause at all, which is what SQLite
does by default---naming it would be the same behavior spelled out,
and the shorter DDL is easier to read against `.schema' output."
  (concat (format " REFERENCES %s(%s)"
                  (tabularium-db-sql-name (plist-get ref :table))
                  (tabularium-db-sql-name (plist-get ref :column)))
          ;; The update policy is rendered with the delete policy: where
          ;; only the latter is declared, SQLite applies its default of
          ;; no action to a changed parent key and orphans its children.
          (tabularium--db-actions-clause ref)))

;;; * 4 Backend Registry

(defvar tabularium-db--backend-types nil
  "Alist mapping backend type symbols to their classes.
Each backend enters itself with `tabularium-db-register-backend' when
its file is loaded.")

(defun tabularium-db-get-backend-class (backend-type)
  "Get the backend class for BACKEND-TYPE symbol."
  (or (alist-get backend-type tabularium-db--backend-types)
      (error "Unknown database backend: %s" backend-type)))

(defun tabularium-db-create-backend (backend-type)
  "Create a new backend instance for BACKEND-TYPE."
  (make-instance (tabularium-db-get-backend-class backend-type)))

(defun tabularium-db-register-backend (type class)
  "Register backend CLASS for TYPE symbol."
  (setf (alist-get type tabularium-db--backend-types) class))

;;; * 5 Connection Manager

(defvar tabularium--db-connections (make-hash-table :test 'equal)
  "Active backend objects keyed by database file.
See `tabularium-db--connection-key'.  Keyed by file rather than by
schema name so that several schemata naming one file share a handle:
two handles on one file would mean two `PRAGMA foreign_keys' states,
and the closing of one would leave the other live.")

(defvar tabularium-db--hooks-registered nil
  "Whether cleanup hooks have been registered.")

(defvar tabularium-db--refcounts (make-hash-table :test 'equal)
  "How many schemata currently hold each connection, keyed as its cache key.
One database file may back several schemata, each naming its own
table, and they share a handle---so a handle is closed when the last
of them lets go, not the first.")

(defvar tabularium--db-key-holders (make-hash-table :test 'equal)
  "Cache keys currently held, keyed by schema name.
Recorded so a schema can release what it took without recomputing the
key from a configuration that may since have changed.")

(defun tabularium-db--connection-key (config)
  "Return the cache key for CONFIG.
Keyed by the database file rather than by the schema name, so two
schemata naming one file share one connection.  `file-truename'
collapses symlinks and `~', so the same file reached by two paths is
still one connection---which matters because two handles mean two
`PRAGMA foreign_keys' states, and enforcement would then depend on
which schema was opened first.

A server backend has no file; its host, port, and database name serve
the same purpose."
  (let ((file (plist-get config :file)))
    (if file
        (file-truename (expand-file-name file))
      (format "%s:%s:%s:%s"
              (or (plist-get config :backend) 'sqlite)
              (or (plist-get config :host) "")
              (or (plist-get config :port) "")
              (or (plist-get config :database) "")))))

(defun tabularium-db-get-connection (schema-name config)
  "Get or create a backend for SCHEMA-NAME using CONFIG plist.
Connections are shared by file, and refcounted so that closing one
schema does not disconnect another still using the same one."
  (let* ((backend-type (or (plist-get config :backend) 'sqlite))
         (key (tabularium-db--connection-key config))
         (previous (gethash schema-name tabularium--db-key-holders))
         (cached (gethash key tabularium--db-connections)))
    ;; A schema that has moved to a different file releases the old one.
    (when (and previous (not (equal previous key)))
      (tabularium-db--release previous))
    (unless (and cached (tabularium-db-connected-p cached))
      (when cached (ignore-errors (tabularium-db-disconnect cached)))
      (setq cached (tabularium-db-create-backend backend-type))
      (tabularium-db-connect cached config)
      (puthash key cached tabularium--db-connections)
      (puthash key 0 tabularium-db--refcounts)
      (unless tabularium-db--hooks-registered
        (add-hook 'suspend-hook #'tabularium-db--suspend-hook)
        (add-hook 'kill-emacs-hook #'tabularium-db--kill-hook)
        (setq tabularium-db--hooks-registered t)))
    (unless (equal previous key)
      (puthash key (1+ (gethash key tabularium-db--refcounts 0))
               tabularium-db--refcounts)
      (puthash schema-name key tabularium--db-key-holders))
    cached))

(defun tabularium-db--release (key)
  "Drop one hold on KEY, disconnecting when the last one is dropped."
  (let ((n (1- (gethash key tabularium-db--refcounts 1))))
    (if (> n 0)
        (puthash key n tabularium-db--refcounts)
      (when-let* ((backend (gethash key tabularium--db-connections)))
        (ignore-errors (tabularium-db-disconnect backend)))
      (remhash key tabularium--db-connections)
      (remhash key tabularium-db--refcounts))))

(defun tabularium-db-close-connection (schema-name)
  "Release SCHEMA-NAME's hold on its connection.
The connection itself closes only when no other schema is using it,
so closing one table of a multi-table file leaves the others live."
  (when-let* ((key (gethash schema-name tabularium--db-key-holders)))
    (remhash schema-name tabularium--db-key-holders)
    (tabularium-db--release key)))

(defun tabularium-db-close-connections-of (schema-name)
  "Close the connection of SCHEMA-NAME, whatever else is holding it.
Every schema holding the same connection, the other tables of its
database, is released with it.  Returns the names of those schemata."
  (when-let* ((key (gethash schema-name tabularium--db-key-holders)))
    (let ((holders '()))
      (maphash (lambda (name k) (when (equal k key) (push name holders)))
               tabularium--db-key-holders)
      (dolist (name holders)
        (remhash name tabularium--db-key-holders))
      (when-let* ((backend (gethash key tabularium--db-connections)))
        (ignore-errors (tabularium-db-disconnect backend)))
      (remhash key tabularium--db-connections)
      (remhash key tabularium-db--refcounts)
      holders)))

(defun tabularium-db-close-all-connections ()
  "Close all active database connections."
  (maphash (lambda (_key backend)
             (ignore-errors (tabularium-db-disconnect backend)))
           tabularium--db-connections)
  (clrhash tabularium--db-connections)
  (clrhash tabularium-db--refcounts)
  (clrhash tabularium--db-key-holders))

;;; * 6 SQL Quoting and Matching

(defun tabularium-db-sql-name (name)
  "Return NAME, the name of a table, column, index, or view, quoted for SQL.
NAME is a symbol or a string.  It is set in double quotes, the quoting
of names that SQL itself defines and both backends read, with any
double quote within it doubled.  A name so quoted is never read as a
keyword: a column named `order' or `group' is a name like any other,
where unquoted it ended the statement in a syntax error."
  (let ((s (if (symbolp name) (symbol-name name) name)))
    (concat "\"" (string-replace "\"" "\"\"" s) "\"")))

(defun tabularium-db-sql-names (names)
  "Return NAMES, symbols or strings, quoted for SQL and joined by commas."
  (mapconcat #'tabularium-db-sql-name names ", "))

(defun tabularium-db-sql-unquote-name (sql)
  "Return the name that SQL, a string, is when it is one quoted name.
The inverse of `tabularium-db-sql-name'.  Nil for anything else, such
as an expression or an alias."
  (when (string-match "\\`\"\\(\\(?:[^\"]\\|\"\"\\)*\\)\"\\'" sql)
    (string-replace "\"\"" "\"" (match-string 1 sql))))

(defun tabularium-db-like-escape-clause (case-sensitive)
  "Return the ESCAPE clause to follow a pattern, or the empty string.
CASE-SENSITIVE selects GLOB, which needs none, over LIKE.
LIKE relies on the backslashes `tabularium-db-like-pattern' inserts,
and they are meaningless without this clause.  GLOB escapes its
wildcards inline with bracket expressions, so it needs none."
  (if case-sensitive "" " ESCAPE '\\'"))

(defun tabularium-db-build-like-clause (column pattern &optional case-sensitive)
  "Build a substring match clause for COLUMN matching PATTERN.
COLUMN is a symbol, the name of a column, or a string, an SQL
expression used as it is, such as a name already quoted.  PATTERN is
a literal substring: single quotes are doubled and wildcards are
escaped, so a search for a wildcard finds that character rather than
matching everything.  When CASE-SENSITIVE is non-nil, uses GLOB;
otherwise LIKE, which then carries an ESCAPE clause."
  (let* ((col (if (symbolp column) (tabularium-db-sql-name column) column))
         (op (tabularium-db-like-op case-sensitive))
         (wrapped (tabularium-db-like-pattern (format "%s" pattern) case-sensitive))
         (escaped (replace-regexp-in-string "'" "''" wrapped)))
    (format "%s %s '%s'%s" col op escaped
            (tabularium-db-like-escape-clause case-sensitive))))

(cl-defgeneric tabularium-db-regexp-clause (backend column pattern
                                                    &optional case-sensitive)
  "Build a regexp match clause for COLUMN matching PATTERN on BACKEND.
COLUMN is a symbol, the name of a column, or a string, an SQL
expression used as it is.  CASE-SENSITIVE selects a case-sensitive
match where the backend distinguishes the two.  Backends without a
regexp operator signal a `user-error' explaining the limitation.")

(defun tabularium-db-sql-quote (value)
  "Quote VALUE for safe SQL insertion."
  (if (numberp value)
      (number-to-string value)
    (format "'%s'" (replace-regexp-in-string "'" "''" (format "%s" value)))))

(defun tabularium-db-collate (case-sensitive)
  "Return SQL COLLATE clause.
When CASE-SENSITIVE is non-nil, returns COLLATE BINARY."
  (if case-sensitive " COLLATE BINARY" ""))

(defun tabularium-db-like-op (case-sensitive)
  "Return the SQL match operator.
When CASE-SENSITIVE is non-nil, returns GLOB (case-sensitive).
Otherwise returns LIKE (case-insensitive)."
  (if case-sensitive "GLOB" "LIKE"))

(defun tabularium-db-like-pattern (value case-sensitive)
  "Wrap VALUE in a wildcard pattern for the current match operator.
When CASE-SENSITIVE is non-nil, uses *value* for GLOB; otherwise
%value% for LIKE.

Wildcards inside VALUE are escaped either way, so the pattern matches
the character the user typed rather than treating it as a wildcard.
The two operators escape differently: GLOB inline with brackets, LIKE
with a backslash that `tabularium-db-like-escape-clause' declares."
  (if case-sensitive
      ;; GLOB: escape [ ] * ? by wrapping each in [c]
      (let ((escaped (replace-regexp-in-string
                      "[][*?]"
                      (lambda (m) (format "[%s]" m))
                      value t t)))
        (format "*%s*" escaped))
    ;; LIKE: escape the wildcards with a backslash, and the backslash
    ;; itself first so a search term containing one still matches it.
    ;; Left live, a search for "50%" returned everything beginning "50".
    (let ((escaped (replace-regexp-in-string
                    "[\\\\%_]"
                    (lambda (m) (concat "\\" m))
                    value t t)))
      (format "%%%s%%" escaped))))

(defun tabularium-db-update-schema-file-path (schema-file new-db-path)
  "Update the :file path in SCHEMA-FILE to NEW-DB-PATH.
Modifies the schema file on disk.  Returns non-nil on success."
  (with-temp-buffer
    (insert-file-contents schema-file)
    (goto-char (point-min))
    (when (re-search-forward ":file\\s-+\"\\([^\"]+\\)\"" nil t)
      (replace-match (format ":file \"%s\"" (abbreviate-file-name new-db-path)))
      (write-region (point-min) (point-max) schema-file)
      t)))

;;; * 7 Closing on Suspend and Exit

(defcustom tabularium-db-close-on-suspend t
  "Whether to close all connections when Emacs suspends."
  :type 'boolean
  :group 'tabularium)

(defcustom tabularium-db-close-on-kill t
  "Whether to close all connections when Emacs exits."
  :type 'boolean
  :group 'tabularium)

(defun tabularium-db--suspend-hook ()
  "Close databases on suspend if configured."
  (when tabularium-db-close-on-suspend
    (tabularium-db-close-all-connections)))

(defun tabularium-db--kill-hook ()
  "Close databases on exit if configured."
  (when tabularium-db-close-on-kill
    (tabularium-db-close-all-connections)))

;;; * 8 Provide

(provide 'tabularium-db)

;;; tabularium-db.el ends here
