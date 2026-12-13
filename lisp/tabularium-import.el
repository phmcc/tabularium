;;; tabularium-import.el --- Import and export for Tabularium  -*- lexical-binding: t; -*-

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

;; Import from CSV, TSV, and Org tables, the import flow that builds
;; or fills a database, and export of whole or scoped tables.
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
(require 'tabularium-schema)
(require 'tabularium-complete)
(require 'tabularium-wizard)
(require 'tabularium-undo)
(require 'tabularium-registry)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--row-selection "tabularium-filter")
(declare-function tabularium-select-rows "tabularium-api")
(declare-function tabularium-derived-p "tabularium-pivot")
(declare-function tabularium-view "tabularium-view")
(declare-function tabularium--view-ordered-visible-columns "tabularium-view")
(declare-function tabularium--view-update-mark-display "tabularium-view")
(declare-function tabularium-view-mode "tabularium-view")

;; Defined in org-table, which the import and export of Org tables load.
(declare-function org-at-table-p "org-table" (&optional table-type))
(declare-function org-table-end "org-table" (&optional table-type))
(declare-function org-table-to-lisp "org-table" (&optional txt))

;;; * 1 Import

;;; ** 1.1 Reading Data Files

(defun tabularium-import--file-to-table (file)
  "Return (HEADERS . ROWS) parsed from FILE.
Dispatches on the extension: \".org\" files yield their first
table, \".tsv\" and \".csv\" (or anything else) are parsed as
delimited text."
  (if (string= (file-name-extension file) "org")
      (with-temp-buffer
        (insert-file-contents file)
        (org-mode)
        (or (tabularium-import--org-find-first-table)
            (user-error "No Org table found in %s"
                        (file-name-nondirectory file))))
    (tabularium-import--parse-delimited-file file)))

(defun tabularium-import--read-any (file)
  "Parse FILE as CSV, TSV, or an org table, returning (HEADERS . ROWS)."
  (pcase (downcase (or (file-name-extension file) ""))
    ("org" (with-temp-buffer
             (insert-file-contents file)
             (org-mode)
             (tabularium-import--org-table-by-label
              (or (tabularium-import--org-read-table-name file)
                  (car (car (tabularium-import--org-list-tables)))))))
    ;; Characters, not strings: the parser compares them with `eq' against
    ;; the characters of the buffer.
    ("tsv" (tabularium-import--parse-delimited-file file ?\t))
    ("csv" (tabularium-import--parse-delimited-file file ?,))
    (_ (tabularium-import--parse-delimited-file file))))

(defun tabularium--import-sanitize-column-name (name &optional index)
  "Convert NAME to a valid SQL column name.
INDEX is the column's position, used to build a fallback name when
NAME survives sanitizing as nothing at all.

Two shapes SQLite will not accept as an identifier, both of which came
out of real spreadsheets:

A name beginning with a digit---`30-day f/u?' sanitizes to
`30_day_f_u', which SQL reads as a numeric literal and rejects with
`unrecognized token'.  Such names are prefixed with `c', giving
`c30_day_f_u'.

An empty name---a heading written entirely in non-ASCII, or blank to
begin with, sanitizes away completely and produced `SELECT row_id, ,
...'.  These become `column_N', numbered from the position so two
blank headings do not collide."
  (let ((clean (replace-regexp-in-string "[^a-zA-Z0-9_]" "_" (string-trim name))))
    (setq clean (replace-regexp-in-string "_+" "_" clean))
    (setq clean (replace-regexp-in-string "^_\\|_$" "" clean))
    (setq clean (downcase clean))
    (cond
     ((string-empty-p clean)
      (format "column_%d" (1+ (or index 0))))
     ((string-match-p "\\`[0-9]" clean) (concat "c" clean))
     (t clean))))

(defun tabularium-import--append-table (file)
  "Return (HEADERS . ROWS) for FILE, for use by `tabularium-import-append'.
Thin wrapper around `tabularium-import--file-to-table' kept as a
separate name so the append path has a stable internal entry point."
  (tabularium-import--file-to-table-checked file))

(defun tabularium-import--file-to-table-checked (file)
  "Return (HEADERS . ROWS) for FILE, signaling if it has no data rows."
  (let ((table (tabularium-import--file-to-table file)))
    (unless (car table)
      (user-error "No header row found in %s"
                  (file-name-nondirectory file)))
    table))

(defun tabularium-import--coerce-value (value type)
  "Coerce a string VALUE from an imported file to schema TYPE.
Integer and number columns parse numerically (empty stays nil);
all other types keep the string as-is."
  (pcase type
    ('integer (if (and value (not (string-empty-p (format "%s" value))))
                  (string-to-number (format "%s" value))
                nil))
    ('number (if (and value (not (string-empty-p (format "%s" value))))
                 (string-to-number (format "%s" value))
               nil))
    (_ value)))

(defun tabularium-import--parse-delimited-file (file &optional separator)
  "Parse a delimited FILE into (HEADERS . ROWS).
SEPARATOR defaults to comma for .csv, tab for .tsv.
Handles RFC 4180 quoting: columns may contain the separator,
newlines, and escaped quotes (\"\") when wrapped in double quotes."
  (let* ((sep (or separator
                  (if (string-match-p "\\.tsv$" file) ?\t ?,)))
         (content (with-temp-buffer
                    (insert-file-contents file)
                    (buffer-string)))
         (len (length content))
         (i 0)
         (rows '())
         (current-row '())
         (current-column "")
         (in-quotes nil))
    (while (< i len)
      (let ((char (aref content i)))
        (cond
         ((= char ?\")
          (if in-quotes
              (if (and (< (1+ i) len) (= (aref content (1+ i)) ?\"))
                  (progn
                    (setq current-column (concat current-column "\""))
                    (cl-incf i))
                (setq in-quotes nil))
            (setq in-quotes t)))
         ((and (= char sep) (not in-quotes))
          (push current-column current-row)
          (setq current-column ""))
         ((and (memq char '(?\n ?\r)) (not in-quotes))
          (when (and (= char ?\r) (< (1+ i) len) (= (aref content (1+ i)) ?\n))
            (cl-incf i))
          (when (or (> (length current-column) 0) current-row)
            (push current-column current-row)
            (push (nreverse current-row) rows)
            (setq current-row nil)
            (setq current-column "")))
         (t
          (setq current-column (concat current-column (char-to-string char))))))
      (cl-incf i))
    ;; The last row, when the file does not end with a newline.
    (when (or (> (length current-column) 0) current-row)
      (push current-column current-row)
      (push (nreverse current-row) rows))
    (setq rows (nreverse rows))
    (cons (car rows) (cdr rows))))

;;; ** 1.2 Appending Rows

(defun tabularium-import--append-map-columns (headers columns primary match-by)
  "Map HEADERS to schema COLUMNS by name, returning a per-column column list.
HEADERS is the list of file column names; COLUMNS the schema column
plists; PRIMARY the name of the primary-key column.  MATCH-BY is `id' or
`label'---which column property each header is compared against.
Matching is case-insensitive.  The result has one row per
header: the matching column plist, or nil for an unmatched header
or one that maps to the primary key (which is never written)."
  (let ((column-key (if (eq match-by 'label)
                        (lambda (f) (or (plist-get f :label)
                                        (symbol-name (plist-get f :name))))
                      (lambda (f) (symbol-name (plist-get f :name))))))
    (mapcar (lambda (h)
              (let ((column (cl-find-if
                             (lambda (f)
                               (string-equal-ignore-case
                                (funcall column-key f) h))
                             columns)))
                (and column
                     (not (eq (plist-get column :name) primary))
                     column)))
            headers)))

;;;###autoload (autoload 'tabularium-import-append "tabularium" nil t)
(defun tabularium-import-append (file &optional match-by)
  "Append the rows of FILE, a CSV, TSV, or Org file, to the open table.
Columns are matched by header, case-insensitively and in any order:
against the column names, then against the labels if no name matches,
unless MATCH-BY, `id' or `label', fixes one.  Headers that match no
column are ignored, and a key column in FILE is not written: the
database numbers the appended rows itself.

With MATCH-BY `position', FILE has no header row: its first row is a
row like the others, and the values of each row go to the table's
stored columns in order, the key aside."
  (interactive
   (progn
     (tabularium--ensure-writable "append rows")
     (list (tabularium-import--read-existing-file
            "Append a file to the current table: " nil nil
            (lambda (f) (or (file-directory-p f)
                            (string-match-p "\\.csv$\\|\\.tsv$\\|\\.org$" f)))))))
  (tabularium--ensure-writable "append rows")
  (unless (and tabularium--open-table tabularium--db)
    (user-error "No database is open.  Use `tabularium-import' to import into a new one"))
  (let* ((file (expand-file-name file))
         (table (tabularium-import--append-table file))
         (by-position (eq match-by 'position))
         (headers (mapcar (lambda (h) (string-trim (format "%s" h)))
                          (car table)))
         (rows (if by-position table (cdr table)))
         (columns (tabularium--schema-columns))
         (primary (tabularium--primary-key-name))
         ;; Without MATCH-BY, `label' is tried only when `id' matches
         ;; nothing.
         (used-mode match-by)
         (col-columns
          (cond
           (by-position
            (let ((stored (cl-remove-if
                           (lambda (f) (or (tabularium--computed-column-p f)
                                           (eq (plist-get f :name) primary)))
                           columns)))
              (mapcar (lambda (_) (pop stored)) headers)))
           (match-by
            (tabularium-import--append-map-columns
             headers columns primary match-by))
           (t
            (let ((by-id (tabularium-import--append-map-columns
                          headers columns primary 'id)))
              (if (delq nil (copy-sequence by-id))
                  (progn (setq used-mode 'id) by-id)
                (setq used-mode 'label)
                (tabularium-import--append-map-columns
                 headers columns primary 'label))))))
         (matched (delq nil (copy-sequence col-columns)))
         (undo-ops '())
         (imported 0)
         (reasons '())
         (skipped 0))
    (when (null matched)
      (user-error
       "No file columns match schema columns (headers: %s)"
       (string-join headers ", ")))
    (tabularium-db-with-transaction tabularium--db
      (dolist (values rows)
        (if (or (null values)
                (cl-every (lambda (v) (or (null v)
                                          (string-empty-p (format "%s" v))))
                          values))
            (cl-incf skipped)
          (condition-case err
              (let ((alist '()))
                (cl-loop for column in col-columns
                         for value in values
                         when column
                         do (push (cons (plist-get column :name)
                                        (tabularium-import--coerce-value
                                         value (plist-get column :type)))
                                  alist))
                (setq alist (nreverse alist))
                ;; Through the one door every row goes through, so that a
                ;; scoped foreign key holds; the id is kept so that the
                ;; append can be undone.
                (pcase-let ((`(,id . ,written) (tabularium--insert-row alist)))
                  (push (list :type 'insert :row id :data written) undo-ops))
                (cl-incf imported))
            (error
             (cl-incf skipped)
             (when (<= skipped 3)
               (push (or (tabularium--constraint-message err)
                         (format "row %d: %s" (+ imported skipped)
                                 (error-message-string err)))
                     reasons)))))))
    (when undo-ops
      (tabularium--undo-push
       (if (= 1 (length undo-ops))
           (car undo-ops)
         (list :type 'multi :ops (nreverse undo-ops)))))
    (tabularium--invalidate-data-cache)
    (when (derived-mode-p 'tabularium-view-mode)
      (revert-buffer))
    (message "Appended %d row%s to `%s' (matched columns by %s)%s"
             imported (if (= imported 1) "" "s")
             (tabularium-table-label tabularium--open-table)
             (if (eq used-mode 'label) "label" "ID")
             (if (> skipped 0)
                 (format ", skipped %d%s" skipped
                         (if (car (last reasons))
                             (format ".  %s" (car (last reasons)))
                           ""))
               ""))
    (when (> skipped 0)
      ;; Why, not just how many: a row a foreign key refused and a row of
      ;; the wrong length are different problems.
      (display-warning
       'tabularium
       (format-message "%d row%s %s not appended to `%s'.\n\n%s%s"
                       skipped (if (= 1 skipped) "" "s")
                       (if (= 1 skipped) "was" "were")
                       (tabularium-table-label tabularium--open-table)
                       (mapconcat (lambda (r) (format "  %s" r))
                                  (nreverse reasons) "\n")
                       (if (> skipped 3)
                           (format "\n  … and %d more" (- skipped 3))
                         ""))
       :warning))))

;;; ** 1.3 The Import Flow

;; One stem, two branches.  Where the data are going is asked first,
;; because it rules out half the answers; then what is arriving.  Data
;; and schema are the two things a database is made of, and each branch
;; offers the other afterward.

(defun tabularium--unique-schema-name (name file)
  "Return NAME, or a suffixed variant, free for a schema on FILE.

A schema name is the key everything else looks a table up by, so
defining one that is taken silently repoints the existing schema at a
different database---which is how importing `cases.csv' next to a
`cases' table already in another file produced an empty table and a
schema pointing at the wrong place."
  (if (or (null (assoc name tabularium-schemata))
          (equal (file-truename
                  (expand-file-name
                   (or (plist-get (tabularium--get-schema name) :file) "")))
                 (file-truename (expand-file-name file))))
      name
    (tabularium--next-free-name
     name (lambda (c) (assoc c tabularium-schemata)))))

(defvar tabularium-import--data-extensions
  "\\.\\(csv\\|tsv\\|org\\)\\'"
  "Files the import prompts offer.")

(defun tabularium-import--create-database (db-file schema-name columns)
  "Define SCHEMA-NAME on DB-FILE with COLUMNS, and open it.

Through `tabularium-define-schema', not by pushing onto the schema
list: that is where a schema is validated, where its source file is
recorded, and where a new one is appended rather than put in front of
the tables already there.  Returns the schema file it would be written
to; writing it is the caller's question to ask."
  (setq db-file (expand-file-name db-file))
  (make-directory (file-name-directory db-file) t)
  (let ((schema-name (tabularium--unique-schema-name schema-name db-file)))
    (tabularium-define-schema
        schema-name :file db-file
        :table (tabularium--import-sanitize-column-name schema-name 0)
        :columns columns)
    (setq tabularium--open-table schema-name)
    (kill-local-variable 'tabularium--buffer-table)
    (condition-case err
        (tabularium--ensure-db)
      (error
       (setq tabularium-schemata
             (assoc-delete-all schema-name tabularium-schemata)
             tabularium--open-table nil)
       (signal (car err) (cdr err))))
    (tabularium--registry-add
     (list :name schema-name :file db-file
           :schema-file (tabularium--import-schema-file-default db-file)
           :last-used (float-time)))
    (tabularium--registry-refresh-if-visible)
    (tabularium--import-schema-file-default db-file)))

(defun tabularium-import--read-data-files (&optional dir)
  "Read data files one at a time, from DIR, ending on an empty answer.

Each prompt starts in the directory of the last file chosen: a set is
usually gathered from one place, and starting at `default-directory'
every time meant navigating back."
  (let (files (done nil))
    (while (not done)
      (let* ((here (or (and files (file-name-directory (car files))) dir))
             (f (read-file-name
                 "Import data from files [empty to finish]: "
                 here "" nil nil
                 (lambda (x) (or (file-directory-p x)
                                 (string-match-p
                                  tabularium-import--data-extensions x))))))
        (if (or (null f) (string-empty-p f) (file-directory-p f))
            (setq done t)
          (push (expand-file-name f) files))))
    (nreverse files)))

(defun tabularium-import--delete-database-files (file)
  "Delete FILE and the files SQLite writes beside it.
The WAL and shared-memory files hold committed data of their own; a
database deleted without them comes back with rows in it."
  (let ((n 0))
    (dolist (f (list file
                     (concat file "-wal")
                     (concat file "-shm")
                     (concat file "-journal")))
      (when (file-exists-p f)
        (delete-file f)
        (setq n (1+ n))))
    n))

(defun tabularium-import--read-existing-file (prompt dir &optional default predicate)
  "Read an existing regular file for PROMPT, starting in DIR.
DEFAULT is offered, and PREDICATE narrows the completions.

Asks again while the answer is a directory, and says so where the
answer was given.  `read-file-name' takes a directory even with
`require-match', because navigating into one is how a file is reached,
so the rejection has to come from here, not from whatever opens the
file three prompts later."
  (let ((file nil))
    (while (null file)
      (let ((answer (expand-file-name
                     (read-file-name prompt dir default t nil predicate))))
        (cond
         ((file-directory-p answer)
          (message "`%s' is a directory; choose a file inside it"
                   (abbreviate-file-name answer))
          (sit-for 1.5)
          (setq dir (file-name-as-directory answer)))
         ((not (file-regular-p answer))
          (message "`%s' is not a file" (abbreviate-file-name answer))
          (sit-for 1.5))
         (t (setq file answer)))))
    file))

(defun tabularium-import--read-writable-file (prompt dir default)
  "Read a file for PROMPT from DIR, asking again while it is a directory.
DEFAULT is offered.

Said where the answer is given rather than after the next question.
A directory traveling on as a filename reached the overwrite check,
which reported that a file of that name existed---true, and about
something the user had not meant to name."
  (let ((file nil))
    (while (null file)
      (let ((answer (expand-file-name
                     (read-file-name prompt dir default nil
                                     (file-name-nondirectory default)))))
        (if (file-directory-p answer)
            (progn
              (message "`%s' is a directory; name a file inside it"
                       (abbreviate-file-name answer))
              (sit-for 1.5)
              (setq dir (file-name-as-directory answer)))
          (setq file answer))))
    file))

(defun tabularium-import--read-new-database ()
  "Read a label and a file for a database being created.
Returns the file.  An empty label takes the default, as the other
default-bearing prompts in this package do."
  (let* ((fallback (tabularium--default-database-label))
         (typed (read-string (format "Database label [%s]: " fallback)))
         (name (if (string-empty-p (string-trim typed)) fallback (string-trim typed)))
         (slug (tabularium--slugify name))
         (default (expand-file-name
                   (concat (if (string-empty-p slug) "database" slug) ".db")
                   default-directory))
         (file (tabularium--confirm-overwrite
                (tabularium-import--read-writable-file
                 "Database file: " (file-name-directory default) default)
                "A file of that name")))
    (make-directory (file-name-directory file) t)
    ;; Overwriting a database means the tables it used to hold are gone,
    ;; so the rows naming them are stale.  Left behind they point at a
    ;; file whose contents no longer match, which is worse than absent.
    (tabularium-import--purge-database file)
    ;; Any handle still open would keep the deleted file alive and hand
    ;; the new database the old rows.
    (ignore-errors (tabularium-db-close-all-connections))
    ;; Replaced rather than reopened, so that the import starts a database
    ;; instead of appending to the old rows.
    (tabularium-import--delete-database-files file)
    (let ((conn (sqlite-open file))) (sqlite-close conn))
    (tabularium--record-database-label file name)
    file))

(defun tabularium-import--purge-database (file)
  "Remove every schema and registry row naming FILE."
  (let ((truename (ignore-errors (file-truename (expand-file-name file)))))
    (when truename
      (dolist (n (tabularium--registry-schemata-for-file file))
        (tabularium--registry-remove n)
        (setq tabularium-schemata (assoc-delete-all n tabularium-schemata)))
      (dolist (e (cl-remove-if-not
                  (lambda (e)
                    (let ((f (plist-get e :file)))
                      (and f (equal (ignore-errors
                                      (file-truename (expand-file-name f)))
                                    truename))))
                  (copy-sequence tabularium--registry-list)))
        (tabularium--registry-remove (plist-get e :name)))
      (tabularium--registry-refresh-if-visible))))

(defun tabularium--import-schema-file-default (db-file)
  "Return the schema file to offer for DB-FILE.

The one its tables already came from, when they came from one:
importing into a database that has a schema file should offer to write
that file, not a second one beside it describing half the database."
  (or (car (delq nil
                 (mapcar (lambda (n)
                           (car (gethash n tabularium--schema-source-files)))
                         (tabularium--registry-schemata-for-file db-file))))
      (expand-file-name (concat (file-name-base db-file) ".schema.el")
                        (file-name-directory db-file))))

(defun tabularium-import--place-schema (source db-file)
  "Return the schema file to use for DB-FILE, given SOURCE.

Offers to copy rather than assuming it: a schema file that came from
somewhere else should not silently become the one this package writes
to and an expunge deletes."
  (if (not (y-or-n-p "Copy the schema file, leaving the original where it is? "))
      ;; Used where it lies, but still repointed, since the file names
      ;; the database its author had and the import is for this one.
      (let ((file (expand-file-name source)))
        (tabularium-import--repoint-schema-file file db-file)
        file)
    (let* ((default (tabularium--import-schema-file-default db-file))
           (dest (tabularium--confirm-overwrite
                  (expand-file-name
                   (read-file-name "Save the copy as: "
                                   (file-name-directory default)
                                   default nil
                                   (file-name-nondirectory default)))
                  "A file of that name")))
      (make-directory (file-name-directory dest) t)
      (copy-file (expand-file-name source) dest t)
      (tabularium-import--rename-schema-file-references dest)
      ;; And the paths inside it, which name the database its author
      ;; had, so that the tables are registered under this one.
      (tabularium-import--repoint-schema-file dest db-file)
      dest)))

(defun tabularium-import--repoint-schema-file (file db-file)
  "Rewrite every `:file' in FILE to name DB-FILE.

Returns the number rewritten.  Says so when it finds a `:file' it
cannot rewrite---one given a variable rather than a literal path.
That one comes out the other side unchanged, which leaves some of the
file's schemata pointing at the old database and the registry showing
two rows for what the user named once."
  (when (file-exists-p file)
    (let ((want (abbreviate-file-name (expand-file-name db-file)))
          (n 0) (skipped 0))
      (with-temp-file file
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward
                "^\\([ \t]*:file[ \t]+\\)\"[^\"\n]*\"" nil t)
          (replace-match (format "\\1\"%s\"" want) t)
          (setq n (1+ n)))
        ;; Anything else after `:file' is a form, not a path.
        (goto-char (point-min))
        (while (re-search-forward
                "^[ \t]*:file[ \t]+\\([^\" \t\n][^ \t\n]*\\)" nil t)
          (setq skipped (1+ skipped))))
      (when (> skipped 0)
        (message "%d `:file' value%s in %s %s not a literal path and %s left alone"
                 skipped (if (= 1 skipped) "" "s")
                 (file-name-nondirectory file)
                 (if (= 1 skipped) "is" "are")
                 (if (= 1 skipped) "was" "were"))
        (sit-for 2))
      n)))

(defun tabularium-import--rename-schema-file-references (file)
  "Rewrite FILE's own name in its header, footer, and `provide' form.

A copied schema file otherwise announces itself as the original in
three places, and a `provide' naming the old feature means loading the
copy marks the original as loaded---so the next `require' of it does
nothing and the original is never read."
  (when (file-exists-p file)
    (let* ((base (file-name-nondirectory file))
           (stem (file-name-base file))
           (feature (replace-regexp-in-string "\\.schema\\\'" "" stem)))
      (with-temp-file file
        (insert-file-contents file)
        ;; ;;; OLD --- SUMMARY  -*- ... -*-
        (goto-char (point-min))
        (when (re-search-forward "^;;;[ \t]+\\([^ \t\n]+\\)[ \t]+---" nil t)
          (replace-match base t t nil 1))
        ;; ;;; OLD ends here
        (goto-char (point-min))
        (when (re-search-forward "^;;;[ \t]+\\([^ \t\n]+\\)[ \t]+ends here" nil t)
          (replace-match base t t nil 1))
        ;; (provide 'old)
        (goto-char (point-min))
        (when (re-search-forward "^(provide[ \t]+.\\([^ \t)]+\\))" nil t)
          (replace-match feature t t nil 1))))
    file))

(defun tabularium-import--load-schema-file (file)
  "Load FILE and return the schema names it declared.
Signals when it declares none, or will not load."
  (let ((tabularium--declared-by-file '()))
    (condition-case err
        (load (expand-file-name file) nil t)
      (error (user-error "Schema file has an error (%s)"
                         (error-message-string err))))
    (let ((declared (nreverse tabularium--declared-by-file)))
      (unless declared
        (user-error "%s declares no schemata"
                    (file-name-nondirectory file)))
      declared)))

(defun tabularium-import--labels-question ()
  "Ask whether a file's header row names the columns."
  (y-or-n-p "Use the file headers as column labels? "))

(defun tabularium-import--generic-labels (columns)
  "Return COLUMNS with generic labels: column_1, column_2, and so on."
  (let ((n 0))
    (mapcar (lambda (c)
              (setq n (1+ n))
              (plist-put (copy-sequence c) :label (format "column_%d" n)))
            columns)))

(defvar tabularium-import--pending-draft nil
  "A draft to show once the table it describes is on screen, or nil.
Held as (TEXT SCHEMA-FILE DB-FILE).")

(defun tabularium-import--finish (name)
  "Open NAME, show it, and open any draft beside it."
  (when name
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open name))
    (tabularium--registry-refresh-if-visible)
    (tabularium-view)
    ;; After the view has the window, so the split goes to the draft.
    (when tabularium-import--pending-draft
      (let ((d tabularium-import--pending-draft))
        (setq tabularium-import--pending-draft nil)
        (apply #'tabularium--schema-draft-buffer d)))))

;;; *** 1.3.1 Data-Based Import

(defun tabularium-import--free-table-name (base db-file)
  "Return a table name for BASE that DB-FILE does not already use.

Asks when it collides.  Suffixing in silence gave `patients_2' beside
`patients', which is a guess about what was meant---the file may be
a second batch for the table already there, or a table of its own that
happens to share a filename."
  (let ((taken (delq nil (mapcar #'tabularium-table-label
                                 (tabularium--registry-schemata-for-file
                                  db-file)))))
    (if (not (member base taken))
        base
      (let ((answer (read-string (tabularium--prompt "`%s' is already a table of this database.  Name for the new table: "
                                                     base)
                                 (tabularium--scoped-schema-name base db-file))))
        (if (string-empty-p (string-trim answer))
            (tabularium--scoped-schema-name base db-file)
          answer)))))

(defun tabularium-import--plan-for-file (file db-file labels-p)
  "Return (NAME COLUMNS ROWS) for FILE bound for DB-FILE, writing nothing.

LABELS-P decides whether the header row names the columns.  Without
it the first row is data, so the columns are named by position and
every row is kept."
  (let* ((parsed (tabularium-import--read-any file))
         (headers (car parsed))
         (rows (cdr parsed)))
    ;; Without labels the header row was never a header: it is data,
    ;; and dropping it would lose a row.
    (unless labels-p
      (setq rows (cons headers rows)))
    (unless rows
      (user-error "No rows in %s" (file-name-nondirectory file)))
    (let* ((base (tabularium--slugify (file-name-base file)))
           (base (if (string-empty-p base) "table" base))
           ;; A name already in this database is asked about rather
           ;; than suffixed in silence, since it is as likely a
           ;; mistake as an intention.
           (base (tabularium-import--free-table-name base db-file))
           ;; Two names: the key, unique across the package, and the
           ;; name this table is known by inside its own database.
           (key (tabularium--unique-schema-name base db-file))
           (shown (tabularium--scoped-schema-name base db-file))
           (columns (tabularium-import--generate-schema
                     headers rows (tabularium-import--primary-column rows)))
           (columns (if labels-p columns
                      (tabularium-import--generic-labels columns))))
      (list key columns rows shown))))

(defun tabularium-import--realize (plan db-file)
  "Create the table PLAN describes in DB-FILE and fill it."
  (let ((name (nth 0 plan))
        (columns (nth 1 plan))
        (rows (nth 2 plan)))
    (tabularium-define-schema
        name :file db-file
        :label (or (nth 3 plan) name)
        :table (tabularium--import-sanitize-column-name
                (or (nth 3 plan) name) 0)
        :columns columns)
    (tabularium--registry-add
     (list :name name :file db-file
           :schema-file (tabularium--import-schema-file-default db-file)
           :last-used (float-time)))
    (let ((tabularium--switch-confirmed t))
      (tabularium-database-open name))
    (tabularium--import-insert-rows rows columns)
    name))

(defun tabularium-import--append-to-schema-file (plans db-file)
  "Add the definitions PLANS describe to DB-FILE's schema file.

Inserted before the file's footer rather than rewritten from the
schema list, and no prompt asks where: the database is the one already
open, so its schema file is known, and it may carry computed columns,
foreign keys, and labels that were typed by hand.  Regenerating it would put
those back the way the package would have written them, which is to
say lose them."
  (let ((file (tabularium--import-schema-file-default db-file)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (when (file-exists-p file)
        (insert-file-contents file))
      (if (zerop (buffer-size))
          (progn
            (insert (format ";;; %s --- Schema for %s  -*- lexical-binding: t; -*-\n\n"
                            (file-name-nondirectory file)
                            (tabularium-database-label db-file)))
            (insert "(require 'tabularium)\n\n")
            (dolist (p plans)
              (insert (tabularium--schema-definition-of
                       (nth 0 p) db-file (nth 1 p) (nth 3 p)) "\n"))
            (insert (format ";;; %s ends here\n" (file-name-nondirectory file))))
        ;; Before the footer when there is one, at the end when there
        ;; is not.  Either way nothing already in the file moves.
        (goto-char (point-max))
        (if (re-search-backward "^;;;[^\n]*ends here" nil t)
            (goto-char (match-beginning 0))
          (goto-char (point-max))
          (unless (bolp) (insert "\n")))
        (dolist (p plans)
          (insert (tabularium--schema-definition-of
                   (nth 0 p) db-file (nth 1 p) (nth 3 p)) "\n"))))
    (dolist (p plans)
      (puthash (nth 0 p) (list file) tabularium--schema-source-files))
    (message "Added %d table%s to %s"
             (length plans) (if (= 1 (length plans)) "" "s")
             (abbreviate-file-name file))
    file))

(defun tabularium-import--plans-schema-file (plans db-file)
  "Write the schema PLANS describe for DB-FILE to a file the user chooses."
  (let* ((default (tabularium--import-schema-file-default db-file))
         (dest (tabularium--confirm-overwrite
                (expand-file-name
                 (read-file-name "Save the schema as: "
                                 (file-name-directory default)
                                 default nil
                                 (file-name-nondirectory default)))
                "A file of that name")))
    (make-directory (file-name-directory dest) t)
    ;; The tables the database already has come first, then the new
    ;; ones, so that the schema file describes all of them.
    (let* ((keys (mapcar #'car plans))
           (existing (cl-remove-if
                      (lambda (n) (member n keys))
                      (tabularium--registry-schemata-for-file db-file))))
      (with-temp-file dest
        (insert (format ";;; %s --- Schema for %s  -*- lexical-binding: t; -*-\n\n"
                        (file-name-nondirectory dest)
                        (tabularium-database-label db-file)))
        (insert "(require 'tabularium)\n\n")
        (dolist (n existing)
          (insert (tabularium--schema-definition-string n) "\n"))
        (dolist (p plans)
          (insert (tabularium--schema-definition-of
                   (nth 0 p) db-file (nth 1 p) (nth 3 p)) "\n"))
        (insert (format ";;; %s ends here\n" (file-name-nondirectory dest)))))
    (dolist (p plans)
      (puthash (nth 0 p) (list dest) tabularium--schema-source-files))
    (message "Schema saved to %s" (abbreviate-file-name dest))
    dest))

(defun tabularium-import--save-plans (plans db-file new)
  "Write the schema PLANS describe for DB-FILE.

NEW says the database was created by this import, in which case the
file is written whole and the user is asked where.  Otherwise the
definitions are added to the schema file the database already has:
where to put them is not a question, and rewriting the file would
discard whatever was typed into it by hand."
  (if new
      (tabularium-import--plans-schema-file plans db-file)
    (tabularium-import--append-to-schema-file plans db-file)))

(defun tabularium-import--shorthand-plans (plans db-file new)
  "Read the columns of PLANS as shorthand lines, then write the schema.
DB-FILE is the database, and NEW says it is being created.

The same work the wizard does, in one line per table instead of eight
prompts per column.  Each line arrives filled in with what was read
from the file---under the header row's labels or under `column_1' and
its successors, exactly as the wizard is seeded---so the common case
is reading it and accepting it.

Computed columns are not in the syntax: a formula is Lisp, and
cramming one into a colon-separated token would be a worse notation
than the one it already has.  `Manual' is where those go."
  (let ((out
         (mapcar
          (lambda (p)
            (let* ((n (nth 0 p))
                   (shown (or (nth 3 p) n))
                   (label (read-string (tabularium--prompt "Table label [%s]: " shown)
                                       nil nil shown))
                   (line (read-string
                          (format "%s columns: " label)
                          (tabularium--columns-to-shorthand (nth 1 p))))
                   (columns (condition-case err
                                (tabularium--parse-shorthand line)
                              (error (message "%s; the columns read from the file are kept"
                                              (error-message-string err))
                                     nil))))
              (if columns (list n columns (nth 2 p) label) p)))
          plans)))
    (tabularium-import--save-plans out db-file new)
    out))

(defun tabularium-import--schema-method (plans db-file labels-p new)
  "Offer the five ways to settle the schema for PLANS.  Return PLANS.
DB-FILE is the database, LABELS-P says the files carry header rows,
and NEW says the database is being created.

Each method works on the plans---name, columns, rows---rather than
on tables, because no table exists yet.  Changing a schema after its
table is built leaves the two disagreeing, and the rows are then
queried by names the table does not have."
  (pcase (tabularium--read-action
          "Schema"
          '((?a "Auto-generate" "Infer the columns and their types from the data.")
            (?l "Locate" "Take the columns of an existing schema file.")
            (?w "Wizard" "Build the columns by questions, one property at a time.")
            (?s "Shorthand" "Write the columns on one line, as name:type:flag, comma-separated.")
            (?m "Manual" "Write the columns in the schema file, from a draft.")
            (?k "Skip" "Build the tables without writing a schema file.")))
    ("Auto-generate"
     (tabularium-import--save-plans plans db-file new) plans)
    ("Locate"
     ;; The located file lends its columns and is left as it is, since
     ;; its tables would load under names another database may hold.
     (let* ((src (tabularium-import--read-existing-file "Schema file: " nil nil
                                                        (lambda (f) (or (file-directory-p f)
                                                                        (string-match-p "\\.el\\'" f)))))
            (adopted (tabularium-import--adopt-into-plans plans src)))
       (tabularium-import--save-plans adopted db-file new)
       adopted))
    ("Wizard" (tabularium-import--wizard-plans plans db-file labels-p new))
    ("Shorthand" (tabularium-import--shorthand-plans plans db-file new))
    ("Manual" (tabularium-import--draft-plans plans db-file new))
    ("Skip" plans)))

(defun tabularium-import--schema-columns (file)
  "Return an alist of each name schema FILE declares and its columns.
Read without loading the file, so nothing it declares is defined, and
nothing in it is evaluated: columns written other than as a quoted
list are not read."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((out '()))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form) (eq (car form) 'tabularium-define-schema)
                         (stringp (cadr form)))
                (let ((value (plist-get (cddr form) :columns)))
                  (push (cons (cadr form)
                              (and (eq (car-safe value) 'quote) (cadr value)))
                        out)))))
        (error nil))
      (nreverse out))))

(defun tabularium-import--adopt-into-plans (plans schema-file)
  "Replace the columns of each of PLANS with what SCHEMA-FILE declares.
The file is read, not loaded: what it declares is not defined here."
  (let* ((declared (tabularium-import--schema-columns schema-file))
         (names (mapcar #'car declared)))
    (mapcar
     (lambda (p)
       (let* ((n (nth 0 p))
              (match (or (car (member n names))
                         (and (= 1 (length names)) (car names)))))
         (if (not match)
             (progn (message "`%s' is not declared in %s; left as imported"
                             n (file-name-nondirectory schema-file))
                    p)
           ;; The display name is carried through, so that a Locate on a
           ;; re-import names the table as every other method does.
           (list n (cdr (assoc match declared)) (nth 2 p) (nth 3 p)))))
     plans)))

(defun tabularium-import--wizard-plans (plans db-file labels-p new)
  "Walk the wizard over each of PLANS, then write the schema.
DB-FILE is the database, and NEW says it is being created.

Each table is named before its columns are asked about, and the
columns already read from the file are offered as the starting point
-- with LABELS-P, under the labels the header row gave; without it,
under `column_1' and its successors, so the count is still right."
  (let ((out
         (mapcar
          (lambda (p)
            (let* ((n (nth 0 p))
                   (shown (or (nth 3 p) n))
                   (label (read-string (tabularium--prompt "Table label [%s]: " shown)
                                       nil nil shown))
                   (tabularium--wizard-table-label label)
                   (seeds (mapcar (lambda (c)
                                    (list :name (plist-get c :name)
                                          :label (plist-get c :label)))
                                  (nth 1 p)))
                   (columns (tabularium--wizard-read-columns seeds)))
              (if columns (list n columns (nth 2 p) label) p)))
          plans)))
    (ignore labels-p)
    (tabularium-import--save-plans out db-file new)
    out))

(defun tabularium-import--draft-plans (plans db-file new)
  "Arrange for the schema PLANS describe to open beside the table.
DB-FILE is the database, and NEW says it is being created.

Deferred rather than shown now: the tables do not exist yet, so the
view that should hold the window is not there either---opening the
draft first meant both buffers landed in the split, with the table on
top of the schema meant to describe it.

Returns the plans unchanged.  What the buffer writes is a file, not
the tables, so the two agree until it is loaded."
  (setq tabularium-import--pending-draft
        (list (mapconcat (lambda (p)
                           (tabularium--schema-definition-of
                            (nth 0 p) db-file (nth 1 p) (nth 3 p)))
                         plans "\n")
              (tabularium--import-schema-file-default db-file)
              db-file
              (not new)))
  plans)

(defun tabularium-import--data (db-file &optional new)
  "Import data files into DB-FILE, which is being created when NEW is non-nil.

The schema is settled *before* any rows go in.  Creating the tables
first and asking about the schema afterward meant the wizard and the
other methods changed a schema whose table already existed with the
old columns---so the view queried names the table did not have, and
every table read as empty."
  (let ((files (tabularium-import--read-data-files)))
    (unless files
      (user-error "No files chosen"))
    (let* ((labels-p (tabularium-import--labels-question))
           (plans '())
           (failed '()))
      ;; Read every file first: what is in them decides the columns, and
      ;; nothing is written until the columns are agreed.
      (dolist (f files)
        (condition-case err
            (push (tabularium-import--plan-for-file f db-file labels-p) plans)
          (error (push (cons f (error-message-string err)) failed))))
      (setq plans (nreverse plans))
      (unless plans
        (user-error "Nothing to import"))
      ;; The wording follows the destination: creating a database, the
      ;; question is whether it gets a schema file at all; adding to one,
      ;; the file exists and the question is about the new tables.
      (when (y-or-n-p (if new
                          "Create a schema file? "
                        "Create schemata for the imported data? "))
        (setq plans
              (tabularium-import--schema-method plans db-file labels-p new)))
      (dolist (p plans)
        (tabularium-import--realize p db-file))
      (message "Imported %s%s"
               (string-join (mapcar #'car plans) ", ")
               (if failed
                   (format ".  Skipped: %s"
                           (mapconcat (lambda (f)
                                        (format "%s (%s)"
                                                (file-name-nondirectory (car f))
                                                (cdr f)))
                                      failed ", "))
                 ""))
      (tabularium-import--finish (car (car plans))))))

;;; *** 1.3.2 Schema-Based Import

(defun tabularium-import--schema-names (file)
  "Return the names schema FILE declares, read without loading it."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((names '()))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form) (eq (car form) 'tabularium-define-schema)
                         (stringp (cadr form)))
                (push (cadr form) names))))
        (error nil))
      (nreverse names))))

(defun tabularium-import--held-names (file db-file)
  "Return the names schema FILE declares that are in another database.
Held by a table loaded for another database or by a registry row for
one; or, when FILE is the schema file another database is registered
with, all of them.  Loaded for DB-FILE as they are, they would take
that database's tables over, and its row in the registry."
  (tabularium--registry-ensure-loaded)
  (let* ((names (tabularium-import--schema-names file))
         (other (lambda (f) (and f (not (tabularium--same-file-p f db-file))))))
    (if (cl-some (lambda (row)
                   (and (funcall other (plist-get row :file))
                        (plist-get row :schema-file)
                        (tabularium--same-file-p (plist-get row :schema-file) file)))
                 tabularium--registry-list)
        names
      (seq-filter
       (lambda (n)
         (or (funcall other (plist-get (tabularium--get-schema n) :file))
             (cl-some (lambda (row)
                        (and (equal (plist-get row :name) n)
                             (funcall other (plist-get row :file))))
                      tabularium--registry-list)))
       names))))

(defun tabularium-import--adopt-renamed (file db-file)
  "Give DB-FILE a copy of the tables schema FILE declares, renamed where taken.
FILE belongs to another database, so its tables are that database's:
they are loaded for it where they are not already, then copied as
`tabularium-database-create-from-schema-file' copies them, every name
another table holds numbered on, with foreign keys, joins, and pivots
following.  The copy is written to a schema file of DB-FILE's own.
Returns the names it declares."
  (let ((names (tabularium-import--schema-names file)))
    (unless (cl-every #'tabularium--get-schema names)
      (unless (tabularium--registry-load-schema-file file)
        (user-error "%s does not load: %s" (abbreviate-file-name file)
                    (or (cdr tabularium--registry-last-schema-error)
                        "it declares no schema"))))
    (let* ((source-file (plist-get (tabularium--get-schema (car names)) :file))
           (primary (or (car (tabularium--declared-table-order source-file))
                        (cl-find-if-not #'tabularium-derived-p names)
                        (car names)))
           (taken (lambda (c)
                    (or (assoc c tabularium-schemata)
                        (cl-some (lambda (row) (equal (plist-get row :name) c))
                                 tabularium--registry-list))))
           (new-primary (tabularium--next-free-name primary taken))
           (built (tabularium--save-as-schemata primary new-primary
                                                (expand-file-name db-file)))
           (defs (car built))
           (order (cdr built)))
      (dolist (d defs)
        (apply #'tabularium-define-schema (car d) (cdr d)))
      (when order
        (apply #'tabularium-define-table-order order))
      (tabularium--save-schema-to-file new-primary)
      (mapcar #'car defs))))

(defun tabularium-import--from-schema (db-file &optional new)
  "Import a schema file into DB-FILE, then offer to fill its tables.
NEW says the database is being created."
  (let* ((src (tabularium-import--read-existing-file "Schema file: " nil nil
                                                     (lambda (f) (or (file-directory-p f)
                                                                     (string-match-p "\\.el\\'" f)))))
         ;; A file another database uses gives this one a renamed copy,
         ;; never its own tables: loaded as they are, they would take that
         ;; database's over, and its row in the registry.
         (held (tabularium-import--held-names src db-file))
         (schema-file (if held
                          (tabularium--registry-schema-file-for-db db-file)
                        (tabularium-import--place-schema src db-file)))
         (declared (if held
                       (progn
                         (message "%s belongs to another database; this one gets a copy, its tables renamed where their names were taken"
                                  (file-name-nondirectory src))
                         (tabularium-import--adopt-renamed src db-file))
                     (tabularium-import--load-schema-file schema-file)))
         ;; The order the file declares, read before its tables are moved
         ;; to this database: it is kept under the file they named.
         (order (and declared (not held)
                     (tabularium--table-order-for
                      (plist-get (tabularium--get-schema (car declared)) :file)))))
    ;; Every table it declares lives in the database being imported into,
    ;; whatever paths the file itself named.
    (dolist (n declared)
      (let ((plist (tabularium--get-schema n)))
        (setcdr (assoc n tabularium-schemata)
                (plist-put (copy-sequence plist) :file db-file)))
      (puthash n (list schema-file) tabularium--schema-source-files)
      (tabularium--registry-add
       (list :name n :file db-file :schema-file schema-file
             :last-used (float-time))))
    ;; Only when this import made the database: its file then
    ;; describes every table.  Adding a schema file to one already
    ;; open, the file chosen is the file.
    (when (and new
               (cl-set-difference
                (tabularium--registry-schemata-for-file db-file) declared
                :test #'equal))
      (tabularium--save-schema-to-file (car declared)))
    (let ((kept (seq-filter (lambda (n) (member n declared)) order)))
      (when kept
        (apply #'tabularium-define-table-order kept)))
    (when (y-or-n-p "Import data? ")
      (tabularium-import--fill declared schema-file))
    (tabularium-import--finish
     (or (car (tabularium--declared-table-order db-file)) (car declared)))))

(defun tabularium-import--fill (names schema-file)
  "Fill the tables NAMES of SCHEMA-FILE, asking for each one's data source.

Per table rather than by matching filenames: the schema already says
what the tables are, so the only question left is which file goes with
which---and asking it directly also covers the case where the header
row is not a header row, which no amount of name matching can.

Joins and pivots are passed over: their rows are derived from the
tables they read, and have no file of their own to come from."
  (let ((relabeled nil)
        (relabeled-this nil)
        ;; Each prompt opens where the last one found something, since
        ;; the tables of one database almost always come from one
        ;; folder.
        (here nil))
    (dolist (n (cl-remove-if #'tabularium-derived-p names))
      (let ((f (read-file-name (tabularium--prompt "Data source for table `%s' [empty to skip]: "
                                                   (tabularium-table-label n))
                               here "" nil nil
                               (lambda (x) (or (file-directory-p x)
                                               (string-match-p
                                                tabularium-import--data-extensions x))))))
        (unless (or (null f) (string-empty-p f) (file-directory-p f))
          (setq here (file-name-directory (expand-file-name f)))
          (let ((tabularium--switch-confirmed t))
            (tabularium-database-open n))
          (setq relabeled-this nil)
          (unless (tabularium-import--labels-question)
            (setq relabeled-this t)
            ;; The first row is data, not names, so the schema's
            ;; labels are replaced and the rows are taken by position;
            ;; the rest stays as declared.
            (let ((plist (tabularium--get-schema n)))
              (apply #'tabularium-define-schema n
                     (plist-put (copy-sequence plist) :columns
                                (tabularium-import--generic-labels
                                 (plist-get plist :columns)))))
            (setq relabeled t))
          (condition-case err
              (tabularium-import-append (expand-file-name f)
                                        (and relabeled-this 'position))
            (error (message "%s: %s" (file-name-nondirectory f)
                            (error-message-string err)))))))
    (when (and relabeled schema-file)
      (tabularium--save-schema-to-file (car names))
      (message "Labels replaced and %s rewritten"
               (abbreviate-file-name schema-file)))))

;;; *** 1.3.3 The Stem

;;;###autoload (autoload 'tabularium-import "tabularium" nil t)
(defun tabularium-import ()
  "Import data or a schema, into a new database or the one open.

Two questions before anything happens: where it is going, then what is
arriving.  Where comes first because it rules out half the answers---
there is nothing to append to in a database that does not exist yet."
  (interactive)
  (let* ((open (ignore-errors (tabularium--database-file)))
         (where (tabularium--read-action
                 "Import into"
                 (append
                  '((?n "New database" "Create a database, and import into it."))
                  (and open
                       '((?a "Active database" "Import into the database that is open."))))))
         (new (equal where "New database")))
    (if new (tabularium-import-new) (tabularium-import-active))))

(defun tabularium-import--branch (db-file new)
  "Ask what is arriving into DB-FILE, and run it.
NEW says whether the database was just created, which is what rules
out appending: there are no rows there to append to."
  (unless db-file
    (user-error "No database is open to import into"))
  (pcase (tabularium--read-action
          "Import"
          (append
           '((?d "Data" "Import rows from a file, with a schema made for them.")
             (?s "Schema" "Create the tables of a schema file, without rows."))
           (unless new
             '((?a "Append" "Add rows from a file to a table of the database.")))))
    ("Data" (tabularium-import--data db-file new))
    ("Schema" (tabularium-import--from-schema db-file new))
    ("Append" (call-interactively 'tabularium-import-append))))

;;;###autoload (autoload 'tabularium-import-new "tabularium" nil t)
(defun tabularium-import-new ()
  "Import into a database created now.
`tabularium-import' asks which; this answers it."
  (interactive)
  (tabularium-import--branch (tabularium-import--read-new-database) t))

;;;###autoload (autoload 'tabularium-import-active "tabularium" nil t)
(defun tabularium-import-active ()
  "Import into the database already open."
  (interactive)
  (let ((open (ignore-errors (tabularium--database-file))))
    (unless open
      (user-error "No database is open"))
    (tabularium-import--branch open nil)))

;;; ** 1.4 Schema Generation

(defun tabularium-import--infer-type (values)
  "Infer the best type for a list of VALUES.
Returns one of: integer, number, date, text."
  (let ((non-empty (seq-filter (lambda (v) (and v (not (string-empty-p v)))) values)))
    (cond
     ((null non-empty) 'text)
     ((seq-every-p (lambda (v) (string-match-p "^-?[0-9]+$" v)) non-empty)
      'integer)
     ((seq-every-p (lambda (v) (string-match-p "^-?[0-9]*\\.?[0-9]+$" v)) non-empty)
      'number)
     ((seq-every-p (lambda (v) (string-match-p "^[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}$" v)) non-empty)
      'date)
     (t 'text))))

(defun tabularium-import--estimate-width (values name)
  "Estimate display width for column NAME based on VALUES."
  (let* ((max-value-len (apply #'max 0 (mapcar #'length values)))
         (name-len (length name))
         (max-len (max max-value-len name-len)))
    (min 50 (max 5 max-len))))

(defun tabularium-import--unique-name (name seen)
  "Return NAME, or NAME with a numeric suffix if it is already in SEEN.
SEEN is a hash table recording the names taken so far, and is updated.

The second `dose' becomes `dose_2', the third `dose_3', which keeps
every source column and keeps them in order---dropping one, or letting
the collision reach SQLite, loses data the file plainly contained."
  (let ((candidate name)
        (n 1))
    (while (gethash candidate seen)
      (setq n (1+ n)
            candidate (format "%s_%d" name n)))
    (puthash candidate t seen)
    candidate))

(defun tabularium-import--primary-column (rows)
  "Return 0 when the first column of ROWS can serve as the primary key.
Returns nil otherwise, in which case a `row_id' is synthesized.

Being integers is not enough.  A primary key has to identify the row,
so every value must be present and no two may repeat---a column of
measurements that happens to hold whole numbers is data, not an
identifier.

Adopting any integer first column meant a blank in it was quietly
filled by SQLite with the next free id, and appending a second file
overwrote its identifiers the same way: values the file plainly
contained came out as a counter."
  (let ((first (mapcar #'car rows)))
    (and rows
         (eq (tabularium-import--infer-type first) 'integer)
         (not (cl-some (lambda (v) (or (null v) (string-empty-p (string-trim v))))
                       first))
         (= (length first)
            (length (delete-dups (mapcar #'string-trim (copy-sequence first)))))
         0)))

(defun tabularium-import--generate-schema (headers rows &optional primary-col)
  "Generate a Tabularium schema from HEADERS and ROWS.
PRIMARY-COL specifies which column (0-indexed) should be the primary key.
If no primary column is specified, an `id' column is prepended automatically."
  (let* ((n-cols (length headers))
         (columns-data (make-vector n-cols nil))
         ;; Sanitized headers can collide where the originals did not,
         ;; as `Total (n)' and `Total (%)', and SQLite refuses the
         ;; CREATE TABLE.  Made unique before anything is written.
         (seen (make-hash-table :test 'equal))
         (columns '()))
    (dotimes (i n-cols)
      (aset columns-data i
            (mapcar (lambda (row) (string-trim (or (nth i row) ""))) rows)))
    (dotimes (i n-cols)
      (let* ((header (nth i headers))
             (name (tabularium-import--unique-name
                    (tabularium--import-sanitize-column-name header i) seen))
             (values (aref columns-data i))
             (type (tabularium-import--infer-type values))
             (width (tabularium-import--estimate-width values name))
             (is-primary (and primary-col (= i primary-col)))
             (column (list :name (intern name)
                           :type type
                           ;; Trimmed: "  Pre-op BMI  " is padding in the
                           ;; sheet, not the name.
                           :label (string-trim header)
                           :width width)))
        (when is-primary
          (setq column (plist-put column :pk t)))
        (when (eq type 'text)
          (let ((unique-count (length (delete-dups (copy-sequence values)))))
            (when (and (> (length values) 5)
                       (< unique-count (* 0.8 (length values))))
              (setq column (plist-put column :complete 'historical)))))
        (push column columns)))
    (setq columns (nreverse columns))
    (unless (cl-find-if (lambda (f) (plist-get f :pk)) columns)
      ;; `:auto-primary' marks this column as made by Tabularium rather than
      ;; read from the file, so that `tabularium--import-insert-rows' skips it
      ;; when lining columns up.
      (push (list :name 'row_id :type 'integer :pk t :auto-primary t
                  :label "<id>" :width 5)
            columns))
    columns))

;;; ** 1.5 Writing Rows

(defun tabularium-import--flatten-cell (value)
  "Return VALUE with any newlines folded into single spaces.
`tabulated-list-mode' draws one row per line, so a cell containing a
newline splits its row in two and every column after it lands under
the wrong heading.  RFC 4180 allows the newline and the parser reads
it correctly; it is only the display that cannot carry it, so it is
folded on the way in rather than rejected."
  (if (and (stringp value) (string-match-p "[\r\n]" value))
      (string-trim (replace-regexp-in-string "[ \t]*[\r\n]+[ \t]*" " " value))
    value))

(defun tabularium-import--align-columns (stored rows)
  "Return STORED narrowed to what ROWS actually carry.

Values are matched to columns by *position*, so a file one column
short does not leave the last column empty---it shifts every value
one place to the left, and the first data value lands in the primary
key.  Nothing refuses that: a case number is a fine integer and a date
is a fine string, so the import succeeds and the table is quietly
wrong.

A file one short of a schema whose first column is the primary key is
the ordinary case: a key is the database's to assign, and writing it
in the file is the exception.  So the key is dropped and SQLite
numbers the rows.

Any other mismatch is refused, because there is no way to tell which
column the file left out."
  (let ((width (length (car rows)))
        (n (length stored)))
    (cond
     ((or (null rows) (= width n)) stored)
     ((and (= width (1- n)) (plist-get (car stored) :pk))
      (cdr stored))
     ((> width n)
      (user-error "The file has %d columns and `%s' takes %d"
                  width (tabularium-table-label
                         (tabularium--current-table))
                  n))
     (t
      (user-error
       "The file has %d columns and `%s' takes %d; name the missing one%s"
       width (tabularium-table-label (tabularium--current-table)) n
       (if (= 1 (- n width)) "" "s"))))))

(defun tabularium--import-insert-rows (rows columns)
  "Insert ROWS into the current Tabularium database using COLUMNS schema.
Two kinds of column are skipped, both because the file has no value for
them and leaving either in the zip shifts every later column along by
one:

Computed columns, which have no physical column at all.

A synthesized primary key, marked `:auto-primary' by
`tabularium-import--generate-schema' when the file declared none.  It
consumed the first source value, so a text first column landed in an
INTEGER PRIMARY KEY and SQLite refused the row with `datatype
mismatch'.  Omitting it lets SQLite assign the row id itself, which is
what an INTEGER PRIMARY KEY does."
  (let* ((stored-columns (cl-remove-if
                          (lambda (f) (or (tabularium--computed-column-p f)
                                          (plist-get f :auto-primary)))
                          columns))
         (stored-columns (tabularium-import--align-columns stored-columns rows))
         (column-names (mapcar (lambda (f) (plist-get f :name)) stored-columns))
         (imported 0)
         (errors 0)
         (reasons '()))
    (tabularium-db-with-transaction tabularium--db
      (dolist (row rows)
        (let ((data '()))
          (cl-loop for name in column-names
                   for value in row
                   do (let ((clean-value
                             (tabularium-import--flatten-cell
                              (string-trim (or value "")))))
                        (push (cons name (if (string-empty-p clean-value) nil clean-value))
                              data)))
          (setq data (nreverse data))
          (condition-case err
              (progn
                (tabularium--insert-row data)
                (cl-incf imported))
            (error
             (cl-incf errors)
             (when (<= errors 3)
               (push (or (tabularium--constraint-message err)
                         (format "row %d: %s"
                                 (+ imported errors) (error-message-string err)))
                     reasons))))))
      (setq reasons (nreverse reasons)))
    (when (> errors 0)
      ;; A warning rather than a message, which the view opening after
      ;; it would hide.
      (display-warning
       'tabularium
       (format-message "%d of %d rows were refused by `%s'.\n\n%s%s"
                       errors (+ imported errors)
                       (tabularium-table-label (tabularium--current-table))
                       (mapconcat (lambda (r) (format "  %s" r)) reasons "\n")
                       (if (> errors 3)
                           (format "\n  … and %d more" (- errors 3))
                         ""))
       :warning))
    imported))

;;; ** 1.6 Org Tables

(defun tabularium-import--org-strip (value)
  "Return VALUE as a plain string, trimmed and without text properties.
`org-table-to-lisp' hands back the buffer's own strings, fontification
and all.  A propertized label is not merely untidy in the schema file:
its `%' is consumed when the header is used as a format string, so
`% Change' rendered as `Change'."
  (substring-no-properties (string-trim (format "%s" (or value "")))))

(defun tabularium-import--org-parse-table-at-point ()
  "Parse the org-table at point, returning (HEADERS . ROWS)."
  (unless (org-at-table-p)
    (user-error "Not at an Org table"))
  (let* ((table (org-table-to-lisp))
         (data-rows (seq-filter #'listp table))
         (strip (lambda (row) (mapcar #'tabularium-import--org-strip row)))
         (headers (funcall strip (car data-rows)))
         (rows (mapcar strip (cdr data-rows))))
    (cons headers rows)))

(defun tabularium-import--org-table-by-label (label)
  "Return (HEADERS . ROWS) for the table LABEL names in the current buffer.
LABEL is either a `#+NAME' or one of the generated descriptions
`tabularium-import--org-list-tables' gives an unnamed table, so a table
with no name of its own can still be chosen."
  (let ((row (assoc label (tabularium-import--org-list-tables))))
    (when row
      (save-excursion
        (goto-char (cdr row))
        (tabularium-import--org-parse-table-at-point)))))

(defun tabularium-import--org-find-first-table ()
  "Find and return the first org-table in the buffer."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^|" nil t)
      (beginning-of-line)
      (when (org-at-table-p)
        (tabularium-import--org-parse-table-at-point)))))

(defun tabularium-import--org-list-tables ()
  "Return a list of all tables in the current org buffer.
Each element is (NAME . POSITION) where NAME is the #+NAME or a generated
description like \"Table at line 42\", and POSITION is the buffer position."
  (save-excursion
    (goto-char (point-min))
    (let ((tables '()))
      (while (re-search-forward "^|" nil t)
        (beginning-of-line)
        (if (org-at-table-p)
            (let* ((pos (point))
                   (line-num (line-number-at-pos))
                   (name (save-excursion
                           (forward-line -1)
                           (if (looking-at "^#\\+NAME:\\s-*\\(.+\\)\\s-*$")
                               (match-string-no-properties 1)
                             (forward-line -1)
                             (when (looking-at "^#\\+NAME:\\s-*\\(.+\\)\\s-*$")
                               (match-string-no-properties 1)))))
                   (display-name (or name
                                     (format "Unnamed table at line %d" line-num))))
              (push (cons display-name pos) tables)
              ;; `org-table-end' gives a position but does not move
              ;; point, so go there for the next search to start
              ;; beyond this table.
              (goto-char (org-table-end)))
          ;; Not at a table---advance past the matched `|' so the search
          ;; does not re-find the same position on the next iteration.
          (forward-line 1)))
      (nreverse tables))))

;;;###autoload (autoload 'tabularium-import-org-table-at-point "tabularium" nil t)
(defun tabularium-import-org-table-at-point ()
  "Import the org-table at point into a Tabularium database.
Must be called with point inside an org-table.

The destination is offered with the database beside the file being
read pre-filled---\"notes.org\" gives \"notes.db\"---so accepting it costs
a keystroke and choosing elsewhere is still possible."
  (interactive)
  (require 'org)
  (require 'org-table)
  (unless (org-at-table-p)
    (user-error "Point is not inside an Org table"))
  (let* ((parsed (tabularium-import--org-parse-table-at-point))
         (headers (car parsed))
         (rows (cdr parsed))
         (org-file (or buffer-file-name "untitled.org"))
         (default-db (concat (file-name-sans-extension org-file) ".db"))
         ;; Offered rather than assumed: the database beside the file is
         ;; the common case, not the only one, and it is pre-filled so
         ;; accepting it costs a keystroke.
         (db-file (expand-file-name
                   (read-file-name "Database file: "
                                   (file-name-directory org-file)
                                   default-db nil
                                   (file-name-nondirectory default-db))))
         (schema-name (file-name-base db-file))
         (default-schema-file (concat (file-name-sans-extension db-file)
                                      tabularium-schema-file-suffix))
         schema-file columns use-existing)
    (unless parsed
      (user-error "Could not parse the Org table at point"))
    (if (y-or-n-p "Create a new schema from the data? ")
        (let* ((primary-col (tabularium-import--primary-column rows)))
          (setq columns (tabularium-import--generate-schema headers rows primary-col))
          (setq schema-file default-schema-file)
          (setq use-existing nil))
      (setq schema-file
            (tabularium-import--read-existing-file "Schema file: "
                                                   (file-name-directory db-file)
                                                   (when (file-exists-p default-schema-file)
                                                     default-schema-file)
                                                   (lambda (f) (or (file-directory-p f)
                                                                   (string-match-p "\\.schema\\.el$\\|\\.el$" f)))))
      (setq use-existing t))
    (when (y-or-n-p
           (format "Import %d rows with %d columns into %s%s? "
                   (length rows) (length headers) (abbreviate-file-name db-file)
                   (if use-existing
                       (format " using schema %s" (file-name-nondirectory schema-file))
                     " (generating new schema)")))
      (if use-existing
          (tabularium-import--with-existing-schema
           schema-file db-file schema-name rows)
        (let ((created-schema (tabularium-import--create-database db-file schema-name columns)))
          (let ((imported (tabularium--import-insert-rows rows columns)))
            (tabularium-view)
            (message "Imported %d rows into %s\nSchema saved to %s"
                     imported db-file created-schema)))))))

;;;###autoload (autoload 'tabularium-import-org-select-table "tabularium" nil t)
(defun tabularium-import-org-select-table (org-file)
  "Select and import a specific table from ORG-FILE.
`tabularium-import-org' under a name of its own: nothing is asked
when the file holds one table, and every table, unnamed ones included,
is offered when it holds more."
  (interactive
   (list (tabularium-import--read-existing-file
          "Org file: " nil nil
          (lambda (f) (or (file-directory-p f)
                          (string-match-p "\\.org$" f))))))
  (let* ((org-file (expand-file-name org-file))
         (default-db (concat (file-name-sans-extension org-file) ".db"))
         (db-file (tabularium--confirm-overwrite
                   (read-file-name "Database file: "
                                   (file-name-directory org-file)
                                   default-db nil
                                   (file-name-nondirectory default-db))
                   "A file of that name")))
    (tabularium-import-org org-file db-file
                           (tabularium-import--org-read-table-name org-file))))
(defun tabularium-import--org-read-table-name (org-file)
  "Return the name of the table to import from ORG-FILE, or nil.
Nil means the only table, and is returned without asking when the file
holds just one.  Otherwise every table is offered, unnamed ones
included---a file can have several tables and no `#+NAME' among them,
which a prompt for a name could not reach."
  (require 'org)
  (require 'org-table)
  (let ((tables (with-temp-buffer
                  (insert-file-contents org-file)
                  (org-mode)
                  (tabularium-import--org-list-tables))))
    (cond
     ((null tables) (user-error "No tables found in %s"
                                (abbreviate-file-name org-file)))
     ((= 1 (length tables)) nil)
     (t (completing-read (format "Table (%d in this file): " (length tables))
                         (mapcar #'car tables) nil t)))))

;;;###autoload (autoload 'tabularium-import-org "tabularium" nil t)
(defun tabularium-import-org (org-file db-file &optional table-name)
  "Import an org-table from ORG-FILE into a Tabularium database at DB-FILE.
TABLE-NAME is the #+NAME of the table to import, or nil for the first table.

Prompts for schema handling: create new from data, or use existing schema file."
  (interactive
   (let* ((org (tabularium-import--read-existing-file
                "Org file: " nil nil
                (lambda (f) (or (file-directory-p f)
                                (string-match-p "\\.org$" f)))))
          (default-db (concat (file-name-sans-extension org) ".db"))
          (db (read-file-name "Database file: "
                              (file-name-directory org)
                              default-db nil
                              (file-name-nondirectory default-db)
                              (lambda (f) (or (file-directory-p f)
                                              (string-match-p "\\.db$" f)))))
          ;; Offer the tables the file holds, the unnamed ones
          ;; included: a file with one table needs no question.
          (name (tabularium-import--org-read-table-name org)))
     (list org db name)))
  (require 'org)
  (require 'org-table)
  (let* ((org-file (expand-file-name org-file))
         (db-file (expand-file-name db-file))
         (schema-name (file-name-base db-file))
         (default-schema-file (concat (file-name-sans-extension db-file)
                                      tabularium-schema-file-suffix))
         parsed headers rows schema-file columns use-existing)
    (with-temp-buffer
      (insert-file-contents org-file)
      (org-mode)
      (setq parsed (if table-name
                       (tabularium-import--org-table-by-label table-name)
                     (tabularium-import--org-find-first-table))))
    (unless parsed
      (user-error "No Org table found in %s%s"
                  org-file
                  (if table-name (format-message " with name `%s'" table-name) "")))
    (setq headers (car parsed)
          rows (cdr parsed))
    (if (y-or-n-p "Create a new schema from the data? ")
        (let* ((primary-col (tabularium-import--primary-column rows)))
          (setq columns (tabularium-import--generate-schema headers rows primary-col))
          (setq schema-file default-schema-file)
          (setq use-existing nil))
      (setq schema-file
            (tabularium-import--read-existing-file "Schema file: "
                                                   (file-name-directory db-file)
                                                   (when (file-exists-p default-schema-file)
                                                     default-schema-file)
                                                   (lambda (f) (or (file-directory-p f)
                                                                   (string-match-p "\\.schema\\.el$\\|\\.el$" f)))))
      (setq use-existing t))
    (when (y-or-n-p
           (format "Import %d rows with %d columns into %s%s? "
                   (length rows) (length headers) db-file
                   (if use-existing
                       (format " using schema %s" (file-name-nondirectory schema-file))
                     " (generating new schema)")))
      (if use-existing
          (tabularium-import--with-existing-schema
           schema-file db-file schema-name rows)
        (let ((created-schema (tabularium-import--create-database db-file schema-name columns)))
          (let ((imported (tabularium--import-insert-rows rows columns)))
            (tabularium-view)
            (message "Imported %d rows into %s\nSchema saved to %s"
                     imported db-file created-schema)))))))

;;; ** 1.7 Existing Schemata

(defun tabularium-import--with-existing-schema (schema-file db-file schema-name rows)
  "Import ROWS into DB-FILE using existing SCHEMA-FILE.
SCHEMA-NAME is used to look up the schema after loading."
  (load-file (expand-file-name schema-file))
  ;; Find the schema by name first, then the one loaded most recently,
  ;; since its :file may not be the database being imported to.
  (let* ((schema (or
                  (assoc schema-name tabularium-schemata)
                  (car tabularium-schemata)))
         (actual-name (car schema))
         (columns (plist-get (cdr schema) :columns))
         (old-db-path (plist-get (cdr schema) :file)))
    (unless schema
      (user-error "No schema found in %s; it needs a (tabularium-define-schema ...) form"
                  schema-file))
    (unless columns
      (user-error "Schema `%s' has no :columns defined" actual-name))
    ;; The schema may name another database; the path is abbreviated so
    ;; that it holds on another machine.
    (plist-put (cdr schema) :file (abbreviate-file-name (expand-file-name db-file)))
    ;; The database is deleted first: the import starts afresh, and the
    ;; schema it is made with may differ from the old one.
    (when (file-exists-p db-file)
      (if (yes-or-no-p (format "Database %s exists.  Delete and reimport? "
                               (abbreviate-file-name db-file)))
          (progn
            (delete-file db-file)
            (let ((wal-file (concat db-file "-wal"))
                  (shm-file (concat db-file "-shm")))
              (when (file-exists-p wal-file) (delete-file wal-file))
              (when (file-exists-p shm-file) (delete-file shm-file))))
        (user-error "Import canceled.  An existing database is deleted before an import replaces it")))
    ;; Set directly: the registry does not know the database yet.
    (setq tabularium--open-table actual-name)
    ;; A stale buffer-local name outranks the global one, which would
    ;; send the connection to a different database than the one being
    ;; imported into.
    (kill-local-variable 'tabularium--buffer-table)
    ;; Building the table is where a bad schema shows.  If it fails,
    ;; leave nothing selected, or the next open of any database would
    ;; pick it up.
    (condition-case err
        (tabularium--ensure-db)
      (error
       (setq tabularium--open-table nil)
       (setq tabularium--db nil)
       (signal (car err) (cdr err))))
    (tabularium--registry-add
     (list :name actual-name
           :file db-file
           :schema-file schema-file
           :last-used (float-time)))
    (let ((imported (tabularium--import-insert-rows rows columns))
          (schema-updated nil))
      (tabularium-view)
      (when (and old-db-path
                 (not (equal (expand-file-name old-db-path)
                             (expand-file-name db-file))))
        (when (y-or-n-p (format "Update schema file to point to %s? "
                                (abbreviate-file-name db-file)))
          (setq schema-updated
                (tabularium-db-update-schema-file-path schema-file db-file))))
      (message "Imported %d rows into %s using schema from %s%s"
               imported (abbreviate-file-name db-file)
               (file-name-nondirectory schema-file)
               (if schema-updated
                   (format ".  Schema updated to point to %s"
                           (abbreviate-file-name db-file))
                 "")))))

;;;###autoload (autoload 'tabularium-import-preview-schema "tabularium" nil t)
(defun tabularium-import-preview-schema (file)
  "Preview the schema that would be generated from FILE.
FILE can be .org, .csv, or .tsv."
  (interactive
   (list (tabularium-import--read-existing-file "File to preview: " nil)))
  (let* ((file (expand-file-name file))
         (ext (file-name-extension file))
         parsed headers rows columns)
    (cond
     ((string= ext "org")
      (require 'org)
      (require 'org-table)
      (with-temp-buffer
        (insert-file-contents file)
        (org-mode)
        (setq parsed (tabularium-import--org-find-first-table))))
     ((member ext '("csv" "tsv"))
      (setq parsed (tabularium-import--parse-delimited-file file)))
     (t
      (user-error "`%s' is not an Org, CSV, or TSV file"
                  (file-name-nondirectory file))))
    (unless parsed
      (user-error "No table found in %s" file))
    (setq headers (car parsed)
          rows (cdr parsed))
    (let* ((primary-col (tabularium-import--primary-column rows)))
      (setq columns (tabularium-import--generate-schema headers rows primary-col)))
    (with-current-buffer (tabularium--kept-buffer "*Tabularium Schema Preview*"
                                                  'emacs-lisp-mode t)
      (erase-buffer)
      (emacs-lisp-mode)
      (insert ";; Auto-generated schema preview\n")
      (insert (format ";; Source: %s\n" file))
      (insert (format ";; Rows: %d, Columns: %d\n\n" (length rows) (length columns)))
      (insert "(tabularium-define-schema \"database-name\"\n")
      (insert "  :file \"~/path/to/database.db\"\n")
      (insert "  :columns\n")
      (insert "  '(")
      (let ((first t))
        (dolist (column columns)
          (if first
              (setq first nil)
            (insert "\n    "))
          (insert (pp-to-string column))))
      (insert "))\n")
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

;;; * 2 Export

;;; ** 2.1 Formats and Destinations

(defun tabularium-import--export-extension (fmt)
  "Return the filename extension for export format FMT."
  (pcase fmt ('tsv "tsv") ('org "org") (_ "csv")))

(defun tabularium-import--escape-column (value separator)
  "Escape VALUE for RFC 4180-compliant export with SEPARATOR."
  (let ((s (if value (format "%s" value) "")))
    (if (or (string-match-p (regexp-quote (char-to-string separator)) s)
            (string-match-p "[\"\n\r]" s))
        (format "\"%s\"" (replace-regexp-in-string "\"" "\"\"" s))
      s)))

(defun tabularium-import--export-format-for (file &optional format)
  "Return the export format to use for FILE.
An explicit FORMAT wins.  Otherwise the filename decides: a name
ending \".csv\" is written as CSV and one ending \".tsv\" as TSV, falling
back to `tabularium-export-format' only when the name says nothing.

Taking the format from the option alone meant a file named \".csv\"
could be written tab-separated, and the message then named the option
rather than the file.  Reimporting such a file split it on commas,
found none, and produced a single column whose name was every heading
run together."
  (or format
      (pcase (and file (downcase (or (file-name-extension file) "")))
        ("csv" 'csv)
        ("tsv" 'tsv)
        ("tab" 'tsv)
        ("org" 'org)
        (_ tabularium-export-format))))

(defun tabularium-import--export-read-destination (prompt &optional suffix format)
  "Read an export destination for PROMPT, defaulting sensibly.
SUFFIX is appended to the database name, so a range export can offer
`name-range.csv'.  FORMAT picks the extension; it falls back to
`tabularium-export-format'.

The prompt opens in the current directory with nothing typed, and an
empty answer takes the default name.  Passing a full path as the
minibuffer's initial input instead produced
`~/<point>/home/paul/.../houseplants.csv'---the directory prompt and
the absolute path concatenated."
  (let* ((fmt (or format tabularium-export-format))
         (ext (tabularium-import--export-extension fmt))
         ;; Only a destination the schema names, and only with a
         ;; schema selected: the fallback, named for the database, is
         ;; the same for every table.
         (declared (ignore-errors
                     (plist-get (tabularium--current-schema) :export-file)))
         (stem (if (and declared (null suffix))
                   ;; A schema naming its own `:export-file' has said
                   ;; where its exports belong.  Only the stem is
                   ;; taken: the extension follows the format chosen.
                   (file-name-sans-extension (file-name-nondirectory declared))
                 ;; The table's own name, slugged, so that the tables
                 ;; of one export do not land on each other.
                 (format "%s%s"
                         (let ((n (and tabularium--open-table
                                       (tabularium--slugify
                                        (tabularium-table-label
                                         tabularium--open-table)))))
                           (if (and n (not (string-empty-p n)))
                               n
                             "tabularium-export"))
                         (or suffix ""))))
         (base (format "%s.%s" stem ext))
         (dir (if (and declared (null suffix))
                  (file-name-directory declared)
                default-directory))
         (default (expand-file-name base dir))
         ;; The same shape the import prompts use: the directory is where
         ;; the prompt starts and the bare filename is already typed in,
         ;; so RET accepts it and the path stays easy to edit.
         (file (read-file-name prompt dir default nil base)))
    (when (or (null file) (string-empty-p file)
              (file-directory-p file) (directory-name-p file))
      ;; A bare directory is what `read-file-name' hands back when the
      ;; answer names only a path; take the default name inside it.
      (setq file (expand-file-name base (or file dir))))
    (tabularium--confirm-overwrite file)))

(defun tabularium--confirm-overwrite (file &optional what)
  "Signal a `user-error' unless FILE may be overwritten.
WHAT names the kind of thing being written, for the prompt.  Returns
FILE when it does not exist or the user agrees, so the result can be
used in place of the path.

`read-file-name' does not ask: it will hand back the name of an
existing file as readily as a new one, and both export and import then
wrote over it without a word."
  (when (and file (file-exists-p file))
    ;; A directory cannot be written to, which is the answer to give
    ;; rather than that a file of that name exists.
    (when (file-directory-p file)
      (user-error "`%s\' is a directory" (abbreviate-file-name file)))
    (unless (yes-or-no-p (format "%s exists.  Overwrite? "
                                 (or what (abbreviate-file-name file))))
      (user-error "Canceled")))
  file)

(defun tabularium-import--export-header-name (column)
  "Return the header text COLUMN should be exported under.
The `:label' if it has one, otherwise the column name.  A label is what
the file was read with and what the view shows, so exporting the
internal id instead handed back something the user never typed---
`pre_op_bmi' for a column they know as `Pre-op BMI'.

Re-importing such a file is unaffected either way: the label is
sanitized back to a column name on the way in."
  (or (plist-get column :label)
      (symbol-name (plist-get column :name))))

(defun tabularium-import--org-escape-cell (value)
  "Return VALUE as an org-table cell.
A pipe would end the cell, so it becomes the `\\vert{}' entity org
reads back as one.  Newlines fold to spaces: an org table is one row
per line, exactly as the view is, so a cell cannot carry one."
  (let ((s (string-trim (format "%s" (or value "")))))
    (setq s (replace-regexp-in-string "[ \t]*[\r\n]+[ \t]*" " " s))
    (replace-regexp-in-string "|" "\\\\vert{}" s)))

(defun tabularium-import--export-org-table (columns rows)
  "Return COLUMNS and ROWS rendered as an aligned org table.
Columns are padded to their widest cell so the result is readable as
written; org would realign it with `org-table-align', but a file that
only lines up after being edited is a poor thing to hand someone."
  (let* ((head (mapcar #'tabularium-import--org-escape-cell columns))
         (body (mapcar (lambda (r)
                         (mapcar #'tabularium-import--org-escape-cell r))
                       rows))
         (n (length head))
         (widths
          (cl-loop for i from 0 below n
                   collect (apply #'max (length (or (nth i head) ""))
                                  (mapcar (lambda (r)
                                            (string-width (or (nth i r) "")))
                                          body))))
         (pad (lambda (cells)
                (concat "| "
                        (string-join
                         (cl-loop for i from 0 below n
                                  for c = (or (nth i cells) "")
                                  collect (concat
                                           c
                                           (make-string
                                            (max 0 (- (nth i widths)
                                                      (string-width c)))
                                            ?\s)))
                         " | ")
                        " |"))))
    (concat (funcall pad head) "\n"
            "|" (string-join (mapcar (lambda (w) (make-string (+ w 2) ?-))
                                     widths)
                             "+")
            "|\n"
            (mapconcat pad body "\n")
            (if body "\n" ""))))

(defun tabularium-import--export-render (fmt columns rows)
  "Return ROWS with COLUMNS as a header, rendered in FMT.
Shared by the file and clipboard exports, so the two cannot drift."
  (if (eq fmt 'org)
      (tabularium-import--export-org-table columns rows)
    (let* ((sep (if (eq fmt 'tsv) "\t" ","))
           (sep-char (string-to-char sep)))
      (concat (string-join columns sep) "\n"
              (mapconcat (lambda (row)
                           (mapconcat
                            (lambda (v) (tabularium-import--escape-column v sep-char))
                            row sep))
                         rows "\n")
              (if rows "\n" "")))))

(defun tabularium-import--export-write (file fmt columns rows)
  "Write ROWS to FILE as FMT (`tsv', `csv', or `org') with COLUMNS as header.
COLUMNS is a list of column-name strings; ROWS is a list of value
lists already in the desired output order and already projected
to COLUMNS.  Callers confirm overwriting; this refuses a directory,
which `read-file-name' will otherwise hand back happily."
  (when (or (file-directory-p file) (directory-name-p file))
    (user-error "Cannot export to a directory: %s"
                (abbreviate-file-name file)))
  (with-temp-file file
    (insert (tabularium-import--export-render fmt columns rows))))

(defun tabularium--export-compute-rows (columns where order &optional limit)
  "Return rows for COLUMNS as fully-computed value lists for export.
COLUMNS is the ordered list of column plists to export---it may
include computed columns, both SQL-expression and elisp `:computed'
ones, and may be any subset of the schema.  WHERE and ORDER are
SQL clause strings (without the leading keywords; empty string for
none).  LIMIT, when non-nil, is an integer row cap.

Computation runs over the *whole* schema, not just COLUMNS: an
elisp `:computed' lambda may reference any column, so restricting
the query to the selected columns would starve it of context and
yield blank values.  The query therefore selects every schema
column (plus SQL-computed expressions), elisp `:computed' columns
are resolved against that full row via
`tabularium--apply-elisp-computed', and only then is each row
projected down to COLUMNS in COLUMNS order.  Computed values are
whatever the expression or lambda yields, written literally."
  (tabularium--ensure-db)
  (let* ((all-columns (tabularium--schema-columns))
         (computed-select (tabularium--build-select-with-computed all-columns))
         (sql (format "SELECT %s FROM %s %s%s%s"
                      (string-join computed-select ", ")
                      (tabularium-db-sql-name (tabularium-schema-table))
                      (if (string-empty-p where) "" (concat where " "))
                      (if (string-empty-p order) ""
                        (concat "ORDER BY " order))
                      (if limit (format " LIMIT %d" limit) "")))
         (rows (tabularium-db-query tabularium--db sql))
         (elisp-computed (cl-remove-if-not
                          (lambda (f)
                            (and (tabularium--computed-column-p f)
                                 (not (tabularium--computed-sql-expression f))))
                          all-columns))
         ;; `tabularium--build-select-with-computed' selected one item
         ;; per schema column in schema order, so a display-offset of 0
         ;; lines the row up with `all-columns' directly.
         (computed-rows
          (if elisp-computed
              (tabularium--apply-elisp-computed
               rows all-columns elisp-computed 0)
            rows))
         (index (let ((h (make-hash-table :test 'eq))
                      (i 0))
                  (dolist (f all-columns h)
                    (puthash (plist-get f :name) i h)
                    (setq i (1+ i)))))
         (sel-indices (mapcar (lambda (f) (gethash (plist-get f :name) index))
                              columns)))
    (mapcar (lambda (row)
              (mapcar (lambda (idx) (and idx (nth idx row))) sel-indices))
            computed-rows)))

(defun tabularium-import--export-read-format ()
  "Prompt for an export format, returning `tsv', `csv', or `org'."
  (pcase (tabularium--read-action
          "Export format"
          '((?t "TSV" "Write values separated by tabs.")
            (?c "CSV" "Write values separated by commas, quoted where needed.")
            (?o "Org" "Write an Org table.")))
    ("TSV" 'tsv) ("Org" 'org) (_ 'csv)))

(defun tabularium-import--export-exportable-columns ()
  "Return the schema columns that may be exported.
This is every schema column, computed columns included---computed
columns export with their computed values rendered literally."
  (tabularium--schema-columns))

;;; ** 2.2 Exporting Tables

;;;###autoload (autoload 'tabularium-export-multiple "tabularium" nil t)
(defun tabularium-export-multiple (names directory format)
  "Export each of NAMES to DIRECTORY in FORMAT, one file per table.

The counterpart of importing a directory: a database becomes a directory
of files, each named for its table.  Useful for handing a set of related
tables to something that reads one table at a time."
  (interactive
   (let* ((all (tabularium-sibling-tables t))
          (picked (tabularium--complete-tables
                   "Tables [<<ALL>>, or comma-separated]: "
                   (cons "<<ALL>>" all) nil nil nil nil "<<ALL>>"))
          (chosen (if (or (null picked) (member "<<ALL>>" picked)) all picked))
          (fmt (tabularium-import--export-read-format))
          (dir (read-directory-name "Export into: " nil nil nil)))
     (list chosen dir fmt)))
  (unless names
    (user-error "No tables chosen"))
  (make-directory directory t)
  (let ((current (tabularium--current-table))
        (written '()))
    (unwind-protect
        (dolist (n names)
          (let ((file (tabularium--confirm-overwrite
                       (expand-file-name
                        (format "%s.%s" n (tabularium-import--export-extension format))
                        directory)
                       (format-message "`%s'" n))))
            (let ((tabularium--switch-confirmed t))
              (tabularium-database-open n))
            (tabularium-export-all file format)
            (push (file-name-nondirectory file) written)))
      (unless (equal current (tabularium--current-table))
        (let ((tabularium--switch-confirmed t))
          (tabularium-database-open current))))
    (message "Exported %d table%s to %s: %s"
             (length written) (if (= 1 (length written)) "" "s")
             (abbreviate-file-name directory)
             (string-join (nreverse written) ", "))))

;;;###autoload (autoload 'tabularium-export-table "tabularium" nil t)
(defun tabularium-export-table (name file format)
  "Export table NAME from this database to FILE in FORMAT.
Offers the tables of this database, so one can be written out without
switching to it first."
  (interactive
   (let* ((names (tabularium-sibling-tables t))
          (n (tabularium--complete-table "Export table: " names nil t
                                         nil nil (tabularium--current-table)))
          (fmt (tabularium-import--export-read-format)))
     (list n (tabularium-import--export-read-destination
              (tabularium--prompt "Export `%s' to: " (tabularium-table-label n)) nil fmt)
           fmt)))
  (let ((current (tabularium--current-table)))
    (unwind-protect
        (progn
          (let ((tabularium--switch-confirmed t))
            (tabularium-database-open name))
          (tabularium-export-all file format))
      ;; Back where this started, whatever happened.
      (unless (equal current name)
        (let ((tabularium--switch-confirmed t))
          (tabularium-database-open current))))))

;;;###autoload (autoload 'tabularium-export-marked "tabularium" nil t)
(defun tabularium-export-marked ()
  "Export the marked rows, refusing when nothing is marked.

`tabularium-export' already exports marks when there are any, which
makes it two commands depending on state---and no way to say \"the
marked ones\" and be told when there are none.  This says it."
  (interactive)
  (unless tabularium--marked-rows
    (user-error "No rows are marked"))
  (call-interactively 'tabularium-export))

;;;###autoload (autoload 'tabularium-export "tabularium" nil t)
(defun tabularium-export (&optional file format ignore-marks columns)
  "Export rows to FILE in FORMAT (tsv or csv).
Exports the marked rows if any are marked, otherwise every row.
With non-nil IGNORE-MARKS (interactively, never---use
`tabularium-export-all'), marks are ignored and every row is
exported regardless.

COLUMNS, when non-nil, is a list of column-name strings limiting the
export to those columns in that order; nil means every column.
Computed columns are included and written with their computed
values rendered literally.  Interactively the columns are picked
with `completing-read-multiple'; an `<<ALL>>' row (the default)
selects every column."
  (interactive
   (let* ((fmt (tabularium-import--export-read-format))
          ;; The label: a key may carry a uniqueness suffix.
          (db-label (or (ignore-errors
                          (tabularium-table-label
                           tabularium--open-table))
                        tabularium--open-table
                        "table"))
          (all-cols (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                            (tabularium--schema-columns)))
          (chosen (tabularium--complete-columns
                   "Columns [<<ALL>>, or comma-separated]: "
                   (cons "<<ALL>>" all-cols) nil nil nil nil "<<ALL>>"))
          (cols (if (or (null chosen) (member "<<ALL>>" chosen))
                    nil
                  chosen))
          (file (tabularium-import--export-read-destination
                 (if tabularium--marked-rows
                     (tabularium--prompt "Export %d marked rows of `%s' to: "
                                         (length tabularium--marked-rows) db-label)
                   (tabularium--prompt "Export `%s' to: " db-label))
                 nil fmt)))
     (list file fmt nil cols)))
  (tabularium--ensure-db)
  (let* ((fmt (tabularium-import--export-format-for file format))
         ;; The label: a key may carry a uniqueness suffix.
         (db-label (or (ignore-errors
                         (tabularium-table-label
                          tabularium--open-table))
                       tabularium--open-table
                       "table"))
         (all-columns (tabularium--schema-columns))
         (columns (if columns
                      (let ((bad (cl-remove-if
                                  (lambda (c)
                                    (cl-find-if
                                     (lambda (f)
                                       (equal (symbol-name (plist-get f :name)) c))
                                     all-columns))
                                  columns)))
                        (when bad
                          (user-error "Unknown column%s: %s"
                                      (if (= 1 (length bad)) "" "s")
                                      (string-join bad ", ")))
                        (mapcar (lambda (c)
                                  (cl-find-if
                                   (lambda (f)
                                     (equal (symbol-name (plist-get f :name)) c))
                                   all-columns))
                                columns))
                    all-columns))
         (col-names (mapcar #'tabularium-import--export-header-name columns))
         (primary-name (tabularium-db-sql-name (tabularium--primary-key-name)))
         (marked-ids (and (not ignore-marks) tabularium--marked-rows))
         (where (if marked-ids
                    (format "WHERE %s IN (%s)"
                            primary-name
                            (tabularium--sql-ids marked-ids))
                  ""))
         (rows (tabularium--export-compute-rows columns where primary-name)))
    (tabularium-import--export-write file fmt col-names rows)
    (when marked-ids
      (setq tabularium--marked-rows nil)
      (tabularium--view-update-mark-display))
    (message "`%s' exported to %s (%d %s, %s)"
             db-label file
             (length rows)
             (if marked-ids "marked rows" "rows")
             (upcase (symbol-name fmt)))))

;;;###autoload (autoload 'tabularium-export-all "tabularium" nil t)
(defun tabularium-export-all (&optional file format)
  "Export every row and every column to FILE in FORMAT (tsv or csv).
Identical to `tabularium-export' except that marked rows are never
treated specially and the column set is not narrowed---the whole
table is always written, computed columns included."
  (interactive
   (let* ((fmt (tabularium-import--export-read-format))
          (file (tabularium-import--export-read-destination
                 (tabularium--prompt "Export all of `%s' to: "
                                     (if tabularium--open-table
                                         (tabularium-table-label tabularium--open-table)
                                       "the table"))
                 nil fmt)))
     (list file fmt)))
  (tabularium-export file format t nil))

;;; ** 2.3 Visible Rows and Ranges

;;; *** 2.3.1 Row and Column Specifications

(defun tabularium-import--format-row-ids (ids &optional max)
  "Format IDS, a list of row ids, as a compact bracket-less string.
IDS are de-duplicated and sorted ascending, then each run of three or
more consecutive ids collapses to \"LO-HI\", so that 5 6 7 8 9 becomes
\"5-9\", while a lone pair such as 5 6 stays split.  At most MAX
tokens (default 3) are shown; any beyond that are elided as \"…\", giving
forms like \"1,3,5-9,…\".  This is the display inverse of
`tabularium-import--parse-id-range-spec' (lossy only in the elision), meant for
the brackets that mark a rule's row restriction.  Returns the empty
string when IDS is nil.  Keys of text, which make no runs, follow
the numbers one by one."
  (let* ((max (or max 3))
         (unique (delete-dups (copy-sequence ids)))
         (sorted (sort (cl-remove-if-not #'numberp unique) #'<))
         (tokens '()))
    (while sorted
      (let ((lo (car sorted))
            (hi (car sorted)))
        (setq sorted (cdr sorted))
        (while (and sorted (= (car sorted) (1+ hi)))
          (setq hi (car sorted)
                sorted (cdr sorted)))
        (if (>= (- hi lo) 2)
            ;; A run of three or more collapses to one range token.
            (push (format "%d-%d" lo hi) tokens)
          ;; A lone id, or a bare pair, stays as individual tokens so each
          ;; one counts as a row toward the MAX cutoff.
          (cl-loop for i from lo to hi
                   do (push (number-to-string i) tokens)))))
    (setq tokens (append (nreverse tokens)
                         (mapcar (lambda (id) (format "%s" id))
                                 (tabularium--sorted-ids
                                  (cl-remove-if #'numberp unique)))))
    (if (> (length tokens) max)
        (concat (string-join (seq-take tokens max) ",") ",…")
      (string-join tokens ","))))

(defun tabularium--format-column-names (cols &optional max)
  "Format COLS, a list of column-name symbols, as a compact brace-less string.
Returns \"*\" for nil, meaning every column.  Up to MAX names (default 3)
are listed; beyond that the count is shown as \"N cols\", since column names
are names rather than a contiguous range to abbreviate.  Meant for the
brace that marks a column rule's eligible columns, as \"{notes,tags}\"
or \"{5 cols}\"."
  (let ((max (or max 3)))
    (cond
     ((null cols) "*")
     ((> (length cols) max) (format "%d cols" (length cols)))
     ;; `format' rather than `symbol-name': the interactive readers hand
     ;; back strings.
     (t (mapconcat (lambda (c) (format "%s" c)) cols ",")))))

(defun tabularium-import--parse-id-range-spec (spec)
  "Parse SPEC, a string of integer IDs and ID ranges, into a sorted list.
SPEC items are comma- or whitespace-separated; each item is either
a single integer (\"12\") or an inclusive range (\"20-25\").  Whitespace
around items and around the range dash is tolerated.  The result
is sorted ascending with duplicates removed.  Signals a
`user-error' on any item that is neither an integer nor a range."
  ;; Collapse whitespace around a `-' first, so that a spaced range
  ;; like "5 - 8" survives the split below as the single token "5-8".
  (let* ((normalized (replace-regexp-in-string "[ \t]*-[ \t]*" "-" spec))
         (items (split-string normalized "[, \t\n]+" t))
         (ids '()))
    (dolist (item items)
      (cond
       ((string-match "\\`\\([0-9]+\\)\\'" item)
        (push (string-to-number (match-string 1 item)) ids))
       ((string-match "\\`\\([0-9]+\\)-\\([0-9]+\\)\\'" item)
        (let ((lo (string-to-number (match-string 1 item)))
              (hi (string-to-number (match-string 2 item))))
          (when (> lo hi)
            (user-error "Range %s runs backward; its start is past its end" item))
          (cl-loop for i from lo to hi do (push i ids))))
       (t
        (user-error "Not a row ID or range: %s" item))))
    (sort (delete-dups ids) #'<)))

(defun tabularium-import--display-column ()
  "Return the open table's display column, as its property list, or nil.
Nil, too, when no table is open."
  (when-let* ((name (plist-get (ignore-errors (tabularium--current-schema))
                               :display-column)))
    (tabularium--column-by-name name)))

(defun tabularium-import--row-display-values (&optional ids)
  "Return rows of the open table with their display values, as (ID . VALUE).
The rows are those whose keys are in IDS, or every row when IDS is nil.
VALUE is the row's value in the display column, or nil where it is
blank.  Nil when the table declares no display column."
  (when-let* ((column (tabularium-import--display-column)))
    (let ((display (plist-get column :name))
          (key (tabularium--primary-key-name)))
      (mapcar (lambda (row)
                (let ((value (alist-get display row)))
                  (cons (alist-get key row)
                        (unless (tabularium--blank-p value) value))))
              (tabularium-select-rows
               (tabularium--current-table)
               :columns (list key display)
               :where (and ids (format "%s IN (%s)" (tabularium-db-sql-name key)
                                       (tabularium--sql-ids ids))))))))

(defun tabularium--format-rows (ids &optional max)
  "Format IDS, keys of rows of the open table, as a rule's brackets show them.
Without a display column, the keys, as `tabularium-import--format-row-ids'
formats them.  With one, each row by its value in that column, which is
how the table shows its rows: integers run together as keys do, and a
row whose value is blank is shown by `#' and its key.  MAX is as
`tabularium-import--format-row-ids' takes it."
  (let ((shown (and ids (tabularium-import--display-column)
                    (condition-case nil
                        (cons t (tabularium-import--row-display-values ids))
                      (error nil)))))
    (tabularium-import--format-row-ids
     (if shown
         (mapcar (lambda (id)
                   (let ((value (cdr (assoc id (cdr shown)))))
                     (cond ((integerp value) value)
                           (value (format "%s" value))
                           (t (format "#%s" id)))))
                 ids)
       ids)
     max)))

(defun tabularium--row-spec-prompt (what)
  "Return the prompt that asks for rows of the open table, as WHAT.
WHAT heads the prompt, as \"Mark rows\".  When the rows are named by
an integer display column, the prompt names that column, since its
numbers are what `tabularium--parse-row-spec' reads."
  (if-let* ((column (tabularium-import--integer-display-column)))
      (tabularium--prompt "%s by `%s' [comma-separated or range]: "
                          what (tabularium--column-label column))
    (format "%s [comma-separated or range]: " what)))

(defun tabularium-import--integer-display-column ()
  "Return the open table's display column when it is of integers, or nil."
  (when-let* ((column (tabularium-import--display-column)))
    (and (eq (plist-get column :type) 'integer) column)))

(defun tabularium--parse-row-spec (spec)
  "Return the keys of the rows of the open table SPEC names, sorted.
SPEC is as `tabularium-import--parse-id-range-spec' reads it.  When the table
shows its rows by an integer display column, the numbers are values of
that column, and a number after `#' is a key, as a row whose value there
is blank is shown; a number no row holds names nothing.  Otherwise the
numbers are keys."
  (if (not (tabularium-import--integer-display-column))
      (tabularium-import--parse-id-range-spec spec)
    (let* ((keys '())
           (rest (replace-regexp-in-string
                  "#\\([0-9]+\\)"
                  (lambda (m)
                    (push (string-to-number (substring m 1)) keys)
                    " ")
                  spec))
           (wanted (and (string-match-p "[^ \t\n,]" rest)
                        (tabularium-import--parse-id-range-spec rest))))
      (dolist (row (and wanted (tabularium-import--row-display-values)))
        (when (memql (cdr row) wanted)
          (push (car row) keys)))
      (sort (delete-dups keys) #'<))))

;;; *** 2.3.2 Exporting the View

;;;###autoload (autoload 'tabularium-export-to-clipboard "tabularium" nil t)
(defun tabularium-export-to-clipboard (format &optional ignore-marks)
  "Copy the current view to the kill ring in FORMAT.
FORMAT is `tsv', `csv', or `org'.  With IGNORE-MARKS non-nil, or
interactively with a prefix argument, every visible row is copied
rather than just the marked ones.

Copies exactly what `tabularium-export-visible' would write: the
visible columns in their display order, the rows the filters admit, in
the active sort order and within the current view limit.  Nothing
reaches the disk---which is the point when the destination is a message
or a document rather than a file.

The text goes through `kill-new', so it lands on the kill ring and, with
the default `select-enable-clipboard', on the system clipboard as well."
  (interactive
   (list (tabularium-import--export-read-format) current-prefix-arg))
  (unless (derived-mode-p 'tabularium-view-mode)
    (user-error "Not in a Tabularium view"))
  (tabularium--ensure-db)
  (let* ((visible-columns (tabularium--view-ordered-visible-columns))
         (_ (unless visible-columns
              (user-error "No visible columns to copy")))
         (col-names (mapcar #'tabularium-import--export-header-name visible-columns))
         (primary-name (symbol-name (tabularium--primary-key-name)))
         (marked (and (not ignore-marks) tabularium--marked-rows))
         (selection (tabularium--row-selection))
         (where-parts
          (delq nil
                (list (car selection)
                      (tabularium--view-id-range-clause primary-name)
                      (when marked
                        (format "%s IN (%s)" (tabularium-db-sql-name primary-name)
                                (tabularium--sql-ids
                                 (tabularium--sorted-ids marked)))))))
         (where (if where-parts
                    (concat "WHERE " (string-join where-parts " AND "))
                  ""))
         (order-clause (cdr selection))
         (limit (or tabularium--view-limit tabularium-view-page-size))
         (rows (tabularium--export-compute-rows
                visible-columns where order-clause limit))
         (text (tabularium-import--export-render format col-names rows)))
    (kill-new text)
    (message "Copied %d row%s, %d column%s as %s%s"
             (length rows) (if (= 1 (length rows)) "" "s")
             (length col-names) (if (= 1 (length col-names)) "" "s")
             (upcase (symbol-name format))
             (if marked " (marked)" ""))))

;;;###autoload (autoload 'tabularium-export-visible "tabularium" nil t)
(defun tabularium-export-visible (file format)
  "Export the current view to FILE in FORMAT (`tsv' or `csv').
Exports exactly what the view buffer shows: only the visible
columns, in their current display order, and only the rows that
pass the active filters---in the active sort order, capped at the
current view limit.  Computed columns are included (their
displayed values are written).

This is the export of the view as displayed, distinct from
`tabularium-export' (the whole table, every column) and
`tabularium-export-range' (an explicit id/column range)."
  (interactive
   (let* ((fmt (tabularium-import--export-read-format))
          (file (tabularium-import--export-read-destination
                 "Export visible to: " "-visible" fmt)))
     (list file fmt)))
  (tabularium--ensure-db)
  (let* ((fmt (tabularium-import--export-format-for file format))
         (visible-columns (tabularium--view-ordered-visible-columns))
         (_ (unless visible-columns
              (user-error "No visible columns to export")))
         (col-names (mapcar #'tabularium-import--export-header-name visible-columns))
         (primary-name (symbol-name (tabularium--primary-key-name)))
         (selection (tabularium--row-selection))
         (where-parts (delq nil
                            (list (car selection)
                                  (tabularium--view-id-range-clause primary-name))))
         (where (if where-parts
                    (format "WHERE %s" (string-join where-parts " AND "))
                  ""))
         (order-clause (cdr selection))
         (limit (or tabularium--view-limit tabularium-view-page-size))
         (rows (tabularium--export-compute-rows
                visible-columns where order-clause limit)))
    (tabularium-import--export-write file fmt col-names rows)
    (message "Exported %d visible row%s, %d column%s to %s (%s)"
             (length rows) (if (= 1 (length rows)) "" "s")
             (length col-names) (if (= 1 (length col-names)) "" "s")
             file (upcase (symbol-name fmt)))))

;;;###autoload (autoload 'tabularium-export-range "tabularium" nil t)
(defun tabularium-export-range (file format ids columns)
  "Export an explicit range of rows and columns to FILE in FORMAT.
FORMAT is `tsv' or `csv'.  IDS is a list of primary-key integers
identifying the rows to export.  COLUMNS is a list of column-name
strings to include, in the order given.

Interactively, the rows are entered as a spec of rows and ranges of
rows \(e.g., \"3-7,12,20-25\") parsed by `tabularium--parse-row-spec',
by key, or by display value when the table declares an integer display
column;
and the columns are picked with `completing-read-multiple' over
the column names---a `<<ALL>>' row, or an empty answer, selects
every column.

Unlike `tabularium-export' (the whole table) and
`tabularium-export-visible' (the on-screen view), this command
exports precisely the rows and columns named, in id order for
rows and pick order for columns.  Named \"range\"---not
\"selection\"---to avoid confusion with the marked-row set."
  (interactive
   (progn
     (tabularium--ensure-db)
     (let* ((fmt (tabularium-import--export-read-format))
            (id-spec (read-string (tabularium--row-spec-prompt "Rows")))
            (ids (tabularium--parse-row-spec id-spec))
            (_ (unless ids (user-error "No row IDs given")))
            (all-cols (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                              (tabularium-import--export-exportable-columns)))
            (chosen (tabularium--complete-columns
                     "Columns [<<ALL>>, or comma-separated]: "
                     (cons "<<ALL>>" all-cols) nil nil nil nil "<<ALL>>"))
            (columns (if (or (null chosen) (member "<<ALL>>" chosen))
                         all-cols
                       chosen))
            (file (tabularium-import--export-read-destination
                   "Export range to: " "-range" fmt)))
       (list file fmt ids columns))))
  (tabularium--ensure-db)
  (let* ((fmt (tabularium-import--export-format-for file format))
         (all-columns (tabularium--schema-columns))
         (exportable (mapcar (lambda (f) (symbol-name (plist-get f :name)))
                             all-columns))
         (bad-cols (cl-remove-if (lambda (c) (member c exportable)) columns)))
    (when bad-cols
      (user-error "Unknown column%s: %s"
                  (if (= 1 (length bad-cols)) "" "s")
                  (string-join bad-cols ", ")))
    (unless columns
      (user-error "No columns selected"))
    (unless ids
      (user-error "No row IDs selected"))
    (let* ((primary-name (tabularium-db-sql-name (tabularium--primary-key-name)))
           (sel-columns
            (mapcar (lambda (c)
                      (cl-find-if (lambda (f)
                                    (equal (symbol-name (plist-get f :name)) c))
                                  all-columns))
                    columns))
           (where (format "WHERE %s IN (%s)"
                          primary-name
                          (tabularium--sql-ids ids)))
           (rows (tabularium--export-compute-rows
                  sel-columns where primary-name))
           (found (length rows))
           (missing (- (length ids) found)))
      (tabularium-import--export-write
       file fmt (mapcar #'tabularium-import--export-header-name sel-columns) rows)
      (message "Exported %d row%s, %d column%s to %s (%s)%s"
               found (if (= 1 found) "" "s")
               (length columns) (if (= 1 (length columns)) "" "s")
               file (upcase (symbol-name fmt))
               (if (> missing 0)
                   (format ".  %d requested ID%s not found"
                           missing (if (= 1 missing) "" "s"))
                 "")))))

;;; * 3 Provide

(provide 'tabularium-import)

;;; tabularium-import.el ends here
