;;; tabularium-core.el --- Options, connection, and foreign keys for Tabularium  -*- lexical-binding: t; -*-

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

;; The foundation every other module requires: the customization
;; groups and options, the internal variables, the macros the modules
;; share, the database connection, the candidates prompts offer, and
;; the reading and building of tables and their foreign keys.  It
;; requires no other module of the package: the backends it calls are
;; loaded before it by the main file.
;;
;; Part of Tabularium, and loaded by `tabularium'.

;;; Code:

;;; * 0 Prerequisites

(require 'cl-lib)
(require 'eieio)
(require 'subr-x)

;; Defined in modules that load after this one, or in optional ones.
(declare-function tabularium--computed-column-p "tabularium-compute")
(declare-function tabularium--order-fill-blanks "tabularium-complete")
(declare-function tabularium--as-list "tabularium-schema")
(declare-function tabularium--current-schema "tabularium-schema")
(declare-function tabularium--follow-renamed-key "tabularium-registry")
(declare-function tabularium--get-schema "tabularium-schema")
(declare-function tabularium--invalidate-cache "tabularium-complete")
(declare-function tabularium--key-name-of "tabularium-undo")
(declare-function tabularium--offer-key-rebuild "tabularium-schema")
(declare-function tabularium--sync-choice-checks "tabularium-schema")
(declare-function tabularium--schema-columns "tabularium-schema")
(declare-function tabularium--database-file "tabularium-schema")
(declare-function tabularium--current-table "tabularium-schema")
(declare-function tabularium-export "tabularium-import")
(declare-function tabularium--join-ensure-view "tabularium-join")
(declare-function tabularium-join-p "tabularium-join")
(declare-function tabularium-menu "tabularium")
(declare-function tabularium--pivot-ensure-view "tabularium-pivot")
(declare-function tabularium-pivot-p "tabularium-pivot")
(declare-function tabularium-registry "tabularium-registry")
(declare-function tabularium-table-label "tabularium-registry")
(declare-function tabularium-schema-read-only-p "tabularium-schema")
(declare-function tabularium-schema-table "tabularium-schema")
(declare-function tabularium-sibling-tables "tabularium-compute")

;; Defined in the modules of the backends, which the main file loads
;; before this one, and which each module above it that uses them
;; requires.
(declare-function tabularium-db-create-index "tabularium-db")
(declare-function tabularium-db-create-table "tabularium-db")
(declare-function tabularium-db-drop-index "tabularium-db")
(declare-function tabularium-db-execute "tabularium-db")
(declare-function tabularium-db-get-connection "tabularium-db")
(declare-function tabularium-db-index-names "tabularium-db")
(declare-function tabularium-db-query "tabularium-db")
(declare-function tabularium-db-query-scalar "tabularium-db")
(declare-function tabularium-db-sql-name "tabularium-db")
(declare-function tabularium-db-sql-quote "tabularium-db")
(declare-function tabularium-db-sql-type "tabularium-db")
(declare-function tabularium-db-table-columns "tabularium-db")
(declare-function tabularium-db-table-exists-p "tabularium-db")
(declare-function tabularium--references-clause "tabularium-db")
(defvar tabularium--in-transaction)

;; Defined in crm, which `completing-read-multiple' loads.
(defvar crm-prompt)

;;; * 1 Foundation

;;; ** 1.1 Customization

(defgroup tabularium nil
  "Structured data in Emacs."
  :group 'applications
  :prefix "tabularium-")

(defgroup tabularium-schema nil
  "Schema definition and on-disk schema files."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-database nil
  "Database connections, tables, and caching."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-display nil
  "Display, formatting, and `view-mode' behavior."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-form nil
  "Forms, their fields, and the editing of long columns."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-export nil
  "Import and export formats."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-registry nil
  "Registry of known databases."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-menu nil
  "Menu and dispatch system."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-undo nil
  "Undo history and clipboard limits."
  :group 'tabularium
  :prefix "tabularium-")

(defgroup tabularium-faces nil
  "Faces used by Tabularium for highlighting, marking, and modeline display."
  :group 'tabularium
  :prefix "tabularium-")

(defcustom tabularium-schemata nil
  "Alist of the schemata defined, each of the form (NAME . PLIST).
NAME is a string and PLIST is the property list of the schema.

Schemata are ordinarily declared in schema files, by
`tabularium-define-schema', whose documentation lists the properties of
a schema; the properties of a column are those of
`tabularium-column-keywords'.  Every property is described in full,
with examples, in the manual; see Info node
`(tabularium) Schema Properties'."
  :type '(alist :key-type string :value-type sexp)
  :group 'tabularium-schema)

(defcustom tabularium-date-format "%Y-%m-%d"
  "Format for the entry and display of dates.
A format string consumable by `format-time-string'."
  :type 'string
  :group 'tabularium-display)

(defcustom tabularium-time-format "%H:%M:%S"
  "Format for the entry and display of times, and of `:default now' values.
Should be an ISO 8601-compatible time format string consumable by
`format-time-string'.  Defaults to seconds precision; set to
\"%H:%M\" for minutes-only display."
  :type 'string
  :group 'tabularium-display)

(defcustom tabularium-datetime-format "%Y-%m-%d %H:%M:%S"
  "Format for the entry and display of timestamps, and of `:default now' values.
Should be an ISO 8601-compatible datetime format string consumable
by `format-time-string'.  The default separates the date from the
time with a space; the form accepts either a space or the
letter T as the separator on input."
  :type 'string
  :group 'tabularium-display)

(defcustom tabularium-export-format 'tsv
  "Default export format.
TSV is recommended as it handles commas in text columns better."
  :type '(choice (const :tag "Tab-separated (TSV)" tsv)
                 (const :tag "Comma-separated (CSV)" csv))
  :group 'tabularium-export)

(defcustom tabularium-cache-ttl 300
  "Time-to-live for completion cache in seconds."
  :type 'integer
  :group 'tabularium-database)

(defcustom tabularium-view-page-size 500
  "Number of rows to display per page in list view."
  :type 'integer
  :group 'tabularium-display
  :safe #'integerp)

(defcustom tabularium-table-name "data"
  "Relation name used by a schema that does not declare one.
A schema may name its own table with `:table', which lets one
database file hold several of them.  This option is the fallback for
every schema that does not, which is the single-table case most
databases are---so it stays exported, documented, and load-bearing."
  :type 'string
  :group 'tabularium-database)

(defcustom tabularium-default-table nil
  "Per-database table to open first, as an alist of (DATABASE-FILE . NAME).

Consulted when a database is opened without naming a table.  With no
row, the first in `tabularium-table-order' is used, and failing that
the first declared---so this only has to be set where the answer is
not obvious."
  :type '(alist :key-type (file :tag "Database")
                :value-type (string :tag "Table"))
  :group 'tabularium-database)

(defcustom tabularium-table-order nil
  "Per-database table order, as an alist of (DATABASE-FILE . NAMES).

DATABASE-FILE is a path; NAMES is the order its tables should be
offered and stepped through.  A table absent from NAMES follows the
listed ones, in declaration order---so adding a table to a database
does not require editing this, and a stale row degrades rather than
hides anything.

Declaration order is a reasonable default but not a considered one: it
rows the order the schemata happened to be written in, which drifts
as a database grows."
  :type '(alist :key-type (file :tag "Database")
                :value-type (repeat (string :tag "Table")))
  :group 'tabularium-database)

(defcustom tabularium-view-sort-ascending nil
  "Whether to sort list view in ascending order (oldest first).
When nil (default), newest rows appear at the top."
  :type 'boolean
  :group 'tabularium-display
  :safe #'booleanp)

(defcustom tabularium-debug nil
  "When non-nil, print debug messages for troubleshooting."
  :type 'boolean
  :group 'tabularium
  :safe #'booleanp)

(defcustom tabularium-case-sensitive t
  "When non-nil, replace and mark operations use case-sensitive matching.
This affects `tabularium-replace-substring', `tabularium-replace-exact',
`tabularium-replace-pattern', `tabularium-replace-regexp',
`tabularium-replace-query', and the `tabularium-view-mark-*' family.
Toggle interactively with `tabularium-view-toggle-case-sensitive'.
Default is t, matching standard Emacs/Linux behavior."
  :type 'boolean
  :group 'tabularium-display
  :safe #'booleanp)

(defcustom tabularium-autofill-method 'recent
  "How a column whose `:autofill' names another is filled.
`recent' takes the value stored beside the value just entered in the
row added most recently, so that a new value is taken up as soon as it
is entered once.  `frequent' takes the value stored most often beside
it, the most recent of those equally often stored, so that a value
entered once among others does not displace the usual one.  A column
may choose for itself, with `:autofill (recent COLUMN)' or
`:autofill (frequent COLUMN)'."
  :type '(choice (const :tag "Most recent" recent)
                 (const :tag "Most frequent" frequent))
  :group 'tabularium
  :safe (lambda (v) (memq v '(recent frequent))))

(defcustom tabularium-data-entry-method 'form
  "Preferred method for data entry.
`form' uses a dedicated buffer with columns laid out vertically, as
`tabularium-entry-form' does; `prompt' asks for each column in turn in
the minibuffer, as `tabularium-entry-prompt' does."
  :type '(choice (const :tag "Form buffer (visual layout)" form)
                 (const :tag "Prompts (sequential)" prompt))
  :group 'tabularium-form)

(defcustom tabularium-form-display 'side
  "How to display the form buffer.
`buffer' replaces the current window.
`side' displays in a side window (default)."
  :type '(choice (const :tag "Replace current window" buffer)
                 (const :tag "Side window" side))
  :group 'tabularium-form)

(defconst tabularium--form-buffer-name "*Tabularium Form*"
  "Name of the buffer a row is entered or edited in.")

(defcustom tabularium-form-label-max-width 32
  "Widest a column's label may run in a form, in columns.
The labels take the width of the longest, up to this; a longer label is
cut short with an ellipsis, so the values beside it stay in line."
  :type 'integer
  :group 'tabularium-display)

(defcustom tabularium-form-show-type-hints nil
  "Whether the form buffer shows an inline column-type marker.
When non-nil, each column's label in the form is followed by
a short type marker---\"[I]\" integer, \"[N]\" number, \"[D]\" date,
\"[T]\" time, \"[DT]\" datetime, \"[C]\" choice, \"[B]\" boolean---faced
with `shadow'.  When nil (the default) the form shows only the
bare label.

This affects only the form buffer's label area.  The minibuffer
prompts of `tabularium-entry-prompt' and `tabularium-entry-quick'
always show their type hint regardless of this setting, since a
prompt has no other type cue."
  :type 'boolean
  :group 'tabularium-form)

(defcustom tabularium-long-column-mode 'text-mode
  "Default major mode for editing `:long' columns.

Common choices are `text-mode', `org-mode', or `markdown-mode'.  A
column may override this with `:long-mode', which is usually preferable
when one table has more than one long column: an operative note
is prose and an outline of learning points is not."
  :type 'function
  :group 'tabularium-form)

(defcustom tabularium-long-column-display 'side
  "Where to display the long-column editing buffer.
`bottom' opens a horizontal split at the bottom (40% height).
`side' opens a vertical split on the right (40% width)."
  :type '(choice (const :tag "Bottom window" bottom)
                 (const :tag "Side window (right)" side))
  :group 'tabularium-form)

(defcustom tabularium-menu-system 'none
  "The menu system Tabularium uses, if any.
`none' uses bare keymaps: the menu key of the view is the prefix of
`tabularium-view-command-map', and `tabularium-command-map' is bound
by the user wherever is wanted.  `transient' and `hydra' use the menus
of that system, which `tabularium-menu' defines.

`none' is the default until `tabularium-menu' is required; requiring
it makes `transient' the default, unless this was set before."
  :type '(choice (const :tag "None: bare keymaps" none)
                 (const :tag "Hydra" hydra)
                 (const :tag "Transient" transient))
  :group 'tabularium-menu)

(defcustom tabularium-undo-limit 100
  "Maximum number of operations each table keeps to undo."
  :type 'integer
  :group 'tabularium-undo)

;; Registry customizations
(defcustom tabularium-registry-file
  (let ((var-dir (if (bound-and-true-p no-littering-var-directory)
                     no-littering-var-directory
                   (locate-user-emacs-file "var/"))))
    (expand-file-name "tabularium/registry.eld" var-dir))
  "File to store the list of known databases, or nil to keep none.
The default is `registry.eld' in the directory `var/tabularium/' of
`user-emacs-directory', or in `tabularium/' of
`no-littering-var-directory' when the package `no-littering' is loaded."
  :type '(choice (file :tag "File")
                 (const :tag "None" nil))
  :group 'tabularium-registry)

(defcustom tabularium-registry-max-recent 100
  "Maximum number of databases to track in registry."
  :type 'integer
  :group 'tabularium-registry)

(defcustom tabularium-registry-auto-register-on-open t
  "Whether to automatically register databases when opened."
  :type 'boolean
  :group 'tabularium-registry)

(defcustom tabularium-schema-file-suffix ".schema.el"
  "Suffix for schema files paired with database files.
For a database `mydata.db', the schema file would be `mydata.schema.el'."
  :type 'string
  :group 'tabularium-schema)

;;; ** 1.2 Session State

(defvar tabularium--switch-confirmed nil
  "Non-nil when the caller has already asked about closing what is open.
`tabularium-database-open' confirms a switch itself, which is right when it is
reached directly and a second question when the caller has just asked
the same thing.")

(defvar tabularium--creating-database nil
  "Non-nil while a wizard is bringing a new database into being.
The registered database is added before the file
exists---`tabularium-database-open' is what creates it---so the
missing-file check has to stand down for that one call, or creating a
database would prompt to relocate it.")

(defvar tabularium--open-table nil
  "The internal name of the open table, or nil when none is open.")

(defvar tabularium--db nil
  "Current database backend object.")

(defvar tabularium--unreconciled-schemata nil
  "Names of the tables declared since their database last saw them.
`tabularium-define-schema' adds each name it declares, and the next
connection to that table's database compares the declaration with what
the database holds: a table renamed in the schema file is offered as a
rename, and a column declared there and missing from its table is
added.  A schema edited by hand and loaded again otherwise declared
columns that no statement could read or write.")

(defvar tabularium--columns-added nil
  "What the last comparison with a database added, described, or nil.
Read by a reload, whose own message would otherwise hide it.")

(defvar tabularium--renamed-relations nil
  "Tables renamed to follow their schema file, as (OLD . NAME) pairs.
OLD is the relation the rows were in, and NAME the table declared in
its place, whose relation holds them now.  Read by whatever loaded the
file, to move what was open on OLD.")

(defvar tabularium--completion-cache (make-hash-table :test 'equal)
  "Cache for completion candidates.")

(defvar tabularium--paired-column-cache (make-hash-table :test 'equal)
  "Cache for paired column mappings (schema:source:target -> hash table).")

(defvar tabularium--vocabulary-cache (make-hash-table :test 'equal)
  "Cache for loaded vocabulary files.
Keys are file paths, values are (MTIME . VALUES) cons cells.")

(defvar tabularium--cache-timestamp nil
  "Timestamp of last cache refresh.")

(defvar-local tabularium--buffer-table nil
  "The internal name of the table of the current buffer, a view or a form.
Nil in any other buffer, whose table is the open one.")

(defvar-local tabularium--filter-rules nil
  "List of filter rule plists.
A data rule has :columns (a list of column-name strings), :value,
an optional :op (nil for substring, `= ', `!= ', or a numeric
comparison), and :connective (the logical connective combining it with
the previous rule---`and', `or', `and-not', `or-not', or nil for
the first rule).  The same VALUE is tested against every column in
:columns and the per-column conditions are joined with OR.  A saved-view rule
instead carries :raw and :sql.")

(defvar-local tabularium--filter-fk-latest nil
  "Non-nil when the view's foreign key rule was added after its other rules.
The foreign key rule stands first in the stack, wherever it came in, so the
order of the stack does not say which rule `tabularium-view-widen'
takes first.")

(defun tabularium--fk-rule-p (rule)
  "Return non-nil when filter RULE is the rule a followed foreign key put there.
Such a rule says which parent row's rows the view shows, and narrows
the whole filter whatever the other rules say: it takes no connective,
and is joined to the rest with AND."
  (plist-get rule :from-fk))

(defvar tabularium--view-memory (make-hash-table :test 'equal)
  "The views of tables left while their databases stay open.
Keyed by schema name; each value is a plist of the database `:file',
the `:state' as (VARIABLE . VALUE) pairs of
`tabularium--view-state-variables', and the `:position', the row id
and column at point.  Moving between the tables of a database closes
the one left and kills its view; without this, every filter, sort,
and highlight would go with it, and returning from a detail view
would show the parent table whole.  Forgotten when the database is
closed, as a database closed and opened again starts from its
default views.")

(defun tabularium--discard-views (file)
  "Discard the views remembered for the tables of database FILE."
  (let ((true (file-truename (expand-file-name file)))
        (gone '()))
    (maphash (lambda (name kept)
               (when (equal (plist-get kept :file) true)
                 (push name gone)))
             tabularium--view-memory)
    (dolist (name gone)
      (remhash name tabularium--view-memory))))

(defvar-local tabularium--sort-ascending nil
  "Buffer-local sort order.  Overrides `tabularium-view-sort-ascending'.")

(defvar-local tabularium--marked-rows nil
  "List of marked row IDs.")

(defun tabularium--id-less-p (a b)
  "Return non-nil when row id A comes before row id B.
Numbers in order, then text in order: a key of text identifies a row as
a number does, and ids compared with `<' signaled on the first such key."
  (cond ((and (numberp a) (numberp b)) (< a b))
        ((numberp a) t)
        ((numberp b) nil)
        (t (string< (format "%s" a) (format "%s" b)))))

(defun tabularium--sorted-ids (ids)
  "Return a copy of row IDS sorted by `tabularium--id-less-p'."
  (sort (copy-sequence ids) #'tabularium--id-less-p))

(defun tabularium--sql-ids (ids)
  "Return row IDS as the values of an SQL `IN' list, each a literal.
A key of text is quoted: written bare, as a number is, it named a
column, or was not SQL at all."
  (mapconcat #'tabularium-db-sql-quote ids ", "))

(defvar-local tabularium--view-limit nil
  "Current limit for view, or nil to use `tabularium-view-page-size'.")

(defvar-local tabularium--view-id-range nil
  "Current row-ID restriction for the view, or nil for no restriction.
Two forms are accepted:

  (MIN . MAX)  a contiguous inclusive range of row IDs;
  (ID ID ...)  an explicit list of row IDs (a proper list).

`tabularium-view-show-range' stores the contiguous form for a
simple START-END answer and the explicit-list form for a spec
with gaps (e.g., \"3-7,12,20-25\").  Use
`tabularium--view-id-range-clause' to turn either form into a SQL
WHERE fragment.")

(defun tabularium--view-id-range-clause (primary-name)
  "Return a SQL condition on PRIMARY-NAME, or nil.
Restricts it to `tabularium--view-id-range'.
Returns nil when no restriction is active.  Handles both the
contiguous (MIN . MAX) cons form and the explicit ID-list form.
PRIMARY-NAME is the name of the key column, which is quoted here."
  (when tabularium--view-id-range
    (setq primary-name (tabularium-db-sql-name primary-name))
    (if (and (consp tabularium--view-id-range)
             (not (listp (cdr tabularium--view-id-range))))
        (format "%s >= %d AND %s <= %d"
                primary-name (car tabularium--view-id-range)
                primary-name (cdr tabularium--view-id-range))
      (format "%s IN (%s)"
              primary-name
              (mapconcat #'number-to-string
                         tabularium--view-id-range ",")))))

(defvar-local tabularium--current-view nil
  "Name of the currently active saved view, if any.")

(defvar-local tabularium--sort-columns nil
  "List of (COLUMN . DIRECTION) for multi-column sorting.
DIRECTION is `asc' or `desc'.  First element is primary sort.")

(defvar-local tabularium--frozen-ids nil
  "List of row IDs to keep at top of view (frozen rows).")

(defvar-local tabularium--column-order nil
  "Custom column order as list of column names, or nil for schema order.")

(defvar-local tabularium--hidden-columns nil
  "List of column names (symbols) to hide in view mode.")

(defvar-local tabularium--highlight-row-faces nil
  "Hash table mapping row-id to a highlight face.
Populated by `tabularium--view-refresh' from the active highlight
rules (scope `row') and consumed by
`tabularium--view-update-highlight-display'.  Nil means no row rules apply.")

(defvar-local tabularium--highlight-row-newest nil
  "Hash table mapping row-id to the newest highlight rule that reaches it.
A rule reaches a row when it tints one of the row's cells: a row rule
that matches it, a cell rule that matches one of its values, or a
column rule that tints one of its columns.  Populated by
`tabularium--view-refresh', and read by
`tabularium-view-highlight-remove' to offer that rule by default.  Nil
when no highlight rule is active.")

(defvar tabularium--highlight-newest nil
  "Index of the newest highlight rule found for the row being formatted.
Bound to -1 by `tabularium--view-refresh' while it formats the cells of
a row, and raised by `tabularium--highlight-cell-face'; nil otherwise.")

(defvar-local tabularium--highlight-runtime-rules nil
  "Buffer-local stack of interactively-added highlight rules.
Each element is a rule plist of the same shape as the schema's
`:highlight' rules.  Rules added with `tabularium-view-highlight-numeric'
are pushed here; `tabularium-view-highlight-save' persists one rule
and `tabularium-view-highlight-save-all' the whole stack into the
schema file's `:highlight' property; `tabularium-view-highlight-remove'
empties it.  `tabularium--highlight-rules' returns these runtime rules
*ahead of* the schema-declared rules, so the most recently applied
highlight wins---matching the additive, last-applied-first feel of
the filter stack.")

(defvar-local tabularium--highlight-suppressed nil
  "Buffer-local list of saved highlight rules hidden in this view.
When the user removes a saved (schema) highlight rule with
`tabularium-view-highlight-remove', the rule is added here rather
than deleted from the schema---so the schema file is never
touched and a database reload restores every saved rule.
`tabularium--highlight-rules' filters these out of the active set.  Only
`tabularium-view-highlight-expunge' permanently removes saved
rules from the schema file; `tabularium-view-highlight-save'
persists the current view state (runtime rules added, suppressed
rules removed) and then clears both this list and the runtime
stack.")

(defvar-local tabularium--highlight-dup-cache nil
  "Buffer-local cache for `duplicates' highlight rules.
A hash table keyed by column-name symbol; each value is itself a hash
table mapping a stringified cell value to the number of times it
occurs in that column.  Rebuilt once per `tabularium--view-refresh'
so a duplicate-scoped rule needs only an O(1) lookup per cell
instead of rescanning the column.  Nil when no duplicate rule is
active.")

(defvar tabularium--registry-list nil
  "List of known databases (plists with :name :file :schema-file :last-used).")

(defvar tabularium--registry-loaded nil
  "Whether the registry has been loaded from disk.")

(defvar tabularium--registry-loaded-schemata nil
  "List of schema files that have been loaded this session.")

(defun tabularium-core--file-changed (_symbol _value operation _where)
  "Forget the registry read, so that it is read from its new file.
Watches `tabularium-registry-file': without it, a registry file set in
a session went on listing the databases of the file read before, and
wrote them into the new one at the next change.  OPERATION `set' is
acted on; a binding by `let' is left to the code that binds it, which
may bind the list read as well."
  (when (eq operation 'set)
    (setq tabularium--registry-list nil
          tabularium--registry-loaded nil)))

(add-variable-watcher 'tabularium-registry-file
                      #'tabularium-core--file-changed)

;;; * 2 Contexts and Conditions

;;; ** 2.1 Contexts

;; Used across the modules, so defined before any of them.

(defmacro tabularium--in-schema (schema &rest body)
  "Run BODY as though SCHEMA were the open schema; nil means as it is."
  (declare (indent 1) (debug t))
  (let ((s (make-symbol "schema")))
    `(let ((,s ,schema))
       (if ,s
           (let ((tabularium--buffer-table ,s)
                 (tabularium--open-table ,s))
             ,@body)
         (progn ,@body)))))

(defmacro tabularium--with-deferred-fks (&rest body)
  "Run BODY with foreign keys suspended, then restore them.

Undo and redo put back a state the database was in a moment ago.  Judging
that against a constraint the row already broke means the row most
likely to be deleted by mistake---an orphan, found by
`tabularium-table-check-integrity' and deleted by
`tabularium-table-repair-orphans'---is the one that cannot be brought back.

Only these two.  Everything else that writes goes through the
constraints, which is what they are for."
  (declare (indent 0) (debug t))
  (let ((were (make-symbol "were-on")))
    `(let ((,were (ignore-errors
                    (caar (tabularium-db-query tabularium--db
                                               "PRAGMA foreign_keys")))))
       (unwind-protect
           (progn
             (ignore-errors
               (tabularium-db-execute tabularium--db
                                      "PRAGMA foreign_keys = OFF"))
             ,@body)
         (when (and ,were (not (equal 0 ,were)))
           (ignore-errors
             (tabularium-db-execute tabularium--db
                                    "PRAGMA foreign_keys = ON")))))))

;;; ** 2.2 Conditions

;; What Tabularium signals when it refuses a value or a write, so that a
;; program may tell a refusal from a fault, and one refusal from
;; another.  Each condition is a `user-error', so that a handler of
;; `user-error' catches it as it did, and the debugger passes it over.

(define-error 'tabularium-error "Refused by Tabularium" 'user-error)
(define-error 'tabularium-invalid-value "Invalid value" 'tabularium-error)
(define-error 'tabularium-missing-value "Missing value"
              'tabularium-invalid-value)
(define-error 'tabularium-duplicate-value "Duplicate value"
              'tabularium-invalid-value)
(define-error 'tabularium-missing-parent "No such parent row"
              'tabularium-invalid-value)
(define-error 'tabularium-row-has-children "Row has children"
              'tabularium-error)
(define-error 'tabularium-read-only "Read-only table" 'tabularium-error)

(defun tabularium--refuse (condition properties format &rest args)
  "Signal CONDITION with PROPERTIES and the message FORMAT and ARGS make.
CONDITION is `tabularium-error' or a condition under it.  FORMAT and
ARGS are as for `format-message'.  PROPERTIES is a plist of what was
refused, read with `tabularium-error-get': `:table', `:column',
`:value', `:reason', `:row', and `:children', those that apply.

The message is shown exactly as a `user-error' with FORMAT and ARGS
shows it.  Emacs shows the data of every other condition after its
message, quoted and separated by commas, so the condition signaled is
a symbol made for this signal alone: its parent is CONDITION, its
message is the message, and it carries no data.  A handler of
CONDITION, or of a condition above it, catches it, and
`tabularium-error-condition' returns CONDITION."
  (let* ((message (apply #'format-message format args))
         (signaled (make-symbol (symbol-name condition))))
    ;; As `define-error' makes a condition.  The message is escaped
    ;; for `substitute-command-keys', which Emacs passes it through.
    (put signaled 'error-conditions
         (cons signaled (get condition 'error-conditions)))
    (put signaled 'error-message
         (replace-regexp-in-string "[\\`']" (lambda (c) (concat "\\" "=" c))
                                   message t t))
    (put signaled 'tabularium-condition condition)
    (put signaled 'tabularium-properties
         (append (list :message message) properties))
    (signal signaled nil)))

(defun tabularium--ensure-writable (&optional operation)
  "Signal `tabularium-read-only' unless the current table may be written to.
OPERATION is the operation refused, a verb phrase completing the
message \"cannot ...\"; \"modify it\" by default."
  (when (tabularium-schema-read-only-p)
    ;; The table as the user knows it, then what was refused: how the
    ;; relation came to be read-only is the package's business, and it
    ;; was taking half the line.
    (tabularium--refuse 'tabularium-read-only
                        (list :table (tabularium--current-table))
                        "`%s' is read-only; cannot %s"
                        (tabularium-table-label (tabularium--current-table))
                        (or operation "modify it"))))

;;; * 3 Infrastructure

;;; ** 3.1 Database Connection

(defun tabularium-core--build-connection-config ()
  "Build connection config from current schema."
  (let* ((schema (tabularium--current-schema))
         (backend (or (plist-get schema :backend) 'sqlite))
         (config (plist-get schema :connection)))
    (when (eq backend 'sqlite)
      (setq config (plist-put config :file (plist-get schema :file))))
    (plist-put config :backend backend)))

(defun tabularium--ensure-db ()
  "Ensure database connection is open and schema exists."
  (tabularium--current-schema)
  (let* ((schema-name (tabularium--current-table))
         (config (tabularium-core--build-connection-config)))
    (setq tabularium--db (tabularium-db-get-connection schema-name config))
    ;; What the schema file declared since the database last saw it,
    ;; first: a table renamed there is the table it was, and is offered
    ;; as a rename before an empty one is created under the new name.
    (tabularium-core--reconcile-renamed-tables)
    ;; A join or a pivot has no table of its own but a view, checked
    ;; on every connect against the spec in the schema file.
    (cond
     ((tabularium-join-p)
      (tabularium--join-ensure-view (tabularium--current-table)))
     ((tabularium-pivot-p)
      (tabularium--pivot-ensure-view (tabularium--current-table)))
     (t
      ;; Created only for a schema that is declared, so that a stale
      ;; name does not rebuild a table just deleted.
      (let ((want (tabularium-schema-table)))
        ;; A schema written before `:table' existed has its rows in
        ;; `tabularium-table-name', which is adopted rather than left
        ;; beside an empty table.
        (when (and (not (tabularium-db-table-exists-p tabularium--db want))
                   (not (equal want tabularium-table-name))
                   (tabularium-db-table-exists-p tabularium--db
                                                 tabularium-table-name))
          (let* ((key (tabularium--current-table))
                 (plist (tabularium--get-schema key)))
            (when plist
              (setcdr (assoc key tabularium-schemata)
                      (plist-put (copy-sequence plist)
                                 :table tabularium-table-name))
              (setq want tabularium-table-name)
              (message "`%s' keeps its rows in `%s'"
                       (tabularium-table-label key)
                       tabularium-table-name))))
        (unless (or (tabularium-db-table-exists-p tabularium--db want)
                    (null (tabularium--get-schema (tabularium--current-table))))
          (tabularium-core--create-table))
        (tabularium-core--ensure-sibling-tables))))
    (tabularium-core--reconcile-declared-columns)
    ;; The indices the schemata declare, a child key's among them, which
    ;; SQLite does not make.
    (tabularium--ensure-indices)
    (tabularium--offer-key-rebuild))
  tabularium--db)

;;; ** 3.2 Prompts and Messages

(defun tabularium--prompt (fmt &rest args)
  "Return a minibuffer prompt from FMT and ARGS.

Renders `like this' the way a message does.  `message', `error', and
`y-or-n-p' pass their text through `substitute-command-keys', so the
grave-and-apostrophe pair comes out as curly quotes; `read-string',
`completing-read', and `read-file-name' do not, so the same source
text printed as a literal backtick.  One convention in the source, one
result on screen.

FMT is substituted *before* ARGS are formatted in, so a value
containing something `substitute-command-keys' would act on---a
directory named `[odd]', say---is left alone."
  (apply #'format (substitute-command-keys fmt) args))

(defun tabularium--first-three (items)
  "Return ITEMS, or the first three and a count of the rest.

Three is where the rest of the package draws this line: a question
naming nine tables is one nobody reads to the end, and the number is
the part that decides the answer."
  (if (> (length items) 3)
      (let ((rest (- (length items) 3)))
        (append (seq-take items 3)
                (list (format "%d more table%s" rest (if (= 1 rest) "" "s")))))
    items))

(defun tabularium--and-list (items)
  "Join the strings ITEMS as a series: a, a and b, a, b, and c."
  (pcase (length items)
    (0 "")
    (1 (car items))
    (2 (concat (car items) " and " (cadr items)))
    (_ (concat (mapconcat #'identity (butlast items) ", ")
               ", and " (car (last items))))))

;;; ** 3.3 Candidates

;; A column or a table is offered as its label with its name in
;; brackets, "Approach [approach]": the label is what a header or a
;; list shows, and the name what the schema and the SQL use.  Either
;; can be typed to find it, no two candidates read alike, and the
;; answer is mapped back to the name.  Specials such as <<ALL>> are
;; offered as they are.

(defface tabularium-sentinel
  '((t :inherit font-lock-constant-face))
  "Face for a sentinel in a prompt, such as <<ALL>> or <<POINT>>.
A sentinel stands in for something other than itself: every row, the
column at point, the end of a list.  Offered among a table's columns,
tables, or values, it is set apart from them by this face as well as
by its brackets."
  :group 'tabularium-faces)

(defun tabularium-core--sentinel (choice)
  "Return CHOICE in the sentinel face when it is a sentinel, as <<ALL>> is.
Anything else, or a non-string, comes back as it is."
  (if (and (stringp choice) (string-prefix-p "<<" choice))
      (propertize choice 'face 'tabularium-sentinel)
    choice))

(defun tabularium--read-action (prompt actions)
  "Read one of ACTIONS by its key, and return its name.
PROMPT is the question, without a colon.  ACTIONS are (KEY NAME HELP)
lists, as `read-multiple-choice' takes them: KEY a character, NAME
the action, capitalized, and HELP a sentence that the prompt's help
shows.  A choice
among a fixed few actions is read so, by a single key; a value or an
object of the user's, by `completing-read'.  In batch mode, where no
key can be read alone, the name is read as a line instead."
  (if noninteractive
      (completing-read (concat prompt ": ") (mapcar #'cadr actions) nil t)
    (nth 1 (read-multiple-choice prompt actions))))

(defun tabularium--mark-sentinels (choices)
  "Return CHOICES with each sentinel among them in the sentinel face.
CHOICES is a list of strings, or of conses keyed by strings."
  (mapcar (lambda (c)
            (if (consp c)
                (cons (tabularium-core--sentinel (car c)) (cdr c))
              (tabularium-core--sentinel c)))
          choices))

(defvar tabularium--candidate-columns nil
  "Column plists that candidate labels are read from, while bound.
Bound around a read of another table's columns; the open table's are
read otherwise.")

(defun tabularium--candidate (label name)
  "Return LABEL and NAME as one completion candidate, \"Label [name]\".
The bracketed name is shaded and slanted: the label is what is read,
and the name is there to tell alike labels apart and to be typed."
  (concat label " " (propertize (format "[%s]" name) 'face '(italic shadow))))

(defun tabularium-core--candidate-p (string)
  "Return non-nil when STRING is a candidate already, ending in [name]."
  (and (stringp string) (string-match-p "\\[[^][]+\\][^][]*\\'" string)))

(defun tabularium-core--candidate-label (candidate)
  "Return the label of CANDIDATE, the text before its bracketed name."
  (if (string-match "\\`\\(.*\\) \\[[^][]+\\][^][]*\\'" candidate)
      (match-string-no-properties 1 candidate)
    candidate))

(defun tabularium-core--candidate-name (answer &optional candidates)
  "Return the name ANSWER was offered for, the one in its brackets.
An answer that is the label of exactly one of CANDIDATES is that
candidate's name.  Anything else, as <<ALL>> or a name typed out,
comes back as it is."
  (let ((bracketed (lambda (s)
                     (and (string-match "\\[\\([^][]+\\)\\][^][]*\\'" s)
                          (match-string-no-properties 1 s)))))
    (cond ((not (stringp answer)) answer)
          ((member answer candidates)
           (or (funcall bracketed answer) (substring-no-properties answer)))
          ((let ((hits (cl-remove-if-not
                        (lambda (c) (equal (tabularium-core--candidate-label c) answer))
                        candidates)))
             (and (= 1 (length hits)) (funcall bracketed (car hits)))))
          ((funcall bracketed answer))
          (t (substring-no-properties answer)))))

(defun tabularium-core--candidate-table (candidates)
  "Return CANDIDATES as a completion table that takes a name or label too.
A completion style that matches from the start of a candidate never
reaches the name in its brackets, so the name, or the label, typed
out whole is accepted for the candidate it belongs to."
  (let ((whole (append (mapcar #'tabularium-core--candidate-name candidates)
                       (mapcar #'tabularium-core--candidate-label candidates))))
    (lambda (string pred action)
      (if (and (eq action 'lambda) (member string whole))
          t
        (complete-with-action action candidates string pred)))))

(defun tabularium--candidates-for-several (candidates)
  "Return CANDIDATES fit to be read several at once.
`completing-read-multiple' splits what is typed at its separator, a
comma, so a comma inside a label is shown as the low comma that looks
like one.  The name in the brackets has none."
  (mapcar (lambda (c) (if (stringp c) (replace-regexp-in-string "," "‚" c) c))
          candidates))

(defun tabularium--read-multiple
    (prompt collection &optional predicate require-match initial hist def inherit)
  "Read several answers as `completing-read-multiple' does, under PROMPT alone.
COLLECTION, PREDICATE, REQUIRE-MATCH, INITIAL, HIST, DEF, and INHERIT
are as there.  Emacs may write a note that answers
are separated by commas before the prompt; every prompt here says so in
its own hint, and the note only repeated it."
  (let ((crm-prompt "%p"))
    (completing-read-multiple prompt collection predicate require-match
                              initial hist def inherit)))

(defun tabularium--column-candidate (name)
  "Return column NAME, a string or symbol, as \"Label [name]\".
The label is the one its header shows.  A candidate already made, a
special such as <<ALL>>, or nil comes back as it is, and <<POINT>>
keeps its mark before the column it names."
  (let ((name (if (and name (symbolp name)) (symbol-name name) name)))
    (cond ((or (null name) (string-empty-p name) (tabularium-core--candidate-p name))
           name)
          ((string-prefix-p "<<POINT>> " name)
           (concat (tabularium-core--sentinel "<<POINT>>") " "
                   (tabularium--column-candidate (substring name 10))))
          ((string-prefix-p "<<" name) (tabularium-core--sentinel name))
          (t (let ((column (cl-find-if
                            (lambda (c) (equal (symbol-name (plist-get c :name)) name))
                            (or tabularium--candidate-columns
                                (ignore-errors (tabularium--schema-columns))))))
               (tabularium--candidate (or (plist-get column :label) name) name))))))

(defun tabularium-core--column-candidates (names)
  "Return column NAMES as candidates, as `tabularium--column-candidate' does."
  (let ((tabularium--candidate-columns
         (or tabularium--candidate-columns
             (ignore-errors (tabularium--schema-columns)))))
    (mapcar #'tabularium--column-candidate names)))

(defun tabularium-core--table-candidate (name)
  "Return table NAME as \"Label [name]\", under the label it is shown by.
A candidate already made, a special such as <<DONE>>, or nil comes
back as it is."
  (cond ((or (null name) (string-empty-p name) (tabularium-core--candidate-p name)) name)
        ((string-prefix-p "<<" name) (tabularium-core--sentinel name))
        (t (tabularium--candidate (tabularium-table-label name) name))))

(defun tabularium--complete-column
    (prompt collection &optional predicate require-match initial hist def inherit)
  "Read a column as `completing-read' does, each offered as \"Label [name]\".
PROMPT, PREDICATE, REQUIRE-MATCH, INITIAL, HIST, and INHERIT are as
there.  COLLECTION lists column names, with any specials such as
<<ALL>>, and DEF may name a column.  Return the name chosen, or the
special.  The labels are the open table's, or those
`tabularium--candidate-columns' is bound to."
  (let ((candidates (tabularium-core--column-candidates collection)))
    (tabularium-core--candidate-name
     (completing-read prompt (tabularium-core--candidate-table candidates)
                      predicate require-match initial hist
                      (if (listp def)
                          (tabularium-core--column-candidates def)
                        (tabularium--column-candidate def))
                      inherit)
     candidates)))

(defun tabularium--complete-columns
    (prompt collection &optional predicate require-match initial hist def inherit)
  "Read columns as `completing-read-multiple' does, offered as \"Label [name]\".
PROMPT, COLLECTION, PREDICATE, REQUIRE-MATCH, INITIAL, HIST, DEF, and
INHERIT are as for `tabularium--complete-column'.  Return the names
chosen, and any specials."
  (let ((candidates (tabularium--candidates-for-several
                     (tabularium-core--column-candidates collection))))
    (mapcar (lambda (answer) (tabularium-core--candidate-name answer candidates))
            (tabularium--read-multiple
             prompt (tabularium-core--candidate-table candidates)
             predicate require-match initial hist
             (if (listp def)
                 (tabularium--candidates-for-several (tabularium-core--column-candidates def))
               (car (tabularium--candidates-for-several
                     (list (tabularium--column-candidate def)))))
             inherit))))

(defun tabularium--complete-table
    (prompt collection &optional predicate require-match initial hist def inherit)
  "Read a table as `completing-read' does, each offered as \"Label [name]\".
COLLECTION lists schema names, with any specials such as <<DONE>>,
and DEF may name one.  PROMPT, PREDICATE, REQUIRE-MATCH, INITIAL,
HIST, and INHERIT are as there.  Return the name chosen, or the
special."
  (let ((candidates (mapcar #'tabularium-core--table-candidate collection)))
    (tabularium-core--candidate-name
     (completing-read prompt (tabularium-core--candidate-table candidates)
                      predicate require-match initial hist
                      (tabularium-core--table-candidate def) inherit)
     candidates)))

(defun tabularium--complete-tables
    (prompt collection &optional predicate require-match initial hist def inherit)
  "Read tables as `completing-read-multiple' does, offered as \"Label [name]\".
PROMPT, COLLECTION, PREDICATE, REQUIRE-MATCH, INITIAL, HIST, DEF, and
INHERIT are as for `tabularium--complete-table'.  Return the names
chosen, and any specials."
  (let ((candidates (tabularium--candidates-for-several
                     (mapcar #'tabularium-core--table-candidate collection))))
    (mapcar (lambda (answer) (tabularium-core--candidate-name answer candidates))
            (tabularium--read-multiple
             prompt (tabularium-core--candidate-table candidates)
             predicate require-match initial hist
             (if (listp def)
                 (tabularium--candidates-for-several
                  (mapcar #'tabularium-core--table-candidate def))
               (car (tabularium--candidates-for-several
                     (list (tabularium-core--table-candidate def)))))
             inherit))))

;;; ** 3.4 Tables and Keys

(defun tabularium-core--ensure-sibling-tables ()
  "Create any table this database's other schemata declare but lack.

Empty, which is what they are anyway before anything is entered.  A
foreign key, a count of children, or a completion reading from a sibling all
need the table to exist before there is a single row in it."
  (dolist (n (ignore-errors (tabularium-sibling-tables)))
    (let ((plist (tabularium--get-schema n)))
      (when (and plist (not (or (plist-get plist :join)
                                (plist-get plist :pivot))))
        (let ((rel (tabularium-schema-table plist)))
          (unless (or (null rel)
                      (tabularium-db-table-exists-p tabularium--db rel))
            (condition-case err
                (tabularium--create-table-named plist rel)
              (error (message "`%s': %s" n (error-message-string err))))))))))

;;; *** 3.4.1 Indices

(defvar tabularium--indexed-tables (make-hash-table :test #'equal)
  "The tables whose indices have been brought up to date in this session.
Keyed by a list of the database file, the table, and the names of the
indices its schema declares, so that an index declared since is made in
its turn.  Cleared when a table is rebuilt; see
`tabularium--rebuild-relation'.")

(defconst tabularium-core--index-prefixes '("tabularium_fk_" "tabularium_ix_")
  "The prefixes of the names of the indices Tabularium makes.
An index whose name begins with one is Tabularium's to drop when its
schema no longer declares it; any other is left alone.")

(defun tabularium-core--foreign-key-index-columns (plist)
  "Return the columns of the foreign keys PLIST declares, for their indices.
Each element is a list of column names, as strings: one name for a
foreign key of one column, and several for a foreign key of several.  A
foreign key declared on a column that says `:index nil' is left out."
  (let ((groups '()))
    (dolist (column (plist-get plist :columns))
      (when (and (tabularium-column-fk column)
                 (not (tabularium--computed-column-p column))
                 (not (and (plist-member column :index)
                           (null (plist-get column :index)))))
        (let* ((fk (tabularium-column-fk column))
               (cols (plist-get fk :columns))
               (group (if (and (consp cols) (cdr cols))
                          (mapcar #'symbol-name cols)
                        (list (symbol-name (plist-get column :name))))))
          (unless (member group groups)
            (push group groups)))))
    (nreverse groups)))

(defun tabularium-core--declared-indices (plist)
  "Return the indices the table of PLIST is to have, as (NAME . COLUMNS).
COLUMNS are the index's columns, as strings.  A foreign key is indexed
unless its column says `:index nil', under a name that begins
`tabularium_fk_'; a column that says `:index t', and each list of
columns `:indices' holds, under one that begins `tabularium_ix_'.  Each
name goes on with the table and the columns, joined by underscores.  A
key of one column, and a unique column, are indexed by the database
already, and are left out."
  (let* ((table (tabularium-schema-table plist))
         (fks (tabularium-core--foreign-key-index-columns plist))
         (keys (cl-remove-if-not (lambda (c) (plist-get c :pk))
                                 (plist-get plist :columns)))
         (indices '())
         (add (lambda (prefix columns)
                (let ((name (format "%s%s_%s" prefix table
                                    (string-join columns "_"))))
                  (unless (assoc name indices)
                    (push (cons name columns) indices))))))
    (dolist (group fks)
      (funcall add "tabularium_fk_" group))
    (dolist (column (plist-get plist :columns))
      (let ((name (symbol-name (plist-get column :name))))
        (when (and (plist-get column :index)
                   (not (tabularium--computed-column-p column))
                   (not (plist-get column :unique))
                   (not (and (null (cdr keys)) (eq (car keys) column)))
                   (not (member (list name) fks)))
          (funcall add "tabularium_ix_" (list name)))))
    (dolist (columns (plist-get plist :indices))
      (funcall add "tabularium_ix_"
               (mapcar #'symbol-name (tabularium--as-list columns))))
    (nreverse indices)))

(defun tabularium--ensure-indices ()
  "Give every table of the current database the indices its schema declares.
SQLite indexes a key and a unique column, and not the child key that
refers to a parent, nor a column rows are looked up by.  Without an
index, each deletion of a parent row, each cascade, each count of
children, and each lookup by such a column reads the whole table.  The
indices are those of `tabularium-core--declared-indices'; an index
Tabularium named that the schema no longer declares is dropped, and no
other index is touched.

The indices are brought up to date once a session for each table and
declaration, and only where the table may be written: a table declared
read-only is left as it is.  A file that refuses the change is reported
in one message, since an index changes how fast a table is read, never
what is read from it."
  (let ((file (ignore-errors (tabularium--database-file)))
        (failed '())
        (why nil))
    (when file
      (dolist (name (ignore-errors (tabularium-sibling-tables t)))
        (let* ((plist (tabularium--get-schema name))
               (table (and plist
                           (not (plist-get plist :join))
                           (not (plist-get plist :pivot))
                           (tabularium-schema-table plist)))
               (wanted (and table (tabularium-core--declared-indices plist)))
               (key (list file table (mapcar #'car wanted))))
          (when (and table
                     (not (gethash key tabularium--indexed-tables))
                     (not (ignore-errors (tabularium-schema-read-only-p plist)))
                     (tabularium-db-table-exists-p tabularium--db table))
            (let ((result (tabularium-core--reconcile-indices table wanted)))
              ;; A refusal is remembered as well, so that a file that
              ;; cannot be written is reported once, not at every command.
              (unless (eq result 'pending)
                (puthash key t tabularium--indexed-tables))
              (when (stringp result)
                (push (tabularium-table-label name) failed)
                (setq why result))))))
      (when failed
        (message "Indices of %s not brought up to date: %s"
                 (tabularium--and-list
                  (mapcar (lambda (label) (format-message "`%s'" label))
                          (nreverse failed)))
                 why)))))

(defun tabularium-core--reconcile-indices (table wanted)
  "Make the indices WANTED of TABLE it lacks, and drop Tabularium's others.
WANTED is as `tabularium-core--declared-indices' returns it.  An index
naming a column the table does not hold yet is passed over, and made
once the column is there.  Return nil when the indices are as WANTED,
`pending' when one was passed over, or the message of the error that
stopped the change."
  (condition-case err
      (let* ((have (tabularium-db-index-names tabularium--db table))
             (columns (mapcar (lambda (c) (format "%s" (plist-get c :name)))
                              (tabularium-db-table-columns tabularium--db table)))
             (result nil))
        (dolist (index wanted)
          (cond
           ((member (car index) have))
           ((cl-set-difference (cdr index) columns :test #'equal)
            (setq result 'pending))
           (t (tabularium-db-create-index tabularium--db table
                                          (cdr index) (car index)))))
        (dolist (name have)
          (when (and (cl-some (lambda (prefix) (string-prefix-p prefix name))
                              tabularium-core--index-prefixes)
                     (not (assoc name wanted)))
            (tabularium-db-drop-index tabularium--db name)))
        result)
    ;; SQLite's own words, as `attempt to write a readonly database',
    ;; without the name of the condition before them.
    (error (if (stringp (car-safe (cdr err)))
               (cadr err)
             (error-message-string err)))))

(defun tabularium-core--unreconciled-here ()
  "Return the tables of the open database declared since it last saw them.
By name, and only tables with relations of their own that may be
written to: a join or a pivot is a view, built again from its spec on
every connect, and a database declared read-only is left as it is."
  (when tabularium--unreconciled-schemata
    (let ((file (ignore-errors (tabularium--database-file))))
      (when file
        (let ((here (file-truename file))
              ;; Several tables name one file, so each spelling of it
              ;; is resolved once.
              (resolved (make-hash-table :test 'equal)))
          (cl-remove-if-not
           (lambda (n)
             (let* ((p (cdr (assoc n tabularium-schemata)))
                    (f (plist-get p :file)))
               (and f
                    (not (or (plist-get p :join) (plist-get p :pivot)
                             (plist-get p :read-only)))
                    (equal (with-memoization (gethash f resolved)
                             (file-truename (expand-file-name f)))
                           here))))
           tabularium--unreconciled-schemata))))))

;;; *** 3.4.2 Renamed Tables

(defun tabularium--relation-columns (relation)
  "Return the names of RELATION's columns in the open database, downcased.
Downcased because SQLite compares column names regardless of case, so
a schema that only recases a name declares no new column."
  (mapcar (lambda (c) (downcase (symbol-name (plist-get c :name))))
          (ignore-errors (tabularium-db-table-columns tabularium--db relation))))

(defun tabularium--stored-names (plist &optional keys-only)
  "Return the names of PLIST's stored columns, downcased.
With KEYS-ONLY, the names of its key columns only."
  (mapcar (lambda (c) (downcase (symbol-name (plist-get c :name))))
          (cl-remove-if (lambda (c)
                          (or (tabularium--computed-column-p c)
                              (and keys-only (not (plist-get c :pk)))))
                        (plist-get plist :columns))))

(defun tabularium-core--reconcile-renamed-tables ()
  "Offer as renames the tables a schema file has renamed.

A table renamed in the schema file by hand is declared under a name
the database does not have, while its rows are in a table the file no
longer declares.  Left alone, an empty table was created under the new
name and the full one was offered for deletion.  Each new name is
matched with the undeclared table that shares the most of its columns,
half of them at least and its key among them, and the rename is
offered.  One declined leaves both as they were, and the new table is
created empty."
  (let ((new (cl-remove-if
              (lambda (n)
                ;; A relation of the name, of either kind: a schema may
                ;; name a view someone wrote by hand.
                (ignore-errors
                  (tabularium-db-query
                   tabularium--db
                   "SELECT 1 FROM sqlite_master WHERE type IN ('table', 'view') AND name = ?"
                   (list (tabularium-schema-table n)))))
              (tabularium-core--unreconciled-here))))
    (when new
      (let* ((declared (mapcar #'tabularium-schema-table
                               (ignore-errors (tabularium-sibling-tables t))))
             (undeclared
              (cl-remove-if
               (lambda (rel)
                 (or (member rel declared)
                     (string-prefix-p "sqlite_" rel)
                     ;; Adopted below by a schema written before `:table',
                     ;; under its own name.
                     (equal rel tabularium-table-name)
                     ;; What a failed rebuild left behind is no table
                     ;; anyone renamed.
                     (string-suffix-p "_tabularium_rebuild" rel)))
               (mapcar #'car
                       (ignore-errors
                         (tabularium-db-query
                          tabularium--db
                          "SELECT name FROM sqlite_master WHERE type = 'table'")))))
             (matches '()))
        (dolist (n new)
          (let* ((plist (cdr (assoc n tabularium-schemata)))
                 (wanted (tabularium--stored-names plist))
                 (keys (tabularium--stored-names plist t)))
            (dolist (rel undeclared)
              (let* ((have (tabularium--relation-columns rel))
                     (shared (length (cl-intersection have wanted :test #'equal)))
                     (score (/ (float shared)
                               (max 1 (length (cl-union have wanted :test #'equal))))))
                (when (and (>= score 0.5)
                           (cl-subsetp keys have :test #'equal))
                  (push (list score n rel) matches))))))
        (let ((names-taken '())
              (tables-taken '()))
          (dolist (m (sort matches (lambda (a b) (> (car a) (car b)))))
            (pcase-let ((`(,_ ,n ,rel) m))
              (unless (or (member n names-taken) (member rel tables-taken))
                (push n names-taken)
                (push rel tables-taken)
                (let ((target (tabularium-schema-table n))
                      (rows (or (ignore-errors
                                  (tabularium-db-query-scalar
                                   tabularium--db
                                   (format "SELECT COUNT(*) FROM %s"
                                           (tabularium-db-sql-name rel))))
                                0)))
                  (when (y-or-n-p
                         (tabularium--prompt
                          "`%s' is not in the database, and `%s' (%d row%s) is no longer declared.  Rename `%s' to `%s'? "
                          target rel rows (if (= rows 1) "" "s") rel target))
                    (condition-case err
                        (progn
                          (tabularium-db-execute
                           tabularium--db
                           (format "ALTER TABLE %s RENAME TO %s"
                                   (tabularium-db-sql-name rel)
                                   (tabularium-db-sql-name target)))
                          (push (cons rel n) tabularium--renamed-relations)
                          (tabularium--follow-renamed-key rel n)
                          (message "Renamed `%s' to `%s'" rel target))
                      (error
                       (message "`%s' was not renamed: %s"
                                rel (error-message-string err))))))))))))))

;;; *** 3.4.3 Choices

(defvar tabularium--choices-kept nil
  "Values a table holds beyond its choices, which its check admits as well.
An alist of a column name, a symbol, and the values of that column
that its choices no longer include.  Bound by
`tabularium--rebuild-relation' over the creation of the new table: held
to the choices alone, it would refuse the rows it is rebuilt to carry
over, and a choice renamed in the schema could then be changed in
neither the rows nor the table.")

(defun tabularium--declared-choices (column)
  "Return the choices COLUMN declares, or nil."
  (plist-get column :choice))

(defun tabularium--choice-check (column)
  "Return the SQL check holding COLUMN to its choices, or nil.
For a `choice' column whose choices are declared: one of them, or
empty, or a value `tabularium--choices-kept' keeps for it."
  (let ((choices (tabularium--declared-choices column)))
    (when (and (eq (plist-get column :type) 'choice) choices)
      (format "%s IN (%s, '')"
              (tabularium-db-sql-name (plist-get column :name))
              (mapconcat #'tabularium-db-sql-quote
                         (append choices
                                 (cl-remove-if
                                  (lambda (v) (member (format "%s" v)
                                                      (mapcar (lambda (c) (format "%s" c))
                                                              choices)))
                                  (alist-get (plist-get column :name)
                                             tabularium--choices-kept)))
                         ", ")))))

(defun tabularium-core--checked-choices (sql column)
  "Return the values to which table definition SQL limits COLUMN, as strings.
SQL is a `CREATE TABLE' statement as SQLite keeps it, and the check is
the one `tabularium--choice-check' writes, renamed with its column if
the column was renamed.  Return t when SQL holds COLUMN to no such
check."
  (with-temp-buffer
    (insert sql)
    (goto-char (point-min))
    (let ((case-fold-search t))
      (if (not (re-search-forward
                (format "CHECK (\\(?:%s\\|%s\\) IN ("
                        (regexp-quote (tabularium-db-sql-name column))
                        (regexp-quote column))
                nil t))
          t
        (let ((values '()))
          (while (looking-at
                  "\\(?:'\\(\\(?:[^']\\|''\\)*\\)'\\|\\([-+.0-9eE]+\\)\\)\\(?:, \\)?")
            (push (if (match-beginning 1)
                      (string-replace "''" "'" (match-string 1))
                    (match-string 2))
                  values)
            (goto-char (match-end 0)))
          (nreverse values))))))

(defun tabularium--stale-choice-columns (name)
  "Return the columns of table NAME held to fewer values than they allow.
Each is a column whose check in the database refuses a value its
schema allows: a choice added to it since the table was made, or any
value at all of a column that is no longer a `choice' column.  SQLite
keeps a check from `CREATE TABLE' on, so the schema can change and the
table refuse every new choice the form offers.  SQLite only; nil for a
table not yet made."
  (let* ((plist (tabularium--get-schema name))
         (table (and plist (tabularium-schema-table name)))
         (sql (and table
                   (object-of-class-p tabularium--db 'tabularium-db-sqlite)
                   (ignore-errors
                     (caar (tabularium-db-query
                            tabularium--db
                            "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = ?"
                            (list table)))))))
    (when (stringp sql)
      (cl-remove-if-not
       (lambda (column)
         (let ((held (tabularium-core--checked-choices
                      sql (symbol-name (plist-get column :name)))))
           (and (listp held)
                (or (not (tabularium--choice-check column))
                    (cl-some (lambda (c) (not (member (format "%s" c) held)))
                             (tabularium--declared-choices column))))))
       (cl-remove-if #'tabularium--computed-column-p
                     (plist-get plist :columns))))))

;;; *** 3.4.4 Declared Columns

(defun tabularium-core--add-column-statement (plist relation column)
  "Return the statement adding COLUMN of schema PLIST to RELATION.
With what `ALTER TABLE' can add: the type, the check a `choice'
column's values are held to, and a foreign key to one parent column.  Not a
default, which SQLite refuses beside a foreign key; the rows already there
are given it by `tabularium-core--fill-new-column'."
  (let ((check (tabularium--choice-check column))
        (ref (unless (ignore-errors (tabularium-core--composite-fk column plist))
               (tabularium-core--references-spec column))))
    (format "ALTER TABLE %s ADD COLUMN %s %s%s%s"
            (tabularium-db-sql-name relation)
            (tabularium-db-sql-name (plist-get column :name))
            (tabularium-db-sql-type tabularium--db (plist-get column :type))
            (if check (format " CHECK (%s)" check) "")
            (if ref (tabularium--references-clause ref) ""))))

(defun tabularium-core--fill-new-column (relation column)
  "Write COLUMN's literal default into the rows of RELATION without a value.
As adding a column from the view does.  A default that is computed,
such as `today', is the form's to work out for a new row, and is not
written into rows entered before the column existed."
  (let ((default (plist-get column :default))
        (name (symbol-name (plist-get column :name))))
    (when (or (numberp default)
              (and (stringp default) (not (string-empty-p default))))
      (condition-case err
          (tabularium-db-execute
           tabularium--db
           (format "UPDATE %s SET %s = %s WHERE %s IS NULL"
                   (tabularium-db-sql-name relation) (tabularium-db-sql-name name)
                   (tabularium-db-sql-quote default) (tabularium-db-sql-name name)))
        (error (message "`%s': %s" name (error-message-string err)))))))

(defun tabularium-core--column-series (names)
  "Return the column NAMES quoted as a series, or their count past three."
  (if (> (length names) 3)
      (format "%d columns" (length names))
    (tabularium--and-list
     (mapcar (lambda (n) (format-message "`%s'" n)) names))))

(defun tabularium-core--add-declared-columns (name)
  "Bring the columns of table NAME to those its schema declares.

A column renamed in the schema file by hand is declared under a name
the table lacks, beside the column it was, which the file no longer
declares.  When a table lacks as many declared columns as it has
undeclared ones, they are paired in order and each rename is offered.
Every other declared column it lacks is added as
`tabularium-core--add-column-statement' renders it, with its literal default
written into the rows already there.  A key column cannot be added that
way, and is reported for `tabularium-table-rebuild', which can add it.
A column the schema no longer declares is left as it is, with its
data.  Return a description of the columns added, or nil."
  (let* ((plist (cdr (assoc name tabularium-schemata)))
         (relation (and plist (tabularium-schema-table name))))
    (when (and relation (tabularium-db-table-exists-p tabularium--db relation))
      (let* ((present (mapcar (lambda (c) (symbol-name (plist-get c :name)))
                              (ignore-errors
                                (tabularium-db-table-columns tabularium--db relation))))
             (have (mapcar #'downcase present))
             (declared (tabularium--stored-names plist))
             (undeclared (cl-remove-if (lambda (p) (member (downcase p) declared))
                                       present))
             (missing (cl-remove-if
                       (lambda (c)
                         (or (tabularium--computed-column-p c)
                             (member (downcase (symbol-name (plist-get c :name)))
                                     have)))
                       (plist-get plist :columns)))
             (added '()))
        ;; Renames first, and only where the pairing is plain: as many
        ;; undeclared columns as missing ones, in order.  SQLite only,
        ;; since a server keeps columns of its own.
        (when (and undeclared
                   (= (length undeclared) (length missing))
                   (object-of-class-p tabularium--db 'tabularium-db-sqlite))
          (cl-loop for old in undeclared
                   for column in (copy-sequence missing)
                   for new = (symbol-name (plist-get column :name))
                   when (y-or-n-p
                         (tabularium--prompt
                          "`%s' lacks `%s', and has `%s', which is no longer declared.  Rename `%s' to `%s'? "
                          relation new old old new))
                   do (condition-case err
                          (progn
                            (tabularium-db-execute
                             tabularium--db
                             (format "ALTER TABLE %s RENAME COLUMN %s TO %s"
                                     (tabularium-db-sql-name relation)
                                     (tabularium-db-sql-name old)
                                     (tabularium-db-sql-name new)))
                            (setq missing (delq column missing))
                            (message "Renamed `%s' to `%s' in `%s'" old new relation))
                        (error (message "`%s' was not renamed: %s"
                                        old (error-message-string err))))))
        (dolist (column missing)
          (if (plist-get column :pk)
              (message "`%s' declares the key `%s', which the database lacks; `tabularium-table-rebuild' adds it"
                       relation (plist-get column :name))
            (tabularium-db-execute
             tabularium--db (tabularium-core--add-column-statement plist relation column))
            (tabularium-core--fill-new-column relation column)
            (push (symbol-name (plist-get column :name)) added)))
        (when added
          (format-message "%s to `%s'"
                          (tabularium-core--column-series (nreverse added))
                          relation))))))

(defun tabularium-core--reconcile-declared-columns ()
  "Add the columns the schema file declared and the tables lack.
For the tables of the open database declared since it last saw them.
Each is compared once: an error with one is reported, and the rest go
on.  A table that refuses choices its schema has gained since is
rebuilt to take them, by `tabularium--sync-choice-checks'; inside a
transaction, where a rebuild cannot run, it is compared again on the
next call."
  (let ((names (tabularium-core--unreconciled-here))
        (done '())
        (numbered '()))
    (when names
      (setq tabularium--unreconciled-schemata
            (cl-set-difference tabularium--unreconciled-schemata names
                               :test #'equal))
      (dolist (n names)
        (condition-case err
            (let ((what (tabularium-core--add-declared-columns n)))
              (when what (push what done)))
          (error (message "`%s': %s" n (error-message-string err))))
        ;; Rows without a place in a hand order, such as those a newly
        ;; declared order column found, are given one.
        (condition-case err
            (let ((filled (let ((tabularium--buffer-table n))
                            (tabularium--order-fill-blanks))))
              (when (> filled 0)
                (push (format-message "order values to %d row%s of `%s'"
                                      filled (if (= filled 1) "" "s")
                                      (tabularium-table-label n))
                      numbered)))
          (error (message "`%s': %s" n (error-message-string err))))
        (if tabularium--in-transaction
            (when (tabularium--stale-choice-columns n)
              (cl-pushnew n tabularium--unreconciled-schemata :test #'equal))
          (condition-case err
              (tabularium--sync-choice-checks n)
            (error (message "`%s': %s" n (error-message-string err))))))
      (when done
        (tabularium--invalidate-cache)
        (setq tabularium--columns-added
              (mapconcat #'identity (nreverse done) "; "))
        (message "Added %s" tabularium--columns-added))
      (when numbered
        (tabularium--invalidate-cache)
        (message "Gave %s" (mapconcat #'identity (nreverse numbered) "; "))))))

;;; *** 3.4.5 Primary Keys

(defun tabularium--primary-key-columns (&optional schema)
  "Return the columns that SCHEMA declares `:pk', in declaration order.
Several is a composite key: a pair such as patient_id and visit_date
identifies a row, and neither half does it alone."
  (cl-remove-if-not (lambda (f) (plist-get f :pk))
                    (if schema
                        (plist-get (if (stringp schema)
                                       (tabularium--get-schema schema)
                                     schema)
                                   :columns)
                      (tabularium--schema-columns))))

(defun tabularium--primary-column ()
  "Get the column a row is identified by.

With a composite key there is no such column---the key is a pair, and
neither half identifies a row.  Rather than teach undo, marks, sort,
foreign keys, and ninety other call sites to carry a tuple, the identifier
becomes SQLite's own `rowid', which every ordinary table already has
and which is exactly one column wide.  The declared key stays a real
constraint in the file; it is simply not what the buffer points at.

Signals when no column is marked `:pk' at all."
  (let ((keys (tabularium--primary-key-columns)))
    (cond
     ((null keys)
      (error "Schema has no :pk column.  Add :pk t to one column definition"))
     ((cdr keys) '(:name rowid :type integer :label "#" :width 5 :pk t))
     (t (car keys)))))

(defun tabularium--primary-key-name ()
  "Get the name of the primary key column."
  (plist-get (tabularium--primary-column) :name))

(defun tabularium--assigned-key-p (&optional schema)
  "Return non-nil when SCHEMA's rows are keyed by a number assigned to them.
SCHEMA is a schema name or plist, the current schema by default.  A key
of one integer column is assigned when a row is inserted, never changes
after, and is never given to another row: it is the row's identity, and
the foreign keys and exports that cite it stay true.  A key of text, or of
several columns, is part of the data and is entered with it."
  (let* ((plist (cond ((stringp schema) (tabularium--get-schema schema))
                      (schema schema)
                      (t (ignore-errors (tabularium--current-schema)))))
         (keys (and plist
                    (not (plist-get plist :join))
                    (not (plist-get plist :pivot))
                    (tabularium--primary-key-columns plist))))
    (and keys (null (cdr keys))
         (eq (plist-get (car keys) :type) 'integer))))

(defun tabularium--column-required-p (column)
  "Return non-nil when COLUMN of the open table cannot be left empty.
A column declared `:required', and a column of a key entered with its
row: a key of text, or one of several columns.  Such a key is the
row's data, and a row without it is named by no key, where an assigned
key is given by the database."
  (or (plist-get column :required)
      (and (plist-get column :pk)
           (not (tabularium--computed-column-p column))
           (not (tabularium--assigned-key-p)))))

(defun tabularium--read-row-id (prompt &optional default)
  "Read the id of a row with PROMPT, which ends in a colon, offering DEFAULT.
A number when rows are identified by one---an integer key, or the
`rowid' of a key of several columns---and otherwise the text typed, a
key of text, which `read-number' refused."
  (if (memq (plist-get (tabularium--primary-column) :type) '(integer number))
      (read-number prompt default)
    (let ((typed (string-trim
                  (read-string (format-prompt (string-remove-suffix
                                               ":" (string-trim-right prompt))
                                              default)
                               nil nil (and default (format "%s" default))))))
      (when (string-empty-p typed)
        (user-error "No row ID given"))
      typed)))

(defun tabularium--fixed-key-p (name)
  "Return non-nil when column NAME is the open table's assigned key.
Such a key does not change once the row has it."
  (and name
       (tabularium--assigned-key-p)
       (eq name (tabularium--primary-key-name))))

;;; *** 3.4.6 Foreign Keys

(defconst tabularium-fk-actions '(restrict cascade set-null no-action)
  "Referential actions a `:fk' may name.
`restrict' refuses to delete a parent that still has children, and is
the default because it is the one that cannot lose data.  `cascade'
deletes the children with it, `set-null' empties their child keys, and
`no-action' leaves the database to decide.")

(defun tabularium-column-fk (column)
  "Return the foreign key of COLUMN, which is its `:fk' plist, or nil.
The plist names the parent with `:schema', the column it points at
with `:column', the referential action with `:on-delete', and optionally a
`:display' column to annotate completion with."
  (plist-get column :fk))

(defun tabularium--fk-parent (fk)
  "Return the schema plist FK points at, or nil when it is not loaded.
A parent that has not been loaded is not an error: schema files load
in whatever order the registry reaches them, and a foreign key is resolved
when it is used rather than when it is declared."
  (and fk (ignore-errors (tabularium--get-schema (plist-get fk :schema)))))

(defun tabularium--fk-target (fk)
  "Return the parent column FK points at, as a symbol.
Defaults to the parent's primary key, which is what a foreign key almost
always means and saves naming it twice."
  (or (plist-get fk :column)
      (let ((parent (tabularium--fk-parent fk)))
        (when parent
          (let ((pk (cl-find-if (lambda (f) (plist-get f :pk))
                                (plist-get parent :columns))))
            (plist-get pk :name))))))

(defun tabularium--fk-column-pairs (fk column)
  "Return FK's (LOCAL . TARGET) column pairs, COLUMN its local one.

One pair for an ordinary foreign key, several for one over a composite key.
Callers that set or clear a foreign key have to touch every column of it:
nulling half a pair leaves a row that matches nothing and is not an
orphan either."
  (let ((cols (plist-get fk :columns))
        (targets (plist-get fk :target)))
    (if (and (consp cols) (consp targets)
             (= (length cols) (length targets)))
        (cl-mapcar #'cons cols targets)
      (list (cons column (tabularium--fk-target fk))))))

(defun tabularium--fk-scope (fk)
  "Return the scope of foreign key FK as (LOCAL . PARENT) pairs of column names.
Each element of `:scope' names a column on which the row and the parent
row it refers to must agree: a symbol for a column of that name in both,
or a cons of the row's column and the parent's.  A foreign key to a pathology
row scoped by `case_id' offers, and accepts, only the pathology rows of
the row's own case."
  (let ((scope (plist-get fk :scope)))
    (mapcar (lambda (e) (if (consp e) e (cons e e)))
            (if (and scope (symbolp scope)) (list scope) scope))))

(defun tabularium--parent-row-id (parent pairs row)
  "Return the id of the PARENT row that ROW refers to through PAIRS, or nil.

PAIRS is what `tabularium--fk-column-pairs' returns.  The parent row is
found by its own columns and named by its row id---its key, or `rowid'
for a key of several columns---since that is what a view goes to.  A
foreign key value is not a row id: going to one landed on the wrong row, or on
none, for any foreign key but an ordinary one to a primary key."
  (caar (tabularium-db-query
         tabularium--db
         (format "SELECT %s FROM %s WHERE %s LIMIT 1"
                 (tabularium-db-sql-name (tabularium--key-name-of parent))
                 (tabularium-db-sql-name (tabularium-schema-table parent))
                 (mapconcat (lambda (p) (format "%s = ?" (tabularium-db-sql-name (cdr p))))
                            pairs " AND "))
         (mapcar (lambda (p) (alist-get (car p) row)) pairs))))

(defun tabularium--fk-action (fk)
  "Return FK's delete action, `restrict' by default."
  (let ((a (plist-get fk :on-delete)))
    (if (memq a tabularium-fk-actions) a 'restrict)))

(defun tabularium-core--fk-update-action (fk)
  "Return FK's update action, or nil for SQLite's default.

No default of its own: a delete has to do *something* with the
children, so `restrict' is the safe answer there.  An update of a
parent key usually never happens, and declaring a policy for it
changes what the database does---so it is declared or it is not."
  (let ((a (plist-get fk :on-update)))
    (and (memq a tabularium-fk-actions) a)))

(defun tabularium-schema-fks (&optional schema)
  "Return the foreign keys SCHEMA declares, as (COLUMN . FK) pairs.
COLUMN is the name of the column holding the foreign key, a symbol,
and FK its `:fk' plist."
  (let ((plist (cond
                ((stringp schema) (tabularium--get-schema schema))
                (schema schema)
                (t (ignore-errors (tabularium--current-schema))))))
    (delq nil
          (mapcar (lambda (f)
                    (let ((fk (tabularium-column-fk f)))
                      (when fk (cons (plist-get f :name) fk))))
                  (and plist (plist-get plist :columns))))))

(defun tabularium-child-tables (name)
  "Return the tables whose foreign keys point *to* the table NAME.
Each is (TABLE COLUMN . FK): the internal name of the child table,
the column holding the foreign key, and the foreign key's `:fk' plist.

Computed by walking every loaded schema rather than by an index, so a
schema loaded after this one is found without anything being
rebuilt---and a stale index cannot claim a child table that no longer
exists.  The walk is over schemata, not rows, so it is cheap."
  (let (out)
    (dolist (row tabularium-schemata)
      (dolist (pair (tabularium-schema-fks (cdr row)))
        (when (equal (plist-get (cdr pair) :schema) name)
          (push (cons (car row) pair) out))))
    (nreverse out)))

(defun tabularium-core--references-spec (column)
  "Return the REFERENCES description for COLUMN, or nil.
A plist of (:table :column :on-delete :on-update) for the backend.
Nil when the column declares no foreign key, or when the parent it names is
not loaded---an unresolvable foreign key is left out of the DDL rather than
failing the table creation, since the parent may simply not have been
opened yet."
  (let* ((fk (tabularium-column-fk column))
         (parent (and fk (tabularium--fk-parent fk)))
         (target (and parent (tabularium--fk-target fk))))
    (when (and parent target)
      (list :table (tabularium-schema-table parent)
            :column (symbol-name target)
            :on-delete (tabularium--fk-action fk)
            :on-update (tabularium-core--fk-update-action fk)))))

(defun tabularium--check-composite-fk (plist cols parent target)
  "Signal unless a foreign key of PLIST over COLS to PARENT's TARGET is met.

Three things have to be true and none of them is checked by anything
else: this schema has every column in COLS, PARENT has every column in
TARGET, and TARGET is PARENT's primary key.  SQLite requires the last
because a foreign key must point at something unique, and says so only
as `foreign key mismatch', which names neither column."
  (let* ((mine (mapcar (lambda (c) (plist-get c :name))
                       (plist-get plist :columns)))
         (theirs (mapcar (lambda (c) (plist-get c :name))
                         (plist-get parent :columns)))
         (their-key (mapcar (lambda (c) (plist-get c :name))
                            (cl-remove-if-not (lambda (c) (plist-get c :pk))
                                              (plist-get parent :columns))))
         (missing-here (cl-remove-if (lambda (c) (memq c mine)) cols))
         (missing-there (cl-remove-if (lambda (c) (memq c theirs)) target)))
    (when missing-here
      (user-error "`%s' has no column %s, which its `:fk' names"
                  (tabularium-table-label
                   (or (car (rassq plist tabularium-schemata)) "this table"))
                  (mapconcat (lambda (c)
                               (format-message "`%s'" c))
                             missing-here " or ")))
    (when missing-there
      (user-error "`%s' has no column %s, which the `:fk' points at"
                  (tabularium-table-label
                   (or (car (rassq parent tabularium-schemata)) "the parent"))
                  (mapconcat (lambda (c)
                               (format-message "`%s'" c))
                             missing-there " or ")))
    (unless (equal (sort (mapcar #'symbol-name target) #'string<)
                   (sort (mapcar #'symbol-name their-key) #'string<))
      (user-error
       "A `:fk' must point at the whole primary key of `%s', which is %s"
       (tabularium-table-label
        (or (car (rassq parent tabularium-schemata)) "the parent"))
       (if their-key
           (mapconcat (lambda (c)
                        (format-message "`%s'" c))
                      their-key ", ")
         "not declared")))))

(defun tabularium-core--composite-fk (column &optional owner)
  "Return COLUMN's multi-column foreign key in schema OWNER, or nil.

Declared by naming several columns on one of them:

  (:name patient_id :fk (:schema \"visits\"
                       :columns (patient_id visit_date)
                       :target  (patient_id visit_date)))

The parent has to be keyed on the same pair for SQLite to accept it,
which is the whole reason a composite key needs saying at all."
  (let* ((fk (tabularium-column-fk column))
         (cols (and fk (plist-get fk :columns)))
         (target (and fk (plist-get fk :target)))
         (parent (and cols target (tabularium--fk-parent fk)))
         ;; The schema the column belongs to, which is not always
         ;; the one open: a rebuild builds a table from a plist it was
         ;; handed.
         (plist (or owner (ignore-errors (tabularium--current-schema)))))
    (when (and parent (consp cols) (consp target)
               (= (length cols) (length target))
               (> (length cols) 1))
      ;; Both sides have to name columns that exist, and the parent's
      ;; have to be its key.  Checked here, since SQLite checks late
      ;; and vaguely.
      (tabularium--check-composite-fk plist cols parent target)
      (list :table (tabularium-schema-table parent)
            :columns cols
            :target target
            :on-delete (tabularium--fk-action fk)
            :on-update (tabularium-core--fk-update-action fk)))))

;;; *** 3.4.7 Creating Tables

(defun tabularium--create-table-named (plist table)
  "Create TABLE from PLIST's columns, whatever relation PLIST names.
A rebuild builds the new table under a temporary name before swapping
it in, so the name cannot come from the schema."
  (let* ((columns (cl-remove-if #'tabularium--computed-column-p
                                (plist-get plist :columns)))
         (primary (cl-find-if (lambda (f) (plist-get f :pk)) columns))
         (primary-name (plist-get primary :name))
         (composite (> (length (cl-remove-if-not
                                (lambda (f) (plist-get f :pk)) columns))
                       1))
         (defs (mapcar (lambda (f)
                         (list :name (plist-get f :name)
                               :sql-type (tabularium-db-sql-type
                                          tabularium--db (plist-get f :type))
                               :pk (if composite
                                       (and (plist-get f :pk) t)
                                     (eq (plist-get f :name) primary-name))
                               ;; `:in-key' says the column belongs to
                               ;; a key of several, which the backend
                               ;; renders as a table constraint.
                               :in-key (and composite (plist-get f :pk) t)
                               :required (plist-get f :required)
                               :unique (plist-get f :unique)
                               ;; A `choice' column is checked in the
                               ;; file too, not only at entry.
                               :check (tabularium--choice-check f)
                               :references (unless (tabularium-core--composite-fk f plist)
                                             (tabularium-core--references-spec f))
                               :composite-ref (tabularium-core--composite-fk f plist)))
                       columns)))
    (tabularium-db-create-table tabularium--db table defs)))

(defun tabularium-core--create-table-for (schema)
  "Create SCHEMA's table using its own column list."
  (tabularium--create-table-named schema (tabularium-schema-table schema)))

(defun tabularium-core--create-table ()
  "Create the open schema's table if it does not exist.
The one builder of tables, so every key is declared as the schema
declares it, a key of several columns included."
  (tabularium-core--create-table-for (tabularium--current-schema)))

;;; ** 3.5 Faces of Text

(defface tabularium-marked
  '((((class color) (background dark))
     :background "#3a3a00" :foreground "#ffcc00" :weight bold :extend t)
    (((class color) (background light))
     :background "#ffffcc" :foreground "#8b6914" :weight bold :extend t)
    (t :weight bold :extend t))
  "Face for marked rows in Tabularium view."
  :group 'tabularium-faces)

(defface tabularium-fk-arrow-backward
  '((((class color) (min-colors 88) (background dark))
     :foreground "#87afff" :weight bold)
    (((class color) (min-colors 88) (background light))
     :foreground "#0000af" :weight bold)
    (t :inherit link :weight bold))
  "Face for the ← arrow in the table list, on an incoming foreign key.
A different hue from the outgoing arrow: the two directions are the
thing being read, so they should not be the same color."
  :group 'tabularium-faces)

(defface tabularium-fk-arrow-forward
  '((((class color) (min-colors 88) (background dark))
     :foreground "#ffaf5f" :weight bold)
    (((class color) (min-colors 88) (background light))
     :foreground "#af5f00" :weight bold)
    (t :inherit warning :weight bold))
  "Face for the → arrow in the table list, on an outgoing foreign key.
As bright as the `+' indicator and a different hue, so a row's foreign keys
read at a glance without competing with the marker for which table is
active."
  :group 'tabularium-faces)

(defface tabularium-open-indicator
  '((((class color) (min-colors 88) (background dark))
     :foreground "#7fffd4" :weight bold)
    (((class color) (min-colors 88) (background light))
     :foreground "#00875f" :weight bold)
    (t :inherit success :weight bold))
  "Face for the `+' indicator on the open database in the registry."
  :group 'tabularium-faces)

(defface tabularium-query-replace
  '((t :inherit isearch))
  "Face for the matches of a query replacement."
  :group 'tabularium-faces)

(defun tabularium-core--face-list-p (value)
  "Return non-nil when VALUE, a `face' property's value, is a list of faces.
A face name is not one, and neither is an anonymous face, which is a
property list of attributes or a pair such as (foreground-color . COLOR)."
  (and (consp value)
       (not (keywordp (car value)))
       (not (memq (car value) '(foreground-color background-color)))))

(defun tabularium-core--face-with (value face)
  "Return VALUE, the value of a `face' property, with FACE appended.
The value returned is a new list.  VALUE is often a list that several
cells share, or the face of a highlight rule itself, and it is not
modified."
  (cond ((null value) face)
        ((tabularium-core--face-list-p value) (append value (list face)))
        (t (list value face))))

(defun tabularium--face-without (value face)
  "Return VALUE, the value of a `face' property, with FACE removed.
FACE is recognized by identity, as `tabularium-core--face-with' appended it."
  (cond ((eq value face) nil)
        ((and (tabularium-core--face-list-p value) (memq face value))
         (let ((rest (remq face value)))
           (if (cdr rest) rest (car rest))))
        (t value)))

(defun tabularium--map-face-runs (start end function)
  "Pass the `face' property of each run between START and END through FUNCTION.
A run is a stretch of text over which the property does not change.
FUNCTION receives its value and returns the value that replaces it."
  (let ((pos start))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'face nil end)))
        (put-text-property pos next 'face
                           (funcall function (get-text-property pos 'face)))
        (setq pos next)))))

(defun tabularium--append-face (start end face)
  "Append FACE to the `face' property of the text between START and END.
The faces the text already has take precedence over FACE.  This is what
`add-face-text-property' does when it appends, save that the lists the
text already holds are left as they are: in a buffer that function
extends such a list in place, and a list that cells share, or that
belongs to a highlight rule, would then carry FACE wherever else it is
used."
  (tabularium--map-face-runs
   start end (lambda (value) (tabularium-core--face-with value face))))

;;; ** 3.6 Kept Buffers

(defvar-local tabularium-core--kept-name nil
  "The name a buffer kept by the package was made with, or nil.
Set when the buffer is made, and kept when a mode is enabled in it, so
that the buffer is found by it, whatever name the buffer bears.")
(put 'tabularium-core--kept-name 'permanent-local t)

(defun tabularium--kept-buffer (name mode &optional create)
  "Return the package's buffer in MODE that was made as NAME.
The package keeps one buffer of each such kind.  It is found by its
mode and by the name it was made with, not by the name it bears, so
that one the user renamed is still the one, and one of the user's that
bears NAME is never taken for it.  One made but not yet put in MODE, as
when its first drawing failed, is found as well.  Without one, return
nil, or with CREATE a new buffer named NAME, numbered as
`generate-new-buffer' numbers one whose name is in use, which the
caller puts in MODE."
  (or (cl-find-if
       (lambda (buffer)
         (and (equal (buffer-local-value 'tabularium-core--kept-name buffer) name)
              (memq (buffer-local-value 'major-mode buffer)
                    (list mode 'fundamental-mode))))
       (buffer-list))
      (and create
           (let ((buffer (generate-new-buffer name)))
             (with-current-buffer buffer
               (setq tabularium-core--kept-name name))
             buffer))))

;;; * 4 Provide

(provide 'tabularium-core)

;;; tabularium-core.el ends here
