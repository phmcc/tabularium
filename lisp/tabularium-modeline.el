;;; tabularium-modeline.el --- Mode-line indicator for Tabularium  -*- lexical-binding: t; -*-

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

;; This module adds to the mode line a segment that names the database
;; and the table in use.  It serves the standard mode line and the
;; packages doom-modeline, powerline, spaceline, mood-line,
;; simple-modeline, awesome-tray, and telephone-line.
;;
;; Nothing in Tabularium requires this module; it is loaded by requiring
;; it, or by `tabularium-modeline-mode' or `tabularium-modeline-setup',
;; which `tabularium' autoloads.  The mode-line packages it serves are
;; installed separately.
;;
;; The standard mode line:
;;
;;   (require 'tabularium-modeline)
;;   (tabularium-modeline-mode 1)
;;
;; doom-modeline, powerline, and spaceline.  The package is loaded, the
;; segment is defined for it, and the segment is then added to the
;; format of that package under the name given here:
;;
;;   (tabularium-modeline-setup 'doom-modeline) ; the segment `tabularium'
;;   (tabularium-modeline-setup 'powerline)     ; `tabularium-modeline-powerline-segment'
;;   (tabularium-modeline-setup 'spaceline)     ; the segment `tabularium'
;;
;; mood-line, simple-modeline, and awesome-tray:
;;
;;   ;; mood-line: add (tabularium-modeline-mood-line-segment) to the format.
;;   ;; simple-modeline: add `tabularium-modeline-simple-modeline-segment'
;;   ;; to `simple-modeline-segments'.
;;   (tabularium-modeline-setup 'awesome-tray)
;;   ;; Then add "tabularium" to `awesome-tray-active-modules'.
;;
;; telephone-line requires its segments to be defined before its layout
;; is set, so the segment is defined within the configuration of that
;; package:
;;
;;   (telephone-line-defsegment telephone-line-tabularium-segment ()
;;     (when (fboundp 'tabularium-modeline-string)
;;       (tabularium-modeline-string)))
;;
;; In every case the segment is shown only while `tabularium-modeline-mode'
;; is enabled.  The options of the group `tabularium-modeline' govern its
;; form:
;;
;;   (setq tabularium-modeline-format 'full)     ; `full', `minimal', or `icon-only'
;;   (setq tabularium-modeline-show-table t)     ; name the table as well
;;   (setq tabularium-modeline-use-icon t)       ; an icon in place of the backend
;;   (setq tabularium-modeline-icon "T")         ; the icon, as a string
;;   (setq tabularium-modeline-contextual t)     ; only in Tabularium buffers

;;; Code:

;;; * 0 Prerequisites

(require 'tabularium)

;; Defined by `define-minor-mode' further down, and read before that.
(defvar tabularium-modeline-mode)

;; Of the optional mode-line packages.  Their macros are not named here:
;; a form that uses one is quoted and evaluated once the package is
;; loaded; see `tabularium-modeline--doom-setup'.
(defvar awesome-tray-module-alist)
(declare-function doom-modeline-icon "doom-modeline-core" (icon-set icon-name &rest args))
(declare-function doom-modeline-spc "doom-modeline-core" nil)

;;; * 1 Customization

(defgroup tabularium-modeline nil
  "The mode-line indicator of Tabularium."
  :group 'tabularium
  :prefix "tabularium-modeline-")

(defcustom tabularium-modeline-use-icon nil
  "Whether to use an icon in the modeline segment.
When non-nil, displays an icon (from `tabularium-modeline-icon' or a
Nerd Font glyph if available).  When nil, displays the backend name."
  :type 'boolean
  :group 'tabularium-modeline)

(defcustom tabularium-modeline-icon nil
  "Icon string for the modeline when `tabularium-modeline-use-icon' is t.
Set to any string, e.g. a Nerd Font glyph or a short label like
\"T\" or \"DB\"."
  :type '(choice (string :tag "Icon string")
                 (const :tag "None" nil))
  :group 'tabularium-modeline)

(defcustom tabularium-modeline-nerd-font-icon nil
  "Nerd Font icon to use when nerd-icons is available.
For example, the nf-fa-database glyph.  Set to nil to use
`tabularium-modeline-icon' instead."
  :type '(choice string (const nil))
  :group 'tabularium-modeline)

(defcustom tabularium-modeline-show-table t
  "Whether the segment names the current table after the database.
When non-nil, the segment reads `Database:Table'.  The table is left
out when it bears the label of its database, as the one table of a
database ordinarily does.  When nil, the segment names the database
alone."
  :type 'boolean
  :group 'tabularium-modeline)

(defcustom tabularium-modeline-format 'full
  "Format of the modeline segment.
- `full': the backend or the icon, then the database and its table.
- `minimal': the database and its table alone.
- `icon-only': the icon alone, or the names when no icon is set."
  :type '(choice (const :tag "Full: [Backend | Database:Table]" full)
                 (const :tag "Minimal: [Database:Table]" minimal)
                 (const :tag "Icon only" icon-only))
  :group 'tabularium-modeline)

(defcustom tabularium-modeline-contextual nil
  "Whether the segment is shown only in the buffers of Tabularium.
When nil, it is shown in every buffer while a database is open."
  :type 'boolean
  :group 'tabularium-modeline)

;;; * 2 Faces

(defface tabularium-modeline-database
  '((t (:inherit font-lock-constant-face :weight bold)))
  "Face for the name of the database in the modeline."
  :group 'tabularium-faces)

(defface tabularium-modeline-table
  '((t (:inherit font-lock-type-face)))
  "Face for the name of the table in the modeline."
  :group 'tabularium-faces)

(defface tabularium-modeline-backend
  '((t (:inherit font-lock-keyword-face)))
  "Face for the icon, or the name of the backend, in the modeline."
  :group 'tabularium-faces)

(defface tabularium-modeline-bracket
  '((t (:inherit shadow)))
  "Face for the brackets and separators of the modeline segment."
  :group 'tabularium-faces)

;;; * 3 Text of the Indicator

(defun tabularium-modeline--backend-name ()
  "Return the name of the backend in use, such as \"SQLite\", or nil."
  (when tabularium--db
    (ignore-errors (tabularium-db-backend-name tabularium--db))))

(defun tabularium-modeline--icon ()
  "Return the icon string for the modeline, or nil if none configured.
Prefers `tabularium-modeline-nerd-font-icon' when a Nerd Font package is
loaded, then falls back to `tabularium-modeline-icon'."
  (cond
   ((and tabularium-modeline-nerd-font-icon
         (or (featurep 'nerd-icons)
             (featurep 'all-the-icons-nerd-fonts)))
    (propertize tabularium-modeline-nerd-font-icon
                'face 'tabularium-modeline-backend))
   (tabularium-modeline-icon
    (propertize tabularium-modeline-icon
                'face 'tabularium-modeline-backend))))

(defun tabularium-modeline--in-context-p ()
  "Return non-nil when the segment should be shown in this context."
  (or (not tabularium-modeline-contextual)
      (derived-mode-p 'tabularium-view-mode)
      (derived-mode-p 'tabularium-form-mode)))

(defun tabularium-modeline--active-p ()
  "Return non-nil when the segment is to be shown in the current buffer.
`tabularium-modeline-mode' must be enabled, a table must be in use, and
the buffer must be one that `tabularium-modeline-contextual' admits."
  (and tabularium-modeline-mode
       (tabularium--current-table)
       (tabularium-modeline--in-context-p)))

(defvar tabularium-modeline--label-memo nil
  "The label of a database as last worked out, or nil.
Of the form (TABLE LABELS . LABEL): the table asked about, the value
that `tabularium-database-labels' then had, and the label found.  The
mode line is drawn far more often than a label changes, and finding a
label compares file names on disk.")

(defun tabularium-modeline--database-label (table)
  "Return the label of the database of TABLE.
The label is worked out once for a table, and again when
`tabularium-database-labels' changes."
  (let ((memo tabularium-modeline--label-memo))
    (if (and memo
             (equal (car memo) table)
             (eq (cadr memo) tabularium-database-labels))
        (cddr memo)
      (let ((label (or (ignore-errors (tabularium--database-label-of table))
                       table)))
        (setq tabularium-modeline--label-memo
              (cons table (cons tabularium-database-labels label)))
        label))))

(defun tabularium-modeline--names ()
  "Return the names in the segment, as (DATABASE . TABLE), or nil.
DATABASE is the label of the database in use.  TABLE is the label of
the current table; it is nil when `tabularium-modeline-show-table' is
nil, and when the table bears the label of its database."
  (when-let* ((table (tabularium--current-table)))
    (let ((database (tabularium-modeline--database-label table))
          (label (tabularium-table-label table)))
      (cons database
            (and tabularium-modeline-show-table
                 label
                 (not (equal label database))
                 label)))))

(defun tabularium-modeline--plain-names (names)
  "Return NAMES, a pair (DATABASE . TABLE), as plain text."
  (if (cdr names)
      (format "%s:%s" (car names) (cdr names))
    (car names)))

(defun tabularium-modeline--faced-names (names)
  "Return NAMES, a pair (DATABASE . TABLE), in the faces of the segment."
  (concat (propertize (car names) 'face 'tabularium-modeline-database)
          (when (cdr names)
            (concat (propertize ":" 'face 'tabularium-modeline-bracket)
                    (propertize (cdr names) 'face 'tabularium-modeline-table)))))

(defun tabularium-modeline-string ()
  "Return the modeline segment as a string.
Return nil when the segment is not to be shown; see
`tabularium-modeline--active-p'.  The form of the segment follows
`tabularium-modeline-format'."
  (when-let* (((tabularium-modeline--active-p))
              (names (tabularium-modeline--names)))
    (let ((name (tabularium-modeline--faced-names names))
          (help (format "Tabularium: %s" (tabularium-modeline--plain-names names))))
      (pcase tabularium-modeline-format
        ('icon-only
         ;; With no icon configured, the names stand in for it.
         (propertize (or (tabularium-modeline--icon) name) 'help-echo help))
        ('minimal
         (concat
          (propertize "[" 'face 'tabularium-modeline-bracket)
          name
          (propertize "]" 'face 'tabularium-modeline-bracket)))
        ('full
         ;; [Icon | Database:Table], or [SQLite | Database:Table].
         (let ((icon (and tabularium-modeline-use-icon
                          (tabularium-modeline--icon))))
           (concat
            (propertize "[" 'face 'tabularium-modeline-bracket)
            (or icon
                (propertize (or (tabularium-modeline--backend-name) "Tab")
                            'face 'tabularium-modeline-backend))
            (propertize " | " 'face 'tabularium-modeline-bracket)
            name
            (propertize "]" 'face 'tabularium-modeline-bracket))))
        (_ "")))))

(defvar tabularium-modeline-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'tabularium-menu)
    map)
  "Keymap of the segment in the mode line.")

(defun tabularium-modeline-string-with-props ()
  "Return the modeline segment with its help text and its mouse binding."
  (when-let* ((str (tabularium-modeline-string))
              (names (tabularium-modeline--names)))
    (propertize str
                'help-echo (format "Tabularium: %s\nmouse-1: Open the menu"
                                   (tabularium-modeline--plain-names names))
                'mouse-face 'mode-line-highlight
                'local-map tabularium-modeline-map)))

;;; * 4 Mode Line Formats

;;; ** 4.1 Standard Mode Line

(defvar tabularium-modeline--standard-construct
  '(:eval (tabularium-modeline-string-with-props))
  "Mode line construct for standard Emacs mode line.")

(defun tabularium-modeline--standard-enable ()
  "Enable Tabularium segment in standard mode line."
  (unless (member tabularium-modeline--standard-construct
                  global-mode-string)
    (push tabularium-modeline--standard-construct global-mode-string)))

(defun tabularium-modeline--standard-disable ()
  "Disable Tabularium segment in standard mode line."
  (setq global-mode-string
        (delete tabularium-modeline--standard-construct global-mode-string)))

;;; ** 4.2 Telephone Line

;; telephone-line requires its segments to be defined before its layout
;; is set, which this module, loaded afterward, cannot arrange.  The
;; segment is therefore defined within the configuration of that
;; package, as the commentary of this file shows.

(defun tabularium-modeline--telephone-line-setup ()
  "Say how the Tabularium segment joins telephone-line.
The segment is defined within the configuration of that package; the
commentary of this file gives the form."
  (message "Tabularium: telephone-line needs the segment defined inline in its configuration; tabularium-modeline.el gives an example"))

;;; ** 4.3 Doom Modeline

(defun tabularium-modeline--doom-segment ()
  "Return the content of the doom-modeline segment, or nil."
  (when-let* (((tabularium-modeline--active-p))
              (names (tabularium-modeline--names)))
    (let ((backend (propertize (format "%s |" (or (tabularium-modeline--backend-name)
                                                  "Tab"))
                               'face 'tabularium-modeline-backend)))
      (concat
       (doom-modeline-spc)
       (if tabularium-modeline-use-icon
           ;; The icon of doom-modeline, then the icon configured here,
           ;; then the name of the backend.
           (let ((icon (or (doom-modeline-icon 'faicon "database" nil nil
                                               :face 'tabularium-modeline-backend)
                           (tabularium-modeline--icon))))
             (if icon (concat icon " |") backend))
         backend)
       (doom-modeline-spc)
       (propertize (tabularium-modeline--faced-names names)
                   'help-echo (format "Tabularium: %s"
                                      (tabularium-modeline--plain-names names)))
       (doom-modeline-spc)))))

(defun tabularium-modeline--require (feature)
  "Load FEATURE, the mode-line package being set up, or signal an error."
  (unless (require feature nil t)
    (user-error "Tabularium: `%s' is not installed" feature)))

(defun tabularium-modeline--doom-setup ()
  "Define the segment `tabularium' for doom-modeline, loading it first.
`doom-modeline-def-segment' is a macro of a package that need not be
present when this file is compiled.  Compiled without it, a use of the
macro would become a call to a function of that name, with the name of
the segment evaluated as a variable, and would fail when run.  The form
is therefore quoted, and expanded when it is evaluated."
  (tabularium-modeline--require 'doom-modeline)
  (eval '(doom-modeline-def-segment tabularium
           "The database and the table that Tabularium has in use."
           (tabularium-modeline--doom-segment))
        t)
  (message "Tabularium: doom-modeline segment defined.  Add `tabularium' to the doom-modeline format"))

;;; ** 4.4 Powerline / Spaceline

(defun tabularium-modeline--powerline-setup ()
  "Define `tabularium-modeline-powerline-segment' for powerline, loading it.
The form is quoted for the reason `tabularium-modeline--doom-setup' gives."
  (tabularium-modeline--require 'powerline)
  (eval '(defpowerline tabularium-modeline-powerline-segment
           (tabularium-modeline-string))
        t)
  (message "Tabularium: powerline segment defined.  Add `tabularium-modeline-powerline-segment' to the powerline format"))

(defun tabularium-modeline--spaceline-setup ()
  "Define the segment `tabularium' for spaceline, loading it first.
The form is quoted for the reason `tabularium-modeline--doom-setup' gives."
  (tabularium-modeline--require 'spaceline)
  (eval '(spaceline-define-segment tabularium
           "The database and the table that Tabularium has in use."
           (tabularium-modeline-string)
           :when (tabularium-modeline--active-p))
        t)
  (message "Tabularium: spaceline segment defined.  Add `tabularium' to the spaceline segments"))

;;; ** 4.5 Mood Line

(defun tabularium-modeline-mood-line-segment ()
  "Return the Tabularium segment for mood-line.
Named with this package's prefix, as every definition here is; mood-line
takes any function in its format, so the name need not be its own."
  (when (tabularium-modeline--active-p)
    (concat " " (tabularium-modeline-string) " ")))

(defun tabularium-modeline--mood-line-setup ()
  "Say how the Tabularium segment joins a mood-line format."
  (message "Tabularium: add `(tabularium-modeline-mood-line-segment)' to the mood-line format"))

;;; ** 4.6 Simple Modeline

(defun tabularium-modeline-simple-modeline-segment ()
  "Return the Tabularium segment for simple-modeline."
  (tabularium-modeline-string-with-props))

(defun tabularium-modeline--simple-modeline-setup ()
  "Say how the Tabularium segment joins simple-modeline."
  (message "Tabularium: add `tabularium-modeline-simple-modeline-segment' to `simple-modeline-segments'"))

;;; ** 4.7 Awesome Tray

(defun tabularium-modeline-awesome-tray-module ()
  "Return the Tabularium information for awesome-tray."
  (or (tabularium-modeline-string) ""))

(defun tabularium-modeline--awesome-tray-setup ()
  "Define the Tabularium module for awesome-tray, loading it first."
  (tabularium-modeline--require 'awesome-tray)
  (add-to-list 'awesome-tray-module-alist
               '("tabularium" . (tabularium-modeline-awesome-tray-module
                                 tabularium-modeline-database)))
  (message "Tabularium: awesome-tray module defined.  Add \"tabularium\" to `awesome-tray-active-modules'"))

(defun tabularium-modeline--awesome-tray-disable ()
  "Remove the Tabularium module from the module alist of awesome-tray."
  (when (boundp 'awesome-tray-module-alist)
    (setq awesome-tray-module-alist
          (assoc-delete-all "tabularium" awesome-tray-module-alist))))

;;; * 5 Auto-Detection and Minor Mode

(defun tabularium-modeline-setup (&optional modeline)
  "Set up the Tabularium segment for the mode-line package MODELINE.
MODELINE is `standard', for the mode line of Emacs, or the name of a
package: `telephone-line', `doom-modeline', `powerline', `spaceline',
`mood-line', `simple-modeline', or `awesome-tray'.  A package not yet
loaded is loaded first.  When MODELINE is nil or `all', the segment is
set up for the standard mode line and for every package loaded."
  (interactive
   (list (intern (completing-read "Mode line package: "
                                  '("standard" "telephone-line" "doom-modeline"
                                    "powerline" "spaceline" "mood-line"
                                    "simple-modeline" "awesome-tray" "all")
                                  nil t))))
  (pcase modeline
    ('standard (tabularium-modeline--standard-enable))
    ('telephone-line (tabularium-modeline--telephone-line-setup))
    ('doom-modeline (tabularium-modeline--doom-setup))
    ('powerline (tabularium-modeline--powerline-setup))
    ('spaceline (tabularium-modeline--spaceline-setup))
    ('mood-line (tabularium-modeline--mood-line-setup))
    ('simple-modeline (tabularium-modeline--simple-modeline-setup))
    ('awesome-tray (tabularium-modeline--awesome-tray-setup))
    ((or 'all 'nil)
     (tabularium-modeline--standard-enable)
     (when (featurep 'telephone-line)
       (tabularium-modeline--telephone-line-setup))
     (when (featurep 'doom-modeline)
       (tabularium-modeline--doom-setup))
     (when (featurep 'powerline)
       (tabularium-modeline--powerline-setup))
     (when (featurep 'spaceline)
       (tabularium-modeline--spaceline-setup))
     (when (featurep 'mood-line)
       (tabularium-modeline--mood-line-setup))
     (when (featurep 'simple-modeline)
       (tabularium-modeline--simple-modeline-setup))
     (when (featurep 'awesome-tray)
       (tabularium-modeline--awesome-tray-setup)))))

;;;###autoload
(define-minor-mode tabularium-modeline-mode
  "Toggle the Tabularium indicator in the mode line.
When enabled, the mode line names the database and the table in use.
The segments defined for other mode-line packages (doom-modeline,
telephone-line, powerline, spaceline, mood-line, simple-modeline,
awesome-tray) are empty while this mode is disabled, since
`tabularium-modeline--active-p' governs their content."
  :global t
  :group 'tabularium-modeline
  (cond
   (tabularium-modeline-mode
    (tabularium-modeline-setup 'all))
   (t
    (tabularium-modeline--standard-disable)
    (tabularium-modeline--awesome-tray-disable)))
  (force-mode-line-update t))

;;; * 6 Provide

(provide 'tabularium-modeline)

;;; tabularium-modeline.el ends here
