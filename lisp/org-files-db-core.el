;;; org-files-db-core.el --- Shared customization for org-files-db -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Hubmann

;; This file is not part of GNU Emacs

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Shared user customization, public faces, and package-wide definitions.
;; Specialized modules keep their implementation logic outside Core.

;;; Code:

(require 'org)
(require 'org-faces)

(defgroup org-files-db nil
  "Emacs interface for orgfdb."
  :group 'org
  :prefix "org-files-db-")

(define-error 'org-files-db-error "org-files-db error")

(defconst org-files-db-core--decode-gc-cons-threshold (* 64 1024 1024)
  "Value of `gc-cons-threshold' while decoding a large orgfdb response.
It is let-bound around the synchronous JSON parse, presentation decode
and candidate construction, which allocate many short-lived and
long-lived objects. The previous value is restored afterwards.")

(defcustom org-files-db-executable "orgfdb"
  "Path or command name of the orgfdb executable.
A command name is looked up in the variable `exec-path'. Example:

  (setq org-files-db-executable \"~/.cargo/bin/orgfdb\")"
  :type 'string
  :group 'org-files-db)

(defcustom org-files-db-configs nil
  "Named orgfdb configuration files.
Each entry has the form (NAME . FILE). NAME is a unique non-empty string.
FILE is the orgfdb configuration file for that name. Use more than one
entry for separate indexes. Select one per call with a prefix argument or
the :config keyword; without one, `org-files-db-default-config' applies.
Example:

  (setq org-files-db-configs
        \\='((\"main\" . \"~/org/org-files-db.toml\")
          (\"work\" . \"~/work/org-files-db.toml\")))"
  :type '(alist :key-type string :value-type file)
  :group 'org-files-db)

(defcustom org-files-db-default-config nil
  "Name of the default entry in `org-files-db-configs'.
It must be set as soon as `org-files-db-configs' is not empty. Example:

  (setq org-files-db-default-config \"main\")"
  :type '(choice (const :tag "Not configured" nil) string)
  :group 'org-files-db)

(defcustom org-files-db-show-hidden nil
  "Whether filesystem queries include hidden files and directories.
This setting applies to `fs-files' and `fs-dirs' queries. A query or named
view can override it with `:show-hidden'. Org queries ignore this setting.
Example:

  (setq org-files-db-show-hidden t)"
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-heading-columns
  '((todo-keyword :width (max 10))
    (priority :width (fixed 3))
    (outline-path :width (max 80))
    (file-name :width (max 30)))
  "Default columns for heading query results.
Each column is a list (NAME OPTION VALUE ...). Columns for headings:

  title             todo-keyword      todo-type         priority
  outline-path      tags              scheduled-raw     deadline-raw
  closed-raw        file-title        file-name         file-path
  file-dir          line-number

With a row source only: tag (:row-source tags), property-name and
property-value (effective-properties), keyword-name and keyword-value
\(keywords).

Options for every column:

  :width     auto (widest value), (max N) or (fixed N); default auto.
  :truncate  (:position left|middle|right :marker STRING) for values that
             are too wide; default position right, marker \"…\".

Options for outline-path, source-outline-path and target-outline-path:

  :separator      string between the outline parts; default \" » \".
  :include-root   t to start with the file title; default nil.
  :include-match  nil to leave out the matched heading itself; default t.

Option for file-path and file-dir:

  :abbreviate-home  t to show paths under the home directory with ~/.
  :depth            N to show only the first N directory components, as in
                    ~/memento/path/…/a.org for file-path; the search keeps
                    the complete path.

Option for file-name:

  :strip-extension  t to show the name without its extension, notes for
                    notes.org.

Example:

  (setq org-files-db-heading-columns
        \\='((todo-keyword :width (fixed 6))
          (file-name :width (max 30) :strip-extension t)
          (outline-path :width (max 80) :separator \" / \")
          (tags :width (max 20) :truncate (:position left))))

The presentation reference of org-files-db describes the columns in full."
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-file-columns
  '((file-title :width (max 50))
    (file-path :width (max 100)))
  "Default columns for file query results.
Each column is a list (NAME OPTION VALUE ...). Columns for files:

  file-title  file-name  file-path  file-dir  tags  line-number

With a row source only: tag (:row-source tags), property-name and
property-value (effective-properties), keyword-name and keyword-value
\(keywords). See `org-files-db-heading-columns' for the options. Example:

  (setq org-files-db-file-columns
        \\='((file-title :width (max 50))
          (file-dir :width (max 60) :abbreviate-home t)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-link-columns
  '((link-type :width (max 12))
    (link-target :width (max 60))
    (source-outline-path :width (max 70))
    (file-name :width (max 30)))
  "Default columns for link query results.
Each column is a list (NAME OPTION VALUE ...). Columns for links:

  link-type            link-target          link-description
  resolution-status    source-outline-path  target-outline-path
  file-name            file-path            file-dir
  line-number

The file columns describe the file that holds the link. See
`org-files-db-heading-columns' for the options. Example:

  (setq org-files-db-link-columns
        \\='((link-description :width (max 40))
          (target-outline-path :width (max 60))
          (resolution-status :width (fixed 10))))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-fs-files-columns
  '((file-name :width (max 50))
    (file-dir :width (max 100)))
  "Default columns for filesystem file query results.
Columns for filesystem entries are `file-name', `file-path' and `file-dir'.
See `org-files-db-heading-columns' for column options. Example:

  (setq org-files-db-fs-files-columns
        \\='((file-name :width (max 40) :strip-extension t)
          (file-path :width (max 100) :abbreviate-home t)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-fs-dirs-columns
  '((file-name :width (max 50))
    (file-dir :width (max 100)))
  "Default columns for filesystem directory query results.
Columns for filesystem entries are `file-name', `file-path' and `file-dir'.
See `org-files-db-heading-columns' for column options. Example:

  (setq org-files-db-fs-dirs-columns
        \\='((file-name :width (max 40))
          (file-path :width (max 100) :abbreviate-home t)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-heading-sort nil
  "Default sort order for heading query results.
A list of rules (COLUMN :direction asc|desc); the direction defaults to asc.
Rules apply in order. COLUMN is any column name of
`org-files-db-heading-columns'; it does not have to be shown. Missing values
sort last. nil keeps the order that orgfdb returns. Example:

  (setq org-files-db-heading-sort
        \\='((priority :direction asc)
          (outline-path :direction asc)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-file-sort nil
  "Default sort order for file query results.
A list of rules (COLUMN :direction asc|desc); the direction defaults to asc.
Rules apply in order. COLUMN is any column name of
`org-files-db-file-columns'; it does not have to be shown. Missing values
sort last. nil keeps the order that orgfdb returns. Example:

  (setq org-files-db-file-sort
        \\='((file-path :direction asc)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-link-sort nil
  "Default sort order for link query results.
A list of rules (COLUMN :direction asc|desc); the direction defaults to asc.
Rules apply in order. COLUMN is any column name of
`org-files-db-link-columns'; it does not have to be shown. Missing values
sort last. nil keeps the order that orgfdb returns. Example:

  (setq org-files-db-link-sort
        \\='((resolution-status :direction asc)
          (link-target :direction asc)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-heading-action 'org-files-db-actions-open-result
  "Function to run on a selected heading result.
It takes the result record as its only argument. A view or a call can
override it with :action. Built-in actions include
`org-files-db-actions-open-result', `org-files-db-actions-open-link-target',
`org-files-db-actions-follow-heading-link',
`org-files-db-actions-follow-or-open-heading',
`org-files-db-actions-insert-file-link',
`org-files-db-actions-insert-heading-link' and
`org-files-db-actions-rename-file'. Example:

  (setq org-files-db-heading-action
        #\\='org-files-db-actions-insert-heading-link)"
  :type 'function
  :group 'org-files-db)

(defcustom org-files-db-file-action 'org-files-db-actions-open-result
  "Function to run on a selected file result.
It takes the result record as its only argument. A view or a call can
override it with :action. Built-in actions include
`org-files-db-actions-open-result', `org-files-db-actions-open-link-target',
`org-files-db-actions-open-directory',
`org-files-db-actions-follow-heading-link',
`org-files-db-actions-follow-or-open-heading',
`org-files-db-actions-insert-file-link',
`org-files-db-actions-insert-heading-link' and
`org-files-db-actions-rename-file'. Example:

  (setq org-files-db-file-action
        #\\='org-files-db-actions-insert-file-link)"
  :type 'function
  :group 'org-files-db)

(defcustom org-files-db-link-action 'org-files-db-actions-open-result
  "Function to run on a selected link result.
It takes the result record as its only argument. A view or a call can
override it with :action. Built-in actions include
`org-files-db-actions-open-result', `org-files-db-actions-open-link-target',
`org-files-db-actions-follow-heading-link',
`org-files-db-actions-follow-or-open-heading',
`org-files-db-actions-insert-file-link',
`org-files-db-actions-insert-heading-link' and
`org-files-db-actions-rename-file'. Example:

  (setq org-files-db-link-action
        #\\='org-files-db-actions-insert-heading-link)"
  :type 'function
  :group 'org-files-db)

(defcustom org-files-db-create-heading-id nil
  "Which identifier inserting a heading link creates for a heading without one.
`org-files-db-actions-insert-heading-link' uses this for a heading that has
neither an ID nor a CUSTOM_ID property. With `custom-id' it sets CUSTOM_ID to
a value from `org-id-new' and inserts a file link to it. With `id' it creates
an ID with `org-id-get-create' and inserts an `id:' link. With nil it creates
nothing and inserts a file link with the heading title as search option."
  :type '(choice (const :tag "Create nothing" nil)
                 (const :tag "Create CUSTOM_ID" custom-id)
                 (const :tag "Create ID" id))
  :group 'org-files-db)

(defcustom org-files-db-views nil
  "Named org-files-db query views.
Each entry is (NAME KEY VALUE ...) with a unique string NAME. Keys:

  :query       the structural query (required).
  :config      a name from `org-files-db-configs'; default
               `org-files-db-default-config'.
  :columns     columns as in `org-files-db-heading-columns'.
  :sort        sort rules as in `org-files-db-heading-sort'.
  :row-source  tags, effective-properties or keywords.
  :show-hidden  t to include hidden filesystem entries; default inherits
               `org-files-db-show-hidden'.
  :action      function to run on the selected result.
  :cache       t to keep the view prepared while `org-files-db-cache-mode'
               is on; default nil.
  :display     buffer to show all rows in a result buffer; default nil.

Run a view with `org-files-db-view' or `org-files-db-show-view'. Example:

  (setq org-files-db-views
        \\='((\"open-tasks\"
           :query (headings (not (done)))
           :sort ((priority :direction asc)))
          (\"tags\"
           :query (headings)
           :row-source tags
           :columns ((tag :width (max 20)) (outline-path))
           :display buffer)))"
  :type '(repeat sexp)
  :group 'org-files-db)

(defcustom org-files-db-watch-startup-timeout 60
  "Maximum seconds to wait for an orgfdb watcher to become ready.
Set this to nil to wait without a timeout. Example:

  (setq org-files-db-watch-startup-timeout 120)"
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'org-files-db)

;;; Outline export

(defcustom org-files-db-outline-export-ancestors t
  "Whether the outline export includes the ancestors of matched headings.
When non-nil the outline keeps the heading hierarchy of each file. When nil
only the matched headings are exported, flat directly under their file.
Ancestors get only their headline and planning line."
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-outline-export-children nil
  "Which descendants of matched headings the outline export adds as links.
Nil adds none, `children' adds the direct child headings and `subtree' adds
all descendant headings. Added headings get only their headline. Example:

  (setq org-files-db-outline-export-children \\='children)"
  :type '(choice (const :tag "None" nil)
                 (const :tag "Direct children" children)
                 (const :tag "Whole subtree" subtree))
  :group 'org-files-db)

(defcustom org-files-db-outline-export-planning t
  "Whether the outline export copies the planning line of headings.
Ancestors and matched headings both keep their planning line."
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-outline-export-properties nil
  "Whether the outline export copies the property drawer of matched headings.
Example:

  (setq org-files-db-outline-export-properties t)"
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-outline-export-body nil
  "Whether the outline export copies the body text of matched headings.
Example:

  (setq org-files-db-outline-export-body t)"
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-search-min-input 3
  "Minimum number of characters before `org-files-db-search' searches."
  :type 'natnum
  :group 'org-files-db)

(defcustom org-files-db-search-live nil
  "Whether `org-files-db-search' shows the matches while you type.
Nil reads the search input first and then one match. Non-nil reads one
match whose candidates update from `org-files-db-search-min-input'
characters on; each changed input runs orgfdb synchronously. Ad-hoc
search with sources always reads the input first.
Example:

  (setq org-files-db-search-live t)"
  :type 'boolean
  :group 'org-files-db)

(defcustom org-files-db-search-input-style 'words
  "How `org-files-db-search' reads the input.
`words' searches each whitespace-separated word as a word prefix, in any
order, so `rez foc' finds \"Focaccia ... Rezept\".  `substring' matches
each word of at least three characters anywhere inside words, so `zept'
finds \"Rezept\"; it needs `substring_search = true' in the orgfdb
configuration.  `fts' passes the input as a raw SQLite FTS5 expression, for
phrases, OR and NOT."
  :type '(choice (const :tag "Word prefixes in any order" words)
                 (const :tag "Substrings in any order" substring)
                 (const :tag "Raw FTS5 expression" fts))
  :group 'org-files-db)

(defface org-files-db-search-match
  '((t (:inherit match)))
  "Face for the matched text in `org-files-db-search' candidates."
  :group 'org-files-db)

(defface org-files-db-outline-match
  '((t (:inherit highlight)))
  "Face for matched headings in the org-files-db outline export."
  :group 'org-files-db)

(defface org-files-db-heading
  '((t (:inherit org-level-1 :height 1.0)))
  "Face for heading cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-title
  '((t (:inherit org-document-title :height 1.0)))
  "Face for title cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-todo
  '((t (:inherit org-todo)))
  "Face for open TODO cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-done
  '((t (:inherit org-done)))
  "Face for closed TODO cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-priority
  '((t (:inherit org-priority)))
  "Face for priority cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-tag
  '((t (:inherit org-tag)))
  "Face for tag cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-date
  '((t (:inherit org-date)))
  "Face for date cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-file-name
  '((t (:inherit org-document-info)))
  "Face for file-name cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-file-path
  '((t (:inherit shadow)))
  "Face for file-path cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-keyword-name
  '((t (:inherit org-special-keyword)))
  "Face for keyword-name cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-keyword-value
  '((t (:inherit org-document-info)))
  "Face for keyword-value cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-property-name
  '((t (:inherit org-special-keyword)))
  "Face for property-name cells in org-files-db completion."
  :group 'org-files-db)

(defface org-files-db-property-value
  '((t (:inherit org-property-value)))
  "Face for property-value cells in org-files-db completion."
  :group 'org-files-db)

(provide 'org-files-db-core)

;;; org-files-db-core.el ends here
