;;; org-files-db-query.el --- Structural queries for org-files-db -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Hubmann

;; This file is not part of GNU Emacs

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Structural query data access and the public interactive query command.
;; All result display data comes from the shared Rust presentation pipeline.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-files-db-process)
(require 'org-files-db-presentation)
(require 'org-files-db-actions)

(defvar org-files-db-query--history nil
  "History for interactive structural org-files-db queries.")

(defun org-files-db-query--read-query ()
  "Read and return one structural org-files-db query form."
  (org-files-db-query--form
   (read-from-minibuffer "orgfdb query: " nil nil nil
                         'org-files-db-query--history)))

(defun org-files-db-query--form (query)
  "Return QUERY as one Emacs Lisp structural query form."
  (cond
   ((consp query) query)
   ((stringp query)
    (condition-case err
        (pcase-let ((`(,form . ,position) (read-from-string query)))
          (unless (string-match-p "\\`[[:space:]]*\\'"
                                  (substring query position))
            (user-error "Query contains trailing data: %s" query))
          form)
      (error
       (user-error "Cannot read org-files-db query: %s"
                   (error-message-string err)))))
   (t
    (user-error "Query must be an Emacs Lisp form or string: %S" query))))

(defun org-files-db-query--target (query)
  "Return the structural query target for QUERY."
  (let* ((form (org-files-db-query--form query))
         (target (and (consp form) (car form))))
    (unless (memq target '(headings files links fs-files fs-dirs))
      (user-error "Unsupported org-files-db query target: %S" target))
    target))

(defun org-files-db-query--string (query)
  "Return QUERY as the structural expression sent to orgfdb."
  (if (stringp query)
      query
    (prin1-to-string (org-files-db-query--form query))))

(defun org-files-db-query--effective-show-hidden (target show-hidden)
  "Return SHOW-HIDDEN when TARGET is a filesystem query target.
Org query targets always return nil because hidden-entry visibility is a
filesystem-only option."
  (and (memq target '(fs-files fs-dirs)) show-hidden))

(defun org-files-db-query--check-sources (sources recursive)
  "Validate ad-hoc SOURCES and RECURSIVE and return the expanded sources.
Signal a `user-error' unless SOURCES is nil or a list of non-empty strings,
or when RECURSIVE is non-nil without SOURCES."
  (unless (and (listp sources)
               (cl-every (lambda (source)
                           (and (stringp source) (not (string-empty-p source))))
                         sources))
    (user-error "Ad-hoc sources must be a list of file names: %S" sources))
  (when (and recursive (null sources))
    (user-error "Recursive needs ad-hoc sources"))
  (mapcar #'expand-file-name sources))

(defun org-files-db-query--source-arguments (sources recursive)
  "Return the orgfdb arguments for ad-hoc SOURCES and RECURSIVE."
  (append (mapcan (lambda (source) (list "--source" source)) sources)
          (and recursive (list "--recursive"))))

(defun org-files-db-query--optional-config-name (config sources)
  "Return the configuration name for CONFIG, or nil without one.
Only a query of ad-hoc SOURCES may run without any configuration, then
orgfdb uses its built-in settings."
  (unless (and sources (null config) (null org-files-db-default-config))
    (org-files-db-process--config-name config)))

(cl-defun org-files-db-query-results
    (query &key config columns (sort nil sort-supplied-p) row-source
           (show-hidden org-files-db-show-hidden) sources recursive)
  "Return prepared Rust presentation data for structural QUERY.
CONFIG is a name from `org-files-db-configs'.  When CONFIG is nil, use the
configured default.  COLUMNS, SORT, and ROW-SOURCE use the flat Emacs
presentation forms.  SHOW-HIDDEN includes hidden entries for filesystem
queries when non-nil. SOURCES is a list of files and directories to query
instead of the index; RECURSIVE searches directory sources recursively.
Without any configuration, orgfdb uses its built-in settings for SOURCES.
This function does not open completion or run an action."
  (let* ((sources (org-files-db-query--check-sources sources recursive))
         (target (org-files-db-query--target query))
         (show-hidden
          (org-files-db-query--effective-show-hidden target show-hidden))
         (config-name (org-files-db-query--optional-config-name config sources))
         (effective-columns (or columns (org-files-db-presentation--default-columns target)))
         (effective-sort
          (if sort-supplied-p sort (org-files-db-presentation--default-sort target)))
         (spec-json
          (org-files-db-presentation--spec-json
           effective-columns effective-sort row-source))
         (arguments
          (append
           (list "query"
                 "--format" "presentation-json"
                 "--presentation-spec-json" spec-json)
           (and show-hidden (list "--hidden"))
           (org-files-db-query--source-arguments sources recursive)
           (and config-name (org-files-db-process--config-arguments config-name))
           (list (org-files-db-query--string query)))))
    (let ((presentation
           (org-files-db-presentation--decode
            (org-files-db-process--call-json arguments))))
      (setf (org-files-db-presentation-config presentation) config-name
            (org-files-db-presentation-sources presentation) sources
            (org-files-db-presentation-recursive presentation) (and recursive t))
      presentation)))

(defun org-files-db-query--effective-action (target action)
  "Return ACTION or the configured default action for TARGET."
  (let ((effective-action (or action (org-files-db-actions--default-action target))))
    (unless (functionp effective-action)
      (user-error "Org-files-db action is not callable: %S" effective-action))
    effective-action))

(defun org-files-db-query--run-presentation-action
    (presentation target &optional action candidates)
  "Select one row from PRESENTATION and run ACTION for TARGET.
Use the configured default action when ACTION is nil. CANDIDATES are
already built candidates of PRESENTATION. Return the selected action
record."
  (let* ((effective-action (org-files-db-query--effective-action target action))
         (result (org-files-db-presentation--read presentation nil candidates))
         (org-files-db-actions--current-presentation presentation)
         (org-files-db-actions--current-action-config
          (org-files-db-presentation-config presentation)))
    (funcall effective-action result)
    result))

(defconst org-files-db-query--reload-targets
  '((heading . "headings") (link . "links") (file . "files") (root . "files"))
  "Query target names for reloading records by kind.")

(cl-defun org-files-db-query--guarded-json
    (query-string presentation &key includes config output database-id generation)
  "Run QUERY-STRING guarded by the index state of PRESENTATION.
Return the parsed JSON `results' vector. INCLUDES is a list of include
names. OUTPUT is an optional output shape name such as \"outline\".
CONFIG defaults to the configuration of PRESENTATION. DATABASE-ID and
GENERATION give the index state directly and may replace PRESENTATION, which
is then nil. Signal `org-files-db-stale-index' when the index changed."
  (org-files-db-presentation--require-index presentation "Reloading results")
  (let* ((config-name (org-files-db-process--config-name
                       (or config (org-files-db-presentation-config presentation))))
         (database-id (or database-id
                          (org-files-db-presentation-database-id presentation)))
         (generation (or generation
                         (org-files-db-presentation-generation presentation)))
         (arguments
          (append
           (list "query" "--format" "json")
           (and output (list "--output" output))
           (apply #'append
                  (mapcar (lambda (include) (list "--include" include)) includes))
           (list "--expect-database-id"
                 (format "%s" database-id)
                 "--expect-generation"
                 (format "%s" generation))
           (org-files-db-process--config-arguments config-name)
           (list query-string))))
    (alist-get 'results (org-files-db-process--call-json arguments))))

(cl-defun org-files-db-reload-results (records presentation &key includes config)
  "Reload RECORDS by id from the index state of PRESENTATION.
RECORDS is a non-empty list of `org-files-db-record' of one kind group:
headings, links, or files and roots. Return the parsed JSON `results'
vector. INCLUDES is a list of include names such as \"properties\".
CONFIG defaults to the configuration of PRESENTATION. Signal
`org-files-db-stale-index' when the index changed since PRESENTATION."
  (unless records
    (user-error "No records to reload"))
  (let* ((targets (delete-dups
                   (mapcar (lambda (record)
                             (or (alist-get (org-files-db-record-kind record)
                                            org-files-db-query--reload-targets)
                                 (user-error "Cannot reload record kind: %S"
                                             (org-files-db-record-kind record))))
                           records)))
         (target (progn
                   (when (cdr targets)
                     (user-error "Cannot reload records of mixed kinds: %s"
                                 (string-join targets ", ")))
                   (car targets)))
         (ids (mapcar #'org-files-db-record-id records)))
    (org-files-db-query--guarded-json
     (format "(%s (id %s))" target (mapconcat #'number-to-string ids " "))
     presentation :includes includes :config config)))

;;;###autoload
(cl-defun org-files-db-query
    (query &key config columns (sort nil sort-supplied-p) row-source action
           (show-hidden org-files-db-show-hidden) sources recursive)
  "Run structural QUERY, select one result, and execute its action.
CONFIG is a name from `org-files-db-configs'.  COLUMNS, SORT, and ROW-SOURCE
override the configured presentation defaults.  ACTION overrides the default
action for the query target.  SHOW-HIDDEN includes hidden entries for
filesystem queries when non-nil. SOURCES is a list of files and directories
to query instead of the index; RECURSIVE searches directory sources
recursively. Return the selected action record.

With an interactive prefix argument, select the configuration before running
the query."
  (interactive
   (list (org-files-db-query--read-query)
         :config (org-files-db-process--interactive-config-name current-prefix-arg)))
  (let* ((target (org-files-db-query--target query))
         (show-hidden
          (org-files-db-query--effective-show-hidden target show-hidden))
         (effective-action (org-files-db-query--effective-action target action))
         (arguments (list :config config
                          :columns columns
                          :row-source row-source
                          :show-hidden show-hidden
                          :sources sources
                          :recursive recursive))
         (arguments (if sort-supplied-p
                        (append arguments (list :sort sort))
                      arguments))
         (presentation (apply #'org-files-db-query-results query arguments)))
    (org-files-db-query--run-presentation-action presentation target effective-action)))

;;; Ad-hoc sources

(declare-function dired-get-marked-files "dired")

(defun org-files-db-query--read-sources ()
  "Return the expanded default ad-hoc sources for an interactive command.
Use the marked files or the file at point in Dired, else the file of the
current buffer, else a file or directory read from the minibuffer."
  (mapcar #'expand-file-name
          (cond
           ((derived-mode-p 'dired-mode)
            (or (delq nil (dired-get-marked-files))
                (user-error "No file at point")))
           (buffer-file-name (list buffer-file-name))
           (t (list (read-file-name "Ad-hoc source: " nil nil t))))))

;;;###autoload
(defun org-files-db-query-ad-hoc (query sources &optional recursive)
  "Run structural QUERY on SOURCES instead of the index.
SOURCES is a list of files and directories. Select one result and execute
its action like `org-files-db-query'. Non-nil RECURSIVE searches directory
sources recursively. Only the TODO keywords, link protocols and time zone of
the default configuration apply.

Interactively, SOURCES are the marked files in Dired, else the file of the
current buffer, else a file or directory read from the minibuffer.
A prefix argument searches directories recursively."
  (interactive
   (let ((sources (org-files-db-query--read-sources)))
     (list (org-files-db-query--read-query) sources current-prefix-arg)))
  (org-files-db-query query :sources sources :recursive (and recursive t)))

(provide 'org-files-db-query)

;;; org-files-db-query.el ends here
