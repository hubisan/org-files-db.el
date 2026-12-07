;;; org-files-db-test.el --- Tests for org-files-db -*- lexical-binding: t; -*-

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

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'org-files-db)

(defvar org-files-db-test--directory nil)

(defun org-files-db-test--config-file (name)
  "Create and return a readable configuration file named NAME."
  (let ((file (expand-file-name name org-files-db-test--directory)))
    (with-temp-file file
      (insert "[database]\n"))
    file))

(defun org-files-db-test--single-result-presentation (result config)
  "Return a one-row presentation for RESULT and configuration CONFIG."
  (org-files-db-presentation--make-presentation
   :version 3
   :database-id "db"
   :generation 1
   :config config
   :results (vector result)
   :schemas nil
   :rows
   (vector
    (org-files-db-presentation--make-presentation-row
     :result-index 0
     :row-context nil
     :cells
     (vector
      (org-files-db-presentation--make-presentation-cell
       :search-text "Selected result"
       :display-text "Selected result"
       :role 'title))))))

(defun org-files-db-test--ad-hoc-presentation (&rest records)
  "Return an ad-hoc presentation with one row for each of RECORDS."
  (org-files-db-presentation--make-presentation
   :version 3
   :database-id "adhoc"
   :generation 0
   :sources '("/tmp/a.org")
   :results (vconcat records)
   :rows
   (vconcat
    (mapcar
     (lambda (index)
       (org-files-db-presentation--make-presentation-row
        :result-index index
        :row-context nil
        :cells (vector)))
     (number-sequence 0 (1- (length records)))))))

(defun org-files-db-test--ad-hoc-error (thunk)
  "Return the error data signaled by THUNK, or nil when it returns."
  (condition-case err
      (progn (funcall thunk) nil)
    (error err)))

(defun org-files-db-test--select-first-candidate (_prompt table &rest _args)
  "Return the first candidate from completion TABLE."
  (car (org-files-db-presentation--completion-candidates table)))

(defconst org-files-db-test--fixture-directory
  (expand-file-name
   "fixtures"
   (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "Directory with recorded orgfdb payloads.")

(defun org-files-db-test--fixture (name)
  "Return the recorded presentation-json fixture NAME parsed like process output."
  (org-files-db-process--parse-json
   (with-temp-buffer
     (insert-file-contents
      (expand-file-name (format "presentation-v3-%s.json" name)
                        org-files-db-test--fixture-directory))
     (buffer-string))))

(defun org-files-db-test--fixture-text (file-name)
  "Return the raw text of the recorded fixture FILE-NAME."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name file-name org-files-db-test--fixture-directory))
    (buffer-string)))

(defun org-files-db-test--schemas (&optional role-values)
  "Return a version 3 schemas alist with ROLE-VALUES."
  `((result_kinds . ["root" "heading" "file" "link"])
    (result_shapes
     . ((root . ["kind" "id" "file" "line" "byte_start"])
        (heading . ["kind" "id" "file" "line" "byte_start"])
        (file . ["kind" "id" "file" "line" "byte_start"])
        (link . ["kind" "id" "file" "line" "byte_start"
                 "target_file" "target_line" "target_byte_start"])))
    (result_file_encoding . "index-into-files")
    (row_fields . ["result_index" "row_context" "cells"])
    (cell_fields . ["search_text" "display_text" "role"])
    (row_context_shapes
     . ((tag . ["kind" "value"])
        (effective-property . ["kind" "name" "value"])
        (keyword . ["kind" "name" "value"])))
    (display_text_null . "same-as-search_text")
    (role_encoding . "null-or-index-into-role_values")
    (role_values . ,(or role-values []))))

(defun org-files-db-test--wire (&rest overrides)
  "Return a minimal valid version 3 wire alist with OVERRIDES applied.
OVERRIDES is a plist keyed by keywords such as `:files' or `:results'."
  (let ((wire (copy-tree `((presentation_version . 3)
                           (database_id . "db")
                           (generation . 1)
                           (files . ["/notes/a.org"])
                           (results . [])
                           (schemas . ,(org-files-db-test--schemas))
                           (rows . [])) t)))
    (while overrides
      (setf (alist-get (intern (substring (symbol-name (pop overrides)) 1)) wire)
            (pop overrides)))
    wire))

(defun org-files-db-test--empty-wire ()
  "Return a valid empty version 3 wire alist."
  (org-files-db-test--wire :files []))

(defun org-files-db-test--empty-presentation-json ()
  "Return a valid empty presentation-json version 3 payload."
  (json-serialize
   (org-files-db-test--json-object (org-files-db-test--empty-wire))
   :null-object nil))

(defun org-files-db-test--json-object (value)
  "Convert parsed-JSON style alist VALUE into a hash table for serialization."
  (cond
   ((and (consp value) (consp (car value)) (symbolp (caar value)))
    (let ((object (make-hash-table :test #'equal)))
      (dolist (entry value object)
        (puthash (symbol-name (car entry))
                 (org-files-db-test--json-object (cdr entry))
                 object))))
   (t value)))

(describe "clean package foundation"
  (before-each
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-test-" t)))

  (after-each
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "loads only the rebuilt package foundation"
    (expect (featurep 'org-files-db) :to-equal t)
    (expect (featurep 'org-files-db-core) :to-equal t)
    (expect (featurep 'org-files-db-process) :to-equal t)
    (expect (featurep 'org-files-db-presentation) :to-equal t)
    (expect (featurep 'org-files-db-query) :to-equal t)
    (expect (featurep 'org-files-db-views) :to-equal t)
    (expect (featurep 'org-files-db-actions) :to-equal t)
    (expect (featurep 'org-files-db-watch) :to-equal t)
    (expect (featurep 'org-files-db-search) :to-equal t)
    (expect (featurep 'org-files-db-cache) :to-equal t))

  (it "loads Core without specialized org-files-db modules"
    (let* ((emacs (expand-file-name invocation-name invocation-directory))
           (library-directory
            (file-name-directory (locate-library "org-files-db-core")))
           (form
            "(progn (require 'org-files-db-core) (when (or (featurep 'org-files-db-process) (featurep 'org-files-db-presentation) (featurep 'org-files-db-query) (featurep 'org-files-db-views) (featurep 'org-files-db-actions) (featurep 'org-files-db-cache) (featurep 'org-files-db)) (kill-emacs 7)))"))
      (expect
       (call-process emacs nil nil nil
                     "--batch" "-Q" "-L" library-directory
                     "--eval" form)
       :to-equal 0)))

  (it "keeps public customization and faces available"
    (dolist (variable '(org-files-db-executable
                        org-files-db-configs
                        org-files-db-default-config
                        org-files-db-heading-columns
                        org-files-db-file-columns
                        org-files-db-link-columns
                        org-files-db-fs-files-columns
                        org-files-db-fs-dirs-columns
                        org-files-db-heading-sort
                        org-files-db-file-sort
                        org-files-db-link-sort
                        org-files-db-show-hidden
                        org-files-db-heading-action
                        org-files-db-file-action
                        org-files-db-link-action
                        org-files-db-views
                        org-files-db-search-live
                        org-files-db-watch-startup-timeout))
      (expect (not (null (custom-variable-p variable))) :to-equal t))
    (dolist (face '(org-files-db-heading
                    org-files-db-title
                    org-files-db-todo
                    org-files-db-done
                    org-files-db-priority
                    org-files-db-tag
                    org-files-db-date
                    org-files-db-file-name
                    org-files-db-file-path
                    org-files-db-keyword-name
                    org-files-db-keyword-value
                    org-files-db-property-name
                    org-files-db-property-value))
      (expect (not (null (facep face))) :to-equal t)))

  (it "keeps current public entry points unchanged"
    (dolist (function '(org-files-db-query
                        org-files-db-query-results
                        org-files-db-view
                        org-files-db-check-setup
                        org-files-db-current-config
                        org-files-db-actions-open-result
                        org-files-db-watch-mode
                        org-files-db-watch-start
                        org-files-db-watch-stop
                        org-files-db-cache-mode
                        org-files-db-cache-start
                        org-files-db-cache-stop))
      (expect (not (null (fboundp function))) :to-equal t)))

  (it "does not define old configuration or search options"
    (expect (boundp 'org-files-db-config-file) :to-equal nil)
    (expect (boundp 'org-files-db-search-columns) :to-equal nil)
    (expect (boundp 'org-files-db-search-sort) :to-equal nil)
    (expect (boundp 'org-files-db-search-min-input) :to-equal t))

  (it "defines presentation defaults for all query targets"
    (expect (> (length org-files-db-heading-columns) 0) :to-equal t)
    (expect (> (length org-files-db-file-columns) 0) :to-equal t)
    (expect (> (length org-files-db-link-columns) 0) :to-equal t)
    (expect (> (length org-files-db-fs-files-columns) 0) :to-equal t)
    (expect (> (length org-files-db-fs-dirs-columns) 0) :to-equal t)
    (expect (org-files-db-presentation--default-columns 'headings)
            :to-equal org-files-db-heading-columns)
    (expect (org-files-db-presentation--default-columns 'files)
            :to-equal org-files-db-file-columns)
    (expect (org-files-db-presentation--default-columns 'links)
            :to-equal org-files-db-link-columns)
    (expect (org-files-db-presentation--default-columns 'fs-files)
            :to-equal org-files-db-fs-files-columns)
    (expect (org-files-db-presentation--default-columns 'fs-dirs)
            :to-equal org-files-db-fs-dirs-columns)
    (expect (org-files-db-presentation--default-sort 'headings)
            :to-equal org-files-db-heading-sort)
    (expect (org-files-db-presentation--default-sort 'files)
            :to-equal org-files-db-file-sort)
    (expect (org-files-db-presentation--default-sort 'links)
            :to-equal org-files-db-link-sort))

  (it "defines separate default actions for all query targets"
    (expect (org-files-db-actions--default-action 'headings)
            :to-equal org-files-db-heading-action)
    (expect (org-files-db-actions--default-action 'files)
            :to-equal org-files-db-file-action)
    (expect (org-files-db-actions--default-action 'links)
            :to-equal org-files-db-link-action)
    (expect org-files-db-heading-action
            :to-equal #'org-files-db-actions-open-result)
    (expect org-files-db-file-action
            :to-equal #'org-files-db-actions-open-result)
    (expect org-files-db-link-action
            :to-equal #'org-files-db-actions-open-result))

  (it "resolves named and default configurations"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main"))
      (expect (org-files-db-process--config-name) :to-equal "main")
      (expect (org-files-db-process--config-name "work") :to-equal "work")
      (expect (org-files-db-process--config-file)
              :to-equal (expand-file-name main))
      (expect (org-files-db-process--config-file "work")
              :to-equal (expand-file-name work))))

  (it "rejects duplicate configuration names"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (other (org-files-db-test--config-file "other.toml"))
           (org-files-db-configs `(("main" . ,main) ("main" . ,other)))
           (org-files-db-default-config "main"))
      (expect (org-files-db-process--validated-configs)
              :to-throw 'user-error)))

  (it "rejects an unknown default configuration"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "missing"))
      (expect (org-files-db-process--validated-configs)
              :to-throw 'user-error)))

  (it "requires a default when configurations exist"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config nil))
      (expect (org-files-db-process--validated-configs)
              :to-throw 'user-error)))

  (it "rejects a default name without configurations"
    (let ((org-files-db-configs nil)
          (org-files-db-default-config "main"))
      (expect (org-files-db-process--validated-configs)
              :to-throw 'user-error)))

  (it "rejects unknown and unreadable configuration files"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (missing (expand-file-name "missing.toml"
                                      org-files-db-test--directory))
           (directory (expand-file-name "config-dir"
                                        org-files-db-test--directory))
           (org-files-db-configs
            `(("main" . ,main)
              ("missing" . ,missing)
              ("directory" . ,directory)))
           (org-files-db-default-config "main"))
      (make-directory directory)
      (expect (org-files-db-process--config-file "unknown")
              :to-throw 'user-error)
      (expect (org-files-db-process--config-file "missing")
              :to-throw 'user-error)
      (expect (org-files-db-process--config-file "directory")
              :to-throw 'user-error)))

  (it "validates view configuration names and readable files"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main")
           (org-files-db-views
            '(("default-view" :query (headings))
              ("work-view" :config "work" :query (files)))))
      (expect (org-files-db-views--validate-views)
              :to-equal org-files-db-views)
      (expect (org-files-db-views--config-name (car org-files-db-views))
              :to-equal "main")
      (expect (org-files-db-views--config-name (cadr org-files-db-views))
              :to-equal "work")))

  (it "rejects unknown and duplicate view configuration"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main"))
      (let ((org-files-db-views
             '(("bad" :config "missing" :query (headings)))))
        (expect (org-files-db-views--validate-views)
                :to-throw 'user-error))
      (let ((org-files-db-views
             '(("same" :query (headings))
               ("same" :query (files)))))
        (expect (org-files-db-views--validate-views)
                :to-throw 'user-error))))

  (it "rejects unsupported query targets for defaults"
    (expect (org-files-db-presentation--default-columns 'search)
            :to-throw 'user-error)
    (expect (org-files-db-presentation--default-sort 'search)
            :to-throw 'user-error)
    (expect (org-files-db-actions--default-action 'search)
            :to-throw 'user-error)))


(describe "shared orgfdb process layer"
  (before-each
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-process-test-" t)))

  (after-each
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "removes the stderr file when the process is interrupted"
    (spy-on 'org-files-db-process--resolve-executable
            :and-return-value "/bin/true")
    (spy-on 'make-temp-file :and-call-through)
    (spy-on 'call-process :and-call-fake
            (lambda (&rest _) (throw 'org-files-db-test--interrupt t)))
    (expect (catch 'org-files-db-test--interrupt
              (org-files-db-process--run-process '("x")))
            :to-equal t)
    (let ((file (spy-context-return-value (spy-calls-first 'make-temp-file))))
      (expect (file-exists-p file) :to-equal nil)))

  (it "resolves the configured executable without a shell"
    (let ((org-files-db-executable "orgfdb"))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name)
                   (and (equal name "orgfdb") "/opt/bin/orgfdb")))
                ((symbol-function 'file-executable-p)
                 (lambda (file) (equal file "/opt/bin/orgfdb"))))
        (expect (org-files-db-process--resolve-executable)
                :to-equal "/opt/bin/orgfdb"))))

  (it "rejects a missing executable"
    (let ((org-files-db-executable "missing-orgfdb"))
      (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil)))
        (expect (org-files-db-process--resolve-executable)
                :to-throw 'user-error))))

  (it "passes every process argument separately and captures UTF-8 output"
    (let ((script (make-temp-file "org-files-db-test-orgfdb-")))
      (unwind-protect
          (progn
            (with-temp-file script
              (insert "#!/bin/sh\n"
                      "for a in \"$@\"; do printf '%s\\n' \"$a\"; done\n"
                      "printf 'Grüezi\\n'\n"
                      "cat\n"
                      "printf 'Fehler ä\\n' >&2\n"
                      "exit 3\n"))
            (set-file-modes script #o755)
            (let* ((org-files-db-executable script)
                   (result (org-files-db-process--run-process
                            '("query" "value with spaces" "$(not-a-shell-command)")
                            "Eingabe ö\n")))
              (expect (plist-get result :status) :to-equal 3)
              (expect (plist-get result :stdout)
                      :to-equal
                      (concat "query\nvalue with spaces\n$(not-a-shell-command)\n"
                              "Grüezi\nEingabe ö\n"))
              (expect (plist-get result :stderr) :to-equal "Fehler ä\n")))
        (delete-file script))))

  (it "reports runtime stderr in CLI errors"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (&rest _args)
                 '(:status 1 :stdout "" :stderr "database is stale\n"))))
      (let (message)
        (condition-case err
            (org-files-db-process--call-raw '("query" "(headings)"))
          (org-files-db-cli-error
           (setq message (error-message-string err))))
        (expect message :to-match "status 1")
        (expect message :to-match "database is stale"))))

  (it "requests structured JSON errors for every call"
    (let (called)
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 (lambda (arguments &optional _input)
                   (setq called arguments)
                   '(:status 0 :stdout "{}" :stderr ""))))
        (org-files-db-process--call-json '("status" "--format" "json"))
        (expect called
                :to-equal
                '("--error-format" "json" "status" "--format" "json")))))

  (it "decodes structured stderr into error data"
    (dolist (case '(("{\"error\":{\"kind\":\"usage\",\"message\":\"bad option\"}}" 2
                     org-files-db-cli-usage-error "bad option" "usage")
                    ("{\"error\":{\"kind\":\"io\",\"message\":\"cannot read\",\"path\":\"/x\"}}" 1
                     org-files-db-cli-error "cannot read (/x)" "io")
                    ("{\"error\":{\"kind\":\"stale-index\",\"message\":\"stale\"}}" 1
                     org-files-db-stale-index "stale" "stale-index")
                    ("{not json\n" 1 org-files-db-cli-error "{not json" nil)
                    ("{\"other\":1}" 1 org-files-db-cli-error "{\"other\":1}" nil)))
      (pcase-let ((`(,stderr ,status ,symbol ,text ,kind) case))
        (cl-letf (((symbol-function 'org-files-db-process--run-process)
                   (lambda (&rest _args)
                     (list :status status :stdout "" :stderr stderr))))
          (condition-case err
              (org-files-db-process--call-raw '("query"))
            (error
             (expect (car err) :to-be symbol)
             (expect (cadr err) :to-match (regexp-quote text))
             (expect (cadr err) :to-match (format "status %d" status))
             (expect (nth 2 err) :to-equal status)
             (expect (nth 3 err) :to-equal (string-trim stderr))
             (expect (nth 4 err) :to-equal kind)))))))

  (it "signals a stale index from the recorded CLI error"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (&rest _args)
                 (list :status 1 :stdout ""
                       :stderr (org-files-db-test--fixture-text
                                "error-stale-index.stderr")))))
      (expect (org-files-db-process--call-raw '("query"))
              :to-throw 'org-files-db-stale-index)
      (expect (get 'org-files-db-stale-index 'error-conditions)
              :to-contain 'org-files-db-cli-error)))

  (it "uses a separate error type for CLI usage errors"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (&rest _args)
                 '(:status 2 :stdout "" :stderr "unexpected argument\n"))))
      (expect (org-files-db-process--call-raw '("query" "--bad"))
              :to-throw 'org-files-db-cli-usage-error)))

  (it "parses requested JSON as alists and vectors"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (&rest _args)
                 '(:status 0
                           :stdout "{\"name\":\"Grüezi\",\"items\":[1,2],\"flag\":false}"
                           :stderr ""))))
      (let ((value (org-files-db-process--call-json '("status"))))
        (expect (alist-get 'name value) :to-equal "Grüezi")
        (expect (vectorp (alist-get 'items value)) :to-equal t)
        (expect (alist-get 'flag value) :to-equal :false))))

  (it "reports invalid JSON as an org-files-db error"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (&rest _args)
                 '(:status 0 :stdout "not json" :stderr ""))))
      (expect (org-files-db-process--call-json '("status"))
              :to-throw 'org-files-db-error)))

  (it "uses the default configuration unless a prefix selects another one"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main")
           (read-count 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args)
                   (setq read-count (1+ read-count))
                   "work")))
        (expect (org-files-db-process--interactive-config-name nil)
                :to-equal "main")
        (expect read-count :to-equal 0)
        (expect (org-files-db-process--interactive-config-name '(4))
                :to-equal "work")
        (expect read-count :to-equal 1))))

  (it "builds configuration arguments from a configuration name"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main"))
      (expect (org-files-db-process--config-arguments)
              :to-equal (list "--config" (expand-file-name main)))
      (expect (org-files-db-process--config-arguments "work")
              :to-equal (list "--config" (expand-file-name work)))))

  (it "checks a selected named configuration with the shared process helpers"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main")
           raw-arguments
           json-arguments)
      (cl-letf (((symbol-function 'org-files-db-process--resolve-executable)
                 (lambda () "/opt/bin/orgfdb"))
                ((symbol-function 'org-files-db-process--call-raw)
                 (lambda (arguments &optional _input)
                   (setq raw-arguments arguments)
                   "orgfdb 0.1.0\n"))
                ((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (setq json-arguments arguments)
                   '((generation . 3)))))
        (let ((report (org-files-db-check-setup "work")))
          (expect raw-arguments :to-equal '("--version"))
          (expect json-arguments
                  :to-equal
                  (list "status" "--format" "json"
                        "--config" (expand-file-name work)))
          (expect (alist-get 'executable report) :to-equal "/opt/bin/orgfdb")
          (expect (alist-get 'config report) :to-equal "work")
          (expect (alist-get 'config-file report)
                  :to-equal (expand-file-name work))
          (expect (alist-get 'version report) :to-equal "orgfdb 0.1.0")
          (expect (alist-get 'read-check report) :to-equal "ok")))))

  (it "keeps setup diagnostics when the read-only check fails"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main"))
      (cl-letf (((symbol-function 'org-files-db-process--resolve-executable)
                 (lambda () "/opt/bin/orgfdb"))
                ((symbol-function 'org-files-db-process--call-raw)
                 (lambda (&rest _args) "orgfdb 0.1.0\n"))
                ((symbol-function 'org-files-db-process--call-json)
                 (lambda (&rest _args)
                   (signal 'org-files-db-cli-error
                           '("orgfdb exited with status 1: missing database")))))
        (let ((report (org-files-db-check-setup)))
          (expect (alist-get 'config report) :to-equal "main")
          (expect (alist-get 'read-check report)
                  :to-match "missing database"))))))


(describe "reloading results by id"
  (let (called)
    (before-each
      (setq called nil)
      (setq org-files-db-test--directory
            (make-temp-file "org-files-db-reload-test-" t)))
    (after-each
      (when (file-directory-p org-files-db-test--directory)
        (delete-directory org-files-db-test--directory t)))

    (cl-flet ((record (kind id)
                (org-files-db-presentation--make-record
                 :kind kind :id id :file "/f.org" :line 1))
              (presentation ()
                (org-files-db-presentation--make-presentation
                 :database-id "db-1" :generation 4)))
      (it "builds the id query for each record kind"
        (let* ((config (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,config)))
               (org-files-db-default-config "main"))
          (dolist (case '((((heading . 2) (heading . 3)) "headings" "2 3")
                          (((link . 5)) "links" "5")
                          (((file . 1)) "files" "1")
                          (((root . 1)) "files" "1")
                          (((file . 1) (root . 2)) "files" "1 2")))
            (pcase-let ((`(,specs ,target ,ids) case))
              (cl-letf (((symbol-function 'org-files-db-process--call-json)
                         (lambda (arguments &optional _input)
                           (setq called arguments)
                           '((results . [a b])))))
                (expect (org-files-db-reload-results
                         (mapcar (lambda (spec) (record (car spec) (cdr spec)))
                                 specs)
                         (presentation))
                        :to-equal [a b])
                (expect called
                        :to-equal
                        (list "query" "--format" "json"
                              "--expect-database-id" "db-1"
                              "--expect-generation" "4"
                              "--config" (expand-file-name config)
                              (format "(%s (id %s))" target ids))))))))

      (it "passes includes and an explicit configuration"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (work (org-files-db-test--config-file "work.toml"))
               (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
               (org-files-db-default-config "main"))
          (cl-letf (((symbol-function 'org-files-db-process--call-json)
                     (lambda (arguments &optional _input)
                       (setq called arguments)
                       '((results . [])))))
            (org-files-db-reload-results
             (list (record 'heading 2)) (presentation)
             :includes '("properties" "path") :config "work")
            (expect called
                    :to-equal
                    (list "query" "--format" "json"
                          "--include" "properties" "--include" "path"
                          "--expect-database-id" "db-1"
                          "--expect-generation" "4"
                          "--config" (expand-file-name work)
                          "(headings (id 2))")))))

      (it "rejects empty and mixed-kind record lists"
        (expect (org-files-db-reload-results nil (presentation))
                :to-throw 'user-error)
        (expect (org-files-db-reload-results
                 (list (record 'heading 2) (record 'link 3))
                 (presentation))
                :to-throw 'user-error))

      (it "parses a recorded heading reload and propagates stale index"
        (let* ((config (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,config)))
               (org-files-db-default-config "main"))
          (cl-letf (((symbol-function 'org-files-db-process--run-process)
                     (lambda (&rest _args)
                       (list :status 0
                             :stdout (org-files-db-test--fixture-text
                                      "query-json-headings-by-ids.json")
                             :stderr ""))))
            (expect (length (org-files-db-reload-results
                             (list (record 'heading 2)) (presentation)))
                    :to-be-greater-than 0))
          (cl-letf (((symbol-function 'org-files-db-process--run-process)
                     (lambda (&rest _args)
                       (list :status 1 :stdout ""
                             :stderr (org-files-db-test--fixture-text
                                      "error-stale-index.stderr")))))
            (expect (org-files-db-reload-results
                     (list (record 'heading 2)) (presentation))
                    :to-throw 'org-files-db-stale-index)))))))

(describe "presentation-json version 3"
  (before-each
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-presentation-test-" t)))

  (after-each
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "serializes flat Emacs presentation configuration to PresentationSpec JSON"
    (let* ((json
            (org-files-db-presentation--spec-json
             '((outline-path
                :width (max 80)
                :truncate (:position right :marker "…")
                :separator " / "
                :include-root t
                :include-match nil)
               (file-name :width auto))
             '((priority :direction desc))
             'tags))
           (spec (org-files-db-process--parse-json json))
           (columns (alist-get 'columns spec))
           (first (aref columns 0))
           (second (aref columns 1))
           (sort (aref (alist-get 'sort spec) 0))
           (row-source (alist-get 'row_source spec)))
      (expect (length columns) :to-equal 2)
      (expect (alist-get 'name first) :to-equal "outline-path")
      (expect (alist-get 'mode (alist-get 'width first)) :to-equal "max")
      (expect (alist-get 'value (alist-get 'width first)) :to-equal 80)
      (expect (alist-get 'position (alist-get 'truncate first)) :to-equal "right")
      (expect (alist-get 'marker (alist-get 'truncate first)) :to-equal "…")
      (expect (alist-get 'separator (alist-get 'outline_path first)) :to-equal " / ")
      (expect (alist-get 'include_root (alist-get 'outline_path first)) :to-equal t)
      (expect (alist-get 'include_match (alist-get 'outline_path first)) :to-equal :false)
      (expect (alist-get 'name second) :to-equal "file-name")
      (expect (alist-get 'mode (alist-get 'width second)) :to-equal "auto")
      (expect (alist-get 'column sort) :to-equal "priority")
      (expect (alist-get 'direction sort) :to-equal "desc")
      (expect (alist-get 'kind row-source) :to-equal "tags")))

  (it "serializes home abbreviation for path columns"
    (let* ((json (org-files-db-presentation--spec-json
                  '((file-dir :abbreviate-home t :width (max 65))
                    (file-path :abbreviate-home nil))
                  nil nil))
           (columns (alist-get 'columns (org-files-db-process--parse-json json))))
      (expect (alist-get 'name (aref columns 0)) :to-equal "file-dir")
      (expect (alist-get 'abbreviate_home (aref columns 0)) :to-equal t)
      (expect (alist-get 'abbreviate_home (aref columns 1)) :to-equal :false)))

  (it "serializes the path depth and rejects invalid values"
    (let* ((json (org-files-db-presentation--spec-json
                  '((file-path :depth 2) (file-dir))
                  nil nil))
           (columns (alist-get 'columns (org-files-db-process--parse-json json))))
      (expect (alist-get 'depth (aref columns 0)) :to-equal 2)
      (expect (alist-get 'depth (aref columns 1)) :to-equal nil))
    (expect (org-files-db-presentation--spec-json
             '((file-path :depth 0)) nil nil)
            :to-throw 'user-error))

  (it "serializes extension stripping for the file name column"
    (let* ((json (org-files-db-presentation--spec-json
                  '((file-name :strip-extension t) (file-path))
                  nil nil))
           (columns (alist-get 'columns (org-files-db-process--parse-json json))))
      (expect (alist-get 'strip_extension (aref columns 0)) :to-equal t)
      (expect (alist-get 'strip_extension (aref columns 1)) :to-equal nil)))

  (it "serializes Rust defaults without duplicating presentation semantics"
    (let* ((json (org-files-db-presentation--spec-json '((title)) nil nil))
           (spec (org-files-db-process--parse-json json))
           (column (aref (alist-get 'columns spec) 0)))
      (expect (alist-get 'name column) :to-equal "title")
      (expect (alist-get 'mode (alist-get 'width column)) :to-equal "auto")
      (expect (alist-get 'truncate column) :to-equal nil)
      (expect (alist-get 'outline_path column) :to-equal nil)
      (expect (alist-get 'abbreviate_home column) :to-equal nil)
      (expect (alist-get 'sort spec) :to-equal [])
      (expect (alist-get 'row_source spec) :to-equal nil)))

  (it "decodes rows, cells, roles, and row context from version 3 schemas"
    (let* ((wire
            (org-files-db-test--wire
             :database_id "db-1"
             :generation 7
             :results [[1 12 0 6 126]]
             :schemas
             (org-files-db-test--schemas
              ["heading" "title" "todo" "done" "priority" "tag"])
             :rows
             [[0 nil [["Task" nil 1]]]
              [0 ["tag" "project"] [["project" "project " 5]]]]))
           (presentation (org-files-db-presentation--decode wire))
           (rows (org-files-db-presentation-rows presentation))
           (first-row (aref rows 0))
           (second-row (aref rows 1))
           (first-cell (aref (org-files-db-presentation-row-cells first-row) 0))
           (second-cell (aref (org-files-db-presentation-row-cells second-row) 0))
           (record (aref (org-files-db-presentation-results presentation) 0)))
      (expect (org-files-db-presentation-version presentation) :to-equal 3)
      (expect (org-files-db-presentation-database-id presentation) :to-equal "db-1")
      (expect (org-files-db-presentation-generation presentation) :to-equal 7)
      (expect (length rows) :to-equal 2)
      (expect (org-files-db-presentation-row-result-index first-row) :to-equal 0)
      (expect (org-files-db-presentation-row-row-context first-row) :to-equal nil)
      (expect (org-files-db-presentation-cell-search-text first-cell) :to-equal "Task")
      (expect (org-files-db-presentation-cell-display-text first-cell) :to-equal "Task")
      (expect (org-files-db-presentation-cell-role first-cell) :to-equal 'title)
      (expect (org-files-db-presentation-row-row-context second-row)
              :to-equal '((kind . "tag") (value . "project")))
      (expect (org-files-db-presentation-cell-display-text second-cell)
              :to-equal "project ")
      (expect (org-files-db-presentation-cell-role second-cell) :to-equal 'tag)
      (expect (eq (org-files-db-presentation--row-result presentation first-row)
                  record)
              :to-equal t)
      (expect (eq (org-files-db-presentation--row-result presentation second-row)
                  record)
              :to-equal t)))

  (it "uses emitted schema field positions instead of fixed row positions"
    (let* ((schemas (copy-alist (org-files-db-test--schemas ["file-name"])))
           (wire
            (progn
              (setf (alist-get 'row_fields schemas)
                    ["cells" "result_index" "row_context"])
              (setf (alist-get 'cell_fields schemas)
                    ["role" "display_text" "search_text"])
              (setf (alist-get 'row_context_shapes schemas)
                    '((tag . ["value" "kind"])))
              (org-files-db-test--wire
               :results [[2 3 0 1 nil]]
               :schemas schemas
               :rows [[[[0 nil "a.org"]] 0 ["project" "tag"]]])))
           (presentation (org-files-db-presentation--decode wire))
           (row (aref (org-files-db-presentation-rows presentation) 0))
           (cell (aref (org-files-db-presentation-row-cells row) 0)))
      (expect (org-files-db-presentation-row-result-index row) :to-equal 0)
      (expect (org-files-db-presentation-row-row-context row)
              :to-equal '((value . "project") (kind . "tag")))
      (expect (org-files-db-presentation-cell-search-text cell) :to-equal "a.org")
      (expect (org-files-db-presentation-cell-display-text cell) :to-equal "a.org")
      (expect (org-files-db-presentation-cell-role cell) :to-equal 'file-name)))

  (it "indexes the files table and keeps the reload identity"
    (let ((presentation
           (org-files-db-presentation--decode
            (org-files-db-test--fixture "links"))))
      (expect (org-files-db-presentation-files presentation)
              :to-equal ["/notes/projects.org" "/notes/other.org"])
      (expect (org-files-db-presentation-database-id presentation)
              :to-equal "e5410fc4-257f-49ab-84b1-e05803872aa0")
      (expect (org-files-db-presentation-generation presentation) :to-equal 1)))

  (it "decodes root, heading, and file records from recorded payloads"
    (let* ((headings
            (org-files-db-presentation-results
             (org-files-db-presentation--decode
              (org-files-db-test--fixture "headings"))))
           (files
            (org-files-db-presentation-results
             (org-files-db-presentation--decode
              (org-files-db-test--fixture "files"))))
           (root (aref headings 0))
           (heading (aref headings 1))
           (file (aref files 1)))
      (expect (length headings) :to-equal 5)
      (expect (org-files-db-record-kind root) :to-equal 'root)
      (expect (org-files-db-record-id root) :to-equal 1)
      (expect (org-files-db-record-file root) :to-equal "/notes/other.org")
      (expect (org-files-db-record-line root) :to-equal 1)
      (expect (org-files-db-record-byte-start root) :to-equal nil)
      (expect (org-files-db-record-kind heading) :to-equal 'heading)
      (expect (org-files-db-record-id heading) :to-equal 2)
      (expect (org-files-db-record-file heading) :to-equal "/notes/other.org")
      (expect (org-files-db-record-line heading) :to-equal 3)
      (expect (org-files-db-record-byte-start heading) :to-equal 16)
      (expect (org-files-db-record-target-file heading) :to-equal nil)
      (expect (org-files-db-record-kind file) :to-equal 'file)
      (expect (org-files-db-record-id file) :to-equal 2)
      (expect (org-files-db-record-file file) :to-equal "/notes/projects.org")
      (expect (org-files-db-record-byte-start file) :to-equal nil)))

  (it "decodes filesystem paths without adding Org identities or locations"
    (dolist (case '(("fs-files" fs_file "/notes-test/notes/invoice.pdf")
                    ("fs-dirs" fs_dir "/notes-test/notes/empty")))
      (pcase-let* ((`(,fixture ,kind ,path) case)
                   (presentation (org-files-db-presentation--decode
                                  (org-files-db-test--fixture fixture)))
                   (record (aref (org-files-db-presentation-results presentation) 0)))
        (expect (org-files-db-record-kind record) :to-be kind)
        (expect (org-files-db-record-file record) :to-equal path)
        (expect (org-files-db-record-id record) :to-be nil)
        (expect (org-files-db-record-line record) :to-be nil)
        (expect (org-files-db-record-byte-start record) :to-be nil))))

  (it "decodes percent-encoded filesystem path bytes"
    (let ((wire (org-files-db-test--fixture "fs-files")))
      (setf (alist-get 'files wire) ["path-bytes:%2F%74%6D%70%2F%0A%FF"])
      (let* ((presentation (org-files-db-presentation--decode wire))
             (record (aref (org-files-db-presentation-results presentation) 0)))
        (expect (org-files-db-record-file record)
                :to-equal
                (decode-coding-string
                 (unibyte-string #x2f #x74 #x6d #x70 #x2f #x0a #xff)
                 (or file-name-coding-system default-file-name-coding-system))))
      (dolist (path '("path-bytes:%2F%GG"
                      "path-bytes:%72%65%6C%61%74%69%76%65%2F%70%61%74%68"
                      "path-bytes:%2F%74%6D%70%2F%00"))
        (setf (alist-get 'files wire) (vector path))
        (expect (org-files-db-presentation--decode wire)
                :to-throw 'org-files-db-error))))

  (it "decodes link records with resolved and unresolved targets"
    (let* ((results
            (org-files-db-presentation-results
             (org-files-db-presentation--decode
              (org-files-db-test--fixture "links"))))
           (file-target (aref results 0))
           (unresolved (aref results 1))
           (heading-target (aref results 2)))
      (expect (org-files-db-record-kind file-target) :to-equal 'link)
      (expect (org-files-db-record-id file-target) :to-equal 1)
      (expect (org-files-db-record-file file-target) :to-equal "/notes/projects.org")
      (expect (org-files-db-record-line file-target) :to-equal 5)
      (expect (org-files-db-record-byte-start file-target) :to-equal 58)
      (expect (org-files-db-record-target-file file-target) :to-equal "/notes/other.org")
      (expect (org-files-db-record-target-line file-target) :to-equal 1)
      (expect (org-files-db-record-target-byte-start file-target) :to-equal nil)
      (expect (org-files-db-record-target-resolved-p file-target) :to-equal t)
      (expect (org-files-db-record-target-file unresolved) :to-equal nil)
      (expect (org-files-db-record-target-line unresolved) :to-equal nil)
      (expect (org-files-db-record-target-byte-start unresolved) :to-equal nil)
      (expect (org-files-db-record-target-resolved-p unresolved) :to-equal nil)
      (expect (org-files-db-record-target-file heading-target) :to-equal "/notes/other.org")
      (expect (org-files-db-record-target-line heading-target) :to-equal 3)
      (expect (org-files-db-record-target-byte-start heading-target) :to-equal 16)))

  (it "rejects other presentation versions with a clear error"
    (dolist (version '(2 4))
      (let (message)
        (condition-case err
            (org-files-db-presentation--decode
             (org-files-db-test--wire :presentation_version version))
          (org-files-db-error
           (setq message (error-message-string err))))
        (expect message :to-match "Unsupported presentation version")
        (expect message :to-match "expected 3"))))

  (it "rejects invalid payloads"
    (let ((schemas-with
           (lambda (key value)
             (let ((schemas (copy-alist (org-files-db-test--schemas))))
               (setf (alist-get key schemas) value)
               schemas))))
      (dolist (case
               `(("missing files"
                  ,(assq-delete-all 'files (org-files-db-test--wire)))
                 ("files not array" ,(org-files-db-test--wire :files "/a.org"))
                 ("files entry not string" ,(org-files-db-test--wire :files [1]))
                 ("result_index out of range"
                  ,(org-files-db-test--wire :rows [[0 nil []]]))
                 ("role index out of range"
                  ,(org-files-db-test--wire
                    :results [[1 1 0 1 1]]
                    :rows [[0 nil [["Task" nil 5]]]]))
                 ("non-vector record"
                  ,(org-files-db-test--wire :results [((kind . "heading"))]))
                 ("empty record" ,(org-files-db-test--wire :results [[]]))
                 ("kind index out of range"
                  ,(org-files-db-test--wire :results [[4 1 0 1 1]]))
                 ("heading record too long"
                  ,(org-files-db-test--wire :results [[1 1 0 1 1 nil nil nil]]))
                 ("link record too short"
                  ,(org-files-db-test--wire :results [[3 1 0 1 1]]))
                 ("file index out of range"
                  ,(org-files-db-test--wire :results [[1 1 1 1 1]]))
                 ("negative file index"
                  ,(org-files-db-test--wire :results [[1 1 -1 1 1]]))
                 ("file index not integer"
                  ,(org-files-db-test--wire :results [[1 1 "a" 1 1]]))
                 ("id not integer"
                  ,(org-files-db-test--wire :results [[1 "x" 0 1 1]]))
                 ("line not integer"
                  ,(org-files-db-test--wire :results [[1 1 0 "x" 1]]))
                 ("target file out of range"
                  ,(org-files-db-test--wire :results [[3 1 0 1 1 5 1 nil]]))
                 ("target line not integer"
                  ,(org-files-db-test--wire :results [[3 1 0 1 1 0 "x" nil]]))
                 ("unsupported kind in schema"
                  ,(org-files-db-test--wire
                    :schemas (funcall schemas-with 'result_kinds ["root" "bogus"])))
                 ("changed shape"
                  ,(org-files-db-test--wire
                    :schemas (funcall schemas-with 'result_shapes
                                      '((root . ["kind" "id"])))))
                 ("unsupported file encoding"
                  ,(org-files-db-test--wire
                    :schemas (funcall schemas-with 'result_file_encoding "paths")))))
        (expect (org-files-db-presentation--decode (cadr case))
                :to-throw 'org-files-db-error))))

  (it "parses structural query strings without evaluation state"
    (expect (org-files-db-query--form "(headings (not (done)))")
            :to-equal '(headings (not (done)))))

  (it "runs the data-only query path with defaults and no completion or actions"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-columns '((title :width (max 40))))
           (org-files-db-heading-sort '((priority :direction asc)))
           called-arguments)
      (cl-letf (((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (setq called-arguments arguments)
                   (org-files-db-test--empty-wire)))
                ((symbol-function 'completing-read)
                 (lambda (&rest _args)
                   (signal 'error (list "completion must not run"))))
                ((symbol-function 'org-files-db-actions-open-result)
                 (lambda (&rest _args)
                   (signal 'error (list "actions must not run")))))
        (let* ((presentation
                (org-files-db-query-results '(headings (not (done)))))
               (spec-index (cl-position "--presentation-spec-json"
                                        called-arguments :test #'equal))
               (spec-json (nth (1+ spec-index) called-arguments))
               (spec (org-files-db-process--parse-json spec-json)))
          (expect (org-files-db-presentation-p presentation) :to-equal t)
          (expect called-arguments
                  :to-equal
                  (list "query"
                        "--format" "presentation-json"
                        "--presentation-spec-json" spec-json
                        "--config" (expand-file-name main)
                        "(headings (not (done)))"))
          (expect (alist-get 'name (aref (alist-get 'columns spec) 0))
                  :to-equal "title")
          (expect (alist-get 'column (aref (alist-get 'sort spec) 0))
                  :to-equal "priority")))))

  (it "lets data-only callers override config, sorting, and row source"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main")
           (org-files-db-heading-sort '((priority :direction asc)))
           called-arguments)
      (cl-letf (((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (setq called-arguments arguments)
                   (org-files-db-test--empty-wire))))
        (org-files-db-query-results
         "(headings)"
         :config "work"
         :columns '((tag :width (fixed 12)))
         :sort nil
         :row-source 'tags)
        (let* ((spec-index (cl-position "--presentation-spec-json"
                                        called-arguments :test #'equal))
               (spec (org-files-db-process--parse-json
                      (nth (1+ spec-index) called-arguments))))
          (expect (not (null (member (expand-file-name work) called-arguments)))
                  :to-equal t)
          (expect (alist-get 'sort spec) :to-equal [])
          (expect (alist-get 'kind (alist-get 'row_source spec))
                  :to-equal "tags"))))))

(describe "filesystem visibility"
  (before-each
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-filesystem-test-" t)))

  (after-each
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "passes hidden visibility only to filesystem query targets"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-show-hidden t)
           calls)
      (cl-letf (((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (push arguments calls)
                   (org-files-db-test--empty-wire))))
        (org-files-db-query-results '(fs-files))
        (org-files-db-query-results '(fs-dirs) :show-hidden nil)
        (org-files-db-query-results '(headings)))
      (expect (member "--hidden" (nth 2 calls)) :to-be-truthy)
      (expect (member "--hidden" (nth 1 calls)) :to-be nil)
      (expect (member "--hidden" (car calls)) :to-be nil)))

  (it "applies hidden visibility to ad-hoc filesystem queries only"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-show-hidden t)
           (dir (expand-file-name "ad-hoc" org-files-db-test--directory))
           calls)
      (cl-letf (((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (push (cddr (member "--presentation-spec-json" arguments))
                         calls)
                   (org-files-db-test--empty-wire))))
        (org-files-db-query-results '(fs-files) :sources (list dir))
        (org-files-db-query-results '(fs-dirs) :sources (list dir) :recursive t)
        (org-files-db-query-results '(headings) :sources (list dir)))
      (expect (nth 2 calls) :to-equal
              `("--hidden" "--source" ,dir "--config" ,main "(fs-files)"))
      (expect (nth 1 calls) :to-equal
              `("--hidden" "--source" ,dir "--recursive" "--config" ,main
                "(fs-dirs)"))
      (expect (car calls) :to-equal
              `("--source" ,dir "--config" ,main "(headings)")))))


(describe "lightweight completion and semantic faces"
  (before-each
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-completion-test-" t)))

  (after-each
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "keeps full search text and shows Rust-prepared display text"
    (let* ((result '((kind . "heading") (level . 3) (title . "Long heading")))
           (row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context nil
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "A complete heading value"
               :display-text "A complete…"
               :role 'heading)
              (org-files-db-presentation--make-presentation-cell
               :search-text "notes.org"
               :display-text "notes.org  "
               :role 'file-name))))
           (presentation
            (org-files-db-presentation--make-presentation
             :version 3
             :database-id "db"
             :generation 1
             :config "main"
             :results (vector result)
             :schemas nil
             :rows (vector row)))
           (candidate (car (org-files-db-presentation--candidates presentation)))
           (searchable (substring-no-properties candidate))
           (visible (org-files-db-presentation--candidate-visible candidate)))
      (expect searchable :to-match "A complete heading value")
      (expect searchable :to-match "notes\\.org")
      (expect (substring-no-properties visible)
              :to-equal "A complete…  notes.org  ")
      (expect (get-text-property 0 'face visible)
              :to-equal 'org-files-db-heading)
      (expect (get-text-property (length "A complete…  ") 'face visible)
              :to-equal 'org-files-db-file-name)))

  (it "maps all supported semantic roles and ignores unknown roles"
    (expect (org-files-db-presentation--role-face 'heading)
            :to-equal 'org-files-db-heading)
    (expect (org-files-db-presentation--role-face 'title)
            :to-equal 'org-files-db-title)
    (expect (org-files-db-presentation--role-face 'todo)
            :to-equal 'org-files-db-todo)
    (expect (org-files-db-presentation--role-face 'done)
            :to-equal 'org-files-db-done)
    (expect (org-files-db-presentation--role-face 'priority)
            :to-equal 'org-files-db-priority)
    (expect (org-files-db-presentation--role-face 'tag)
            :to-equal 'org-files-db-tag)
    (expect (org-files-db-presentation--role-face 'date)
            :to-equal 'org-files-db-date)
    (expect (org-files-db-presentation--role-face 'file-name)
            :to-equal 'org-files-db-file-name)
    (expect (org-files-db-presentation--role-face 'file-path)
            :to-equal 'org-files-db-file-path)
    (expect (org-files-db-presentation--role-face 'keyword-name)
            :to-equal 'org-files-db-keyword-name)
    (expect (org-files-db-presentation--role-face 'keyword-value)
            :to-equal 'org-files-db-keyword-value)
    (expect (org-files-db-presentation--role-face 'property-name)
            :to-equal 'org-files-db-property-name)
    (expect (org-files-db-presentation--role-face 'property-value)
            :to-equal 'org-files-db-property-value)
    (expect (org-files-db-presentation--role-face 'future-role)
            :to-equal nil))

  (it "uses Org TODO keyword faces before semantic fallback faces"
    (let ((org-todo-keyword-faces
           '(("REVIEW" . org-warning)
             ("DONE" . "green")
             ("CANCEL" . (:foreground "blue" :weight bold))
             ("WAIT" . "orange"))))
      (expect
       (org-files-db-presentation--role-face 'todo "REVIEW")
       :to-equal 'org-warning)
      (expect
       (org-files-db-presentation--role-face 'done "DONE")
       :to-equal
       (org-face-from-face-or-color 'todo 'org-todo "green"))
      (expect
       (org-files-db-presentation--role-face 'done "CANCEL")
       :to-equal '(:foreground "blue" :weight bold))
      (expect
       (org-files-db-presentation--role-face 'todo "WAIT")
       :to-equal
       (org-face-from-face-or-color 'todo 'org-todo "orange"))
      (expect
       (org-files-db-presentation--role-face 'todo "NEXT")
       :to-equal 'org-files-db-todo)
      (expect
       (org-files-db-presentation--role-face 'done "CLOSED")
       :to-equal 'org-files-db-done)))

  (it "uses the Rust TODO role for fallback state"
    (let ((org-todo-keyword-faces nil))
      (expect
       (org-files-db-presentation--role-face 'todo "DONE")
       :to-equal 'org-files-db-todo)
      (expect
       (org-files-db-presentation--role-face 'done "TODO")
       :to-equal 'org-files-db-done)))

  (it "uses full TODO search text when display text is formatted"
    (let* ((org-todo-keyword-faces '(("REVIEW" . org-warning)))
           (row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context nil
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "REVIEW"
               :display-text "REVI…     "
               :role 'todo))))
           (visible
            (org-files-db-presentation--candidate-visible
             (org-files-db-presentation--candidate-body row))))
      (expect (get-text-property 0 'face visible)
              :to-equal 'org-warning)))

  (it "keeps padded cells as plain text and only truncated cells as display"
    (let* ((row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context nil
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "Passphrase" :display-text "Passphrase  " :role 'title)
              (org-files-db-presentation--make-presentation-cell
               :search-text "A long heading" :display-text "A long…" :role 'heading))))
           (body (org-files-db-presentation--candidate-body row)))
      (expect (substring-no-properties body)
              :to-equal "Passphrase    A long heading")
      (expect (get-text-property 0 'display body) :to-be nil)
      (expect (get-text-property 0 'face body) :to-equal 'org-files-db-title)
      (expect (substring-no-properties
               (get-text-property (length "Passphrase    ") 'display body))
              :to-equal "A long…")
      (expect (substring-no-properties
               (org-files-db-presentation--candidate-visible body))
              :to-equal "Passphrase    A long…")))

  (it "faces only non-empty cells and leaves the cell texts untouched"
    (let* ((text (copy-sequence "Task"))
           (row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context nil
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "Task" :display-text text :role 'title)
              (org-files-db-presentation--make-presentation-cell
               :search-text "" :display-text "" :role 'tag)
              (org-files-db-presentation--make-presentation-cell
               :search-text "a" :display-text "a" :role 'tag))))
           (visible (org-files-db-presentation--candidate-visible
                     (org-files-db-presentation--candidate-body row))))
      (expect (substring-no-properties visible) :to-equal "Task    a")
      (expect (get-text-property 0 'face visible)
              :to-equal 'org-files-db-title)
      (expect (get-text-property 4 'face visible) :to-equal nil)
      (expect (get-text-property 8 'face visible)
              :to-equal 'org-files-db-tag)
      (expect (text-properties-at 0 text) :to-equal nil)))

  (it "maps vectors without changing the input"
    (let ((input (vector 1 2 3)))
      (expect (org-files-db-presentation--map-vector #'1+ input)
              :to-equal (vector 2 3 4))
      (expect input :to-equal (vector 1 2 3))))

  (it "defines one heading face with normal completion text height"
    (expect (not (null (facep 'org-files-db-heading))) :to-equal t)
    (expect (= (face-attribute 'org-files-db-heading :height nil 'default) 1.0)
            :to-equal t))

  (it "uses the same heading face for all heading result levels"
    (let ((row
           (org-files-db-presentation--make-presentation-row
            :result-index 0
            :row-context nil
            :cells
            (vector
             (org-files-db-presentation--make-presentation-cell
              :search-text "Heading"
              :display-text "Heading"
              :role 'heading)))))
      (dolist (result '(((kind . "heading") (level . 1))
                        ((kind . "heading") (level . 7))
                        ((kind . "link") (heading_level . 4))))
        (let* ((presentation
                (org-files-db-presentation--make-presentation
                 :version 3
                 :database-id "db"
                 :generation 1
                 :config "main"
                 :results (vector result)
                 :schemas nil
                 :rows (vector row)))
               (candidate
                (car (org-files-db-presentation--candidates presentation)))
               (visible (org-files-db-presentation--candidate-visible candidate)))
          (expect (get-text-property 0 'face visible)
                  :to-equal 'org-files-db-heading)))))

  (it "keeps row result context and configuration metadata on candidates"
    (let* ((result '((kind . "heading") (level . 1) (title . "Task")))
           (context '((kind . "tag") (value . "project")))
           (row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context context
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "project"
               :display-text "project"
               :role 'tag))))
           (presentation
            (org-files-db-presentation--make-presentation
             :version 3
             :database-id "db"
             :generation 1
             :config "work"
             :results (vector result)
             :schemas nil
             :rows (vector row)))
           (candidate (car (org-files-db-presentation--candidates presentation))))
      (expect (eq (get-text-property 0 'org-files-db-presentation-row candidate)
                  row)
              :to-equal t)
      (expect (eq (get-text-property 0 'org-files-db-result candidate)
                  result)
              :to-equal t)
      (expect (get-text-property 0 'org-files-db-row-context candidate)
              :to-equal context)
      (expect (get-text-property 0 'org-files-db-config candidate)
              :to-equal "work")))

  (it "resolves duplicate completion strings to the correct original result"
    (let* ((first '((kind . "heading") (level . 1) (title . "Same")))
           (second '((kind . "heading") (level . 1) (title . "Same")))
           (cell-1
            (org-files-db-presentation--make-presentation-cell
             :search-text "Same" :display-text "Same" :role 'title))
           (cell-2
            (org-files-db-presentation--make-presentation-cell
             :search-text "Same" :display-text "Same" :role 'title))
           (presentation
            (org-files-db-presentation--make-presentation
             :version 3
             :database-id "db"
             :generation 1
             :config "main"
             :results (vector first second)
             :schemas nil
             :rows
             (vector
              (org-files-db-presentation--make-presentation-row
               :result-index 0 :row-context nil :cells (vector cell-1))
              (org-files-db-presentation--make-presentation-row
               :result-index 1 :row-context nil :cells (vector cell-2)))))
           captured-candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _args)
                   (setq captured-candidates
                         (org-files-db-presentation--completion-candidates collection))
                   (substring-no-properties (cadr captured-candidates)))))
        (expect (eq (org-files-db-presentation--read presentation "Result: ")
                    second)
                :to-equal t))
      (expect (length captured-candidates) :to-equal 2)
      (expect (equal (car captured-candidates) (cadr captured-candidates))
              :to-equal nil)
      (expect (substring-no-properties
               (org-files-db-presentation--candidate-visible (car captured-candidates)))
              :to-equal "Same")
      (expect (substring-no-properties
               (org-files-db-presentation--candidate-visible (cadr captured-candidates)))
              :to-equal "Same")))

  (it "preserves Rust row order in completion metadata"
    (let* ((candidates '("b" "a"))
           (table (org-files-db-presentation--completion-table candidates))
           (metadata (funcall table "" nil 'metadata)))
      (expect (cdr (assq 'display-sort-function (cdr metadata)))
              :to-equal #'identity)
      (expect (cdr (assq 'cycle-sort-function (cdr metadata)))
              :to-equal #'identity)
      (expect (org-files-db-presentation--completion-candidates table)
              :to-equal candidates)))

  (it "does not recalculate Rust presentation data while building candidates"
    (let* ((result '((kind . "file") (title . "File")))
           (row
            (org-files-db-presentation--make-presentation-row
             :result-index 0
             :row-context nil
             :cells
             (vector
              (org-files-db-presentation--make-presentation-cell
               :search-text "File"
               :display-text "File   "
               :role 'title))))
           (presentation
            (org-files-db-presentation--make-presentation
             :version 3
             :database-id "db"
             :generation 1
             :config "main"
             :results (vector result)
             :schemas nil
             :rows (vector row))))
      (cl-letf (((symbol-function 'string-width)
                 (lambda (&rest _args) (signal 'error (list "width calculation must not run"))))
                ((symbol-function 'truncate-string-to-width)
                 (lambda (&rest _args) (signal 'error (list "truncation must not run")))))
        (expect (length (org-files-db-presentation--candidates presentation))
                :to-equal 1))))

  (it "stores the effective configuration on one-shot presentation results"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main"))
      (cl-letf (((symbol-function 'org-files-db-process--call-json)
                 (lambda (&rest _args)
                   (org-files-db-test--empty-wire))))
        (expect
         (org-files-db-presentation-config
          (org-files-db-query-results '(files) :config "work"))
         :to-equal "work")))))


(describe "public structural query command"
  (describe "with ad-hoc sources"
    (let (dir main calls)
      (before-each
        (setq dir (make-temp-file "org-files-db-adhoc-" t)
              org-files-db-test--directory dir
              main (org-files-db-test--config-file "main.toml")
              calls nil))

      (after-each
        (when (file-directory-p dir)
          (delete-directory dir t)))

      (cl-flet ((record-calls ()
                  (spy-on 'org-files-db-process--call-json :and-call-fake
                          (lambda (arguments &optional _input)
                            (push arguments calls)
                            (org-files-db-test--empty-wire)))))

        (it "passes ad-hoc sources as --source arguments"
          (let ((org-files-db-configs `(("main" . ,main)))
                (org-files-db-default-config "main")
                (query "(headings)"))
            (record-calls)
            (dolist (case `((() ("--config" ,main ,query))
                            ((:sources nil) ("--config" ,main ,query))
                            ((:sources ("/n/a.org"))
                             ("--source" "/n/a.org" "--config" ,main ,query))
                            ((:sources ("/n/a.org" "/n/dir") :recursive t)
                             ("--source" "/n/a.org" "--source" "/n/dir"
                              "--recursive" "--config" ,main ,query))
                            ((:sources ("rel.org"))
                             ("--source" ,(expand-file-name "rel.org" dir)
                              "--config" ,main ,query))))
              (pcase-let ((`(,keys ,expected) case)
                          (default-directory (file-name-as-directory dir)))
                (setq calls nil)
                (apply #'org-files-db-query-results '(headings) keys)
                (let ((arguments (car calls)))
                  (expect (cddr (member "--presentation-spec-json" arguments))
                          :to-equal expected)
                  (expect (cl-subseq arguments 0 3)
                          :to-equal '("query" "--format" "presentation-json"))
                  (expect (seq-some (lambda (argument)
                                      (string-prefix-p "--expect-" argument))
                                    arguments)
                          :to-be nil))))))

        (it "rejects :recursive without :sources and invalid :sources before a process"
          (let ((org-files-db-configs `(("main" . ,main)))
                (org-files-db-default-config "main"))
            (spy-on 'org-files-db-process--run-process :and-throw-error 'error)
            (spy-on 'org-files-db-process--call-json :and-throw-error 'error)
            (dolist (keys '((:recursive t)
                            (:sources nil :recursive t)
                            (:sources "/n/a.org")
                            (:sources ("/n/a.org" ""))
                            (:sources ("/n/a.org" nil))
                            (:sources (42))
                            (:sources (("/n/a.org")))
                            (:sources ("") :recursive t)))
              (expect (apply #'org-files-db-query-results '(headings) keys)
                      :to-throw 'user-error)
              (expect (apply #'org-files-db-show-query '(headings) keys)
                      :to-throw 'user-error))
            (expect 'org-files-db-process--run-process
                    :not :to-have-been-called)
            (expect 'org-files-db-process--call-json
                    :not :to-have-been-called)))

        (it "records sources and recursion in the presentation"
          (let ((org-files-db-configs `(("main" . ,main)))
                (org-files-db-default-config "main"))
            (record-calls)
            (let ((ad-hoc (org-files-db-query-results
                           '(headings) :sources '("/n/a.org" "/n/dir")
                           :recursive t))
                  (indexed (org-files-db-query-results '(headings))))
              (expect (org-files-db-presentation-sources ad-hoc)
                      :to-equal '("/n/a.org" "/n/dir"))
              (expect (org-files-db-presentation-recursive ad-hoc) :to-be t)
              (expect (org-files-db-presentation-ad-hoc-p ad-hoc) :to-be-truthy)
              (expect (org-files-db-presentation-sources indexed) :to-be nil)
              (expect (org-files-db-presentation-recursive indexed) :to-be nil)
              (expect (org-files-db-presentation-ad-hoc-p indexed) :to-be nil)
              (expect (org-files-db-presentation-ad-hoc-p nil) :to-be nil))))

        (it "omits --config for sources without any configuration"
          (let ((org-files-db-configs nil)
                (org-files-db-default-config nil))
            (record-calls)
            (let ((presentation (org-files-db-query-results
                                 '(headings) :sources '("/n/a.org"))))
              (expect (member "--config" (car calls)) :to-be nil)
              (expect (cddr (member "--presentation-spec-json" (car calls)))
                      :to-equal '("--source" "/n/a.org" "(headings)"))
              (expect (org-files-db-presentation-ad-hoc-p presentation)
                      :to-be-truthy))
            (expect (org-files-db-query-results '(headings))
                    :to-throw 'user-error)))

        (it "passes the selected or default configuration with sources"
          (let* ((other (org-files-db-test--config-file "other.toml"))
                 (org-files-db-configs `(("main" . ,main) ("other" . ,other)))
                 (org-files-db-default-config "main"))
            (record-calls)
            (org-files-db-query-results '(headings) :sources '("/n/a.org"))
            (org-files-db-query-results '(headings) :sources '("/n/a.org")
                                        :config "other")
            (expect (cadr (member "--config" (cadr calls))) :to-equal main)
            (expect (cadr (member "--config" (car calls))) :to-equal other)))

        (it "runs an ad-hoc query and selects a result"
          (let ((org-files-db-configs `(("main" . ,main)))
                (org-files-db-default-config "main")
                (org-files-db-cache-mode nil)
                selected)
            (spy-on 'org-files-db-process--call-json :and-call-fake
                    (lambda (arguments &optional _input)
                      (push arguments calls)
                      (org-files-db-test--fixture "headings")))
            (spy-on 'completing-read :and-call-fake
                    #'org-files-db-test--select-first-candidate)
            (org-files-db-query
             '(headings) :sources '("/n/a.org") :recursive t
             :action (lambda (record)
                       (setq selected
                             (list record
                                   (org-files-db-presentation-ad-hoc-p
                                    (org-files-db-current-presentation))))))
            (expect (cddr (member "--presentation-spec-json" (car calls)))
                    :to-equal `("--source" "/n/a.org" "--recursive"
                                "--config" ,main "(headings)"))
            (expect (org-files-db-record-p (car selected)) :to-be-truthy)
            (expect (cadr selected) :to-be-truthy))))

      (describe "default sources"
        (before-each
          (require 'dired)
          (spy-on 'read-file-name :and-return-value "/n/typed.org")
          (spy-on 'dired-get-marked-files
                  :and-return-value '("/n/a.org" "/n/dir")))

        (it "picks default ad-hoc sources from Dired, the visiting file or a prompt"
          (dolist (case `((dired ("/n/a.org" "/n/dir") 0 1)
                          (file (,(expand-file-name "visited.org" dir)) 0 0)
                          (plain ("/n/typed.org") 1 0)))
            (pcase-let ((`(,kind ,expected ,prompts ,marked) case))
              (spy-calls-reset 'dired-get-marked-files)
              (spy-calls-reset 'read-file-name)
              (with-temp-buffer
                (pcase kind
                  ('dired (setq major-mode 'dired-mode))
                  ('file (setq buffer-file-name
                               (expand-file-name "visited.org" dir))))
                (expect (org-files-db-query--read-sources) :to-equal expected))
              (expect (length (spy-calls-all 'read-file-name))
                      :to-equal prompts)
              (expect (length (spy-calls-all 'dired-get-marked-files))
                      :to-equal marked))))

        (it "refuses Dired without a file at point before any process"
          (spy-on 'org-files-db-process--call-json :and-throw-error 'error)
          (spy-on 'org-files-db-process--run-process :and-throw-error 'error)
          (dolist (marked '(nil (nil)))
            (spy-on 'dired-get-marked-files :and-return-value marked)
            (with-temp-buffer
              (setq major-mode 'dired-mode)
              (expect (org-files-db-query--read-sources)
                      :to-throw 'user-error '("No file at point"))))
          (expect 'org-files-db-process--call-json :not :to-have-been-called)
          (expect 'org-files-db-process--run-process
                  :not :to-have-been-called))

        (it "forwards the arguments of the ad-hoc query commands"
          (spy-on 'org-files-db-query)
          (spy-on 'org-files-db-show-query)
          (org-files-db-query-ad-hoc '(headings) '("/n/a.org") t)
          (org-files-db-show-query-ad-hoc '(files) '("/n/dir"))
          (let ((query-args (spy-calls-args-for 'org-files-db-query 0))
                (show-args (spy-calls-args-for 'org-files-db-show-query 0)))
            (expect (car query-args) :to-equal '(headings))
            (expect (plist-get (cdr query-args) :sources)
                    :to-equal '("/n/a.org"))
            (expect (plist-get (cdr query-args) :recursive) :to-be t)
            (expect (car show-args) :to-equal '(files))
            (expect (plist-get (cdr show-args) :sources) :to-equal '("/n/dir"))
            (expect (plist-get (cdr show-args) :recursive) :to-be nil)))

        (it "enables recursion with a prefix argument"
          (let ((org-files-db-configs `(("main" . ,main)))
                (org-files-db-default-config "main")
                (org-files-db-cache-mode nil)
                (file (expand-file-name "visited.org" dir)))
            (spy-on 'org-files-db-process--call-json :and-call-fake
                    (lambda (arguments &optional _input)
                      (push arguments calls)
                      (org-files-db-test--empty-wire)))
            (spy-on 'read-from-minibuffer :and-return-value "(headings)")
            (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity)
            (unwind-protect
                (dolist (prefix '((4) nil))
                  (setq calls nil)
                  (with-temp-buffer
                    (setq buffer-file-name file)
                    (let ((current-prefix-arg prefix))
                      (call-interactively #'org-files-db-show-query-ad-hoc)))
                  (let ((arguments (car calls)))
                    (expect (cadr (member "--source" arguments)) :to-equal file)
                    (expect (and (member "--recursive" arguments) t)
                            :to-equal (and prefix t))
                    (expect (cadr (member "--config" arguments)) :to-equal main)))
              (when (get-buffer "*org-files-db: query*")
                (kill-buffer "*org-files-db: query*"))))))))

  (it "opens filesystem query results with their own presentation defaults"
    (let* ((org-files-db-test--directory (make-temp-file "org-files-db-fs-" t))
           (main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-fs-files-columns '((file-path :width (fixed 45))))
           (org-files-db-fs-dirs-columns '((file-name :width (fixed 30))))
           (org-files-db-file-sort '((file-title)))
           (org-files-db-file-action (lambda (_) (error "Org file action ran"))))
      (unwind-protect
          (dolist (case '((fs-files find-file "/notes-test/notes/invoice.pdf")
                          (fs-dirs dired "/notes-test/notes/empty")))
            (pcase-let* ((`(,target ,open ,path) case)
                         (query (list target))
                         (wire (org-files-db-test--fixture-text
                                (format "presentation-v3-%s.json" target)))
                         (opened nil))
              (spy-on 'completing-read :and-call-fake
                      #'org-files-db-test--select-first-candidate)
              (spy-on open :and-call-fake (lambda (name &rest _) (setq opened name)))
              (spy-on 'org-files-db-process--run-process :and-call-fake
                      (lambda (arguments &optional _)
                        (expect (nth 2 arguments) :to-equal "query")
                        (expect (car (last arguments)) :to-equal (prin1-to-string query))
                        (let* ((json (cadr (member "--presentation-spec-json" arguments)))
                               (spec (org-files-db-process--parse-json json)))
                          (expect (mapcar (lambda (column) (alist-get 'name column))
                                          (alist-get 'columns spec))
                                  :to-equal
                                  (if (eq target 'fs-files)
                                      '("file-path")
                                    '("file-name")))
                          (expect (alist-get 'sort spec) :to-equal []))
                        (list :status 0 :stdout wire :stderr "")))
              (with-temp-buffer
                (expect (org-files-db-record-file (org-files-db-query query))
                        :to-equal path)
                (expect opened :to-equal path))))
        (delete-directory org-files-db-test--directory t))))

  (it "uses the target-specific default action for headings files and links"
    (dolist (case '(((headings) . headings)
                    ((files) . files)
                    ((links) . links)))
      (let* ((query (car case))
             (target (cdr case))
             (result `((kind . ,(symbol-name target))))
             (presentation
              (org-files-db-test--single-result-presentation result "main"))
             (called nil)
             (org-files-db-heading-action
              (lambda (value) (setq called (list 'headings value))))
             (org-files-db-file-action
              (lambda (value) (setq called (list 'files value))))
             (org-files-db-link-action
              (lambda (value) (setq called (list 'links value)))))
        (cl-letf (((symbol-function 'org-files-db-query-results)
                   (lambda (&rest _args) presentation))
                  ((symbol-function 'completing-read)
                   #'org-files-db-test--select-first-candidate))
          (expect (org-files-db-query query) :to-equal result)
          (expect (car called) :to-equal target)
          (expect (cadr called) :to-be result)))))

  (it "lets a per-call action override the target default"
    (let* ((result '((kind . "heading") (title . "Task")))
           (presentation
            (org-files-db-test--single-result-presentation result "main"))
           (default-called nil)
           (override-called nil)
           (org-files-db-heading-action
            (lambda (_value) (setq default-called t))))
      (cl-letf (((symbol-function 'org-files-db-query-results)
                 (lambda (&rest _args) presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (expect
         (org-files-db-query
          '(headings)
          :action (lambda (value) (setq override-called value)))
         :to-equal result)
        (expect default-called :to-equal nil)
        (expect override-called :to-be result))))

  (it "passes per-call presentation and configuration overrides to the data path"
    (let* ((result '((kind . "heading")))
           (presentation
            (org-files-db-test--single-result-presentation result "work"))
           (called-arguments nil)
           (org-files-db-heading-action #'ignore))
      (cl-letf (((symbol-function 'org-files-db-query-results)
                 (lambda (query &rest arguments)
                   (setq called-arguments (cons query arguments))
                   presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (org-files-db-query
         '(headings (not (done)))
         :config "work"
         :columns '((title :width (max 40)))
         :sort '((priority :direction asc))
         :row-source 'tags)
        (expect (car called-arguments)
                :to-equal '(headings (not (done))))
        (expect (plist-get (cdr called-arguments) :config)
                :to-equal "work")
        (expect (plist-get (cdr called-arguments) :columns)
                :to-equal '((title :width (max 40))))
        (expect (not (null (plist-member (cdr called-arguments) :sort)))
                :to-equal t)
        (expect (plist-get (cdr called-arguments) :sort)
                :to-equal '((priority :direction asc)))
        (expect (plist-get (cdr called-arguments) :row-source)
                :to-equal 'tags))))

  (it "passes effective hidden visibility through the query command"
    (let* ((result '((kind . "file")))
           (presentation
            (org-files-db-test--single-result-presentation result "main"))
           (called-arguments nil)
           (org-files-db-file-action #'ignore))
      (cl-letf (((symbol-function 'org-files-db-query-results)
                 (lambda (query &rest arguments)
                   (setq called-arguments (cons query arguments))
                   presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (org-files-db-query '(fs-files) :show-hidden t :action #'ignore))
      (expect (plist-member (cdr called-arguments) :show-hidden)
              :to-be-truthy)
      (expect (plist-get (cdr called-arguments) :show-hidden)
              :to-be t)))

  (it "provides the effective configuration only while the action runs"
    (let* ((result '((kind . "file") (path . "/tmp/example.org")))
           (presentation
            (org-files-db-test--single-result-presentation result "work"))
           (seen-config nil)
           (org-files-db-file-action
            (lambda (_value)
              (setq seen-config (org-files-db-current-config)))))
      (expect (org-files-db-current-config) :to-equal nil)
      (cl-letf (((symbol-function 'org-files-db-query-results)
                 (lambda (&rest _args) presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (expect (org-files-db-query '(files)) :to-equal result))
      (expect seen-config :to-equal "work")
      (expect (org-files-db-current-config) :to-equal nil)))

  (it "uses the default configuration for an interactive query without a prefix"
    (let* ((result '((kind . "heading")))
           (presentation
            (org-files-db-test--single-result-presentation result "main"))
           (seen-prefix 'unset)
           (seen-config nil)
           (org-files-db-heading-action #'ignore))
      (cl-letf (((symbol-function 'org-files-db-query--read-query)
                 (lambda () '(headings)))
                ((symbol-function 'org-files-db-process--interactive-config-name)
                 (lambda (&optional prefix)
                   (setq seen-prefix prefix)
                   "main"))
                ((symbol-function 'org-files-db-query-results)
                 (lambda (_query &rest arguments)
                   (setq seen-config (plist-get arguments :config))
                   presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (let ((current-prefix-arg nil))
          (call-interactively #'org-files-db-query)))
      (expect seen-prefix :to-equal nil)
      (expect seen-config :to-equal "main")))

  (it "lets an interactive prefix select another configuration"
    (let* ((result '((kind . "heading")))
           (presentation
            (org-files-db-test--single-result-presentation result "work"))
           (seen-prefix nil)
           (seen-config nil)
           (org-files-db-heading-action #'ignore))
      (cl-letf (((symbol-function 'org-files-db-query--read-query)
                 (lambda () '(headings)))
                ((symbol-function 'org-files-db-process--interactive-config-name)
                 (lambda (&optional prefix)
                   (setq seen-prefix prefix)
                   "work"))
                ((symbol-function 'org-files-db-query-results)
                 (lambda (_query &rest arguments)
                   (setq seen-config (plist-get arguments :config))
                   presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (let ((current-prefix-arg '(4)))
          (call-interactively #'org-files-db-query)))
      (expect seen-prefix :to-equal '(4))
      (expect seen-config :to-equal "work")))

  (it "does not print the selected result from the query command"
    (let* ((result '((kind . "heading") (title . "Private data")))
           (presentation
            (org-files-db-test--single-result-presentation result "main"))
           (messages nil)
           (org-files-db-heading-action #'ignore))
      (cl-letf (((symbol-function 'org-files-db-query-results)
                 (lambda (&rest _args) presentation))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate)
                ((symbol-function 'message)
                 (lambda (&rest args) (push args messages))))
        (expect (org-files-db-query '(headings)) :to-equal result))
      (expect messages :to-equal nil)))

  (it "rejects a non-callable action before execution"
    (cl-letf (((symbol-function 'org-files-db-query-results)
               (lambda (&rest _args)
                 (signal 'error (list "Query must not run for an invalid action"))))
              ((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (signal 'error (list "Completion must not run for an invalid action")))))
      (expect (org-files-db-query '(headings) :action 'not-a-function)
              :to-throw 'user-error))))


(describe "watcher lifecycle management"
  (before-each
    (setq org-files-db-watch-mode nil
          org-files-db-watch--activation nil))

  (after-each
    (setq org-files-db-watch-mode nil
          org-files-db-watch--activation nil))

  (it "detects an external watcher through the read-only view probe"
    (let (arguments)
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 (lambda (value)
                   (setq arguments value)
                   '(:status 1
                             :stdout ""
                             :stderr "presentation view request failed (view_not_found): presentation view `__org-files-db-emacs-watcher-probe__` is not registered\n"))))
        (expect (org-files-db-watch--probe-active-p "/tmp/config.toml")
                :to-equal t))
      (expect arguments
              :to-equal
              '("view" "show" "--config" "/tmp/config.toml"
                "__org-files-db-emacs-watcher-probe__"))))

  (it "treats a watcher control connection failure as no active watcher"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (_arguments)
                 '(:status 1
                           :stdout ""
                           :stderr "failed to connect to the active watcher presentation view registry at /tmp/view.sock: No such file or directory\n"))))
      (expect (org-files-db-watch--probe-active-p "/tmp/config.toml")
              :to-equal nil)))

  (it "rejects watcher probe errors that do not mean absence"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               (lambda (_arguments)
                 '(:status 1
                           :stdout ""
                           :stderr "invalid configuration\n"))))
      (expect (org-files-db-watch--probe-active-p "/tmp/config.toml")
              :to-throw 'org-files-db-cli-error)))

  (it "starts missing watchers and keeps external watchers"
    (let (started)
      (cl-letf (((symbol-function 'org-files-db-watch--configured-targets)
                 (lambda ()
                   '(("main" . "/tmp/main.toml")
                     ("work" . "/tmp/work.toml"))))
                ((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (file) (equal file "/tmp/main.toml")))
                ((symbol-function 'org-files-db-watch--start-owned-watcher)
                 (lambda (name file)
                   (push name started)
                   (org-files-db-watch--entry-create
                    :config name
                    :config-file file
                    :ownership 'owned
                    :state 'ready
                    :process 'work-process))))
        (let ((snapshot (org-files-db-watch--activate)))
          (expect started :to-equal '("work"))
          (expect (length snapshot) :to-equal 2)
          (expect (org-files-db-watch--entry-ownership (car snapshot))
                  :to-equal 'external)
          (expect (org-files-db-watch--entry-ownership (cadr snapshot))
                  :to-equal 'owned)))))

  (it "rolls back owned watchers after partial activation failure"
    (let (stopped caught)
      (cl-letf (((symbol-function 'org-files-db-watch--configured-targets)
                 (lambda ()
                   '(("main" . "/tmp/main.toml")
                     ("work" . "/tmp/work.toml"))))
                ((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (_file) nil))
                ((symbol-function 'org-files-db-watch--start-owned-watcher)
                 (lambda (name file)
                   (if (equal name "work")
                       (signal 'org-files-db-error
                               '("Cannot start work watcher"))
                     (org-files-db-watch--entry-create
                      :config name
                      :config-file file
                      :ownership 'owned
                      :state 'ready
                      :process 'main-process))))
                ((symbol-function 'org-files-db-watch--stop-owned-entry)
                 (lambda (entry)
                   (push (org-files-db-watch--entry-config entry) stopped))))
        (condition-case err
            (org-files-db-watch--activate)
          (org-files-db-error
           (setq caught err)))
        (expect (car caught) :to-equal 'org-files-db-error)
        (expect (cadr caught) :to-equal "Cannot start work watcher")
        (expect stopped :to-equal '("main"))
        (expect org-files-db-watch--activation :to-equal nil))))

  (it "stops only Emacs-owned watcher entries"
    (let ((owned
           (org-files-db-watch--entry-create
            :config "main"
            :config-file "/tmp/main.toml"
            :ownership 'owned
            :state 'ready
            :process 'main-process))
          (external
           (org-files-db-watch--entry-create
            :config "work"
            :config-file "/tmp/work.toml"
            :ownership 'external
            :state 'ready
            :process nil))
          stopped)
      (cl-letf (((symbol-function 'org-files-db-watch--stop-owned-entry)
                 (lambda (entry)
                   (push (org-files-db-watch--entry-config entry) stopped))))
        (org-files-db-watch--stop-owned-entries (list owned external)))
      (expect stopped :to-equal '("main"))))

  (it "uses the activation snapshot when stopping"
    (let* ((entry
            (org-files-db-watch--entry-create
             :config "main"
             :config-file "/tmp/old.toml"
             :ownership 'owned
             :state 'ready
             :process 'old-process))
           (org-files-db-watch--activation (list entry))
           (org-files-db-configs '(("new" . "/tmp/new.toml")))
           stopped)
      (cl-letf (((symbol-function 'org-files-db-watch--stop-owned-entry)
                 (lambda (value)
                   (push (org-files-db-watch--entry-config-file value)
                         stopped))))
        (org-files-db-watch--deactivate))
      (expect stopped :to-equal '("/tmp/old.toml"))
      (expect org-files-db-watch--activation :to-equal nil)))

  (it "keeps startup diagnostics until activation reports the failure"
    (let* ((stderr (generate-new-buffer " *org-files-db-watch-startup-error*"))
           (entry
            (org-files-db-watch--entry-create
             :config "main"
             :config-file "/tmp/main.toml"
             :ownership 'owned
             :state 'starting
             :process 'watcher))
           cleaned)
      (with-current-buffer stderr
        (insert "Cannot open configured source\n"))
      (cl-letf (((symbol-function 'process-status)
                 (lambda (_process) 'exit))
                ((symbol-function 'process-get)
                 (lambda (_process key)
                   (pcase key
                     ('org-files-db-watch--entry entry)
                     ('org-files-db-watch--expected-stop nil)
                     ('org-files-db-watch--starting t)
                     ('org-files-db-watch--stderr-buffer stderr))))
                ((symbol-function 'org-files-db-watch--cleanup-process-buffers)
                 (lambda (_process) (setq cleaned t))))
        (org-files-db-watch--sentinel
         'watcher "exited abnormally with code 1\n"))
      (expect cleaned :to-equal nil)
      (expect (buffer-live-p stderr) :to-equal t)
      (expect (org-files-db-watch--entry-state entry) :to-equal 'failed)
      (expect (org-files-db-watch--entry-failure entry)
              :to-match "Cannot open configured source")
      (kill-buffer stderr)))

  (it "records unexpected watcher exits without restarting"
    (let* ((entry
            (org-files-db-watch--entry-create
             :config "main"
             :config-file "/tmp/main.toml"
             :ownership 'owned
             :state 'ready
             :process 'watcher))
           (org-files-db-watch-mode t)
           warning)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _args)
                   (setq warning message)))
                ((symbol-function 'org-files-db-watch--start-owned-watcher)
                 (lambda (&rest _args)
                   (signal 'error (list "Unexpected restart")))))
        (org-files-db-watch--record-unexpected-exit
         entry "exited abnormally with code 1" "watcher failed"))
      (expect (org-files-db-watch--entry-state entry) :to-equal 'failed)
      (expect (org-files-db-watch--entry-failure entry)
              :to-match "watcher failed")
      (expect warning :to-match "Watcher for configuration `main' exited unexpectedly")))

  (it "runs exit cleanup hooks before stopping owned watchers"
    (let* ((order nil)
           (entry
            (org-files-db-watch--entry-create
             :config "main"
             :config-file "/tmp/main.toml"
             :ownership 'owned
             :state 'ready
             :process 'watcher))
           (org-files-db-watch--activation (list entry))
           (org-files-db-watch--before-exit-hook
            (list (lambda () (push 'views order)))))
      (cl-letf (((symbol-function 'org-files-db-watch--stop-owned-entry)
                 (lambda (_entry) (push 'watcher order))))
        (org-files-db-watch--cleanup-at-exit))
      (expect (nreverse order) :to-equal '(views watcher))
      (expect org-files-db-watch--activation :to-equal nil)))

  (it "starts and stops through the public mode commands"
    (let (events)
      (cl-letf (((symbol-function 'org-files-db-watch--activate)
                 (lambda () (push 'start events)))
                ((symbol-function 'org-files-db-watch--deactivate)
                 (lambda () (push 'stop events))))
        (org-files-db-watch-start)
        (expect org-files-db-watch-mode :to-equal t)
        (org-files-db-watch-stop)
        (expect org-files-db-watch-mode :to-equal nil))
      (expect (nreverse events) :to-equal '(start stop))))

  (it "keeps watch mode disabled when activation fails"
    (let ((org-files-db-watch-mode nil)
          (org-files-db-watch--activation nil)
          caught)
      (cl-letf (((symbol-function 'org-files-db-watch--activate)
                 (lambda ()
                   (signal 'org-files-db-error
                           '("Watcher startup failed")))))
        (condition-case err
            (org-files-db-watch-mode 1)
          (org-files-db-error
           (setq caught err))))
      (expect (car caught) :to-equal 'org-files-db-error)
      (expect org-files-db-watch-mode :to-equal nil)
      (expect org-files-db-watch--activation :to-equal nil)))

  (it "does not reactivate an already active watch mode"
    (let ((org-files-db-watch-mode nil)
          (org-files-db-watch--activation nil)
          activations)
      (cl-letf (((symbol-function 'org-files-db-watch--activate)
                 (lambda ()
                   (push 'activate activations)
                   (setq org-files-db-watch--activation '(snapshot))
                   org-files-db-watch--activation))
                ((symbol-function 'org-files-db-watch--deactivate)
                 #'ignore))
        (org-files-db-watch-mode 1)
        (org-files-db-watch-mode 1))
      (expect activations :to-equal '(activate))))

  (it "recognizes the exact Rust watcher readiness line"
    (let ((buffer (generate-new-buffer " *org-files-db-watch-ready*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "watcher ready\n"))
            (expect (not (null (org-files-db-watch--ready-p buffer)))
                    :to-equal t))
        (when (buffer-live-p buffer)
          (kill-buffer buffer)))))

  (it "accepts process output until the ready marker arrives"
    (let ((live t)
          command
          stdout-buffer
          stderr-buffer
          accepted)
      (cl-letf (((symbol-function 'org-files-db-process--resolve-executable)
                 (lambda () "/opt/bin/orgfdb"))
                ((symbol-function 'make-process)
                 (lambda (&rest properties)
                   (setq command (plist-get properties :command)
                         stdout-buffer (plist-get properties :buffer)
                         stderr-buffer (plist-get properties :stderr))
                   'watcher-process))
                ((symbol-function 'process-live-p)
                 (lambda (_process) live))
                ((symbol-function 'process-put)
                 (lambda (&rest _args) nil))
                ((symbol-function 'process-exit-status)
                 (lambda (_process) 1))
                ((symbol-function 'accept-process-output)
                 (lambda (process &rest _args)
                   (push process accepted)
                   (with-current-buffer stderr-buffer
                     (insert "watcher ready\n"))
                   t)))
        (let ((entry
               (org-files-db-watch--start-owned-watcher
                "main" "/tmp/main.toml")))
          (expect command
                  :to-equal
                  '("/opt/bin/orgfdb" "watch" "--config" "/tmp/main.toml"))
          (expect (org-files-db-watch--entry-state entry) :to-equal 'ready)
          (expect (org-files-db-watch--entry-process entry)
                  :to-equal 'watcher-process)
          (expect accepted :to-contain nil)))
      (when (buffer-live-p stdout-buffer)
        (kill-buffer stdout-buffer))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))))

  (it "times out watcher startup instead of waiting forever"
    (let ((org-files-db-watch-startup-timeout 0)
          (live t)
          stdout-buffer
          stderr-buffer)
      (cl-letf (((symbol-function 'org-files-db-process--resolve-executable)
                 (lambda () "/opt/bin/orgfdb"))
                ((symbol-function 'make-process)
                 (lambda (&rest properties)
                   (setq stdout-buffer (plist-get properties :buffer)
                         stderr-buffer (plist-get properties :stderr))
                   'watcher-process))
                ((symbol-function 'process-live-p)
                 (lambda (_process) live))
                ((symbol-function 'process-put)
                 (lambda (&rest _args) nil))
                ((symbol-function 'org-files-db-watch--cleanup-process-buffers)
                 #'ignore)
                ((symbol-function 'accept-process-output)
                 (lambda (&rest _args) nil))
                ((symbol-function 'interrupt-process)
                 (lambda (_process) (setq live nil))))
        (expect
         (org-files-db-watch--start-owned-watcher
          "main" "/tmp/main.toml")
         :to-throw 'org-files-db-error))
      (when (buffer-live-p stdout-buffer)
        (kill-buffer stdout-buffer))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer)))))



(describe "predefined views and Rust cache integration"
  (before-each
    (org-files-db-views--candidate-cache-clear)
    (spy-on 'org-files-db-views--candidate-key
            :and-return-value '("db" 1 "signature" "2026-01-01"))
    (setq org-files-db-test--directory
          (make-temp-file "org-files-db-views-test-" t)
          org-files-db-cache-mode nil
          org-files-db-cache--activation nil
          org-files-db-watch-mode nil
          org-files-db-watch--activation nil))

  (after-each
    (setq org-files-db-cache-mode nil
          org-files-db-cache--activation nil
          org-files-db-watch-mode nil
          org-files-db-watch--activation nil)
    (when (file-directory-p org-files-db-test--directory)
      (delete-directory org-files-db-test--directory t)))

  (it "resolves flat views with inherited defaults and cache disabled by default"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-columns '((title)))
           (org-files-db-heading-sort '((title :direction asc)))
           (org-files-db-heading-action #'ignore)
           (view '("tasks" :query (headings)))
           (resolved (org-files-db-views--resolve view)))
      (expect (org-files-db-views--resolved-name resolved)
              :to-equal "tasks")
      (expect (org-files-db-views--resolved-config resolved)
              :to-equal "main")
      (expect (org-files-db-views--resolved-config-file resolved)
              :to-equal (expand-file-name main))
      (expect (org-files-db-views--resolved-query resolved)
              :to-equal '(headings))
      (expect (org-files-db-views--resolved-columns resolved)
              :to-equal '((title)))
      (expect (org-files-db-views--resolved-sort resolved)
              :to-equal '((title :direction asc)))
      (expect (org-files-db-views--resolved-show-hidden resolved)
              :to-equal nil)
      (expect (org-files-db-views--resolved-cache resolved)
              :to-equal nil)
      (expect (org-files-db-views--resolved-action resolved)
              :to-equal #'ignore)
      (expect (org-files-db-views--resolved-p resolved) :to-equal t)))

  (it "inherits and overrides hidden visibility in filesystem views"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-show-hidden t)
           (org-files-db-views
            '(("inherited" :query (fs-files))
              ("hidden" :query (fs-files) :show-hidden nil)
              ("org" :query (headings) :show-hidden t))))
      (expect (org-files-db-views--resolved-show-hidden
               (org-files-db-views--resolve (nth 0 org-files-db-views)))
              :to-be t)
      (expect (org-files-db-views--resolved-show-hidden
               (org-files-db-views--resolve (nth 1 org-files-db-views)))
              :to-be nil)
      (expect (org-files-db-views--resolved-show-hidden
               (org-files-db-views--resolve (nth 2 org-files-db-views)))
              :to-be nil)))

  (it "passes filesystem view defaults and explicit columns to the query"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-fs-files-columns '((file-path :width (fixed 45))))
           (org-files-db-fs-dirs-columns '((file-name :width (fixed 30))))
           (org-files-db-views
            '(("files" :query (fs-files) :action ignore)
              ("dirs" :query (fs-dirs) :action ignore)
              ("dirs-custom" :query (fs-dirs) :columns ((file-dir))
               :action ignore)))
           seen)
      (cl-letf (((symbol-function 'org-files-db-query)
                 (lambda (query &rest arguments)
                   (setq seen (cons query arguments))
                   'selected)))
        (org-files-db-view "files")
        (expect (car seen) :to-equal '(fs-files))
        (expect (plist-get (cdr seen) :columns)
                :to-equal '((file-path :width (fixed 45))))
        (org-files-db-view "dirs")
        (expect (car seen) :to-equal '(fs-dirs))
        (expect (plist-get (cdr seen) :columns)
                :to-equal '((file-name :width (fixed 30))))
        (org-files-db-view "dirs-custom")
        (expect (car seen) :to-equal '(fs-dirs))
        (expect (plist-get (cdr seen) :columns) :to-equal '((file-dir))))))

  (it "rejects missing queries, unsupported keys, duplicate keys, and invalid cache values"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main"))
      (dolist (views
               '((("missing-query" :cache t))
                 (("unknown-key" :query (headings) :future t))
                 (("duplicate-key" :query (headings) :cache t :cache nil))
                 (("bad-cache" :query (headings) :cache yes))))
        (let ((org-files-db-views views))
          (expect (org-files-db-views--validate-views)
                  :to-throw 'user-error)))))

  (it "runs cache-enabled views through the normal query path when cache mode is disabled"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-columns '((title)))
           (org-files-db-heading-sort nil)
           (org-files-db-views
            '(("tasks" :query (headings) :cache t :action ignore)))
           seen)
      (cl-letf (((symbol-function 'org-files-db-query)
                 (lambda (query &rest arguments)
                   (setq seen (cons query arguments))
                   'selected)))
        (expect (org-files-db-view "tasks") :to-equal 'selected))
      (expect (car seen) :to-equal '(headings))
      (expect (plist-get (cdr seen) :config) :to-equal "main")
      (expect (plist-get (cdr seen) :columns) :to-equal '((title)))
      (expect (plist-get (cdr seen) :sort) :to-equal nil)
      (expect (plist-get (cdr seen) :action) :to-equal #'ignore)))

  (it "keeps non-cached views on the one-shot path while cache mode is active"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("fresh" :query (headings) :cache nil :action ignore)))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create :entries nil))
           seen)
      (cl-letf (((symbol-function 'org-files-db-query)
                 (lambda (query &rest arguments)
                   (setq seen (cons query arguments))
                   'selected))
                ((symbol-function 'org-files-db-cache--read-entry)
                 (lambda (&rest _args)
                   (signal 'error (list "Cached read must not run")))))
        (expect (org-files-db-view "fresh") :to-equal 'selected))
      (expect (car seen) :to-equal '(headings))
      (expect (plist-get (cdr seen) :config) :to-equal "main")))

  (it "asks for a view name during interactive use"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views '(("tasks" :query (headings))))
           prompt
           collection
           selected)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (value choices &rest _args)
                   (setq prompt value
                         collection choices)
                   "tasks"))
                ((symbol-function 'org-files-db-query)
                 (lambda (&rest _args)
                   (setq selected t)
                   'result)))
        (expect (call-interactively #'org-files-db-view)
                :to-equal 'result))
      (expect prompt :to-equal "org-files-db view: ")
      (expect collection :to-equal '("tasks"))
      (expect selected :to-equal t)))

  (it "creates stable private Rust names inside one Emacs session"
    (let ((org-files-db-cache--session-id "session-a"))
      (expect (org-files-db-cache--rust-name "open tasks")
              :to-equal
              (org-files-db-cache--rust-name "open tasks"))
      (expect (org-files-db-cache--rust-name "open tasks")
              :to-match "\\`__org-files-db-emacs-session-a-")
      (expect
       (equal (org-files-db-cache--rust-name "open tasks")
              (org-files-db-cache--rust-name "closed tasks"))
       :to-equal nil)))

  (it "registers only cache-enabled views and stores resolved action requirements"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-columns '((title)))
           (org-files-db-heading-sort '((title :direction asc)))
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t)
              ("fresh" :query (headings))))
           (org-files-db-cache--session-id "test-session")
           registered)
      (cl-letf (((symbol-function 'org-files-db-watch-start)
                 (lambda () (setq org-files-db-watch-mode t)))
                ((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (_file) t))
                ((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments)
                   (push arguments registered)
                   '((status . "registered")))))
        (org-files-db-cache-mode 1))
      (let* ((activation org-files-db-cache--activation)
             (entries
              (org-files-db-cache--activation-entries activation))
             (entry (car entries))
             (resolved (org-files-db-cache--entry-resolved entry))
             (arguments (car registered)))
        (expect org-files-db-cache-mode :to-equal t)
        (expect org-files-db-watch-mode :to-equal t)
        (expect (length entries) :to-equal 1)
        (expect (org-files-db-views--resolved-name resolved)
                :to-equal "cached")
        (expect (org-files-db-views--resolved-columns resolved)
                :to-equal '((title)))
        (expect (org-files-db-views--resolved-sort resolved)
                :to-equal '((title :direction asc)))
        (expect (org-files-db-cache--entry-rust-name entry)
                :to-match "test-session")
        (expect arguments :to-contain "view")
        (expect arguments :to-contain "register")
        (expect arguments :not :to-contain "--include"))))

  (it "passes filesystem hidden visibility into cache registrations and identity"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-show-hidden t)
           (org-files-db-views
            '(("inherited" :query (fs-files) :cache t)
              ("explicit" :query (fs-files) :cache t :show-hidden nil)))
           registered)
      (cl-letf (((symbol-function 'org-files-db-watch-start)
                 (lambda () (setq org-files-db-watch-mode t)))
                ((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (_file) t))
                ((symbol-function 'org-files-db-process--call-json)
                 (lambda (arguments &optional _input)
                   (push arguments registered)
                   '((status . "registered")))))
        (org-files-db-cache-mode 1))
      (let ((inherited
             (seq-find
              (lambda (arguments)
                (cl-some
                 (lambda (argument)
                   (and (stringp argument)
                        (string-match-p "inherited" argument)))
                 arguments))
              registered))
            (explicit
             (seq-find
              (lambda (arguments)
                (cl-some
                 (lambda (argument)
                   (and (stringp argument)
                        (string-match-p "explicit" argument)))
                 arguments))
              registered)))
        (expect inherited :to-be-truthy)
        (expect (member "--hidden" inherited) :to-be-truthy)
        (expect explicit :to-be-truthy)
        (expect (member "--hidden" explicit) :to-be nil))
      (setq org-files-db-show-hidden nil)
      (let (caught)
        (condition-case err
            (org-files-db-view "inherited")
          (user-error (setq caught err)))
        (expect (error-message-string caught)
                :to-match "restart org-files-db-cache-mode"))))

  (it "rolls back registrations and watch mode after cache activation failure"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (work (org-files-db-test--config-file "work.toml"))
           (org-files-db-configs `(("main" . ,main) ("work" . ,work)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("one" :query (headings) :cache t)
              ("two" :config "work" :query (headings) :cache t)))
           registered
           removed
           stopped
           caught)
      (cl-letf (((symbol-function 'org-files-db-watch-start)
                 (lambda () (setq org-files-db-watch-mode t)))
                ((symbol-function 'org-files-db-watch-stop)
                 (lambda ()
                   (setq stopped t
                         org-files-db-watch-mode nil)))
                ((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (_file) t))
                ((symbol-function 'org-files-db-cache--register-entry)
                 (lambda (entry)
                   (let ((name
                          (org-files-db-views--resolved-name
                           (org-files-db-cache--entry-resolved entry))))
                     (if registered
                         (signal 'org-files-db-error '("Registration failed"))
                       (push name registered)))))
                ((symbol-function 'org-files-db-cache--remove-entry)
                 (lambda (entry)
                   (push
                    (org-files-db-views--resolved-name
                     (org-files-db-cache--entry-resolved entry))
                    removed))))
        (condition-case err
            (org-files-db-cache-mode 1)
          (org-files-db-error (setq caught err))))
      (expect (car caught) :to-equal 'org-files-db-error)
      (expect registered :to-equal '("one"))
      (expect removed :to-equal '("one" "two"))
      (expect stopped :to-equal t)
      (expect org-files-db-cache-mode :to-equal nil)
      (expect org-files-db-watch-mode :to-equal nil)
      (expect org-files-db-cache--activation :to-equal nil)))

  (it "does not stop a pre-existing watch mode after cache activation failure"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t)))
           (org-files-db-watch-mode t)
           stopped
           caught)
      (cl-letf (((symbol-function 'org-files-db-watch--probe-active-p)
                 (lambda (_file) t))
                ((symbol-function 'org-files-db-watch-stop)
                 (lambda () (setq stopped t)))
                ((symbol-function 'org-files-db-cache--register-entry)
                 (lambda (_entry)
                   (signal 'org-files-db-error '("Registration failed"))))
                ((symbol-function 'org-files-db-cache--remove-entry)
                 #'ignore))
        (condition-case err
            (org-files-db-cache-mode 1)
          (org-files-db-error (setq caught err))))
      (expect (car caught) :to-equal 'org-files-db-error)
      (expect stopped :to-equal nil)
      (expect org-files-db-watch-mode :to-equal t)))

  (it "removes registrations from the activation snapshot instead of current views"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t)))
           (resolved (org-files-db-views--resolve (car org-files-db-views)))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private-old"))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create
             :entries (list entry)))
           removed)
      (setq org-files-db-views
            '(("cached" :query (files) :cache t)))
      (cl-letf (((symbol-function 'org-files-db-cache--remove-entry)
                 (lambda (value)
                   (push (org-files-db-cache--entry-rust-name value)
                         removed))))
        (org-files-db-cache-mode -1))
      (expect removed :to-equal '("private-old"))
      (expect org-files-db-cache--activation :to-equal nil)))

  (it "uses the cached presentation path for an active cached view"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t :action ignore)))
           (resolved (org-files-db-views--resolve (car org-files-db-views)))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private"))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create
             :entries (list entry)))
           (result '((kind . "heading") (title . "Task")))
           (presentation
            (org-files-db-test--single-result-presentation result "main")))
      (cl-letf (((symbol-function 'org-files-db-cache--read-entry)
                 (lambda (_entry) presentation))
                ((symbol-function 'org-files-db-query)
                 (lambda (&rest _args)
                   (signal 'error (list "One-shot fallback must not run"))))
                ((symbol-function 'completing-read)
                 #'org-files-db-test--select-first-candidate))
        (expect (org-files-db-view "cached") :to-equal result))))

  (it "requires a cache-mode restart after a cached definition changes"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-columns '((title)))
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t :action ignore)))
           (resolved (org-files-db-views--resolve (car org-files-db-views)))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private"))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create
             :entries (list entry)))
           caught)
      (setq org-files-db-heading-columns '((outline-path)))
      (condition-case err
          (org-files-db-view "cached")
        (user-error (setq caught err)))
      (expect (error-message-string caught)
              :to-match "restart org-files-db-cache-mode")))

  (it "opens a cached filesystem view from completion and a result buffer"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-views '(("directories" :query (fs-dirs) :cache t)))
           (wire (org-files-db-test--fixture-text "presentation-v3-fs-dirs.json"))
           (path "/notes-test/notes/empty")
           registered reads opened buffer)
      (spy-on 'org-files-db-watch-start
              :and-call-fake (lambda () (setq org-files-db-watch-mode t)))
      (spy-on 'org-files-db-watch--probe-active-p :and-return-value t)
      (spy-on 'org-files-db-process--run-process
              :and-call-fake
              (lambda (arguments &optional _)
                (let ((stdout
                       (pcase (cadr (member "view" arguments))
                         ("register"
                          (setq registered (car (last arguments)))
                          "{}")
                         ("read" (push (car (last arguments)) reads) wire)
                         ("remove" "{}")
                         (_ (error "Unexpected process arguments: %S" arguments)))))
                  (list :status 0 :stdout stdout :stderr ""))))
      (spy-on 'completing-read :and-call-fake
              #'org-files-db-test--select-first-candidate)
      (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity)
      (spy-on 'dired :and-call-fake (lambda (name &rest _) (push name opened)))
      (unwind-protect
          (progn
            (org-files-db-cache-mode 1)
            (expect registered :to-equal "(fs-dirs)")
            (expect (org-files-db-record-file (org-files-db-view "directories"))
                    :to-equal path)
            (setq buffer (org-files-db-show-view "directories"))
            (with-current-buffer buffer
              (expect (buffer-string) :to-match "empty")
              (call-interactively (key-binding (kbd "RET"))))
            (expect opened :to-equal (list path path))
            (expect (length reads) :to-equal 1))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (org-files-db-cache-mode -1))))

  (it "re-registers the stored snapshot once after view_not_found"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t)))
           (resolved (org-files-db-views--resolve (car org-files-db-views)))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private"))
           (reads 0)
           (registrations 0))
      (cl-letf (((symbol-function 'org-files-db-cache--view-read-result)
                 (lambda (_entry)
                   (setq reads (1+ reads))
                   (if (= reads 1)
                       '(:status 1 :stdout ""
                                 :stderr "presentation view request failed (view_not_found): presentation view `private' is not registered")
                     (list :status 0
                           :stdout (org-files-db-test--empty-presentation-json)
                           :stderr ""))))
                ((symbol-function 'org-files-db-cache--register-entry)
                 (lambda (value)
                   (expect value :to-be entry)
                   (setq registrations (1+ registrations)))))
        (let ((presentation
               (org-files-db-cache--read-entry entry)))
          (expect (org-files-db-presentation-config presentation)
                  :to-equal "main")))
      (expect reads :to-equal 2)
      (expect registrations :to-equal 1)))

  (it "does not fall back to a one-shot query on cached read errors"
    (let* ((main (org-files-db-test--config-file "main.toml"))
           (org-files-db-configs `(("main" . ,main)))
           (org-files-db-default-config "main")
           (org-files-db-heading-action #'ignore)
           (org-files-db-views
            '(("cached" :query (headings) :cache t :action ignore)))
           (resolved (org-files-db-views--resolve (car org-files-db-views)))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private"))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create
             :entries (list entry)))
           fallback
           caught)
      (cl-letf (((symbol-function 'org-files-db-cache--view-read-result)
                 (lambda (_entry)
                   '(:status 1 :stdout "" :stderr "cache rebuild failed")))
                ((symbol-function 'org-files-db-query)
                 (lambda (&rest _args) (setq fallback t))))
        (condition-case err
            (org-files-db-view "cached")
          (org-files-db-cli-error (setq caught err))))
      (expect (car caught) :to-equal 'org-files-db-cli-error)
      (expect fallback :to-equal nil)))

  (it "prevents watch-mode shutdown while cache mode is active"
    (let ((org-files-db-watch-mode t)
          (org-files-db-cache-mode t)
          (org-files-db-watch--activation '(snapshot))
          caught)
      (condition-case err
          (org-files-db-watch-mode -1)
        (user-error (setq caught err)))
      (expect (error-message-string caught)
              :to-match "Disable org-files-db-cache-mode")
      (expect org-files-db-watch-mode :to-equal t)))

  (it "cache-stop with an argument disables cache before watch mode"
    (let ((org-files-db-cache-mode t)
          order)
      (cl-letf (((symbol-function 'org-files-db-cache-mode)
                 (lambda (value)
                   (push (list 'cache value) order)
                   (setq org-files-db-cache-mode nil)))
                ((symbol-function 'org-files-db-watch-stop)
                 (lambda () (push 'watch order))))
        (org-files-db-cache-stop t))
      (expect (nreverse order)
              :to-equal '((cache -1) watch))))

  (it "removes cached registrations before watcher shutdown at normal exit"
    (let* ((resolved
            (org-files-db-views--resolved-create
             :name "cached"
             :config "main"
             :config-file "/tmp/main.toml"
             :query '(headings)
             :query-string "(headings)"
             :target 'headings
             :columns '((title))
             :sort nil
             :row-source nil
             :cache t
             :action #'ignore))
           (entry
            (org-files-db-cache--entry-create
             :resolved resolved :rust-name "private"))
           (org-files-db-cache-mode t)
           (org-files-db-cache--activation
            (org-files-db-cache--activation-create
             :entries (list entry)))
           (org-files-db-watch--activation '(watcher))
           order)
      (cl-letf (((symbol-function 'org-files-db-cache--remove-entry)
                 (lambda (_entry) (push 'view order)))
                ((symbol-function 'org-files-db-watch--deactivate)
                 (lambda () (push 'watcher order))))
        (org-files-db-watch--cleanup-at-exit))
      (expect (nreverse order) :to-equal '(view watcher))
      (expect org-files-db-cache-mode :to-equal nil)
      (expect org-files-db-cache--activation :to-equal nil)))
  )

(defvar org-files-db-test--actions-directory nil)

(defconst org-files-db-test--actions-prefix "#+title: Notes\n\n"
  "Text before the first heading in the action test file.")

(defconst org-files-db-test--actions-first "* TODO Grüße aus Zürich\n"
  "First heading of the action test file.")

(defun org-files-db-test--actions-file (name)
  "Create the multibyte action test file NAME and return its absolute path."
  (let ((file (expand-file-name name org-files-db-test--actions-directory)))
    (with-temp-file file
      (let ((coding-system-for-write 'utf-8-unix))
        (insert org-files-db-test--actions-prefix
                org-files-db-test--actions-first
                "body\n** Zweiter Üß\n")))
    file))

(defun org-files-db-test--actions-configs ()
  "Return `org-files-db-configs' with a main configuration file."
  (let ((config (expand-file-name "main.toml" org-files-db-test--actions-directory)))
    (with-temp-file config (insert "[database]\n"))
    `(("main" . ,config))))

(defun org-files-db-test--actions-record (kind file &rest slots)
  "Return a record of KIND for FILE with SLOTS as keyword arguments."
  (apply #'org-files-db-presentation--make-record
         :kind kind :id 1 :file file slots))

(defun org-files-db-test--corpus-fixture (name corpus)
  "Return fixture NAME with @CORPUS@ replaced by directory CORPUS."
  (string-replace "@CORPUS@" (directory-file-name corpus)
                  (org-files-db-test--fixture-text name)))

(describe "result actions"
  (let (file other messages)
    (before-each
      (setq org-files-db-test--actions-directory
            (make-temp-file "org-files-db-actions-" t)
            file (org-files-db-test--actions-file "notes.org")
            other (org-files-db-test--actions-file "other.org")
            messages nil)
      (spy-on 'message :and-call-fake
              (lambda (format &rest args)
                (push (apply #'format format args) messages)))
      (spy-on 'org-files-db-process--run-process :and-throw-error 'error))

    (after-each
      (dolist (buffer (buffer-list))
        (when-let* ((name (buffer-file-name buffer)))
          (when (string-prefix-p org-files-db-test--actions-directory name)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))))
      (delete-directory org-files-db-test--actions-directory t))

    (it "opens headings, files, roots and links at their source location"
      (let* ((first-byte (string-bytes org-files-db-test--actions-prefix))
             (second-byte (+ first-byte
                             (string-bytes org-files-db-test--actions-first)
                             (string-bytes "body\n"))))
        (dolist (case `((heading :byte-start ,first-byte :line 3)
                        (heading :byte-start ,second-byte :line 5)
                        (heading :byte-start 0 :line 5)
                        (heading :line 4)
                        (heading)
                        (link :byte-start ,second-byte :line 5)
                        (file)
                        (root)))
          (let* ((kind (car case))
                 (slots (cdr case))
                 (line (plist-get slots :line))
                 (byte-start (plist-get slots :byte-start))
                 (record (apply #'org-files-db-test--actions-record
                                kind file slots)))
            (setq messages nil)
            (expect (org-files-db-actions-open-result record) :to-be nil)
            (expect (buffer-file-name) :to-equal file)
            (cond
             ((or line byte-start)
              (expect (line-number-at-pos) :to-equal line)
              (when (and byte-start (> byte-start 0))
                (expect (position-bytes (point)) :to-equal (1+ byte-start))))
             (t (expect (point) :to-equal (point-min))))
            (expect messages :to-equal
                    (list (pcase kind
                            ('heading "Heading opened")
                            ('link "Link opened")
                            (_ "File opened"))))))))

    (it "opens ad-hoc results without the index"
      (let* ((web (expand-file-name "web.org"
                                    org-files-db-test--actions-directory))
             (heading (org-files-db-test--actions-record
                       'heading file
                       :byte-start (string-bytes org-files-db-test--actions-prefix)
                       :line 3))
             (link (org-files-db-test--actions-record
                    'link web :line 2 :byte-start 10))
             (org-files-db-actions--current-presentation
              (org-files-db-test--ad-hoc-presentation heading link))
             opened-directory opened-link)
        (with-temp-file web
          (insert "* Web\nSee [[https://example.org][Example]].\n"))
        (spy-on 'org-files-db-process--call-json :and-throw-error 'error)
        (spy-on 'dired :and-call-fake
                (lambda (directory &rest _) (setq opened-directory directory)))
        (spy-on 'org-link-open :and-call-fake
                (lambda (link &rest _)
                  (setq opened-link (org-element-property :raw-link link))))
        (dolist (case
                 `((,(lambda () (org-files-db-actions-open-result heading))
                    ,(lambda () (list (buffer-file-name) (line-number-at-pos)))
                    ,(list file 3))
                   (,(lambda ()
                       (org-files-db-actions-open-directory
                        (org-files-db-test--actions-record
                         'fs_dir org-files-db-test--actions-directory)))
                    ,(lambda () opened-directory)
                    ,org-files-db-test--actions-directory)
                   (,(lambda ()
                       (org-files-db-actions-open-directory
                        (org-files-db-test--actions-record 'fs_file file)))
                    ,(lambda () opened-directory)
                    ,(file-name-as-directory org-files-db-test--actions-directory))
                   (,(lambda () (org-files-db-actions-open-link-target link))
                    ,(lambda () opened-link)
                    "https://example.org")))
          (pcase-let ((`(,action ,observe ,expected) case))
            (setq opened-directory nil opened-link nil)
            (expect (funcall action) :to-be nil)
            (expect (funcall observe) :to-equal expected)))
        (expect 'org-files-db-process--run-process :not :to-have-been-called)
        (expect 'org-files-db-process--call-json :not :to-have-been-called)))

    (it "refuses id-dependent actions for ad-hoc results"
      (require 'org-id)
      (spy-on 'org-files-db-process--call-json :and-throw-error 'error)
      (spy-on 'org-id-get-create :and-throw-error 'error)
      (spy-on 'read-file-name :and-throw-error 'error)
      (spy-on 'yes-or-no-p :and-throw-error 'error)
      (let* ((file-record (org-files-db-test--actions-record 'file file))
             (heading (org-files-db-test--actions-record
                       'heading file :line 3 :byte-start 0))
             (presentation
              (org-files-db-test--ad-hoc-presentation file-record heading))
             (directory (expand-file-name
                         "sub" org-files-db-test--actions-directory)))
        (make-directory directory)
        (dolist (thunk
                 (list
                  (lambda ()
                    (let ((org-files-db-actions--current-presentation
                           presentation))
                      (with-temp-buffer
                        (org-files-db-actions-insert-file-link file-record))))
                  (lambda ()
                    (let ((org-files-db-actions--current-presentation
                           presentation))
                      (with-temp-buffer
                        (org-files-db-actions-insert-heading-link heading))))
                  (lambda ()
                    (let ((org-files-db-actions--current-presentation
                           presentation))
                      (org-files-db-actions-rename-file file-record)))
                  (lambda ()
                    (org-files-db-outline-export (list heading) presentation))
                  (lambda ()
                    (org-files-db-outline-query '(headings) :sources (list file)))
                  (lambda ()
                    (let ((org-files-db-actions--current-presentation
                           presentation))
                      (org-files-db-rename-directory directory "renamed")))
                  (lambda ()
                    (org-files-db-reload-results (list heading) presentation))))
          (let ((err (org-files-db-test--ad-hoc-error thunk)))
            (expect (car err) :to-be 'user-error)
            (expect (cadr err) :to-match "ad-hoc results")))
        (expect (file-directory-p directory) :to-be t)
        (expect 'org-files-db-process--run-process :not :to-have-been-called)
        (expect 'org-files-db-process--call-json :not :to-have-been-called)
        (expect 'org-id-get-create :not :to-have-been-called)
        (expect 'read-file-name :not :to-have-been-called)
        (expect 'yes-or-no-p :not :to-have-been-called)))

    (it "opens the containing directory of file and root results"
      (dolist (kind '(file root))
        (let ((record (org-files-db-test--actions-record kind file))
              opened)
          (spy-on 'dired :and-call-fake
                  (lambda (directory &rest _)
                    (setq opened directory)))
          (expect (org-files-db-actions-open-directory record) :to-be nil)
          (expect opened :to-equal
                  (file-name-as-directory org-files-db-test--actions-directory))))
      (expect 'org-files-db-process--run-process :not :to-have-been-called))

    (it "rejects unsupported result kinds when opening a directory"
      (expect (org-files-db-actions-open-directory
               (org-files-db-test--actions-record 'heading file))
              :to-throw 'user-error))

    (it "opens a resolved link target at a heading or at the start of a file"
      (let ((byte (string-bytes org-files-db-test--actions-prefix)))
        (dolist (case `((:target-line 3 :target-byte-start ,byte :line 3)
                        (:target-line 1 :target-byte-start nil :line 1)))
          (let ((record (org-files-db-test--actions-record
                         'link file
                         :line 9 :byte-start 0
                         :target-file other
                         :target-line (plist-get case :target-line)
                         :target-byte-start (plist-get case :target-byte-start))))
            (setq messages nil)
            (expect (org-files-db-actions-open-link-target record) :to-be nil)
            (expect (buffer-file-name) :to-equal other)
            (expect (line-number-at-pos) :to-equal (plist-get case :line))
            (expect messages :to-equal '("Link target opened"))))))

    (it "rejects link targets that cannot be opened"
      (dolist (case `((,(org-files-db-test--actions-record 'heading file :line 3)
                       . "Result is not a link")
                      (,(org-files-db-test--actions-record 'link file :line 3)
                       . "Link not found, run the query again")))
        (expect (org-files-db-actions-open-link-target (car case))
                :to-throw 'user-error (list (cdr case))))
      (expect messages :to-equal nil))

    (it "opens an unresolved link with Org from its source file"
      (let ((source (expand-file-name "web.org"
                                      org-files-db-test--actions-directory))
            opened)
        (with-temp-file source
          (insert "* Web\nSee [[https://example.org][Example]].\n"))
        (spy-on 'org-link-open :and-call-fake
                (lambda (link &rest _)
                  (setq opened (list (org-element-property :raw-link link)
                                     default-directory))))
        (expect (org-files-db-actions-open-link-target
                 (org-files-db-test--actions-record 'link source
                                                    :line 2 :byte-start 10))
                :to-be nil)
        (expect opened :to-equal
                (list "https://example.org"
                      (file-name-as-directory
                       org-files-db-test--actions-directory)))
        (expect (find-buffer-visiting source) :to-be nil)
        (expect messages :to-equal '("Link target opened"))))

    (it "inserts file and heading links built from a reloaded result"
      (let* ((org-files-db-create-heading-id nil)
             (org-files-db-configs (org-files-db-test--actions-configs))
             (org-files-db-default-config "main")
             (corpus (file-name-as-directory
                      org-files-db-test--actions-directory)))
        (dolist (case `((org-files-db-actions-insert-file-link file
                                                               "query-json-file-by-id.json" 2 "target.org"
                                                               "[[file:target.org][Target]]" "File link inserted")
                        (org-files-db-actions-insert-heading-link heading
                                                                  "query-json-headings-by-ids.json" 2 "notes.org"
                                                                  "[[id:a1b2c3d4-0000-4000-8000-000000000001][Grüße aus Zürich]]"
                                                                  "Heading link inserted")
                        (org-files-db-actions-insert-heading-link heading
                                                                  "query-json-headings-by-ids.json" 3 "notes.org"
                                                                  "[[file:notes.org::#plain][Plain heading]]"
                                                                  "Heading link inserted")
                        (org-files-db-actions-insert-heading-link heading
                                                                  "query-json-headings-by-ids.json" 4 "notes.org"
                                                                  "[[file:notes.org::*No ids][No ids]]"
                                                                  "Heading link inserted")))
          (pcase-let* ((`(,action ,kind ,fixture ,id ,name ,expected ,text) case)
                       (stdout (org-files-db-test--corpus-fixture fixture corpus))
                       (record (org-files-db-presentation--make-record
                                :kind kind :id id
                                :file (expand-file-name name corpus)))
                       (presentation (org-files-db-test--single-result-presentation
                                      record "main"))
                       (org-files-db-actions--current-presentation presentation))
            (setq messages nil)
            (spy-on 'org-files-db-process--run-process :and-return-value
                    (list :status 0 :stdout stdout))
            (with-temp-buffer
              (setq default-directory corpus)
              (set-visited-file-name (expand-file-name "here.org" corpus) t)
              (expect (funcall action record) :to-be nil)
              (expect (buffer-string) :to-equal expected)
              (set-buffer-modified-p nil))
            (expect messages :to-equal (list text))
            (expect (member "--expect-generation"
                            (car (spy-calls-args-for
                                  'org-files-db-process--run-process 0)))
                    :to-be-truthy)))))

    (it "inserts an absolute file link outside a file buffer"
      (spy-on 'org-files-db-process--run-process :and-return-value
              (list :status 0
                    :stdout (org-files-db-test--corpus-fixture
                             "query-json-file-by-id.json"
                             (file-name-as-directory
                              org-files-db-test--actions-directory))))
      (let* ((org-files-db-configs (org-files-db-test--actions-configs))
             (org-files-db-default-config "main")
             (record (org-files-db-presentation--make-record
                      :kind 'file :id 2 :file file))
             (org-files-db-actions--current-presentation
              (org-files-db-test--single-result-presentation record "main")))
        (with-temp-buffer
          (org-files-db-actions-insert-file-link record)
          (expect (buffer-string) :to-equal
                  (format "[[file:%s][Target]]" (abbreviate-file-name file))))))

    (it "rejects link insertion for the wrong kind, without context and on stale index"
      (let* ((org-files-db-configs (org-files-db-test--actions-configs))
             (org-files-db-default-config "main")
             (heading (org-files-db-test--actions-record 'heading file))
             (file-record (org-files-db-test--actions-record 'file file))
             (org-files-db-actions--current-presentation nil))
        (expect (org-files-db-actions-insert-file-link heading)
                :to-throw 'user-error '("Result is not a file"))
        (expect (org-files-db-actions-insert-heading-link
                 (org-files-db-test--actions-record 'link file))
                :to-throw 'user-error '("Result is not a heading"))
        (expect (org-files-db-actions-insert-file-link file-record)
                :to-throw 'user-error '("No query context for this action"))
        (let ((org-files-db-actions--current-presentation
               (org-files-db-test--single-result-presentation heading "main")))
          (spy-on 'org-files-db-process--run-process :and-return-value
                  (list :status 1 :stdout ""
                        :stderr (org-files-db-test--fixture-text
                                 "error-stale-index.stderr")))
          (with-temp-buffer
            (insert "x")
            (dolist (case (list (cons #'org-files-db-actions-insert-file-link
                                      file-record)
                                (cons #'org-files-db-actions-insert-heading-link
                                      heading)))
              (expect (funcall (car case) (cdr case))
                      :to-throw 'user-error '("Index changed, run the query again")))
            (expect (buffer-string) :to-equal "x")))))

    (it "binds the presentation around the query action"
      (let* ((record (org-files-db-test--actions-record 'heading file :line 3))
             (presentation
              (org-files-db-test--single-result-presentation record "main"))
             seen)
        (expect (org-files-db-current-presentation) :to-be nil)
        (cl-letf (((symbol-function 'completing-read)
                   #'org-files-db-test--select-first-candidate))
          (org-files-db-query--run-presentation-action
           presentation 'headings
           (lambda (_record) (setq seen (org-files-db-current-presentation)))))
        (expect seen :to-be presentation)))

    (it "follows the first link of a heading without starting a process"
      (let ((dir org-files-db-test--actions-directory))
        (with-temp-file (expand-file-name "target.org" dir)
          (insert "* Other\n* Target\n:PROPERTIES:\n:CUSTOM_ID: tid\n:END:\n"))
        (make-directory (expand-file-name "somedir" dir) t)
        (dolist (case '(("[[file:target.org][T]]" file "target.org" nil)
                        ("[[file:target.org::*Target][T]]" file "target.org" "* Target")
                        ("[[file:target.org::#tid][T]]" file "target.org" "* Target")
                        ("[[file:somedir/][D]]" dir "somedir" nil)))
          (let* ((source (expand-file-name "one.org" dir))
                 (org-link-frame-setup '((file . find-file)))
                 (default-directory "/")
                 (record nil))
            (with-temp-file source
              (insert "intro\n* Heading " (nth 0 case) "\n"))
            (setq record (org-files-db-test--actions-record
                          'heading source :line 2))
            (expect (find-buffer-visiting source) :to-be nil)
            (save-window-excursion
              (expect (org-files-db-actions-follow-heading-link record)
                      :to-be nil)
              (if (eq (nth 1 case) 'dir)
                  (expect major-mode :to-be 'dired-mode)
                (expect (file-name-nondirectory (buffer-file-name))
                        :to-equal (nth 2 case)))
              (when (nth 3 case)
                (expect (buffer-substring (line-beginning-position)
                                          (line-end-position))
                        :to-equal (nth 3 case)))
              (expect (find-buffer-visiting source) :to-be nil)
              (expect 'org-files-db-process--run-process
                      :not :to-have-been-called))
            (kill-matching-buffers "\\`\\(target\\.org\\|somedir\\)" nil t)))))

    (it "keeps a heading buffer that was open before and does not display it"
      (let* ((source (expand-file-name "one.org"
                                       org-files-db-test--actions-directory))
             (org-link-frame-setup '((file . find-file)))
             (record nil))
        (with-temp-file source (insert "* Heading [[file:target.org]]\n"))
        (with-temp-file (expand-file-name "target.org"
                                          org-files-db-test--actions-directory)
          (insert "* T\n"))
        (setq record (org-files-db-test--actions-record 'heading source :line 1))
        (let ((buffer (find-file-noselect source)))
          (save-window-excursion
            (org-files-db-actions-follow-heading-link record)
            (expect (current-buffer) :not :to-be buffer)
            (expect (buffer-live-p buffer) :to-be t)
            (expect (buffer-modified-p buffer) :to-be nil)
            (expect (get-buffer-window buffer t) :to-be nil)
            (expect (with-current-buffer buffer (point)) :to-equal 1))
          (kill-buffer buffer)
          (kill-matching-buffers "\\`target\\.org" nil t))))

    (it "signals when the heading has no link or is not a heading"
      (let ((source (expand-file-name "source.org"
                                      org-files-db-test--actions-directory)))
        (with-temp-file source
          (insert "* Plain\ntext\n** Next [[file:other.org]]\n"))
        (expect (org-files-db-actions-follow-heading-link
                 (org-files-db-test--actions-record 'heading source :line 1))
                :to-throw 'user-error '("Heading has no link"))
        (expect (find-buffer-visiting source) :to-be nil)
        (expect (org-files-db-actions-follow-heading-link
                 (org-files-db-test--actions-record 'file source))
                :to-throw 'user-error
                '("File has no link before the first heading"))
        (expect (org-files-db-actions-follow-heading-link
                 (org-files-db-test--actions-record 'link source))
                :to-throw 'user-error '("Result is not a heading"))))

    (it "follows the first link before the first heading of a file result"
      (let ((source (expand-file-name "index.org"
                                      org-files-db-test--actions-directory))
            opened)
        (with-temp-file source
          (insert "#+title: Index\n[[file:sub][Sub]]\n* H [[file:x.org]]\n"))
        (spy-on 'org-link-open :and-call-fake
                (lambda (link &rest _)
                  (setq opened (org-element-property :path link))))
        (org-files-db-actions-follow-heading-link
         (org-files-db-test--actions-record 'root source))
        (expect opened :to-equal "sub")))

    (it "creates a CUSTOM_ID for a heading link when configured"
      (let* ((org-files-db-create-heading-id 'custom-id)
             (org-files-db-configs (org-files-db-test--actions-configs))
             (org-files-db-default-config "main")
             (corpus (file-name-as-directory
                      org-files-db-test--actions-directory))
             (target (expand-file-name "notes.org" corpus))
             (record (org-files-db-presentation--make-record
                      :kind 'heading :id 4 :file target :line 1))
             (org-files-db-actions--current-presentation
              (org-files-db-test--single-result-presentation record "main")))
        (with-temp-file target (insert "* No ids\nText\n"))
        (spy-on 'org-files-db-process--run-process :and-return-value
                (list :status 0
                      :stdout (org-files-db-test--corpus-fixture
                               "query-json-headings-by-ids.json" corpus)))
        (spy-on 'org-id-new :and-return-value "abc-123")
        (with-temp-buffer
          (set-visited-file-name (expand-file-name "here.org" corpus) t)
          (org-files-db-actions-insert-heading-link record)
          (expect (buffer-string) :to-equal
                  "[[file:notes.org::#abc-123][No ids]]")
          (set-buffer-modified-p nil))
        (expect (with-temp-buffer
                  (insert-file-contents target)
                  (buffer-string))
                :to-match ":CUSTOM_ID: +abc-123")))

    (it "follows a headline link or else opens the heading"
      (let ((source (expand-file-name "paths.org"
                                      org-files-db-test--actions-directory))
            opened)
        (with-temp-file source
          (insert "* [[file:sub][Sub]]\n* Plain\n[[file:body.org]]\n"))
        (spy-on 'org-link-open :and-call-fake
                (lambda (link &rest _)
                  (setq opened (org-element-property :path link))))
        (org-files-db-actions-follow-or-open-heading
         (org-files-db-test--actions-record 'heading source :line 1))
        (expect opened :to-equal "sub")
        (expect (find-buffer-visiting source) :to-be nil)
        (setq opened nil messages nil)
        (org-files-db-actions-follow-or-open-heading
         (org-files-db-test--actions-record 'heading source :line 2))
        (expect opened :to-be nil)
        (expect (buffer-file-name) :to-equal source)
        (expect (line-number-at-pos) :to-equal 2)
        (expect messages :to-equal '("Heading opened"))))

    (it "unfolds an opened heading with its body and subheadings"
      (let ((source (expand-file-name "fold.org"
                                      org-files-db-test--actions-directory)))
        (with-temp-file source
          (insert "* Top\nTop body\n** Sub\nSub body\n* Next\n"))
        (with-current-buffer (find-file-noselect source)
          (org-mode)
          (org-overview))
        (org-files-db-actions-open-result
         (org-files-db-test--actions-record 'heading source :line 1))
        (expect (line-number-at-pos) :to-equal 1)
        (dolist (text '("Top body" "** Sub" "Sub body"))
          (goto-char (point-min))
          (search-forward text)
          (expect (org-invisible-p) :to-be nil))))

    (it "creates an ID for a heading link when the heading has none"
      (let* ((org-files-db-create-heading-id 'id)
             (org-files-db-configs (org-files-db-test--actions-configs))
             (org-files-db-default-config "main")
             (org-id-locations-file (expand-file-name
                                     "ids" org-files-db-test--actions-directory))
             (corpus (file-name-as-directory
                      org-files-db-test--actions-directory))
             (target (expand-file-name "notes.org" corpus))
             (record (org-files-db-presentation--make-record
                      :kind 'heading :id 4 :file target :line 1))
             (org-files-db-actions--current-presentation
              (org-files-db-test--single-result-presentation record "main")))
        (with-temp-file target (insert "* No ids\nText\n"))
        (spy-on 'org-files-db-process--run-process :and-return-value
                (list :status 0
                      :stdout (org-files-db-test--corpus-fixture
                               "query-json-headings-by-ids.json" corpus)))
        (with-temp-buffer
          (org-files-db-actions-insert-heading-link record)
          (let ((id (with-temp-buffer
                      (insert-file-contents target)
                      (and (re-search-forward ":ID: +\\(.+\\)" nil t)
                           (match-string 1)))))
            (expect id :to-be-truthy)
            (expect (buffer-string) :to-equal
                    (format "[[id:%s][No ids]]" id))))
        (expect (find-buffer-visiting target) :to-be nil)))

    (it "runs the default open action from a query"
      (let* ((record (org-files-db-test--actions-record
                      'heading file
                      :line 3
                      :byte-start (string-bytes org-files-db-test--actions-prefix)))
             (presentation
              (org-files-db-test--single-result-presentation record "main")))
        (cl-letf (((symbol-function 'org-files-db-query-results)
                   (lambda (&rest _args) presentation))
                  ((symbol-function 'completing-read)
                   #'org-files-db-test--select-first-candidate))
          (expect (org-files-db-query '(headings)) :to-be record)
          (expect (buffer-file-name) :to-equal file)
          (expect (line-number-at-pos) :to-equal 3)
          (expect messages :to-equal '("Heading opened")))))

    (describe "renaming a file"
      (let (corpus notes target renamed json record)
        (before-each
          (setq corpus (expand-file-name
                        "corpus" org-files-db-test--actions-directory)
                notes (expand-file-name "notes.org" corpus)
                target (expand-file-name "target.org" corpus)
                renamed (expand-file-name "renamed.org" corpus)
                json (org-files-db-test--corpus-fixture
                      "query-json-incoming-links.json" corpus)
                record (org-files-db-presentation--make-record
                        :kind 'file :id 2 :file target))
          (copy-directory (expand-file-name "corpus"
                                            org-files-db-test--fixture-directory)
                          corpus)
          (spy-on 'org-files-db-process--run-process :and-return-value
                  (list :status 0 :stdout json)))

        (cl-flet ((rename (&optional (rec record))
                    (let* ((org-files-db-configs
                            (org-files-db-test--actions-configs))
                           (org-files-db-default-config "main")
                           (org-files-db-actions--current-presentation
                            (org-files-db-test--single-result-presentation
                             rec "main")))
                      (org-files-db-actions-rename-file rec renamed)))
                  (text (file)
                    (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string))))

          (it "renames the file and rewrites relative incoming links"
            (expect (rename) :to-be nil)
            (expect (file-exists-p target) :to-be nil)
            (expect (file-exists-p renamed) :to-be t)
            (expect (text notes) :to-match
                    (regexp-quote "[[file:renamed.org][the target file]]"))
            (expect (text notes) :to-match
                    (regexp-quote "[[file:renamed.org::*Target heading][target heading]]"))
            (expect (text notes) :not :to-match "target\\.org")
            (expect messages :to-equal
                    '("File renamed, 2 links updated"))
            (let ((call (car (spy-calls-args-for
                              'org-files-db-process--run-process 0))))
              (expect (member "(links (target (files (id 2))))" call)
                      :to-be-truthy)
              (expect (member "--expect-generation" call)
                      :to-be-truthy)))

          (it "retargets a visiting buffer without marking it modified"
            (let ((buffer (find-file-noselect target)))
              (rename)
              (expect (buffer-file-name buffer) :to-equal renamed)
              (expect (buffer-modified-p buffer) :to-be nil)))

          (it "keeps absolute links absolute"
            (let* ((relative "[[file:target.org][the target file]]")
                   (absolute (format "[[file:%s][the target file]]" target)))
              (with-temp-file notes
                (insert (string-replace relative absolute
                                        (text notes))))
              (spy-on 'org-files-db-process--run-process
                      :and-return-value
                      (list :status 0
                            :stdout
                            (string-replace
                             "\"[[file:target.org][the target file]]\",\n      \"raw_target\": \"file:target.org\",\n      \"raw_description\": \"the target file\",\n      \"link_path\": \"target.org\""
                             (format "\"%s\",\n      \"raw_target\": \"file:target.org\",\n      \"raw_description\": \"the target file\",\n      \"link_path\": \"%s\""
                                     (substring (json-serialize absolute) 1 -1)
                                     (substring (json-serialize target) 1 -1))
                             (let ((delta (- (string-bytes absolute)
                                             (string-bytes relative))))
                               (dolist (offset '(165 225 277) json)
                                 (setq json
                                       (string-replace
                                        (format ": %d" offset)
                                        (format ": %d" (+ offset delta))
                                        json)))))))
              (rename)
              (expect (text notes) :to-match
                      (regexp-quote
                       (format "[[file:%s][the target file]]" renamed)))
              (expect (text notes) :to-match
                      (regexp-quote "[[file:renamed.org::*Target heading]"))))

          (it "skips links whose text no longer matches the index"
            (let ((edited (string-replace "the target file" "the TARGET file"
                                          (text notes))))
              (with-temp-file notes (insert edited))
              (rename)
              (expect (text notes) :to-match
                      (regexp-quote "[[file:target.org][the TARGET file]]"))
              (expect (text notes) :to-match
                      (regexp-quote "[[file:renamed.org::*Target heading]"))
              (expect messages :to-equal
                      '("File renamed, 1 links updated, 1 skipped"))))

          (it "refuses an existing target and changes nothing"
            (with-temp-file renamed (insert "x"))
            (let ((before (text notes)))
              (expect (rename) :to-throw 'user-error)
              (expect (file-exists-p target) :to-be t)
              (expect (text renamed) :to-equal "x")
              (expect (text notes) :to-equal before)))

          (it "changes nothing when the index is stale"
            (spy-on 'org-files-db-process--run-process
                    :and-return-value
                    (list :status 1 :stdout ""
                          :stderr (org-files-db-test--fixture-text
                                   "error-stale-index.stderr")))
            (let ((before (text notes)))
              (expect (rename) :to-throw 'user-error
                      '("Index changed, run the query again"))
              (expect (file-exists-p target) :to-be t)
              (expect (file-exists-p renamed) :to-be nil)
              (expect (text notes) :to-equal before)))

          (it "rejects records that are not files"
            (expect (rename (org-files-db-presentation--make-record
                             :kind 'heading :id 2 :file target))
                    :to-throw 'user-error '("Result is not a file"))
            (expect (file-exists-p target) :to-be t)))))))

(defun org-files-db-test--directory-snapshot (directory)
  "Return the sorted names and contents below DIRECTORY."
  (sort (mapcar (lambda (file)
                  (cons (file-relative-name file directory)
                        (if (file-directory-p file)
                            :directory
                          (with-temp-buffer
                            (insert-file-contents file)
                            (buffer-string)))))
                (seq-remove (lambda (file)
                              (string-prefix-p ".#" (file-name-nondirectory file)))
                            (directory-files-recursively directory "" t)))
        (lambda (a b) (string< (car a) (car b)))))

(defun org-files-db-test--absolute-link-json (json relative absolute)
  "Return JSON with link 6 rewritten from RELATIVE to the ABSOLUTE target."
  (let* ((data (json-parse-string json :null-object :null :false-object :false))
         (links (gethash "results" data))
         (raw (format "[[file:%s::*Teil][Teil]]" absolute)))
    (seq-doseq (link links)
      (when (equal (gethash "raw" link) (format "[[file:%s::*Teil][Teil]]" relative))
        (let ((location (gethash "location" link)))
          (puthash "raw" raw link)
          (puthash "raw_target" (format "file:%s::*Teil" absolute) link)
          (puthash "link_path" absolute link)
          (puthash "byte_end" (+ (gethash "byte_start" location) (string-bytes raw))
                   location))))
    (json-serialize data)))

(describe "directory rename fixtures"
  (it "give each link id one link across all fixtures of the corpus"
    (let ((links (make-hash-table)))
      (dolist (name '("dir-incoming-links.json" "dir-outgoing-links.json"
                      "dir-named-links.json"))
        (seq-doseq (link (alist-get 'results
                                    (json-parse-string
                                     (org-files-db-test--fixture-text name)
                                     :object-type 'alist :null-object nil)))
          (let ((id (alist-get 'id link))
                (key (list (alist-get 'raw link) (alist-get 'location link))))
            (expect (gethash id links key) :to-equal key)
            (puthash id key links)))))))

(describe "renaming a directory"
  (let (corpus old new json outgoing-json named-json messages)
    (before-each
      (setq org-files-db-test--actions-directory
            (make-temp-file "org-files-db-dir-" t)
            corpus (expand-file-name "corpus" org-files-db-test--actions-directory)
            old (expand-file-name "projekte/alt" corpus)
            new (expand-file-name "projekte/neu" corpus)
            messages nil)
      (copy-directory (expand-file-name "dircorpus"
                                        org-files-db-test--fixture-directory)
                      corpus)
      (setq json (org-files-db-test--corpus-fixture
                  "dir-incoming-links.json" corpus)
            outgoing-json (org-files-db-test--corpus-fixture
                           "dir-outgoing-links.json" corpus)
            named-json "{\"results\": []}")
      (spy-on 'message :and-call-fake
              (lambda (format &rest args)
                (push (apply #'format format args) messages)))
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'display-buffer))

    (after-each
      (dolist (buffer (buffer-list))
        (when-let* ((name (buffer-file-name buffer)))
          (when (string-prefix-p org-files-db-test--actions-directory name)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))))
      (when (get-buffer "*org-files-db rename directory*")
        (kill-buffer "*org-files-db rename directory*"))
      (delete-directory org-files-db-test--actions-directory t))

    (cl-flet* ((file (name) (expand-file-name name corpus))
               (text (name)
                 (with-temp-buffer
                   (insert-file-contents (file name))
                   (buffer-string)))
               (serve (&optional (query-json json) query-stderr)
                 (spy-on 'org-files-db-process--run-process :and-call-fake
                         (lambda (arguments &optional _input)
                           (if (member "status" arguments)
                               (list :status 0
                                     :stdout (org-files-db-test--corpus-fixture
                                              "dir-status.json" corpus))
                             (expect (cadr (member "--expect-generation" arguments))
                                     :to-equal "1")
                             (let ((query (car (last arguments))))
                               (cond
                                (query-stderr
                                 (list :status 1 :stdout "" :stderr query-stderr))
                                ((string-prefix-p "(links (target" query)
                                 (expect query :to-equal
                                         (format "(links (target (files (file-path \"^%s/\" :regexp t))))"
                                                 (regexp-quote old)))
                                 (list :status 0 :stdout query-json))
                                ((string-prefix-p "(links (and" query)
                                 (expect query :to-equal
                                         "(links (and (link-type \"file\") (link-target \"alt\")))")
                                 (list :status 0 :stdout named-json))
                                (t
                                 (expect query :to-equal
                                         (format "(links (source (files (file-path \"^%s/\" :regexp t))))"
                                                 (regexp-quote old)))
                                 (list :status 0 :stdout outgoing-json))))))))
               (rename (&optional (destination new) (source old))
                 (let ((org-files-db-configs (org-files-db-test--actions-configs))
                       (org-files-db-default-config "main"))
                   (org-files-db-rename-directory source destination)))
               (snapshot ()
                 (org-files-db-test--directory-snapshot corpus))
               (absolute-variant ()
                 ;; notiz2.org links notiz.org by absolute path.
                 (let ((relative "notiz.org")
                       (absolute (file "projekte/alt/notiz.org")))
                   (with-temp-file (file "projekte/alt/notiz2.org")
                     (insert (string-replace
                              (format "[[file:%s::*Teil]" relative)
                              (format "[[file:%s::*Teil]" absolute)
                              (text "projekte/alt/notiz2.org"))))
                   (setq json (org-files-db-test--absolute-link-json
                               json relative absolute))
                   (serve))))

      (before-each (serve))

      (it "builds an escaped regexp query for the outgoing links"
        (expect (org-files-db-directory--outgoing-query "/x/a.b")
                :to-equal
                "(links (source (files (file-path \"^/x/a\\\\.b/\" :regexp t))))"))

      (it "builds an escaped regexp query for the directory"
        (expect (org-files-db-directory--incoming-query "/x/a.b")
                :to-equal
                "(links (target (files (file-path \"^/x/a\\\\.b/\" :regexp t))))"))

      (it "renames the directory and updates the incoming links"
        (let ((inside (text "projekte/alt/notiz.org")))
          (expect (rename) :to-be nil)
          (expect (file-directory-p old) :to-be nil)
          (expect (file-exists-p (file "projekte/neu/notiz.org")) :to-be t)
          (expect (text "index.org") :to-match
                  (regexp-quote "[[file:projekte/neu/notiz.org][Notiz]]"))
          (expect (text "index.org") :to-match
                  (regexp-quote "[[file:projekte/neu/notiz.org::*Teil][Teil]]"))
          (expect (text "index.org") :to-match
                  (regexp-quote "[[file:archiv/old.org][Old]]"))
          (expect (text "projekte/neu/notiz.org") :to-equal inside)
          (expect messages :to-equal '("Directory renamed, 2 links updated"))
          (expect 'yes-or-no-p :to-have-been-called-with
                  "Rename directory and update 2 links in 1 files? ")))

      (it "rewrites links to the directory and relative links through it"
        (setq named-json (org-files-db-test--corpus-fixture
                          "dir-named-links.json" corpus))
        (with-temp-file (file "projekte/alt/notiz.org")
          (insert (text "projekte/alt/notiz.org")
                  "* Loop\n[[file:../alt/notiz2.org][loop]]\n"))
        (rename)
        (expect (text "index.org") :to-match
                (regexp-quote "[[file:projekte/neu][Alt]] [[file:projekte/neu/][Alt2]]"))
        (expect (text "projekte/neu/notiz.org") :to-match
                (regexp-quote "[[file:notiz2.org][loop]]"))
        (expect (text "projekte/neu/notiz.org") :to-match
                (regexp-quote "[[file:../../index.org][index]]"))
        (expect messages :to-equal '("Directory renamed, 5 links updated")))

      (it "shows the plan before changing anything"
        (rename)
        (with-current-buffer "*org-files-db rename directory*"
          (expect (derived-mode-p 'special-mode) :to-be-truthy)
          (expect (buffer-string) :to-match "\\`Rename .*alt → .*neu\n")
          (expect (buffer-string) :to-match
                  (concat "\n.*index\\.org\n    4 "
                          (regexp-quote "- [[file:projekte/alt/notiz.org][Notiz]]\n")
                          " +"
                          (regexp-quote "+ [[file:projekte/neu/notiz.org][Notiz]]")))
          (expect (buffer-string) :not :to-match "Create ")
          (expect (buffer-string) :not :to-match "Skipped")))

      (it "retargets a visiting buffer without marking it modified"
        (let ((buffer (find-file-noselect (file "projekte/alt/notiz.org"))))
          (rename)
          (expect (buffer-file-name buffer)
                  :to-equal (file "projekte/neu/notiz.org"))
          (expect (buffer-modified-p buffer) :to-be nil)))

      (it "rewrites an absolute link from inside to inside"
        (absolute-variant)
        (rename)
        (expect (text "projekte/neu/notiz2.org") :to-match
                (regexp-quote (format "[[file:%s::*Teil][Teil]]"
                                      (file "projekte/neu/notiz.org"))))
        (expect messages :to-equal '("Directory renamed, 3 links updated")))

      (it "skips links whose text no longer matches the index"
        (with-temp-file (file "index.org")
          (insert (string-replace "[Notiz]" "[NOTIZ]" (text "index.org"))))
        (rename)
        (expect (text "index.org") :to-match
                (regexp-quote "[[file:projekte/alt/notiz.org][NOTIZ]]"))
        (expect (text "index.org") :to-match
                (regexp-quote "[[file:projekte/neu/notiz.org::*Teil]"))
        (expect messages :to-equal
                '("Directory renamed, 1 links updated, 1 skipped"))
        (with-current-buffer "*org-files-db rename directory*"
          (expect (buffer-string) :to-match
                  (concat "Skipped, .*:\n\n.*index\\.org\n    4 "
                          (regexp-quote "- [[file:projekte/alt/notiz.org][NOTIZ]]\n")
                          "\\'"))))

      (it "refuses a source that is not a directory"
        (expect (rename new (file "index.org")) :to-throw 'user-error))

      (it "refuses an existing destination and changes nothing"
        (make-directory new)
        (let ((before (snapshot)))
          (expect (rename) :to-throw 'user-error)
          (expect (snapshot) :to-equal before)))

      (it "leaves the outgoing relative link untouched on a same-parent rename"
        (let ((inside (text "projekte/alt/notiz.org")))
          (rename)
          (expect (text "projekte/neu/notiz.org") :to-equal inside)
          (expect (text "projekte/neu/notiz.org") :to-match
                  (regexp-quote "[[file:../../index.org][index]]"))
          (expect (text "projekte/neu/notiz2.org") :to-match
                  (regexp-quote "[[file:notiz.org::*Teil][Teil]]"))))

      (it "creates a missing destination parent"
        (rename (file "archiv/2026/alt"))
        (expect (file-exists-p (file "archiv/2026/alt/notiz.org")) :to-be t)
        (with-current-buffer "*org-files-db rename directory*"
          (expect (buffer-string) :to-match "\nCreate .*archiv/2026/\n")))

      (it "creates no parent when the move is declined"
        (spy-on 'yes-or-no-p :and-return-value nil)
        (rename (file "archiv/2026/alt"))
        (expect (file-exists-p (file "archiv/2026")) :to-be nil))

      (describe "moving to another parent"
        (before-each
          (setq new (file "archiv/2026/alt"))
          (make-directory (file "archiv/2026")))

        (it "updates incoming and outgoing links"
          (let ((same (text "projekte/alt/notiz2.org")))
            (expect (rename) :to-be nil)
            (expect (file-directory-p old) :to-be nil)
            (expect (text "index.org") :to-match
                    (regexp-quote "[[file:archiv/2026/alt/notiz.org][Notiz]]"))
            (expect (text "index.org") :to-match
                    (regexp-quote "[[file:archiv/2026/alt/notiz.org::*Teil][Teil]]"))
            (expect (text "index.org") :to-match
                    (regexp-quote "[[file:archiv/old.org][Old]]"))
            (expect (text "archiv/2026/alt/notiz.org") :to-match
                    (regexp-quote "[[file:../../../index.org][index]]"))
            (expect (text "archiv/2026/alt/notiz.org") :to-match
                    (regexp-quote "[[file:notiz2.org][notiz2]]"))
            (expect (text "archiv/2026/alt/notiz2.org") :to-equal same)
            (expect messages :to-equal '("Directory moved, 3 links updated"))
            (expect 'yes-or-no-p :to-have-been-called-with
                    "Move directory and update 3 links in 2 files? ")))

        (it "lists the outgoing link in the plan"
          (rename)
          (with-current-buffer "*org-files-db rename directory*"
            (expect (buffer-string) :to-match "\\`Move .*alt → .*2026/alt\n")
            (expect (buffer-string) :to-match
                    (concat "notiz\\.org\n    4 "
                            (regexp-quote "- [[file:../../index.org][index]]\n")
                            " +"
                            (regexp-quote "+ [[file:../../../index.org][index]]")))))

        (it "keeps absolute outgoing links unchanged"
          (let ((absolute (file "index.org")))
            (with-temp-file (file "projekte/alt/notiz.org")
              (insert (string-replace "../../index.org" absolute
                                      (text "projekte/alt/notiz.org"))))
            (setq outgoing-json
                  (string-replace "../../index.org" absolute
                                  outgoing-json))
            (serve)
            (rename)
            (expect (text "archiv/2026/alt/notiz.org") :to-match
                    (regexp-quote (format "[[file:%s][index]]" absolute)))
            (expect messages :to-equal '("Directory moved, 2 links updated"))))

        (dolist (step '(("editing a file inside" org-files-db-directory--save-file "projekte/alt/notiz.org")
                        ("editing a file outside" org-files-db-directory--save-file "index.org")
                        ("moving the directory" org-files-db-directory--rename nil)))
          (it (format "restores the original state when %s fails" (car step))
            (let* ((function (nth 1 step))
                   (target (and (nth 2 step) (file (nth 2 step))))
                   (failed nil)
                   (original (symbol-function function))
                   (buffer (find-file-noselect (file "projekte/alt/notiz.org")))
                   (before (snapshot)))
              (cl-letf (((symbol-function function)
                         (lambda (&rest args)
                           (if (and (not failed)
                                    (or (null target)
                                        (equal (expand-file-name (car args))
                                               target)))
                               (progn (setq failed t)
                                      (signal 'error (list "Injected failure")))
                             (apply original args)))))
                (expect (rename) :to-throw 'user-error))
              (expect failed :to-be t)
              (expect (snapshot) :to-equal before)
              (expect (buffer-file-name buffer)
                      :to-equal (file "projekte/alt/notiz.org"))))))

      (it "refuses a destination inside the source"
        (expect (rename (expand-file-name "sub" old)) :to-throw 'user-error))

      (dolist (name '("index.org" "projekte/alt/notiz.org"))
        (it (format "refuses a modified buffer of %s" name)
          (let ((before (snapshot)))
            (with-current-buffer (find-file-noselect (file name))
              (goto-char (point-max))
              (insert "x"))
            (expect (rename) :to-throw 'user-error)
            (expect (snapshot) :to-equal before))))

      (it "changes nothing when the index is stale"
        (serve json (org-files-db-test--fixture-text "error-stale-index.stderr"))
        (let ((before (snapshot)))
          (expect (rename) :to-throw 'user-error
                  '("Index changed, run the query again"))
          (expect (snapshot) :to-equal before)))

      (it "changes nothing when the confirmation is declined"
        (spy-on 'yes-or-no-p :and-return-value nil)
        (let ((before (snapshot)))
          (expect (rename) :to-be nil)
          (expect (snapshot) :to-equal before)
          (expect messages :to-equal '("Directory not renamed"))
          (expect (get-buffer "*org-files-db rename directory*") :to-be-truthy)))

      (describe "when a step fails"
        (dolist (step '(("editing a file outside" org-files-db-directory--save-file "index.org")
                        ("editing a file inside" org-files-db-directory--save-file "projekte/alt/notiz2.org")
                        ("renaming the directory" org-files-db-directory--rename nil)
                        ("retargeting a buffer" set-visited-file-name nil)))
          (it (format "restores the original state when %s fails" (car step))
            (absolute-variant)
            (let* ((function (nth 1 step))
                   (target (and (nth 2 step) (file (nth 2 step))))
                   (failed nil)
                   (original (symbol-function function))
                   (buffer (find-file-noselect (file "projekte/alt/notiz.org")))
                   (before (snapshot)))
              (cl-letf (((symbol-function function)
                         (lambda (&rest args)
                           (if (and (not failed)
                                    (or (null target)
                                        (equal (expand-file-name (car args))
                                               target)))
                               (progn (setq failed t)
                                      (signal 'error (list "Injected failure")))
                             (apply original args)))))
                (expect (condition-case err (rename)
                          (user-error (cadr err)))
                        :to-match
                        (concat "\\`Directory rename failed: Injected failure; "
                                "restored: .*; not restored: nothing\\'")))
              (expect failed :to-be t)
              (expect (snapshot) :to-equal before)
              (expect (buffer-file-name buffer)
                      :to-equal (file "projekte/alt/notiz.org"))))))

      (describe "undo"
        (before-each
          (setq org-files-db-directory--last-operation nil))

        (it "restores the corpus after a rename"
          (let ((before (snapshot))
                (buffer (find-file-noselect
                         (file "projekte/alt/notiz.org"))))
            (rename)
            (setq messages nil)
            (expect (org-files-db-undo-rename-directory) :to-be nil)
            (expect (snapshot) :to-equal before)
            (expect (buffer-file-name buffer)
                    :to-equal (file "projekte/alt/notiz.org"))
            (expect (buffer-modified-p buffer) :to-be nil)
            (expect messages :to-equal
                    '("Directory rename undone, 1 files restored"))
            (expect 'yes-or-no-p :to-have-been-called-with
                    "Undo directory rename and restore 1 files? ")))

        (it "shows the undo plan"
          (rename)
          (org-files-db-undo-rename-directory)
          (with-current-buffer "*org-files-db rename directory*"
            (expect (buffer-string) :to-match "\\`Undo: move .*neu back to .*alt\n")
            (expect (buffer-string) :to-match "Restore the original links in these files:\n")
            (expect (buffer-string) :to-match "index\\.org")))

        (it "restores the corpus after a move to another parent"
          (setq new (file "archiv/2026/alt"))
          (make-directory (file "archiv/2026"))
          (let ((before (snapshot)))
            (rename)
            (org-files-db-undo-rename-directory)
            (expect (snapshot) :to-equal before)))

        (it "refuses when an edited file changed since"
          (rename)
          (with-temp-buffer
            (insert-file-contents (file "index.org"))
            (goto-char (point-max))
            (insert "more\n")
            (write-region nil nil (file "index.org") nil 'silent))
          (spy-calls-reset 'yes-or-no-p)
          (let ((before (snapshot)))
            (expect (condition-case err (org-files-db-undo-rename-directory)
                      (user-error (cadr err)))
                    :to-match "nothing was undone: .*index\\.org changed")
            (expect (snapshot) :to-equal before)
            (expect 'yes-or-no-p :not :to-have-been-called)))

        (it "refuses when a visiting buffer is modified"
          (rename)
          (with-current-buffer (find-file-noselect (file "index.org"))
            (insert "x"))
          (expect (org-files-db-undo-rename-directory) :to-throw 'user-error))

        (it "refuses when the old directory was recreated"
          (rename)
          (make-directory old)
          (let ((before (snapshot)))
            (expect (org-files-db-undo-rename-directory) :to-throw 'user-error)
            (expect (snapshot) :to-equal before)))

        (it "has nothing to undo without a rename"
          (expect (condition-case err (org-files-db-undo-rename-directory)
                    (user-error (cadr err)))
                  :to-equal "No directory rename to undo"))

        (it "changes nothing when the confirmation is declined"
          (rename)
          (spy-on 'yes-or-no-p :and-return-value nil)
          (let ((before (snapshot)))
            (expect (org-files-db-undo-rename-directory) :to-be nil)
            (expect (snapshot) :to-equal before)
            (expect org-files-db-directory--last-operation :to-be-truthy)))

        (it "has nothing to undo the second time"
          (rename)
          (org-files-db-undo-rename-directory)
          (expect (org-files-db-undo-rename-directory) :to-throw 'user-error))

        (it "restores the renamed state when a step fails"
          (rename)
          (let ((before (snapshot))
                (failed nil)
                (original (symbol-function 'org-files-db-directory--rename)))
            (cl-letf (((symbol-function 'org-files-db-directory--rename)
                       (lambda (&rest args)
                         (if failed (apply original args)
                           (setq failed t)
                           (signal 'error (list "Injected failure"))))))
              (expect (org-files-db-undo-rename-directory)
                      :to-throw 'user-error))
            (expect (snapshot) :to-equal before)
            (expect org-files-db-directory--last-operation :to-be-truthy)))))))

(defmacro org-files-db-test--with-embark-mode (&rest body)
  "Run BODY with `org-files-db-embark-mode' enabled.
Skip the spec when Embark is not available. Disable the mode afterwards."
  (declare (indent 0))
  `(progn
     (unless (require 'embark nil t)
       (buttercup-skip "Embark is not available"))
     (unwind-protect
         (progn (org-files-db-embark-mode 1) ,@body)
       (org-files-db-embark-mode -1))))

(describe "directory entry points"
  (let (root)
    (before-each
      (setq root (file-name-as-directory (make-temp-file "org-files-db-dired-" t)))
      (make-directory (expand-file-name "sub" root))
      (write-region "" nil (expand-file-name "note.org" root)))

    (after-each
      (dolist (buffer (buffer-list))
        (when (with-current-buffer buffer (derived-mode-p 'dired-mode))
          (kill-buffer buffer)))
      (delete-directory root t))

    (it "defaults to nothing outside Dired"
      (with-temp-buffer
        (expect (org-files-db-directory--default-source) :to-be nil)))

    (it "defaults to the directory at point in Dired"
      (with-current-buffer (dired root)
        (goto-char (point-min))
        (re-search-forward " sub$")
        (expect (org-files-db-directory--default-source)
                :to-equal (expand-file-name "sub" root))))

    (it "defaults to the Dired directory on a file line"
      (with-current-buffer (dired root)
        (goto-char (point-min))
        (re-search-forward " note.org$")
        (expect (org-files-db-directory--default-source)
                :to-equal root)))

    (it "offers the default as the source prompt"
      (spy-on 'read-directory-name :and-return-value root)
      (spy-on 'org-files-db-process--interactive-config-name)
      (with-current-buffer (dired root)
        (org-files-db-directory--read-arguments))
      (expect 'read-directory-name :to-have-been-called-with
              "Rename or move directory: " root nil t))

    (it "reverts the Dired buffer showing the parent"
      (let ((buffer (dired root))
            (old (expand-file-name "sub" root)))
        (rename-file old (expand-file-name "other" root))
        (org-files-db-directory--revert-dired
         old (expand-file-name "other" root))
        (with-current-buffer buffer
          (expect (buffer-string) :to-match " other$"))))

    (it "binds M in the Embark file map"
      (org-files-db-test--with-embark-mode
        (expect (lookup-key embark-file-map "M")
                :to-be 'org-files-db-embark-rename-directory)))

    (it "renames the directory chosen in Embark, asking for the destination"
      (spy-on 'read-directory-name :and-return-value "neu")
      (spy-on 'org-files-db-process--interactive-config-name)
      (spy-on 'org-files-db-rename-directory)
      (let ((source (expand-file-name "sub" root)))
        (org-files-db-embark-rename-directory source)
        (expect 'read-directory-name :to-have-been-called-times 1)
        (expect 'org-files-db-rename-directory
                :to-have-been-called-with source "neu" nil)))

    (it "refuses a file in Embark"
      (expect (org-files-db-embark-rename-directory
               (expand-file-name "note.org" root))
              :to-throw 'user-error))))

(describe "Embark integration"
  (let ((cases
         '((org-files-db-embark-open-result org-files-db-actions-open-result "o")
           (org-files-db-embark-open-directory org-files-db-actions-open-directory "d")
           (org-files-db-embark-open-link-target org-files-db-actions-open-link-target "t")
           (org-files-db-embark-insert-file-link org-files-db-actions-insert-file-link "f")
           (org-files-db-embark-insert-heading-link org-files-db-actions-insert-heading-link "h")
           (org-files-db-embark-follow-heading-link org-files-db-actions-follow-heading-link "l")
           (org-files-db-embark-follow-or-open-heading org-files-db-actions-follow-or-open-heading "j")
           (org-files-db-embark-rename-file org-files-db-actions-rename-file "r"))))

    (it "loads the package without loading embark"
      (let ((emacs (expand-file-name invocation-name invocation-directory))
            (lisp (file-name-directory (locate-library "org-files-db"))))
        (unless (file-executable-p emacs)
          (buttercup-skip "No Emacs executable available"))
        (expect (call-process
                 emacs nil nil nil "-Q" "--batch" "-L" lisp
                 "-l" "org-files-db"
                 "--eval" "(when (featurep 'embark) (kill-emacs 1))")
                :to-equal 0)))

    (it "registers the keymap in embark-keymap-alist"
      (org-files-db-test--with-embark-mode
        (expect (cdr (assq 'org-files-db-result embark-keymap-alist))
                :to-be 'org-files-db-embark-result-map)))

    (it "registers nothing in Embark until the mode is enabled"
      (unless (require 'embark nil t)
        (buttercup-skip "Embark is not available"))
      (expect org-files-db-embark-mode :to-be nil)
      (expect (assq 'org-files-db-result embark-keymap-alist) :to-be nil)
      (expect (lookup-key embark-file-map "M") :not :to-be
              'org-files-db-embark-rename-directory))

    (it "removes its Embark registrations when the mode is disabled"
      (org-files-db-test--with-embark-mode)
      (expect (assq 'org-files-db-result embark-keymap-alist) :to-be nil)
      (expect (assq 'org-files-db-result embark-exporters-alist) :to-be nil)
      (expect (memq #'org-files-db-embark--export-target
                    embark-target-finders)
              :to-be nil)
      (expect (lookup-key embark-file-map "M") :not :to-be
              'org-files-db-embark-rename-directory)
      (expect (keymap-parent org-files-db-embark-result-map) :to-be nil))

    (it "stays off with a user error when Embark is not installed"
      (let ((require-function (symbol-function 'require)))
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &rest args)
                     (unless (eq feature 'embark)
                       (apply require-function feature args)))))
          (unwind-protect
              (progn
                (expect (org-files-db-embark-mode 1) :to-throw 'user-error)
                (expect org-files-db-embark-mode :to-be nil))
            (org-files-db-embark-mode -1)))))

    (it "keeps a binding of M in the Embark file map that is not its own"
      (unless (require 'embark nil t)
        (buttercup-skip "Embark is not available"))
      (unwind-protect
          (progn
            (keymap-set embark-file-map "M" #'ignore)
            (org-files-db-test--with-embark-mode
              (expect (keymap-lookup embark-file-map "M") :to-be 'ignore))
            (expect (keymap-lookup embark-file-map "M") :to-be 'ignore))
        (keymap-unset embark-file-map "M" t)))

    (it "binds each key to its Embark command"
      (dolist (case cases)
        (expect (lookup-key org-files-db-embark-result-map (nth 2 case))
                :to-be (nth 0 case))))

    (it "opens exported filesystem results with RET and Embark d"
      (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity)
      (spy-on 'org-files-db-process--run-process :and-throw-error 'error)
      (dolist (case '(("fs-files" find-file "/notes-test/notes/invoice.pdf" "/notes-test/notes/")
                      ("fs-dirs" dired "/notes-test/notes/empty" "/notes-test/notes/empty")))
        (pcase-let* ((`(,fixture ,open ,path ,directory) case)
                     (presentation (org-files-db-presentation--decode
                                    (org-files-db-test--fixture fixture)))
                     (candidates (org-files-db-presentation--candidates presentation))
                     (buffer (org-files-db-embark-export candidates))
                     (opened nil))
          (unwind-protect
              (with-current-buffer buffer
                (spy-on open :and-call-fake (lambda (name &rest _) (setq opened name)))
                (call-interactively (key-binding (kbd "RET")))
                (expect opened :to-equal path)
                (setq opened nil)
                (spy-on 'dired :and-call-fake (lambda (name &rest _) (setq opened name)))
                (funcall (lookup-key org-files-db-embark-result-map "d")
                         (substring-no-properties (car candidates)))
                (expect opened :to-equal directory))
            (kill-buffer buffer)))))

    (it "dispatches the candidate record with the presentation bound"
      (dolist (case cases)
        (let* ((result (list (cons 'kind "heading") (cons 'id (nth 2 case))))
               (presentation
                (org-files-db-test--single-result-presentation result "work"))
               (candidate
                (car (org-files-db-presentation--candidates presentation)))
               seen)
          (spy-on (nth 1 case) :and-call-fake
                  (lambda (record &rest _)
                    (setq seen (list record
                                     org-files-db-actions--current-presentation
                                     org-files-db-actions--current-action-config))))
          (funcall (nth 0 case) candidate)
          (expect seen :to-equal (list result presentation "work")))))

    (it "resolves a candidate without properties by identity"
      (let* ((result '((kind . "heading") (id . 1)))
             (presentation
              (org-files-db-test--single-result-presentation result "work"))
             (candidate (substring-no-properties
                         (car (org-files-db-presentation--candidates presentation))))
             seen)
        (spy-on 'org-files-db-actions-open-result :and-call-fake
                (lambda (record) (setq seen (list record
                                                  org-files-db-actions--current-presentation))))
        (let ((org-files-db-presentation--current-read-presentation presentation))
          (org-files-db-embark-open-result candidate))
        (expect seen :to-equal (list result presentation))))

    (it "resolves a candidate without properties from the result buffer line"
      (let* ((result '((kind . "heading") (id . 1)))
             (presentation
              (org-files-db-test--single-result-presentation result "work"))
             (candidate (car (org-files-db-presentation--candidates presentation)))
             seen)
        (spy-on 'org-files-db-actions-open-result :and-call-fake
                (lambda (record) (setq seen (list record
                                                  org-files-db-actions--current-presentation))))
        (with-temp-buffer
          (org-files-db-export-mode)
          (org-files-db-results--insert (list candidate))
          (org-files-db-embark-open-result (substring-no-properties candidate)))
        (expect seen :to-equal (list result presentation))))

    (it "resolves a stripped candidate of the last read after the minibuffer exited"
      (let* ((result '((kind . "heading") (id . 1)))
             (presentation
              (org-files-db-test--single-result-presentation result "work"))
             (candidates (org-files-db-presentation--candidates presentation))
             (org-files-db-presentation--last-read (cons presentation candidates))
             seen)
        (spy-on 'org-files-db-actions-open-result :and-call-fake
                (lambda (record) (setq seen record)))
        (org-files-db-embark-open-result
         (substring-no-properties (car candidates)))
        (expect seen :to-equal result)))

    (it "keeps the general Embark actions such as export"
      (org-files-db-test--with-embark-mode
        (expect (lookup-key org-files-db-embark-result-map "E")
                :to-be 'embark-export)))

    (it "signals a user error without any presentation"
      (expect (org-files-db-embark-open-result "plain") :to-throw 'user-error))

    (it "sets the result category in completion metadata"
      (let* ((table (org-files-db-presentation--completion-table nil))
             (metadata (funcall table "" nil 'metadata)))
        (expect (cdr (assq 'category (cdr metadata)))
                :to-be 'org-files-db-result)))

    (describe "export"
      (let (presentation candidates)
        (before-each
          (let ((row
                 (lambda (index text)
                   (org-files-db-presentation--make-presentation-row
                    :result-index index
                    :row-context nil
                    :cells
                    (vector
                     (org-files-db-presentation--make-presentation-cell
                      :search-text text
                      :display-text text
                      :role 'title))))))
            (setq presentation
                  (org-files-db-presentation--make-presentation
                   :version 3 :database-id "db" :generation 1
                   :config "work" :schemas nil
                   :results
                   (vector
                    (org-files-db-presentation--make-record
                     :kind 'heading :id 1 :file "/a.org" :line 1)
                    (org-files-db-presentation--make-record
                     :kind 'file :id 2 :file "/b.org" :line 1))
                   :rows
                   (vector (funcall row 0 "First tag a")
                           (funcall row 0 "First tag b")
                           (funcall row 1 "Second"))))
            (setq candidates
                  (org-files-db-presentation--candidates presentation))))

        (after-each
          (when (get-buffer "*org-files-db export*")
            (kill-buffer "*org-files-db export*")))

        (it "lists one line per filtered candidate in order"
          (with-current-buffer
              (org-files-db-embark-export
               (list (nth 2 candidates) (nth 1 candidates)
                     (nth 0 candidates)))
            (expect major-mode :to-be 'org-files-db-export-mode)
            (expect buffer-read-only :to-be t)
            (expect (split-string (buffer-string) "\n" t)
                    :to-equal '("Second" "First tag b" "First tag a"))))

        (it "keeps rows of one result as separate lines with the same record"
          (with-current-buffer
              (org-files-db-embark-export (list (nth 0 candidates)
                                                (nth 1 candidates)))
            (let ((first (get-text-property 1 'org-files-db-result))
                  (second (progn (forward-line 1)
                                 (get-text-property
                                  (point) 'org-files-db-result))))
              (expect (count-lines (point-min) (point-max)) :to-be 2)
              (expect first :to-be second)
              (expect (get-text-property (point) 'org-files-db-candidate)
                      :to-equal (nth 1 candidates))
              (expect (get-text-property (point) 'org-files-db-presentation)
                      :to-be presentation))))

        (it "runs the default action for the record kind on RET"
          (let (seen)
            (spy-on 'org-files-db-actions-open-result
                    :and-call-fake
                    (lambda (record)
                      (push (list record
                                  org-files-db-actions--current-presentation
                                  org-files-db-actions--current-action-config)
                            seen)))
            (let ((org-files-db-heading-action #'org-files-db-actions-open-result)
                  (org-files-db-file-action #'org-files-db-actions-open-result))
              (with-current-buffer
                  (org-files-db-embark-export (list (nth 1 candidates)
                                                    (nth 2 candidates)))
                (execute-kbd-macro (kbd "RET"))
                (execute-kbd-macro (kbd "n"))
                (execute-kbd-macro (kbd "RET"))))
            (expect (mapcar #'car (reverse seen))
                    :to-equal
                    (list (aref (org-files-db-presentation-results presentation) 0)
                          (aref (org-files-db-presentation-results presentation) 1)))
            (expect (nth 1 (car seen)) :to-be presentation)
            (expect (nth 2 (car seen)) :to-equal "work")))

        (it "finds the candidate at point as Embark target"
          (with-current-buffer
              (org-files-db-embark-export (list (nth 0 candidates)
                                                (nth 2 candidates)))
            (forward-line 1)
            (forward-char 2)
            (let ((target (org-files-db-embark--export-target)))
              (expect (car target) :to-be 'org-files-db-result)
              (expect (cadr target) :to-equal (nth 2 candidates))
              (expect (caddr target) :to-be (line-beginning-position))
              (expect (cdddr target) :to-be (line-end-position)))))

        (it "finds no target outside the export mode"
          (with-temp-buffer
            (expect (org-files-db-embark--export-target) :to-be nil)))

        (it "registers the exporter and target finder"
          (org-files-db-test--with-embark-mode
            (expect (cdr (assq 'org-files-db-result embark-exporters-alist))
                    :to-be 'org-files-db-embark-export)
            (expect (memq #'org-files-db-embark--export-target
                          embark-target-finders)
                    :to-be-truthy)))))))

(defun org-files-db-test--outline-trim (node matched)
  "Return outline NODE with MATCHED flags set and unmatched leaves removed.
Return nil when nothing below NODE is matched and NODE is not a root."
  (let* ((children (delq nil
                         (mapcar (lambda (child)
                                   (org-files-db-test--outline-trim child matched))
                                 (append (alist-get 'children node) nil))))
         (is-matched (and (memq (alist-get 'id node) matched) t)))
    (when (or children is-matched (eq (alist-get 'kind node) 'root))
      (setf (alist-get 'children node) (vconcat children))
      (setf (alist-get 'matched node) (if is-matched t :false))
      node)))

(defun org-files-db-test--outline-json (corpus matched)
  "Return the outline fixture for CORPUS with only the ids MATCHED matched."
  (let ((data (json-parse-string
               (org-files-db-test--corpus-fixture
                "query-json-outline-by-ids.json" corpus)
               :object-type 'alist)))
    (setf (alist-get 'results data)
          (vconcat (mapcar (lambda (root)
                             (org-files-db-test--outline-trim root matched))
                           (alist-get 'results data))))
    (json-serialize data)))

(defmacro org-files-db-test--outline-options (options &rest body)
  "Run BODY with the outline export OPTIONS plist bound."
  (declare (indent 1))
  `(let ((org-files-db-outline-export-ancestors
          (if (plist-member ,options :ancestors) (plist-get ,options :ancestors) t))
         (org-files-db-outline-export-children (plist-get ,options :children))
         (org-files-db-outline-export-planning
          (if (plist-member ,options :planning) (plist-get ,options :planning) t))
         (org-files-db-outline-export-properties (plist-get ,options :properties))
         (org-files-db-outline-export-body (plist-get ,options :body)))
     ,@body))

(describe "outline export"
  (let (corpus file)
    (before-each
      (setq org-files-db-test--actions-directory
            (make-temp-file "org-files-db-outline-" t)
            corpus (file-name-as-directory org-files-db-test--actions-directory)
            file (expand-file-name "outline.org" corpus))
      (copy-file (expand-file-name "corpus/outline.org"
                                   org-files-db-test--fixture-directory)
                 file)
      (spy-on 'org-files-db-process--run-process :and-throw-error 'error))

    (after-each
      (dolist (buffer (buffer-list))
        (when-let* ((name (buffer-file-name buffer)))
          (when (string-prefix-p org-files-db-test--actions-directory name)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))))
      (when (get-buffer "*org-files-db outline*")
        (kill-buffer "*org-files-db outline*"))
      (delete-directory org-files-db-test--actions-directory t))

    (cl-flet*
        ((record (id &optional (kind 'heading))
           (org-files-db-presentation--make-record
            :kind kind :id id :file file))
         (export (matched options &optional records)
           (spy-on 'org-files-db-process--run-process :and-return-value
                   (list :status 0
                         :stdout (org-files-db-test--outline-json corpus matched)))
           (let* ((org-files-db-configs (org-files-db-test--actions-configs))
                  (org-files-db-default-config "main")
                  (records (or records (mapcar #'record matched)))
                  (presentation (org-files-db-test--single-result-presentation
                                 (car records) "main")))
             (org-files-db-test--outline-options options
               (with-current-buffer
                   (org-files-db-outline-export records presentation)
                 (buffer-substring-no-properties (point-min) (point-max))))))
         (expected (text)
           (string-replace "@P@" (abbreviate-file-name file) text)))

      (it "exports the matched headings under their shared ancestors"
        (expect (export '(8 9 11) nil)
                :to-equal
                (expected "* [[file:@P@][Outline]]
** [[file:@P@::#parent][Parent]] :proj:
*** TODO [[id:b1b2c3d4-0000-4000-8000-000000000002][Child one]] :work:
SCHEDULED: <2026-10-02 Fri>
**** [[file:@P@::14][Grandchild]]
*** [[file:@P@::16][Child two]]
** [[file:@P@::17][Other]]
*** [[file:@P@::18][Match in other]]
"))
        (let ((arguments (car (spy-calls-args-for
                               'org-files-db-process--run-process 0))))
          (expect arguments :to-contain "--output")
          (expect (cadr (member "--output" arguments)) :to-equal "outline")
          (expect arguments :to-contain "--expect-generation")
          (expect (car (last arguments)) :to-equal "(headings (id 8 9 11))")))

      (it "lists only the matched headings flat without ancestors"
        (expect (export '(8 9 11) '(:ancestors nil))
                :to-equal
                (expected "* [[file:@P@][Outline]]
** [[file:@P@::14][Grandchild]]
** [[file:@P@::16][Child two]]
** [[file:@P@::18][Match in other]]
")))

      (it "adds children or the subtree of matched headings as links"
        (dolist (case
                 `((nil . "* [[file:@P@][Outline]]
** [[file:@P@::#parent][Parent]] :proj:
")
                   (children . "* [[file:@P@][Outline]]
** [[file:@P@::#parent][Parent]] :proj:
*** TODO [[id:b1b2c3d4-0000-4000-8000-000000000002][Child one]] :work:
*** [[file:@P@::16][Child two]]
")
                   (subtree . "* [[file:@P@][Outline]]
** [[file:@P@::#parent][Parent]] :proj:
*** TODO [[id:b1b2c3d4-0000-4000-8000-000000000002][Child one]] :work:
**** [[file:@P@::14][Grandchild]]
*** [[file:@P@::16][Child two]]
")))
          (expect (export '(6) (list :children (car case)))
                  :to-equal (expected (cdr case)))))

      (it "adds children below flat matched headings and skips other matches"
        (expect (export '(6 7) '(:ancestors nil :children subtree))
                :to-equal
                (expected "* [[file:@P@][Outline]]
** [[file:@P@::#parent][Parent]] :proj:
*** [[file:@P@::16][Child two]]
** TODO [[id:b1b2c3d4-0000-4000-8000-000000000002][Child one]] :work:
SCHEDULED: <2026-10-02 Fri>
*** [[file:@P@::14][Grandchild]]
")))

      (it "copies planning, properties and body of matched headings only"
        (let ((child "*** TODO [[id:b1b2c3d4-0000-4000-8000-000000000002][Child one]] :work:\n")
              (planning "SCHEDULED: <2026-10-02 Fri>\n")
              (properties ":PROPERTIES:\n:ID:       b1b2c3d4-0000-4000-8000-000000000002\n:END:\n")
              (body "Child body.\n"))
          (dolist (case `((nil ,(concat child planning))
                          ((:planning nil) ,child)
                          ((:properties t) ,(concat child planning properties))
                          ((:body t) ,(concat child planning body))
                          ((:planning nil :properties t :body t)
                           ,(concat child properties body))))
            (expect (export '(7) (car case))
                    :to-equal
                    (expected (concat "* [[file:@P@][Outline]]\n"
                                      "** [[file:@P@::#parent][Parent]] :proj:\n"
                                      (cadr case)))))))

      (it "marks matched headline lines with the match face only"
        (export '(8 9 11) nil)
        (with-current-buffer "*org-files-db outline*"
          (let (marked plain)
            (goto-char (point-min))
            (while (not (eobp))
              (let ((faces (delq nil
                                 (mapcar (lambda (overlay)
                                           (overlay-get overlay 'face))
                                         (overlays-at
                                          (save-excursion
                                            (skip-chars-forward "* ")
                                            (point))))))
                    (line (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position))))
                (if (memq 'org-files-db-outline-match faces)
                    (push line marked)
                  (push line plain)))
              (forward-line 1))
            (expect (length marked) :to-be 3)
            (expect (cl-every (lambda (line)
                                (string-match-p "Grandchild\\|Child two\\|Match in other" line))
                              marked)
                    :to-be-truthy)
            (expect (cl-some (lambda (line)
                               (string-match-p "Grandchild\\|Child two\\|Match in other" line))
                             plain)
                    :to-be nil))))

      (it "leaves the stars of a matched headline without the match face"
        (export '(8 9 11) nil)
        (with-current-buffer "*org-files-db outline*"
          (goto-char (point-min))
          (let (stars)
            (while (re-search-forward "^\\*+" nil t)
              (dotimes (offset (- (match-end 0) (match-beginning 0)))
                (dolist (overlay (overlays-at (+ (match-beginning 0) offset)))
                  (push (overlay-get overlay 'face) stars))))
            (expect (memq 'org-files-db-outline-match stars) :to-be nil))))

      (it "shows a read-only outline buffer that saves without faces"
        (export '(8 9 11) nil)
        (with-current-buffer "*org-files-db outline*"
          (let ((target (expand-file-name "saved.org" corpus)))
            (expect major-mode :to-be 'org-mode)
            (expect buffer-read-only :to-be t)
            (expect (key-binding (kbd "C-x C-s"))
                    :to-be 'org-files-db-outline-export-save)
            (expect (org-files-db-outline-export-save target) :to-equal target)
            (with-temp-buffer
              (insert-file-contents target)
              (expect (buffer-string) :to-equal
                      (buffer-substring-no-properties
                       (with-current-buffer "*org-files-db outline*" (point-min))
                       (with-current-buffer "*org-files-db outline*" (point-max))))
              (expect (next-single-property-change (point-min) 'face nil (point-max))
                      :to-equal (point-max))))))

      (it "rejects results that are not headings without exporting"
        (dolist (kind '(file link))
          (expect (export '(8) nil (list (record 8 kind)))
                  :to-throw 'user-error '("Outline export needs heading results")))
        (expect 'org-files-db-process--run-process :not :to-have-been-called)
        (expect (get-buffer "*org-files-db outline*") :to-be nil))

      (it "exports a file root result as its marked file heading"
        (expect (export '(2) nil (list (record 2 'root)))
                :to-equal (expected "* [[file:@P@][Outline]]\n"))
        (with-current-buffer "*org-files-db outline*"
          (goto-char (point-min))
          (skip-chars-forward "* ")
          (expect (cl-some (lambda (overlay)
                             (eq (overlay-get overlay 'face)
                                 'org-files-db-outline-match))
                           (overlays-at (point)))
                  :to-be-truthy)))

      (it "shows the headings of a query directly as an outline"
        (let ((presentation (org-files-db-test--single-result-presentation
                             (record 8) "main"))
              (target nil))
          (spy-on 'org-files-db-query-results :and-return-value presentation)
          (spy-on 'org-files-db-outline-export
                  :and-call-fake (lambda (records presentation)
                                   (setq target (cons records presentation))))
          (org-files-db-outline-query '(headings (todo "NEXT")) :config "main")
          (expect 'org-files-db-query-results :to-have-been-called-with
                  '(headings (todo "NEXT")) :config "main")
          (expect (mapcar #'org-files-db-record-id (car target)) :to-equal '(8))
          (expect (cdr target) :to-be presentation)
          (expect (org-files-db-outline-query '(files))
                  :to-throw 'user-error '("Outline export needs heading results"))))

      (it "shows the headings of a view directly as an outline"
        (let* ((presentation (org-files-db-test--single-result-presentation
                              (record 8) "main"))
               (org-files-db-configs (org-files-db-test--actions-configs))
               (org-files-db-default-config "main")
               (org-files-db-views '(("h" :query (headings)) ("f" :query (files))))
               (target nil))
          (spy-on 'org-files-db-views--presentation :and-return-value presentation)
          (spy-on 'org-files-db-outline-export
                  :and-call-fake (lambda (records presentation)
                                   (setq target (cons records presentation))))
          (org-files-db-outline-view "h")
          (expect (mapcar #'org-files-db-record-id (car target)) :to-equal '(8))
          (expect (cdr target) :to-be presentation)
          (expect (org-files-db-outline-view "f")
                  :to-throw 'user-error '("Outline export needs heading results"))))

      (it "reports a stale index and exports nothing"
        (spy-on 'org-files-db-process--run-process :and-return-value
                (list :status 1 :stdout ""
                      :stderr (org-files-db-test--fixture-text
                               "error-stale-index.stderr")))
        (let ((org-files-db-configs (org-files-db-test--actions-configs))
              (org-files-db-default-config "main"))
          (expect (org-files-db-outline-export
                   (list (record 8))
                   (org-files-db-test--single-result-presentation
                    (record 8) "main"))
                  :to-throw 'user-error '("Index changed, run the query again")))
        (expect (get-buffer "*org-files-db outline*") :to-be nil))

      (it "reports a changed source file and exports nothing"
        (dolist (change '(("* Parent" . "* Renamed")
                          ("#+title: Outline\n" . "#+title: Outline\n\n")
                          ("** Match in other" . "*** Match in other")))
          (with-temp-file file
            (insert (string-replace
                     (car change) (cdr change)
                     (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "corpus/outline.org"
                                          org-files-db-test--fixture-directory))
                       (buffer-string)))))
          (expect (export '(8 9 11) nil)
                  :to-throw 'user-error '("Index changed, run the query again"))
          (expect (get-buffer "*org-files-db outline*") :to-be nil)))

      (it "reports a missing source file"
        (delete-file file)
        (expect (export '(8 9 11) nil)
                :to-throw 'user-error '("Index changed, run the query again"))))))

(describe "outline export through Embark"
  (let (presentation candidates)
    (before-each
      (let ((cell (lambda (text)
                    (org-files-db-presentation--make-presentation-cell
                     :search-text text :display-text text :role 'title))))
        (setq presentation
              (org-files-db-presentation--make-presentation
               :version 3 :database-id "db" :generation 1
               :config "work" :schemas nil
               :results (vector
                         (org-files-db-presentation--make-record
                          :kind 'heading :id 1 :file "/a.org" :line 1)
                         (org-files-db-presentation--make-record
                          :kind 'heading :id 2 :file "/a.org" :line 2))
               :rows (vector
                      (org-files-db-presentation--make-presentation-row
                       :result-index 0 :cells (vector (funcall cell "One")))
                      (org-files-db-presentation--make-presentation-row
                       :result-index 1 :cells (vector (funcall cell "Two"))))))
        (setq candidates (org-files-db-presentation--candidates presentation)))
      (spy-on 'org-files-db-outline-export :and-return-value 'buffer))

    (after-each
      (when (get-buffer "*org-files-db export*")
        (kill-buffer "*org-files-db export*")))

    (it "exports the candidates as an outline"
      (expect (org-files-db-embark-export-outline (reverse candidates))
              :to-be 'buffer)
      (expect (spy-calls-args-for 'org-files-db-outline-export 0)
              :to-equal
              (list (list (aref (org-files-db-presentation-results presentation) 1)
                          (aref (org-files-db-presentation-results presentation) 0))
                    presentation)))

    (it "converts the rows of the flat export buffer with o"
      (with-current-buffer (org-files-db-embark-export candidates)
        (expect (key-binding (kbd "o")) :to-be 'org-files-db-embark-export-outline)
        (execute-kbd-macro (kbd "o")))
      (expect (length (car (spy-calls-args-for 'org-files-db-outline-export 0)))
              :to-be 2))

    (it "rejects other buffers and empty candidates"
      (with-temp-buffer
        (expect (org-files-db-results--outline-candidates)
                :to-throw 'user-error))
      (expect (org-files-db-embark-export-outline nil)
              :to-throw 'user-error))))

(describe "result buffer"
  (let (output calls)
    (cl-flet ((presentation (name &optional keep)
                (let ((value (org-files-db-presentation--decode
                              (org-files-db-test--fixture name))))
                  (when keep
                    (setf (org-files-db-presentation-rows value)
                          (cl-subseq (org-files-db-presentation-rows value)
                                     0 keep)))
                  (setf (org-files-db-presentation-config value) "main")
                  value)))
      (before-each
        (setq org-files-db-test--directory
              (make-temp-file "org-files-db-results-test-" t)
              org-files-db-cache-mode nil
              calls nil
              output (presentation "headings"))
        (spy-on 'org-files-db-query-results
                :and-call-fake
                (lambda (&rest args) (push args calls) output))
        (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity))

      (after-each
        (dolist (name '("*org-files-db: query*" "*org-files-db: tasks*"))
          (when (get-buffer name) (kill-buffer name)))
        (when (file-directory-p org-files-db-test--directory)
          (delete-directory org-files-db-test--directory t)))

      (it "shows all rows of a query with their records"
        (with-current-buffer (org-files-db-show-query '(headings))
          (let ((results (org-files-db-presentation-results output)))
            (expect (buffer-name) :to-equal "*org-files-db: query*")
            (expect major-mode :to-be 'org-files-db-export-mode)
            (expect (count-lines (point-min) (point-max))
                    :to-be (length (org-files-db-presentation-rows output)))
            (dotimes (index (length (org-files-db-presentation-rows output)))
              (goto-char (point-min))
              (forward-line index)
              (let ((record (get-text-property (point) 'org-files-db-result)))
                (expect record :to-be
                        (aref results (org-files-db-presentation-row-result-index
                                       (aref (org-files-db-presentation-rows output)
                                             index))))
                (expect (get-text-property (point) 'org-files-db-presentation)
                        :to-be output))))))

      (it "passes the query keywords on, except the action, and again on refresh"
        (with-current-buffer
            (org-files-db-show-query '(headings) :config "main" :columns '((title))
                                     :sort nil :action #'ignore)
          (expect (car calls) :to-equal
                  '((headings) :config "main" :columns ((title)) :sort nil
                    :show-hidden nil))
          (org-files-db-results-refresh)
          (expect (length calls) :to-be 2)
          (expect (car calls) :to-equal (cadr calls))))

      (it "keeps inherited hidden visibility through result refresh"
        (let ((org-files-db-show-hidden t))
          (with-current-buffer (org-files-db-show-query '(fs-files))
            (setq org-files-db-show-hidden nil)
            (org-files-db-results-refresh)))
        (expect (plist-get (cdr (car calls)) :show-hidden) :to-be t)
        (expect (plist-get (cdr (cadr calls)) :show-hidden) :to-be t))

      (it "shows a view by name and refreshes it through the view path"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main")
               (org-files-db-views '(("tasks" :query (headings (todo "NEXT"))))))
          (setq output (presentation "headings" 2))
          (with-current-buffer (org-files-db-show-view "tasks")
            (expect (buffer-name) :to-equal "*org-files-db: tasks*")
            (expect (count-lines (point-min) (point-max)) :to-be 2)
            (expect (caar calls) :to-equal '(headings (todo "NEXT")))
            (setq output (presentation "headings" 4))
            (call-interactively (key-binding (kbd "g")))
            (expect (length calls) :to-be 2)
            (expect (count-lines (point-min) (point-max)) :to-be 4))))

      (it "keeps a view's hidden visibility through result refresh"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main")
               (org-files-db-show-hidden t)
               (org-files-db-views '(("files" :query (fs-files)))))
          (with-current-buffer (org-files-db-show-view "files")
            (setq org-files-db-show-hidden nil)
            (org-files-db-results-refresh)))
        (expect (plist-get (cdr (car calls)) :show-hidden) :to-be t)
        (expect (plist-get (cdr (cadr calls)) :show-hidden) :to-be t))

      (it "reads the view name with completion when none is given"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main")
               (org-files-db-views '(("tasks" :query (headings)))))
          (spy-on 'completing-read :and-return-value "tasks")
          (expect (buffer-name (org-files-db-show-view)) :to-equal "*org-files-db: tasks*")))

      (it "shows a view with :display buffer from org-files-db-view"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main")
               (org-files-db-views '(("tasks" :query (headings) :display buffer))))
          (spy-on 'completing-read)
          (let ((buffer (org-files-db-view "tasks")))
            (expect (buffer-name buffer) :to-equal "*org-files-db: tasks*")
            (expect 'completing-read :not :to-have-been-called))))

      (it "validates the :display value"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main"))
          (dolist (case '((nil . t) (buffer . t) (window . nil) ("buffer" . nil)))
            (let ((org-files-db-views
                   `(("v" :query (headings) :display ,(car case)))))
              (if (cdr case)
                  (expect (org-files-db-views--validate-views) :to-equal org-files-db-views)
                (expect (org-files-db-views--validate-views) :to-throw 'user-error))))))

      (it "keeps the point line on refresh"
        (with-current-buffer (org-files-db-show-query '(headings))
          (forward-line 3)
          (org-files-db-results-refresh)
          (expect (line-number-at-pos) :to-be 4)
          (setq output (presentation "headings" 2))
          (org-files-db-results-refresh)
          (expect (line-number-at-pos) :to-be 2)))

      (it "runs the view action on RET and the kind default otherwise"
        (let* ((main (org-files-db-test--config-file "main.toml"))
               (org-files-db-configs `(("main" . ,main)))
               (org-files-db-default-config "main")
               (view-seen nil)
               (default-seen nil)
               (org-files-db-heading-action (lambda (record) (setq default-seen record)))
               (org-files-db-views
                `(("tasks" :query (headings)
                   :action ,(lambda (record) (setq view-seen record))))))
          (with-current-buffer (org-files-db-show-view "tasks")
            (call-interactively (key-binding (kbd "RET"))))
          (expect (org-files-db-record-p view-seen) :to-be t)
          (expect default-seen :to-be nil)
          (with-current-buffer (org-files-db-show-query '(headings))
            (call-interactively (key-binding (kbd "RET"))))
          (expect (org-files-db-record-p default-seen) :to-be t)))

      (it "shows one No results line for an empty result"
        (setq output (presentation "headings" 0))
        (with-current-buffer (org-files-db-show-query '(headings))
          (expect (buffer-string) :to-equal "No results\n")
          (expect (call-interactively (key-binding (kbd "RET"))) :to-throw 'user-error)))

      (it "reuses the buffer for the same view or query"
        (let ((first (org-files-db-show-query '(headings))))
          (expect (org-files-db-show-query '(files)) :to-be first)
          (expect (length (cl-remove-if-not
                           (lambda (buffer)
                             (string-prefix-p "*org-files-db: query" (buffer-name buffer)))
                           (buffer-list)))
                  :to-be 1))))))

(provide 'org-files-db-test)

(describe "ad-hoc result buffer"
  (let (calls main)
    (before-each
      (setq org-files-db-test--directory
            (make-temp-file "org-files-db-adhoc-buffer-" t)
            main (org-files-db-test--config-file "main.toml")
            org-files-db-cache-mode nil
            calls nil)
      (spy-on 'org-files-db-process--call-json :and-call-fake
              (lambda (arguments &optional _input)
                (push arguments calls)
                (org-files-db-test--fixture "headings")))
      (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity))

    (after-each
      (when (get-buffer "*org-files-db: query*")
        (kill-buffer "*org-files-db: query*"))
      (when (file-directory-p org-files-db-test--directory)
        (delete-directory org-files-db-test--directory t)))

    (it "refreshes an ad-hoc buffer by re-running the ad-hoc query"
      (let ((org-files-db-configs `(("main" . ,main)))
            (org-files-db-default-config "main"))
        (with-current-buffer
            (org-files-db-show-query '(headings) :sources '("/n/a.org" "/n/dir")
                                     :recursive t)
          (org-files-db-results-refresh)
          (expect (length calls) :to-be 2)
          (expect (car calls) :to-equal (cadr calls))
          (dolist (arguments calls)
            (expect (member "--source" arguments) :to-be-truthy)
            (expect (member "--recursive" arguments) :to-be-truthy)
            (expect (seq-filter (lambda (argument)
                                  (string-prefix-p "--expect-" argument))
                                arguments)
                    :to-equal nil)
            (expect (seq-some (lambda (argument) (string-match-p "(id " argument))
                              arguments)
                    :to-be nil)))))

    (it "refreshes relative sources from a buffer in another directory"
      (let ((org-files-db-configs `(("main" . ,main)))
            (org-files-db-default-config "main")
            (default-directory (file-name-as-directory
                                (expand-file-name "rel" org-files-db-test--directory))))
        (with-current-buffer
            (org-files-db-show-query '(headings) :sources '("a.org"))
          (let ((default-directory "/"))
            (org-files-db-results-refresh))
          (expect (length calls) :to-be 2)
          (expect (car calls) :to-equal (cadr calls))
          (expect (cadr (member "--source" (car calls)))
                  :to-equal (expand-file-name "a.org" default-directory)))))))

(describe "view candidate cache"
  (let (status-calls presentation-calls generation date presentations)
    (before-each
      (setq org-files-db-test--directory
            (make-temp-file "org-files-db-vcache-test-" t)
            org-files-db-cache-mode t
            status-calls 0
            presentation-calls 0
            generation 1
            date "2026-01-01"
            presentations nil)
      (org-files-db-views--candidate-cache-clear)
      (spy-on 'org-files-db-process--call-json
              :and-call-fake
              (lambda (&rest _args)
                (setq status-calls (1+ status-calls))
                `((database_id . "db") (generation . ,generation))))
      (spy-on 'org-files-db-views--date :and-call-fake (lambda () date))
      (let ((build
             (lambda (name)
               (setq presentation-calls (1+ presentation-calls))
               (let ((value (org-files-db-presentation--decode
                             (org-files-db-test--fixture "headings"))))
                 (setf (org-files-db-presentation-config value) "main")
                 (push (cons name value) presentations)
                 value))))
        (spy-on 'org-files-db-cache--view-presentation
                :and-call-fake build)
        (spy-on 'org-files-db-views--presentation
                :and-call-fake
                (lambda (name)
                  (if org-files-db-cache-mode
                      (org-files-db-cache--view-presentation name)
                    (funcall build name))))))

    (after-each
      (setq org-files-db-cache-mode nil)
      (org-files-db-views--candidate-cache-clear)
      (when (file-directory-p org-files-db-test--directory)
        (delete-directory org-files-db-test--directory t)))

    (it "reuses candidates while index, definition and date are unchanged"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t)))
             (first (org-files-db-views--candidates "tasks"))
             (second (org-files-db-views--candidates "tasks")))
        (expect presentation-calls :to-be 1)
        (expect status-calls :to-be 2)
        (expect (car second) :to-be (car first))
        (expect (cdr second) :to-be (cdr first))))

    (it "rebuilds when the generation changes"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t)))
             (first (org-files-db-views--candidates "tasks")))
        (setq generation 2)
        (expect (cdr (org-files-db-views--candidates "tasks"))
                :not :to-be (cdr first))
        (expect presentation-calls :to-be 2)))

    (it "rebuilds when the date changes"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t))))
        (org-files-db-views--candidates "tasks")
        (setq date "2026-01-02")
        (org-files-db-views--candidates "tasks")
        (expect presentation-calls :to-be 2)))

    (it "rebuilds when the view definition changes"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t))))
        (org-files-db-views--candidates "tasks")
        (setq org-files-db-views '(("tasks" :query (headings (todo "NEXT")) :cache t)))
        (org-files-db-views--candidates "tasks")
        (expect presentation-calls :to-be 2)))

    (it "never asks for status or caches a view without :cache t"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache nil))))
        (org-files-db-views--candidates "tasks")
        (org-files-db-views--candidates "tasks")
        (expect presentation-calls :to-be 2)
        (expect status-calls :to-be 0)
        (expect org-files-db-views--candidate-entries :to-be nil)))

    (it "never asks for status or caches while cache mode is off"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-cache-mode nil)
             (org-files-db-views '(("tasks" :query (headings) :cache t))))
        (org-files-db-views--candidates "tasks")
        (org-files-db-views--candidates "tasks")
        (expect presentation-calls :to-be 2)
        (expect status-calls :to-be 0)
        (expect org-files-db-views--candidate-entries :to-be nil)))

    (it "reads a miss through the Rust view path"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t)))
             (value (org-files-db-presentation--decode
                     (org-files-db-test--fixture "headings"))))
        (spy-on 'org-files-db-cache--view-presentation
                :and-return-value value)
        (expect (car (org-files-db-views--candidates "tasks"))
                :to-be value)
        (expect 'org-files-db-cache--view-presentation
                :to-have-been-called-with "tasks")))

    (it "keeps every view without eviction"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (names (mapcar (lambda (index) (format "v%d" index))
                            (number-sequence 1 12)))
             (org-files-db-views
              (mapcar (lambda (name) (list name :query '(headings) :cache t))
                      names)))
        (dolist (name names)
          (org-files-db-views--candidates name))
        (dolist (name names)
          (org-files-db-views--candidates name))
        (expect presentation-calls :to-be 12)
        (expect (length org-files-db-views--candidate-entries) :to-be 12)))

    (it "reports cached views"
      (let* (rows (main (org-files-db-test--config-file "main.toml"))
                  (org-files-db-configs `(("main" . ,main)))
                  (org-files-db-default-config "main")
                  (org-files-db-views '(("tasks" :query (headings) :cache t))))
        (setq generation 7)
        (setq rows (length (cdr (org-files-db-views--candidates "tasks"))))
        (save-window-excursion
          (org-files-db-cache-report))
        (with-current-buffer "*org-files-db cache*"
          (expect (derived-mode-p 'special-mode) :to-be-truthy)
          (expect (buffer-string) :to-match "tasks")
          (expect (buffer-string) :to-match (format " %d " rows))
          (expect (buffer-string) :to-match "[0-9]+\\.[0-9] MB")
          (expect (buffer-string) :to-match " 7 ")
          (expect (buffer-string) :to-match "Total: "))
        (kill-buffer "*org-files-db cache*")))

    (it "reports an empty cache"
      (save-window-excursion
        (org-files-db-cache-report))
      (with-current-buffer "*org-files-db cache*"
        (expect (buffer-string) :to-match "No views cached")
        (expect (buffer-string) :not :to-match "cache-mode is off")
        (setq org-files-db-cache-mode nil)
        (save-window-excursion
          (org-files-db-cache-report))
        (expect (buffer-string) :to-match "cache-mode is off"))
      (kill-buffer "*org-files-db cache*"))

    (it "is cleared when the cache mode is toggled"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t))))
        (org-files-db-views--candidates "tasks")
        (org-files-db-cache-mode -1)
        (expect org-files-db-views--candidate-entries :to-be nil)))

    (it "is used by org-files-db-view and org-files-db-show-view"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t :action ignore))))
        (spy-on 'org-files-db-presentation--read :and-return-value 'record)
        (spy-on 'pop-to-buffer-same-window :and-call-fake #'identity)
        (expect (org-files-db-view "tasks") :to-be 'record)
        (expect (org-files-db-view "tasks") :to-be 'record)
        (expect (nth 2 (spy-calls-args-for 'org-files-db-presentation--read 1))
                :to-be (cdr (org-files-db-views--candidates "tasks")))
        (kill-buffer (org-files-db-show-view "tasks"))
        (expect presentation-calls :to-be 1)))

    (it "still guards stale indexes with the stored identifiers"
      (let* ((main (org-files-db-test--config-file "main.toml"))
             (org-files-db-configs `(("main" . ,main)))
             (org-files-db-default-config "main")
             (org-files-db-views '(("tasks" :query (headings) :cache t)))
             (entry (org-files-db-views--candidates "tasks")))
        (expect (org-files-db-presentation-database-id (car entry))
                :to-equal
                (org-files-db-presentation-database-id
                 (cdr (car presentations))))
        (expect (org-files-db-presentation-generation (car entry))
                :to-equal
                (org-files-db-presentation-generation
                 (cdr (car presentations))))))))

(describe "org-files-db-search"
  :var (json calls)
  (before-each
    (setq calls nil)
    (spy-on 'org-files-db-process--config-name :and-return-value "notes")
    (spy-on 'org-files-db-process--config-arguments :and-return-value nil)
    (setq json
          (concat
           "[{\"id\":2,\"title\":\"Videos\",\"location\":{\"file_path\":\"/n/a.org\","
           "\"line\":4,\"byte_start\":30},\"rank\":-1.0,\"occurrences\":["
           "{\"field\":\"body\",\"line\":8,\"column\":4,\"byte_start\":70,\"byte_end\":74,"
           "\"snippet\":\"Ein test und test.\",\"snippet_start\":4,\"snippet_end\":8},"
           "{\"field\":\"body\",\"line\":8,\"column\":13,\"byte_start\":79,\"byte_end\":83,"
           "\"snippet\":\"Ein test und test.\",\"snippet_start\":13,\"snippet_end\":17}]},"
           "{\"id\":1,\"title\":\"a\",\"location\":{\"file_path\":\"/n/a.org\","
           "\"line\":1,\"byte_start\":0},\"rank\":-0.5,\"occurrences\":["
           "{\"field\":\"title\",\"line\":null,\"column\":null,\"byte_start\":null,"
           "\"byte_end\":null,\"snippet\":\"a\",\"snippet_start\":0,\"snippet_end\":1}]}]")))

  (defun org-files-db-test--search-process (arguments &optional _input)
    (push arguments calls)
    (list :status 0 :stdout json :stderr ""))

  (it "requests occurrences, keeps the order and groups one line"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (let ((occurrences (org-files-db-search-occurrences "test")))
        (expect (car calls) :to-equal
                '("--error-format" "json" "search" "--format" "json"
                  "--occurrences" "test"))
        (expect (mapcar #'org-files-db-search-occurrence-byte-start occurrences)
                :to-equal '(70 0))
        (expect (mapcar #'org-files-db-search-occurrence-line occurrences)
                :to-equal '(8 1))
        (expect (org-files-db-search-occurrence-ranges (car occurrences))
                :to-equal '((4 . 8) (13 . 17)))
        (expect (org-files-db-search-occurrence-field (car occurrences))
                :to-equal 'body))))

  (it "limits the search to titles or bodies"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (let ((org-files-db-search--scope 'title))
        (org-files-db-search-occurrences "test")
        (expect (car calls) :to-equal
                '("--error-format" "json" "search" "--format" "json"
                  "--occurrences" "--title" "test")))
      (let ((org-files-db-search--scope 'body))
        (org-files-db-search-occurrences "test")
        (expect (car calls) :to-equal
                '("--error-format" "json" "search" "--format" "json"
                  "--occurrences" "--body" "test")))))

  (it "passes ad-hoc sources to search"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (dolist (case '((nil nil ("/n/a.org") nil
                           ("--occurrences" "--source" "/n/a.org" "test"))
                      (title nil ("/n/a.org" "/n/dir") nil
                             ("--occurrences" "--title" "--source" "/n/a.org"
                              "--source" "/n/dir" "test"))
                      (body nil ("/n/dir") t
                            ("--occurrences" "--body" "--source" "/n/dir"
                             "--recursive" "test"))
                      (nil t ("/n/a.org") t
                           ("--occurrences" "--substring" "--source" "/n/a.org"
                            "--recursive" "test"))
                      (nil nil nil nil ("--occurrences" "test"))))
        (pcase-let ((`(,scope ,substring ,sources ,recursive ,expected) case))
          (setq calls nil)
          (let ((org-files-db-search--scope scope))
            (org-files-db-search-occurrences "test" nil substring sources
                                             recursive))
          (expect (cddr (member "--format" (car calls))) :to-equal expected)))))

  (it "passes the configuration after the ad-hoc flags"
    (cl-letf (((symbol-function 'org-files-db-process--config-arguments)
               (lambda (&rest _) '("--config" "/c.toml")))
              ((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (dolist (case '((nil nil
                           ("--occurrences" "--source" "/n/a.org" "--recursive"
                            "test"))
                      ("notes" nil
                       ("--occurrences" "--source" "/n/a.org" "--recursive"
                        "--config" "/c.toml" "test"))
                      (nil "notes"
                           ("--occurrences" "--source" "/n/a.org" "--recursive"
                            "--config" "/c.toml" "test"))))
        (pcase-let ((`(,config ,default ,expected) case))
          (let ((org-files-db-default-config default))
            (org-files-db-search-occurrences "test" config nil '("/n/a.org") t))
          (expect (cddr (member "--format" (car calls))) :to-equal expected)))))

  (it "rejects invalid search sources before a process"
    (spy-on 'org-files-db-process--run-process :and-throw-error 'error)
    (dolist (sources '("/n/a.org" ("") (42)))
      (expect (org-files-db-search-occurrences "test" nil nil sources)
              :to-throw 'user-error))
    (expect 'org-files-db-process--run-process :not :to-have-been-called))

  (it "passes sources from the search commands"
    (let (seen)
      (spy-on 'org-files-db-search--input-occurrences :and-call-fake
              (lambda (&rest _)
                (push (list org-files-db-search--scope
                            org-files-db-search--sources
                            org-files-db-search--recursive)
                      seen)
                (list (org-files-db-search--make-occurrence
                       :heading-id 1 :title "T" :file "/n/a.org" :field 'body
                       :line 3 :snippet "x" :ranges nil))))
      (spy-on 'read-string :and-return-value "test")
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt table &rest _)
                (car (all-completions "" table))))
      (spy-on 'org-files-db-actions--goto)
      (org-files-db-search nil '("/n/a.org") t)
      (org-files-db-search-title nil '("/n/dir") nil)
      (org-files-db-search-body nil '("/n/b.org" "/n/c.org") t)
      (org-files-db-search)
      (expect (nreverse seen) :to-equal
              '((nil ("/n/a.org") t)
                (title ("/n/dir") nil)
                (body ("/n/b.org" "/n/c.org") t)
                (nil nil nil)))))

  (it "searches the sources of the ad-hoc command, recursively with a prefix"
    (let ((file "/n/visited.org"))
      (spy-on 'org-files-db-search)
      (with-temp-buffer
        (setq buffer-file-name file)
        (let ((current-prefix-arg '(4)))
          (call-interactively #'org-files-db-search-ad-hoc))
        (let ((current-prefix-arg nil))
          (call-interactively #'org-files-db-search-ad-hoc))
        (set-buffer-modified-p nil))
      (expect (spy-calls-args-for 'org-files-db-search 0)
              :to-equal (list nil (list file) t))
      (expect (spy-calls-args-for 'org-files-db-search 1)
              :to-equal (list nil (list file) nil))))

  (it "runs an ad-hoc search end to end"
    (let ((file (expand-file-name "visited.org" temporary-file-directory))
          goto)
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 #'org-files-db-test--search-process)
                ((symbol-function 'read-string) (lambda (&rest _) "test"))
                ((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (nth 0 (all-completions "" table))))
                ((symbol-function 'org-files-db-actions--goto)
                 (lambda (&rest args) (setq goto args))))
        (let ((current-prefix-arg '(4)))
          (with-temp-buffer
            (setq buffer-file-name file)
            (call-interactively #'org-files-db-search-ad-hoc)
            (set-buffer-modified-p nil))))
      (expect (cddr (member "--format" (car calls))) :to-equal
              `("--occurrences" "--source" ,file "--recursive"
                "\"test\"*"))
      (expect goto :to-equal '("/n/a.org" 8 70))))

  (it "binds the scope in the title and body commands"
    (let (scopes)
      (spy-on 'org-files-db-search :and-call-fake
              (lambda (&rest _) (push org-files-db-search--scope scopes)))
      (org-files-db-search-title)
      (org-files-db-search-body)
      (org-files-db-search)
      (expect scopes :to-equal '(nil body title))))

  (it "falls back to the heading when an occurrence has no source position"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (let ((root (nth 1 (org-files-db-search-occurrences "test"))))
        (expect (org-files-db-search-occurrence-line root) :to-equal 1)
        (expect (org-files-db-search-occurrence-byte-start root) :to-equal 0))))

  (it "builds one candidate per line that highlights every match"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (let* ((candidates (org-files-db-search--candidates
                          (org-files-db-search-occurrences "test")))
             (first (car (nth 0 candidates)))
             (title (car (nth 1 candidates))))
        (expect (length candidates) :to-equal 2)
        (expect first :to-equal "Videos  a.org:8  Ein test und test.")
        (dolist (match (list (string-search "test" first)
                             (string-search "test" first 25)))
          (expect (get-text-property match 'face first)
                  :to-equal 'org-files-db-search-match))
        (expect title :to-equal "a  a.org:1")
        (expect (get-text-property 0 'face title)
                :to-equal '(org-files-db-search-match org-files-db-heading)))))

  (it "keeps the best lines of each heading and puts them first"
    (cl-flet ((line (id line matched)
                (org-files-db-search--make-occurrence
                 :heading-id id :title "T" :file "/n/a.org" :field 'body
                 :line line :snippet "s" :ranges nil :matched matched)))
      (let* ((pneu-only (line 1 3 '("Pneu")))
             (both (line 1 5 '("pneus" "Velo")))
             (velo-only (line 2 7 '("velo")))
             (accent (line 3 9 '("Präambel" "Pneu"))))
        (expect (org-files-db-search--rank
                 (list velo-only pneu-only both accent) '("pneu" "velo"))
                :to-equal (list both velo-only accent))
        (expect (org-files-db-search--score accent '("praam" "pneu"))
                :to-equal 2)
        (expect (org-files-db-search--score both nil) :to-equal 2))))

  (it "merges a long line with different snippets into one candidate"
    (let* ((first (org-files-db-search--make-occurrence
                   :heading-id 1 :field 'body :line 4 :snippet "aa pneu"
                   :ranges '((3 . 7)) :matched '("pneu")))
           (second (org-files-db-search--make-occurrence
                    :heading-id 1 :field 'body :line 4 :snippet "velo bb"
                    :ranges '((0 . 4)) :matched '("velo")))
           (grouped (org-files-db-search--group-occurrences (list first second))))
      (expect (length grouped) :to-equal 1)
      (expect (org-files-db-search-occurrence-ranges (car grouped))
              :to-equal '((3 . 7)))
      (expect (org-files-db-search-occurrence-matched (car grouped))
              :to-equal '("pneu" "velo"))))

  (it "numbers candidates with identical text"
    (let* ((occurrence (org-files-db-search--make-occurrence
                        :title "T" :file "/n/a.org" :field 'body :line 3
                        :snippet "x" :ranges nil))
           (candidates (org-files-db-search--candidates
                        (list occurrence (copy-sequence occurrence)))))
      (expect (car (nth 1 candidates)) :to-match "\\[2\\]\\'")))

  (it "turns the input into the occurrences of its search"
    (cl-letf (((symbol-function 'org-files-db-process--run-process)
               #'org-files-db-test--search-process))
      (expect (length (org-files-db-search--candidates
                       (org-files-db-search--input-occurrences "test" nil)))
              :to-equal 2)))

  (it "opens the selected occurrence at the match"
    (let (goto)
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 #'org-files-db-test--search-process)
                ((symbol-function 'read-string) (lambda (&rest _) "test"))
                ((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (nth 0 (all-completions "" table))))
                ((symbol-function 'org-files-db-actions--goto)
                 (lambda (&rest args) (setq goto args))))
        (org-files-db-search)
        (expect goto :to-equal '("/n/a.org" 8 70)))))

  (it "turns input words into quoted prefix terms in any order"
    (let ((org-files-db-search-input-style 'words))
      (expect (org-files-db-search--expression "  rez  foc ")
              :to-equal "\"rez\"* AND \"foc\"*")
      (expect (org-files-db-search--expression "a\"b OR")
              :to-equal "\"a\"\"b\"* AND \"OR\"*"))
    (let ((org-files-db-search-input-style 'fts))
      (expect (org-files-db-search--expression " \"a b\" OR c ")
              :to-equal "\"a b\" OR c"))
    (let ((org-files-db-search-input-style 'substring))
      (expect (org-files-db-search--expression "zept ab foc")
              :to-equal "\"zept\" AND \"foc\"")
      (expect (org-files-db-search--expression "ab c") :to-equal nil)))

  (it "searches the substring index in substring style"
    (let ((org-files-db-search-min-input 3)
          (org-files-db-search-input-style 'substring))
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 #'org-files-db-test--search-process))
        (org-files-db-search--input-occurrences "zept" nil)
        (expect (car calls) :to-equal
                '("--error-format" "json" "search" "--format" "json"
                  "--occurrences" "--substring" "\"zept\""))
        (setq calls nil)
        (expect (org-files-db-search--input-occurrences "ab c" nil)
                :to-throw 'user-error)
        (expect calls :to-equal nil))))

  (it "sends word prefixes"
    (let ((org-files-db-search-min-input 2)
          (org-files-db-search-input-style 'words))
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 #'org-files-db-test--search-process))
        (org-files-db-search--input-occurrences "tr" nil)
        (expect (car (last (car calls))) :to-equal "\"tr\"*"))))

  (it "rejects a too short expression"
    (let ((org-files-db-search-min-input 3))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "ab")))
        (expect (org-files-db-search--read-expression) :to-throw 'user-error))))

  (describe "live search"
    :var (state)
    (before-each
      (setq state (cons nil nil))
      (spy-on 'org-files-db-actions--goto))

    (defun org-files-db-test--live-strings (input)
      "Return the candidate strings of the stubbed search for INPUT."
      (cl-letf (((symbol-function 'org-files-db-process--run-process)
                 #'org-files-db-test--search-process))
        (mapcar #'car (org-files-db-search--candidates
                       (org-files-db-search--input-occurrences input nil)))))

    (defun org-files-db-test--live-error (kind status)
      "Return a run-process fake that fails with KIND and STATUS."
      (lambda (&rest _)
        (list :status status :stdout ""
              :stderr (format "{\"error\":{\"kind\":\"%s\",\"message\":\"boom\"}}"
                              kind))))

    (it "defines the option in Core, off by default"
      (expect (get 'org-files-db-search-live 'custom-type) :to-equal 'boolean)
      (expect (eval (car (get 'org-files-db-search-live 'standard-value)) t)
              :to-equal nil))

    (it "chooses the reader from the option and the sources"
      (dolist (case '((nil nil org-files-db-search--read-with-completion)
                      (t nil org-files-db-search--read-live)
                      (t ("/n/a.org") org-files-db-search--read-live)
                      (nil ("/n/a.org") org-files-db-search--read-with-completion)))
        (pcase-let ((`(,live ,sources ,reader) case))
          (let ((occurrence (org-files-db-search--make-occurrence
                             :file "/n/a.org" :line 1 :byte-start 0))
                (org-files-db-search-live live))
            (spy-on 'org-files-db-search--read-with-completion
                    :and-return-value occurrence)
            (spy-on 'org-files-db-search--read-live :and-return-value occurrence)
            (org-files-db-search nil sources)
            (expect reader :to-have-been-called)
            (expect (if (eq reader 'org-files-db-search--read-live)
                        'org-files-db-search--read-with-completion
                      'org-files-db-search--read-live)
                    :not :to-have-been-called))))
      (let ((org-files-db-search-live t)
            scope)
        (spy-on 'org-files-db-search--read-live :and-call-fake
                (lambda (_config)
                  (setq scope org-files-db-search--scope)
                  (org-files-db-search--make-occurrence
                   :file "/n/a.org" :line 1 :byte-start 0)))
        (org-files-db-search-title)
        (expect scope :to-equal 'title)))

    (it "follows the option in the ad-hoc command with its sources"
      (let ((org-files-db-search-live t)
            sources)
        (spy-on 'read-string)
        (spy-on 'org-files-db-search--read-live :and-call-fake
                (lambda (_config)
                  (setq sources org-files-db-search--sources)
                  (org-files-db-search--make-occurrence
                   :file "/n/a.org" :line 1 :byte-start 0)))
        (spy-on 'org-files-db-search-open-occurrence)
        (org-files-db-search-ad-hoc '("/n/a.org"))
        (expect 'org-files-db-search--read-live :to-have-been-called)
        (expect 'read-string :not :to-have-been-called)
        (expect sources :to-equal '("/n/a.org"))))

    (it "shows candidates from the minimum input on, with the category"
      (let ((org-files-db-search-min-input 3)
            (table (org-files-db-search--live-table nil state)))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (expect (all-completions "te" table) :to-equal nil)
        (expect 'org-files-db-process--run-process :not :to-have-been-called)
        (let ((metadata (completion-metadata "" table nil)))
          (expect (completion-metadata-get metadata 'category)
                  :to-equal 'org-files-db-search-occurrence)
          (expect (completion-metadata-get metadata 'display-sort-function)
                  :to-equal #'identity)
          (expect (completion-metadata-get metadata 'cycle-sort-function)
                  :to-equal #'identity))
        (expect (completion-boundaries "" table nil "") :to-equal '(0 . 0))
        (expect 'org-files-db-process--run-process :not :to-have-been-called)
        (expect (all-completions "test" table)
                :to-equal (org-files-db-test--live-strings "test"))
        (expect (length (all-completions "test" table)) :to-equal 2)))

    (it "opens the selected candidate and keeps the input out of the history"
      (let ((org-files-db-search-live t)
            (org-files-db-search--history nil)
            (selection nil))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt table &rest _)
                  (with-temp-buffer
                    (run-hooks 'minibuffer-setup-hook)
                    (setq selection
                          (nth 1 (completion-all-completions "test" table nil 4)))
                    (substring-no-properties selection))))
        (let ((occurrence (org-files-db-search)))
          (expect (org-files-db-search-occurrence-byte-start occurrence)
                  :to-equal 0))
        (expect 'org-files-db-actions--goto :to-have-been-called-with
                "/n/a.org" 1 0)
        (expect org-files-db-search--history :to-equal '("test"))))

    (it "reports an empty selection"
      (let ((org-files-db-search-live t))
        (spy-on 'completing-read :and-return-value "")
        (expect (org-files-db-search) :to-throw 'user-error)))

    (it "does not let the completion style drop the candidates"
      (let ((org-files-db-search-min-input 3)
            (strings (org-files-db-test--live-strings "test")))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (with-temp-buffer
          (let ((completion-styles '(basic))
                (completion-category-overrides
                 '((org-files-db-search-occurrence (styles basic))))
                (table (org-files-db-search--live-table nil state)))
            (org-files-db-search--live-setup)
            (let* ((metadata (completion-metadata "test" table nil))
                   (first (completion-all-completions "test" table nil 4 metadata))
                   (second (completion-all-completions "test" table nil 4 metadata)))
              (setcdr (last first) nil)
              (setcdr (last second) nil)
              (expect first :to-equal strings)
              (expect first :not :to-be second))
            (expect (completion-try-completion "test" table nil 4)
                    :to-equal '("test" . 4))
            (setq state (cons nil nil)
                  table (org-files-db-search--live-table nil state))
            (spy-on 'org-files-db-search--input-occurrences :and-return-value
                    (list (org-files-db-search--make-occurrence
                           :heading-id 1 :title "T" :file "/n/a.org" :field 'body
                           :line 3 :snippet "x" :ranges nil)))
            (expect (completion-try-completion "test" table nil 4)
                    :to-equal (cons (car (all-completions "test" table))
                                    (length (car (all-completions "test" table)))))))))

    (it "reuses the results of recent inputs"
      (let ((org-files-db-search-min-input 3)
            (table (org-files-db-search--live-table nil state)))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (dolist (input '("test" "tests" "test" "test "))
          (all-completions input table))
        (expect (spy-calls-count 'org-files-db-process--run-process)
                :to-equal 2)))

    (it "evicts the oldest input when the cache is full"
      (let ((org-files-db-search-min-input 1)
            (org-files-db-search--live-cache-size 2)
            (table (org-files-db-search--live-table nil state)))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (dolist (input '("a" "b" "c" "a"))
          (all-completions input table))
        (expect (spy-calls-count 'org-files-db-process--run-process)
                :to-equal 4)))

    (it "does not cache an interrupted computation"
      (let ((org-files-db-search-min-input 3)
            (table (org-files-db-search--live-table nil state))
            (interrupt t))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                (lambda (&rest args)
                  (when interrupt
                    (setq interrupt nil)
                    (throw 'org-files-db-test--interrupt t))
                  (apply #'org-files-db-test--search-process args)))
        (expect (catch 'org-files-db-test--interrupt
                  (all-completions "test" table))
                :to-equal t)
        ;; The same input searches again and finds both candidates.
        (expect (length (all-completions "test" table)) :to-equal 2)))

    (it "hides invalid input and reports other errors"
      (dolist (case '(("fts" "a AND" "query-invalid" 1 nil nil)
                      ("substring" "ab c" nil nil nil nil)
                      ("words" "test" "config" 1 t nil)
                      ("words" "test" "io" 1 t nil)
                      ("words" "test" "usage" 2 t nil)
                      ("words" "test" :missing nil t nil)))
        (pcase-let ((`(,style ,input ,kind ,status ,reported ,_) case))
          (let ((org-files-db-search-input-style (intern style))
                (org-files-db-search-min-input 3)
                (table (org-files-db-search--live-table nil (cons nil nil))))
            (spy-on 'message)
            (spy-on 'org-files-db-process--run-process :and-call-fake
                    (cond ((null kind) #'org-files-db-test--search-process)
                          ((eq kind :missing)
                           (lambda (&rest _)
                             (user-error "Cannot find orgfdb executable: x")))
                          (t (org-files-db-test--live-error kind status))))
            (expect (all-completions input table) :to-equal nil)
            (if reported
                (progn
                  (expect 'message :to-have-been-called)
                  (all-completions input table)
                  (expect (spy-calls-count 'org-files-db-process--run-process)
                          :to-equal 2))
              (expect 'message :not :to-have-been-called))
            (when (and kind (not (eq kind :missing)) (not reported))
              (all-completions input table)
              (expect (spy-calls-count 'org-files-db-process--run-process)
                      :to-equal 1))
            (when (null kind)
              (expect 'org-files-db-process--run-process
                      :not :to-have-been-called))))))

    (it "includes the orgfdb message when it reports an error"
      (let ((org-files-db-search-min-input 3)
            (table (org-files-db-search--live-table nil state)))
        (spy-on 'message)
        (spy-on 'org-files-db-process--run-process :and-call-fake
                (org-files-db-test--live-error "config" 1))
        (all-completions "test" table)
        (expect (apply #'format (spy-calls-args-for 'message 0))
                :to-match "boom")))

    (it "resolves candidates with identical text to their own occurrence"
      (let* ((org-files-db-search-live t)
             (make (lambda (byte)
                     (org-files-db-search--make-occurrence
                      :heading-id 1 :title "T" :file "/n/a.org" :field 'body
                      :line 3 :byte-start byte :snippet "same" :ranges nil))))
        (spy-on 'org-files-db-search--input-occurrences :and-return-value
                (list (funcall make 10) (funcall make 20)))
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt table &rest _)
                  (let ((all (all-completions "test" table)))
                    (substring-no-properties (cadr all)))))
        (let ((occurrence (org-files-db-search)))
          (expect (org-files-db-search-occurrence-byte-start occurrence)
                  :to-equal 20))))

    (it "answers candidate text without a new search"
      (let ((org-files-db-search-min-input 3)
            (table (org-files-db-search--live-table nil state)))
        (spy-on 'org-files-db-process--run-process :and-call-fake
                #'org-files-db-test--search-process)
        (let ((strings (all-completions "test" table)))
          (expect (spy-calls-count 'org-files-db-process--run-process)
                  :to-equal 1)
          (dolist (candidate strings)
            (expect (test-completion candidate table) :to-equal t)
            (expect (all-completions candidate table) :to-equal strings))
          (expect (test-completion "foo" table) :to-equal nil)
          (expect (spy-calls-count 'org-files-db-process--run-process)
                  :to-equal 1))))))

(describe "ad-hoc sources with a real orgfdb (integration)"
  (it "queries a temporary Org file without an index"
    (let ((executable (getenv "ORG_FILES_DB_TEST_ORGFDB")))
      (unless (and executable (file-executable-p executable))
        (buttercup-skip
         "Set ORG_FILES_DB_TEST_ORGFDB to an orgfdb executable to run"))
      (let* ((directory (make-temp-file "org-files-db-real-" t))
             (file (expand-file-name "adhoc.org" directory))
             (org-files-db-executable executable)
             (org-files-db-configs nil)
             (org-files-db-default-config nil))
        (unwind-protect
            (progn
              (with-temp-file file
                (insert "* TODO First heading\n** Second heading\n"))
              (let ((presentation
                     (org-files-db-query-results '(headings)
                                                 :sources (list file))))
                (expect (mapcar #'org-files-db-record-kind
                                (org-files-db-presentation-records presentation))
                        :to-equal '(root heading heading))
                (expect (org-files-db-presentation-ad-hoc-p presentation)
                        :to-be-truthy)
                (expect (org-files-db-presentation-config presentation)
                        :to-be nil)))
          (delete-directory directory t))))))

;;; org-files-db-test.el ends here
