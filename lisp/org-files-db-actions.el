;;; org-files-db-actions.el --- Result action foundation -*- lexical-binding: t; -*-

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

;; Default action selection, dynamic action context and the open actions for
;; headings, files, link sources and link targets.

;;; Code:

(require 'org-files-db-core)
(require 'org-files-db-presentation)
(require 'org-files-db-process)
(require 'ol)
(require 'org-element)
(require 'seq)

(declare-function org-fold-show-context "org-fold" (&optional key))
(declare-function org-fold-show-subtree "org-fold" ())
(declare-function org-id-get-create "org-id" (&optional force))
(declare-function org-id-new "org-id" (&optional prefix))
(declare-function org-files-db-reload-results "org-files-db-query"
                  (records presentation &rest args))
(declare-function org-files-db-query--guarded-json "org-files-db-query"
                  (query-string presentation &rest args))

(defvar org-files-db-actions--current-action-config nil
  "Effective configuration name while an org-files-db action runs.")

(defvar org-files-db-actions--current-presentation nil
  "Presentation whose row is selected while an org-files-db action runs.")

(defun org-files-db-current-presentation ()
  "Return the presentation of the current result action.
Return nil outside an org-files-db result action."
  org-files-db-actions--current-presentation)

(defun org-files-db-current-config ()
  "Return the effective configuration name for the current result action.
Return nil outside an org-files-db result action."
  org-files-db-actions--current-action-config)

(defun org-files-db-actions--move-to (line byte-start)
  "Move point in the current buffer to BYTE-START or, failing that, LINE.
BYTE-START is a 0-based byte offset. When the line at that position differs
from LINE, move to LINE instead. Without either, move to the start of the
buffer. Widen the buffer first."
  (widen)
  (goto-char (point-min))
  (let ((position (and byte-start (byte-to-position (1+ byte-start)))))
    (cond
     ((and position (or (null line)
                        (= (line-number-at-pos position) line)))
      (goto-char position))
     (line
      (goto-char (point-min))
      (forward-line (1- line))))))

(defun org-files-db-actions--goto (file line byte-start)
  "Visit FILE and move point to BYTE-START or, failing that, LINE.
BYTE-START is a 0-based byte offset in FILE. When the line at that position
differs from LINE, move to LINE instead. Without either, stay at the start of
the buffer. Reveal the location when the buffer is in Org mode. At a
heading, also show its body and all its subheadings."
  (find-file file)
  (org-files-db-actions--move-to line byte-start)
  (when (derived-mode-p 'org-mode)
    (org-fold-show-context)
    (when (org-at-heading-p)
      (org-fold-show-subtree))))

(defun org-files-db-actions-open-result (record)
  "Open RECORD and return nil.
Open a heading or link at its stored position, a file or root at the start
of its file, and a filesystem directory in Dired. No orgfdb process is
started."
  (let ((kind (org-files-db-record-kind record)))
    (pcase kind
      ('fs_dir (org-files-db-actions-open-directory record))
      ((or 'heading 'link)
       (org-files-db-actions--goto (org-files-db-record-file record)
                                   (org-files-db-record-line record)
                                   (org-files-db-record-byte-start record)))
      (_ (org-files-db-actions--goto (org-files-db-record-file record) nil nil)))
    (message (pcase kind
               ('heading "Heading opened")
               ('link "Link opened")
               ('fs_dir "Directory opened")
               (_ "File opened")))
    nil))

(defun org-files-db-actions-open-directory (record)
  "Open RECORD in Dired and return nil.
For a file or root record, open its parent directory. For a filesystem
directory, open the directory itself. Signal a user error for other result
kinds. No orgfdb process is started."
  (dired (pcase (org-files-db-record-kind record)
           ('fs_dir (org-files-db-record-file record))
           ((or 'file 'root 'fs_file)
            (file-name-directory
             (expand-file-name (org-files-db-record-file record))))
           (_ (user-error "Result is not a file or directory"))))
  nil)

(defun org-files-db-actions--open-link-in (file find)
  "Open the link that FIND returns in a buffer visiting FILE.
FIND is called without arguments in that buffer and returns a link element
or nil. The buffer is not displayed unless the link points into it, and it
is killed afterwards when it was not open before and is unmodified. Relative
file links resolve against the directory of FILE. Return non-nil when a link
was opened."
  (let* ((existing (find-buffer-visiting file))
         (buffer (or existing (find-file-noselect file))))
    (unwind-protect
        (when-let* ((link (with-current-buffer buffer (funcall find))))
          (let ((default-directory (file-name-directory
                                    (expand-file-name file))))
            ;; Links without a file resolve in the current buffer.
            (when (member (org-element-property :type link)
                          '("fuzzy" "custom-id" "coderef"))
              (pop-to-buffer-same-window buffer))
            (org-link-open link))
          t)
      (when (and (not existing)
                 (buffer-live-p buffer)
                 (not (eq buffer (current-buffer)))
                 (not (get-buffer-window buffer t))
                 (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))))

(defun org-files-db-actions--link-at (line byte-start)
  "Return the link at BYTE-START or LINE in the current buffer, or nil."
  (save-excursion
    (save-restriction
      (org-files-db-actions--move-to line byte-start)
      (when (looking-at org-link-any-re)
        (org-element-link-parser)))))

(defun org-files-db-actions-open-link-target (record)
  "Open the target of link RECORD and return nil.
A resolved heading target opens at its position, a resolved file target at
the start of the file. Any other link, such as a web link or a link to a
directory, is opened by Org as if followed in its source file. Signal a user
error for a non-link RECORD. No orgfdb process is started."
  (unless (eq (org-files-db-record-kind record) 'link)
    (user-error "Result is not a link"))
  (if (org-files-db-record-target-resolved-p record)
      (org-files-db-actions--goto (org-files-db-record-target-file record)
                                  (org-files-db-record-target-line record)
                                  (org-files-db-record-target-byte-start record))
    (unless (org-files-db-actions--open-link-in
             (org-files-db-record-file record)
             (lambda ()
               (org-files-db-actions--link-at
                (org-files-db-record-line record)
                (org-files-db-record-byte-start record))))
      (user-error "Link not found, run the query again")))
  (message "Link target opened")
  nil)

;; The query module requires this one, so reloading is declared, not required.
(defun org-files-db-actions--reload-record (record includes)
  "Reload RECORD with INCLUDES and return its result alist.
Signal a user error outside a result action or when the index changed."
  (unless org-files-db-actions--current-presentation
    (user-error "No query context for this action"))
  (org-files-db-presentation--require-index
   org-files-db-actions--current-presentation "Link insertion")
  (condition-case nil
      (let ((id (org-files-db-record-id record)))
        (or (seq-find (lambda (result) (equal (alist-get 'id result) id))
                      (org-files-db-reload-results
                       (list record) org-files-db-actions--current-presentation
                       :includes includes))
            (user-error "Result no longer exists")))
    (org-files-db-stale-index
     (user-error "Index changed, run the query again"))))

(defun org-files-db-actions--link-path (file)
  "Return FILE relative to the current buffer or abbreviated absolute."
  (if buffer-file-name
      (file-relative-name file (file-name-directory buffer-file-name))
    (abbreviate-file-name file)))

(defun org-files-db-actions-insert-file-link (record)
  "Insert an Org file link to the file of RECORD at point and return nil.
RECORD must be a file or root record. The description is the file title,
or the file name when there is no title."
  (unless (memq (org-files-db-record-kind record) '(file root))
    (user-error "Result is not a file"))
  (let* ((result (org-files-db-actions--reload-record record nil))
         (title (alist-get 'title result))
         (description (if (and (stringp title) (not (string-empty-p title)))
                          title
                        (alist-get 'name result)))
         (path (org-files-db-actions--link-path
                (org-files-db-record-file record))))
    (insert (org-link-make-string (concat "file:" path) description))
    (message "File link inserted")
    nil))

(defun org-files-db-actions--property (result key)
  "Return the non-empty value of property KEY in RESULT, or nil."
  (when-let* ((entry (seq-find (lambda (property)
                                 (equal (alist-get 'key property) key))
                               (alist-get 'properties result)))
              (value (alist-get 'value entry)))
    (and (stringp value) (not (string-empty-p value)) value)))

(defun org-files-db-actions--create-id (record property)
  "Give the heading of RECORD a new PROPERTY, save its file and return it.
PROPERTY is \"ID\", created with `org-id-get-create', or \"CUSTOM_ID\",
set to a value from `org-id-new'.
A buffer that already visits the file and has unsaved changes is left
unsaved. Signal a user error when the heading is no longer at its indexed
position."
  (require 'org-id)
  (let* ((file (org-files-db-record-file record))
         (existing (find-buffer-visiting file))
         (buffer (or existing (find-file-noselect file))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((modified (buffer-modified-p)))
            (prog1 (save-excursion
                     (save-restriction
                       (org-files-db-actions--move-to
                        (org-files-db-record-line record)
                        (org-files-db-record-byte-start record))
                       (unless (org-at-heading-p)
                         (user-error "Heading moved, run the query again"))
                       (if (equal property "ID")
                           (org-id-get-create)
                         (let ((value (org-id-new)))
                           (org-entry-put nil property value)
                           value))))
              (unless modified
                (save-buffer)))))
      (unless (or existing (buffer-modified-p buffer))
        (kill-buffer buffer)))))

(defun org-files-db-actions-insert-heading-link (record)
  "Insert an Org link to the heading of RECORD at point and return nil.
Prefer an `id:' link, then a file link with the custom ID. Without both,
create the identifier `org-files-db-create-heading-id' names, and otherwise
insert a file link with the heading title as search option. A file or root
RECORD inserts a file link as `org-files-db-actions-insert-file-link' does."
  (unless (memq (org-files-db-record-kind record) '(heading file root))
    (user-error "Result is not a heading"))
  (if (memq (org-files-db-record-kind record) '(file root))
      (org-files-db-actions-insert-file-link record)
    (org-files-db-actions--insert-heading-link record)))

(defun org-files-db-actions--insert-heading-link (record)
  "Insert an Org link to the heading RECORD at point and return nil."
  (let* ((result (org-files-db-actions--reload-record record '("properties")))
         (title (alist-get 'title result))
         (id (org-files-db-actions--property result "ID"))
         (custom-id (org-files-db-actions--property result "CUSTOM_ID"))
         (create (and (not id) (not custom-id) org-files-db-create-heading-id))
         (id (or id (and (eq create 'id)
                         (org-files-db-actions--create-id record "ID"))))
         (custom-id (or custom-id
                        (and (eq create 'custom-id)
                             (org-files-db-actions--create-id
                              record "CUSTOM_ID"))))
         (path (org-files-db-actions--link-path
                (org-files-db-record-file record)))
         (target (cond
                  (id (concat "id:" id))
                  (custom-id (concat "file:" path "::#" custom-id))
                  (t (concat "file:" path "::*" title)))))
    (insert (org-link-make-string target title))
    (message "Heading link inserted")
    nil))

(defun org-files-db-actions--first-link (line byte-start)
  "Return the first link of the heading at BYTE-START or LINE.
Search the headline first, then the section body, in the current buffer.
Without LINE and BYTE-START, search the text before the first heading.
Return nil when there is no link."
  (save-excursion
    (save-restriction
      (org-files-db-actions--move-to line byte-start)
      (goto-char (line-beginning-position))
      (let* ((start (point))
             (root (not (or line byte-start)))
             (headline-end (if root start (line-end-position)))
             (section-end (save-excursion
                            (unless root (forward-line 1))
                            (if (re-search-forward org-heading-regexp nil t)
                                (match-beginning 0)
                              (point-max)))))
        (when (or (re-search-forward org-link-any-re headline-end t)
                  (progn (goto-char start)
                         (re-search-forward org-link-any-re section-end t)))
          (goto-char (match-beginning 0))
          (org-element-link-parser))))))

(defun org-files-db-actions-follow-heading-link (record)
  "Open the first link in the heading of RECORD and return nil.
Search the headline first, then the section body. For a file or root RECORD
search the text before the first heading. The file buffer is not displayed
and is killed afterwards when it was not open before and is unmodified.
Relative file links resolve against the directory of the file. No orgfdb
process is started. Signal a user error when there is no link."
  (let ((kind (org-files-db-record-kind record)))
    (unless (memq kind '(heading file root))
      (user-error "Result is not a heading"))
    (unless (org-files-db-actions--open-link-in
             (org-files-db-record-file record)
             (lambda ()
               (if (eq kind 'heading)
                   (org-files-db-actions--first-link
                    (org-files-db-record-line record)
                    (org-files-db-record-byte-start record))
                 (org-files-db-actions--first-link nil nil))))
      (user-error (if (eq kind 'heading)
                      "Heading has no link"
                    "File has no link before the first heading")))
    (message "Heading link followed")
    nil))

(defun org-files-db-actions--headline-link (line byte-start)
  "Return the first link in the headline at BYTE-START or LINE, or nil."
  (save-excursion
    (save-restriction
      (org-files-db-actions--move-to line byte-start)
      (goto-char (line-beginning-position))
      (when (re-search-forward org-link-any-re (line-end-position) t)
        (goto-char (match-beginning 0))
        (org-element-link-parser)))))

(defun org-files-db-actions-follow-or-open-heading (record)
  "Follow the link in the headline of RECORD, or else open the heading.
Only a link in the headline itself counts, of any type and resolved or not;
it opens as `org-files-db-actions-follow-heading-link' opens it. A heading
without one, and a file or root RECORD, opens as
`org-files-db-actions-open-result' opens it. Return nil."
  (if (and (eq (org-files-db-record-kind record) 'heading)
           (org-files-db-actions--open-link-in
            (org-files-db-record-file record)
            (lambda ()
              (org-files-db-actions--headline-link
               (org-files-db-record-line record)
               (org-files-db-record-byte-start record)))))
      (progn (message "Heading link followed") nil)
    (org-files-db-actions-open-result record)))

;; Renaming a file rewrites the indexed incoming links, so the index is
;; queried and guarded before anything on disk changes.
(defun org-files-db-actions--rename-link-path (link-path new-file source)
  "Return the path for NEW-FILE to use in a link of LINK-PATH in SOURCE.
Keep the link relative to the directory of SOURCE when LINK-PATH is relative."
  (cond
   ((string-prefix-p "~" link-path) (abbreviate-file-name new-file))
   ((file-name-absolute-p link-path) new-file)
   (t (file-relative-name new-file (file-name-directory source)))))

(defun org-files-db-actions--rename-link-string (target description format)
  "Return a link to TARGET, a path with optional search option.
DESCRIPTION is the link description or nil. FORMAT is the link format."
  (let ((target (concat "file:" target)))
    (pcase format
      ("angle" (concat "<" target ">"))
      ("plain" target)
      (_ (org-link-make-string target description)))))

(defun org-files-db-actions--link-region (link)
  "Return the (START . END) region of indexed LINK in the current buffer.
Return nil when the buffer text there does not match the indexed link."
  (let* ((location (alist-get 'location link))
         (start (byte-to-position (1+ (alist-get 'byte_start location))))
         (end (byte-to-position (1+ (alist-get 'byte_end location)))))
    (when (and start end
               (equal (buffer-substring-no-properties start end)
                      (alist-get 'raw link)))
      (cons start end))))

(defun org-files-db-actions--link-replacement (link source new-file)
  "Return the text of incoming LINK retargeted to NEW-FILE.
SOURCE is the path of the file holding LINK. Keep the link format, its
description and its search option."
  (let ((search-option (alist-get 'search_option link))
        (description (alist-get 'raw_description link))
        (path (org-files-db-actions--rename-link-path
               (alist-get 'link_path link) new-file source)))
    (org-files-db-actions--rename-link-string
     (concat path (when search-option (concat "::" search-option)))
     (and (stringp description)
          (not (string-empty-p description))
          description)
     (alist-get 'format link))))

(defun org-files-db-actions--rewrite-link (link source new-file)
  "Rewrite incoming LINK in the current buffer for NEW-FILE and return non-nil.
SOURCE is the current path of the file being edited. Return nil without
changes when the buffer text does not match the indexed link."
  (when-let* ((region (org-files-db-actions--link-region link)))
    (goto-char (car region))
    (delete-region (car region) (cdr region))
    (insert (org-files-db-actions--link-replacement link source new-file))
    t))

(defun org-files-db-actions--rename-visiting-buffer (old-file new-file)
  "Make a buffer visiting OLD-FILE visit NEW-FILE, keeping its modified state."
  (when-let* ((buffer (find-buffer-visiting old-file)))
    (with-current-buffer buffer
      (let ((modified (buffer-modified-p)))
        (set-visited-file-name new-file t)
        (set-buffer-modified-p modified)
        (unless modified
          (set-visited-file-modtime))))))

(defun org-files-db-actions-rename-file (record &optional new-name)
  "Rename the file of RECORD to NEW-NAME and update incoming file links.
RECORD must be a file or root record. Read NEW-NAME with `read-file-name'
when nil. Reload the indexed incoming links first so a changed index leaves
everything untouched. Links whose text no longer matches the index are
skipped. Return nil."
  (unless (memq (org-files-db-record-kind record) '(file root))
    (user-error "Result is not a file"))
  (unless org-files-db-actions--current-presentation
    (user-error "No query context for this action"))
  (org-files-db-presentation--require-index
   org-files-db-actions--current-presentation "File rename")
  (let* ((old-file (expand-file-name (org-files-db-record-file record)))
         (links (condition-case nil
                    (org-files-db-query--guarded-json
                     (format "(links (target (files (id %d))))"
                             (org-files-db-record-id record))
                     org-files-db-actions--current-presentation)
                  (org-files-db-stale-index
                   (user-error "Index changed, run the query again"))))
         (new-file (expand-file-name
                    (or new-name
                        (read-file-name "Rename file to: "
                                        (file-name-directory old-file)
                                        old-file nil
                                        (file-name-nondirectory old-file)))))
         (updated 0)
         (skipped 0)
         (by-source nil))
    (when (directory-name-p new-file)
      (setq new-file (expand-file-name (file-name-nondirectory old-file)
                                       new-file)))
    (when (file-exists-p new-file)
      (user-error "File already exists: %s" new-file))
    (rename-file old-file new-file)
    (org-files-db-actions--rename-visiting-buffer old-file new-file)
    (seq-doseq (link links)
      (when (equal (alist-get 'link_type link) "file")
        (let* ((path (alist-get 'file_path (alist-get 'location link)))
               (source (if (string= (expand-file-name path) old-file) new-file path)))
          (push link (alist-get source by-source nil nil #'equal)))))
    (dolist (entry by-source)
      (let ((source (car entry))
            (buffer (find-file-noselect (car entry))))
        (with-current-buffer buffer
          (save-excursion
            (save-restriction
              (widen)
              (dolist (link (sort (cdr entry)
                                  (lambda (a b)
                                    (> (alist-get 'byte_start (alist-get 'location a))
                                       (alist-get 'byte_start (alist-get 'location b))))))
                (if (org-files-db-actions--rewrite-link link source new-file)
                    (setq updated (1+ updated))
                  (setq skipped (1+ skipped))))))
          (when (buffer-modified-p)
            (save-buffer)))))
    (message "File renamed, %d links updated%s" updated
             (if (> skipped 0) (format ", %d skipped" skipped) ""))
    nil))

(defun org-files-db-actions--default-action (target)
  "Return the default action for TARGET."
  (pcase target
    ('headings org-files-db-heading-action)
    ('files org-files-db-file-action)
    ('links org-files-db-link-action)
    ((or 'fs-files 'fs-dirs) #'org-files-db-actions-open-result)
    (_ (user-error "Unsupported org-files-db query target: %S" target))))

(provide 'org-files-db-actions)

;;; org-files-db-actions.el ends here
