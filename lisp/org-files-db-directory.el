;;; org-files-db-directory.el --- Directory actions -*- lexical-binding: t; -*-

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

;; Rename or move a directory and update the indexed file links: incoming
;; links to files inside it and outgoing relative links from files inside it.
;; The change is planned from guarded orgfdb queries, shown for confirmation
;; and rolled back when a step fails.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'diff-mode)
(require 'org-files-db-core)
(require 'org-files-db-process)
(require 'org-files-db-actions)
(require 'org-files-db-query)

(defconst org-files-db-directory--plan-buffer "*org-files-db rename directory*"
  "Name of the buffer showing the planned directory rename or move.")

(defvar org-files-db-directory--last-operation nil
  "The last successful directory rename or move, or nil.
A plist with `:old' and `:new', the directory before and after, and `:files',
a list of (FILE ORIGINAL WRITTEN) for each edited file, FILE being its path
after the move and ORIGINAL and WRITTEN its bytes before and after the edit.")

(defun org-files-db-directory--inside-p (file directory)
  "Return non-nil when FILE is inside DIRECTORY, which has no trailing slash."
  (string-prefix-p (file-name-as-directory directory) file))

(defun org-files-db-directory--quote (string)
  "Return STRING escaped for a double-quoted orgfdb query string."
  (replace-regexp-in-string "[\\\"]" "\\\\\\&" string t))

(defun org-files-db-directory--incoming-query (old)
  "Return the query for links to files inside directory OLD."
  (format "(links (target (files (file-path \"%s\" :regexp t))))"
          (org-files-db-directory--quote
           (concat "^" (regexp-quote (file-name-as-directory old))))))

(defun org-files-db-directory--outgoing-query (old)
  "Return the query for links from files inside directory OLD."
  (format "(links (source (files (file-path \"%s\" :regexp t))))"
          (org-files-db-directory--quote
           (concat "^" (regexp-quote (file-name-as-directory old))))))

(defun org-files-db-directory--named-query (old)
  "Return the query for file links whose target text names directory OLD.
This finds links to OLD itself and to directories inside it, which do not
resolve to an indexed file."
  (format "(links (and (link-type \"file\") (link-target \"%s\")))"
          (org-files-db-directory--quote (file-name-nondirectory old))))

(defun org-files-db-directory--relocate (path old new)
  "Return PATH with directory OLD replaced by NEW when PATH is OLD or inside it."
  (let ((path (directory-file-name path)))
    (if (or (equal path old) (org-files-db-directory--inside-p path old))
        (org-files-db-directory--moved path old new)
      path)))

(defun org-files-db-directory--affected-p (link old new)
  "Return non-nil when file LINK must change for moving directory OLD to NEW.
A relative link must change when it no longer reaches its target from the
moved source file. Other links must change when their target moves."
  (let ((path (alist-get 'link_path link))
        (target (alist-get 'path_absolute link))
        (source (org-files-db-directory--link-file link)))
    (and (equal (alist-get 'link_type link) "file")
         target
         (if (or (file-name-absolute-p path) (string-prefix-p "~" path))
             (not (equal (org-files-db-directory--relocate target old new)
                         (directory-file-name target)))
           (not (equal (directory-file-name
                        (expand-file-name
                         path (file-name-directory
                               (org-files-db-directory--relocate
                                source old new))))
                       (org-files-db-directory--relocate target old new)))))))

(defun org-files-db-directory--affected-links (old new config)
  "Return the indexed file links that must change for moving OLD to NEW.
CONFIG is the configuration name. Collect links to files inside OLD, links
from files inside OLD and file links naming OLD, and keep those that
`org-files-db-directory--affected-p' accepts. Signal a user error when the
index changed between the status check and a query."
  (condition-case nil
      (let* ((status (org-files-db-process--call-json
                      (append '("status" "--format" "json")
                              (org-files-db-process--config-arguments config))))
             (query (lambda (string)
                      (append
                       (org-files-db-query--guarded-json
                        string nil
                        :config config
                        :database-id (alist-get 'database_id status)
                        :generation (alist-get 'generation status))
                       nil)))
             (links (append
                     (funcall query (org-files-db-directory--incoming-query old))
                     (funcall query (org-files-db-directory--outgoing-query old))
                     (funcall query (org-files-db-directory--named-query old)))))
        (seq-filter
         (lambda (link) (org-files-db-directory--affected-p link old new))
         (cl-remove-duplicates
          links :key (lambda (link) (alist-get 'id link)) :from-end t)))
    (org-files-db-stale-index
     (user-error "Index changed, run the query again"))))

(defun org-files-db-directory--moved (path old new)
  "Return PATH, inside directory OLD, with the prefix OLD replaced by NEW."
  (concat new (substring path (length old))))

(defun org-files-db-directory--replacement (link old new)
  "Return the new text of LINK when directory OLD becomes NEW.
The link follows its target and is made relative to its source file, both
taken after the move."
  (org-files-db-actions--link-replacement
   link
   (org-files-db-directory--relocate
    (org-files-db-directory--link-file link) old new)
   (let ((target (org-files-db-directory--relocate
                  (alist-get 'path_absolute link) old new)))
     (if (string-suffix-p "/" (alist-get 'link_path link))
         (file-name-as-directory target)
       target))))

(defun org-files-db-directory--link-start (link)
  "Return the byte start of LINK."
  (alist-get 'byte_start (alist-get 'location link)))

(defun org-files-db-directory--link-file (link)
  "Return the path of the file holding LINK."
  (alist-get 'file_path (alist-get 'location link)))

(defun org-files-db-directory--file-text (file)
  "Return the current text of FILE, from its buffer when one visits it."
  (if-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (buffer-substring-no-properties (point-min) (point-max))))
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun org-files-db-directory--plan (links old new)
  "Return the rename plan for LINKS when renaming OLD to NEW.
Links whose text stays the same are left out. The plan is an alist.
`changes' and `skipped' are lists of entries
\(FILE LINK TEXT) in file and position order, TEXT being the new link text
and nil when skipped. `files' maps each file to change to its links, last
position first. Links whose text differs from the index are skipped."
  (let ((by-file nil) changes skipped files)
    (dolist (link links)
      (push link (alist-get (org-files-db-directory--link-file link)
                            by-file nil nil #'equal)))
    (dolist (entry (sort by-file (lambda (a b) (string< (car a) (car b)))))
      (let* ((file (car entry))
             (sorted (sort (cdr entry)
                           (lambda (a b)
                             (< (org-files-db-directory--link-start a)
                                (org-files-db-directory--link-start b)))))
             (content (and (file-readable-p file)
                           (org-files-db-directory--file-text file)))
             (applied nil))
        (with-temp-buffer
          (when content (insert content))
          (dolist (link sorted)
            (let ((text (org-files-db-directory--replacement link old new)))
              (cond
               ((equal text (alist-get 'raw link)))
               ((and content (org-files-db-actions--link-region link))
                (push (list file link text) changes)
                (push link applied))
               (t (push (list file link nil) skipped))))))
        (when applied
          (push (cons file applied) files))))
    `((changes . ,(nreverse changes))
      (skipped . ,(nreverse skipped))
      (files . ,(nreverse files)))))

(defun org-files-db-directory--modified-buffers (old files)
  "Return the modified buffers visiting a file of FILES or inside OLD."
  (seq-filter
   (lambda (buffer)
     (when-let* ((name (buffer-file-name buffer)))
       (and (buffer-modified-p buffer)
            (or (member name files)
                (org-files-db-directory--inside-p name old)))))
   (buffer-list)))

(defun org-files-db-directory--line-number (entry)
  "Return the line number of the link of plan ENTRY."
  (alist-get 'line (alist-get 'location (nth 1 entry))))

(defun org-files-db-directory--moving-p (old new)
  "Return non-nil when renaming OLD to NEW changes the parent directory."
  (not (equal (file-name-directory old) (file-name-directory new))))

(defun org-files-db-directory--missing-parent (new)
  "Return the parent directory of NEW when it does not exist yet, else nil."
  (let ((parent (file-name-directory new)))
    (unless (file-directory-p parent) parent)))

(defun org-files-db-directory--insert-entries (entries)
  "Insert plan ENTRIES grouped by file, each change as a removed and added line."
  (let ((file nil))
    (dolist (entry entries)
      (unless (equal file (car entry))
        (setq file (car entry))
        (insert "\n" (propertize (abbreviate-file-name file)
                                 'face 'diff-file-header)
                "\n"))
      (let ((prefix (format "%5s " (org-files-db-directory--line-number entry))))
        (insert prefix (propertize (concat "- " (alist-get 'raw (nth 1 entry)))
                                   'face 'diff-removed)
                "\n")
        (when (nth 2 entry)
          (insert (make-string (length prefix) ?\s)
                  (propertize (concat "+ " (nth 2 entry)) 'face 'diff-added)
                  "\n"))))))

(defun org-files-db-directory--show-plan (old new plan)
  "Display the PLAN to rename or move directory OLD to NEW."
  (with-current-buffer (get-buffer-create org-files-db-directory--plan-buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "%s %s → %s\n"
                      (if (org-files-db-directory--moving-p old new)
                          "Move" "Rename")
                      (abbreviate-file-name old)
                      (abbreviate-file-name new)))
      (when-let* ((parent (org-files-db-directory--missing-parent new)))
        (insert (format "Create %s\n" (abbreviate-file-name parent))))
      (org-files-db-directory--insert-entries (alist-get 'changes plan))
      (when-let* ((skipped (alist-get 'skipped plan)))
        (insert "\nSkipped, the file no longer matches the index:\n")
        (org-files-db-directory--insert-entries skipped))
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(defun org-files-db-directory--read-bytes (file)
  "Return the exact bytes of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun org-files-db-directory--write-bytes (bytes file)
  "Write the unibyte string BYTES to FILE."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil file nil 'silent)))

(defun org-files-db-directory--save-file (file buffer)
  "Save the edited text of FILE from BUFFER.
BUFFER is the buffer visiting FILE, or a temporary buffer holding its text."
  (with-current-buffer buffer
    (if (equal (buffer-file-name) (expand-file-name file))
        (save-buffer)
      (write-region nil nil file nil 'silent))))

(defun org-files-db-directory--rename (from to)
  "Rename directory FROM to TO."
  (rename-file from to))

(defun org-files-db-directory--edit-file (file links old new)
  "Rewrite LINKS in FILE, which are sorted by descending position, and save it.
OLD and NEW are the moved directory before and after."
  (let ((buffer (find-buffer-visiting file)))
    (with-current-buffer (or buffer (generate-new-buffer " *org-files-db edit*"))
      (unwind-protect
          (progn
            (unless buffer (insert-file-contents file))
            (save-excursion
              (save-restriction
                (widen)
                (dolist (link links)
                  (when-let* ((region (org-files-db-actions--link-region link)))
                    (goto-char (car region))
                    (delete-region (car region) (cdr region))
                    (insert (org-files-db-directory--replacement
                             link old new))))))
            (org-files-db-directory--save-file file (current-buffer)))
        (unless buffer (kill-buffer))))))

(defun org-files-db-directory--restore (originals old new renamed retargeted)
  "Undo a failed rename of OLD to NEW and return (RESTORED . NOT-RESTORED).
ORIGINALS maps edited files to their original bytes. RENAMED is non-nil when
the directory was moved. RETARGETED maps buffers to their original file."
  (let (restored failed)
    (cl-flet ((attempt (what fn)
                (condition-case err
                    (progn (funcall fn) (push what restored))
                  (error (push (format "%s (%s)" what
                                       (error-message-string err))
                               failed)))))
      (when renamed
        (attempt (abbreviate-file-name old) (lambda () (org-files-db-directory--rename new old))))
      (dolist (entry retargeted)
        (when (buffer-live-p (car entry))
          (with-current-buffer (car entry)
            (unless (equal buffer-file-name (cdr entry))
              (attempt (buffer-name) (lambda ()
                                       (set-visited-file-name (cdr entry) t)
                                       (set-buffer-modified-p nil)))))))
      (dolist (entry originals)
        (attempt (abbreviate-file-name (car entry))
                 (lambda ()
                   (org-files-db-directory--write-bytes (cdr entry) (car entry))
                   (when-let* ((buffer (find-buffer-visiting (car entry))))
                     (with-current-buffer buffer
                       (revert-buffer t t t)))))))
    (cons (nreverse restored) (nreverse failed))))

(defun org-files-db-directory--apply (old new plan)
  "Edit the links of PLAN, then rename directory OLD to NEW.
Restore the previous state and signal a user error when a step fails."
  (let* ((files (alist-get 'files plan))
         (outside (seq-remove (lambda (entry)
                                (org-files-db-directory--inside-p (car entry) old))
                              files))
         (inside (seq-filter (lambda (entry)
                               (org-files-db-directory--inside-p (car entry) old))
                             files))
         (visiting (seq-filter
                    (lambda (buffer)
                      (when-let* ((name (buffer-file-name buffer)))
                        (org-files-db-directory--inside-p name old)))
                    (buffer-list)))
         (retargeted (mapcar (lambda (buffer)
                               (cons buffer (buffer-file-name buffer)))
                             visiting))
         originals renamed written)
    (condition-case err
        (progn
          (dolist (entry (append outside inside))
            (push (cons (car entry)
                        (org-files-db-directory--read-bytes (car entry)))
                  originals))
          (dolist (entry (append outside inside))
            (org-files-db-directory--edit-file
             (car entry) (cdr entry) old new))
          (dolist (entry (append outside inside))
            (push (cons (car entry)
                        (org-files-db-directory--read-bytes (car entry)))
                  written))
          (make-directory (file-name-directory new) t)
          (org-files-db-directory--rename old new)
          (setq renamed t)
          (dolist (entry retargeted)
            (org-files-db-actions--rename-visiting-buffer
             (cdr entry) (org-files-db-directory--moved (cdr entry) old new)))
          (setq org-files-db-directory--last-operation
                (list :old old :new new
                      :files (mapcar
                              (lambda (entry)
                                (let ((file (car entry)))
                                  (list (if (org-files-db-directory--inside-p
                                             file old)
                                            (org-files-db-directory--moved
                                             file old new)
                                          file)
                                        (cdr entry)
                                        (cdr (assoc file written)))))
                              (reverse originals)))))
      (error
       (let ((result (org-files-db-directory--restore
                      (nreverse originals) old new renamed retargeted)))
         (user-error "Directory rename failed: %s; restored: %s; not restored: %s"
                     (error-message-string err)
                     (if (car result) (string-join (car result) ", ") "nothing")
                     (if (cdr result) (string-join (cdr result) ", ")
                       "nothing")))))))

;; Declared here to avoid requiring Dired at load time.
(declare-function dired-get-filename "dired"
                  (&optional localp no-error-if-not-filep))
(declare-function dired-current-directory "dired" (&optional localp))

(defun org-files-db-directory--default-source ()
  "Return the default directory to rename, or nil outside Dired.
In a Dired buffer this is the directory at point, else the current Dired
directory."
  (when (derived-mode-p 'dired-mode)
    (let ((file (dired-get-filename nil t)))
      (if (and file (file-directory-p file))
          file
        (dired-current-directory)))))

(defun org-files-db-directory--read-arguments (&optional source)
  "Read the arguments for `org-files-db-rename-directory'.
Ask for the directory to rename unless SOURCE is given, defaulting to
`org-files-db-directory--default-source'. Then ask for the destination and,
with a prefix argument, the configuration."
  (let* ((directory (or source
                        (read-directory-name "Rename or move directory: "
                                             (org-files-db-directory--default-source)
                                             nil t)))
         (parent (file-name-directory (directory-file-name
                                       (expand-file-name directory)))))
    (list directory
          (read-directory-name "Rename or move to: " parent nil nil
                               (file-name-nondirectory
                                (directory-file-name directory)))
          (org-files-db-process--interactive-config-name current-prefix-arg))))

(defun org-files-db-directory--revert-dired (old new)
  "Revert the Dired buffers showing the parent of directory OLD or of NEW."
  (let ((parents (mapcar (lambda (dir)
                           (file-name-as-directory
                            (expand-file-name (file-name-directory dir))))
                         (list old new))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'dired-mode)
                   (member (file-name-as-directory
                            (expand-file-name default-directory))
                           parents))
          (revert-buffer))))))

;;;###autoload
(defun org-files-db-rename-directory (directory new-name &optional config)
  "Rename or move DIRECTORY to NEW-NAME and update file links.
NEW-NAME is a path, relative to the parent of DIRECTORY when not absolute. A
missing parent directory of NEW-NAME is created. Update the indexed incoming
links to files inside DIRECTORY, links to DIRECTORY itself and relative links
of files inside it that no longer reach their target, using the configuration
CONFIG, the default one when nil. Show the planned changes and ask for
confirmation before anything changes. When a step fails, restore the previous
state. Return nil.

With an interactive prefix argument, select the configuration."
  (interactive (org-files-db-directory--read-arguments))
  (org-files-db-presentation--require-index
   (org-files-db-current-presentation) "Directory rename")
  (let* ((old (directory-file-name (expand-file-name directory)))
         (new (directory-file-name
               (expand-file-name new-name (file-name-directory old))))
         (config-name (org-files-db-process--config-name config))
         (moving (org-files-db-directory--moving-p old new)))
    (unless (file-directory-p old)
      (user-error "Not a directory: %s" old))
    (when (org-files-db-directory--inside-p new old)
      (user-error "Destination is inside the directory: %s" new))
    (when (file-exists-p new)
      (user-error "Destination already exists: %s" new))
    (let* ((links (org-files-db-directory--affected-links old new config-name))
           (plan (org-files-db-directory--plan links old new))
           (changes (alist-get 'changes plan))
           (skipped (length (alist-get 'skipped plan)))
           (files (mapcar #'car (alist-get 'files plan)))
           (modified (org-files-db-directory--modified-buffers old files)))
      (when modified
        (user-error "Save or discard changes first: %s"
                    (mapconcat #'buffer-name modified ", ")))
      (org-files-db-directory--show-plan old new plan)
      (if (not (yes-or-no-p
                (format "%s directory and update %d links in %d files? "
                        (if moving "Move" "Rename")
                        (length changes) (length files))))
          (message (if moving "Directory not moved" "Directory not renamed"))
        (org-files-db-directory--apply old new plan)
        (org-files-db-directory--revert-dired old new)
        (message "Directory %s, %d links updated%s"
                 (if moving "moved" "renamed") (length changes)
                 (if (> skipped 0) (format ", %d skipped" skipped) "")))
      nil)))

(defun org-files-db-directory--undo-problems (operation)
  "Return the problems that prevent undoing OPERATION, as strings."
  (let ((old (plist-get operation :old))
        (new (plist-get operation :new))
        (files (plist-get operation :files))
        problems)
    (unless (file-directory-p new)
      (push (format "%s no longer exists" (abbreviate-file-name new)) problems))
    (when (file-exists-p old)
      (push (format "%s exists again" (abbreviate-file-name old)) problems))
    (dolist (entry files)
      (let ((file (car entry)))
        (cond
         ((not (file-readable-p file))
          (push (format "%s is missing" (abbreviate-file-name file)) problems))
         ((not (equal (org-files-db-directory--read-bytes file) (nth 2 entry)))
          (push (format "%s changed" (abbreviate-file-name file)) problems))
         ((when-let* ((buffer (find-buffer-visiting file)))
            (buffer-modified-p buffer))
          (push (format "%s has unsaved changes" (abbreviate-file-name file))
                problems)))))
    (nreverse problems)))

(defun org-files-db-directory--show-undo-plan (operation)
  "Display the plan to undo OPERATION."
  (with-current-buffer (get-buffer-create org-files-db-directory--plan-buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Undo: move %s back to %s\n"
                      (abbreviate-file-name (plist-get operation :new))
                      (abbreviate-file-name (plist-get operation :old))))
      (insert "\nRestore the original links in these files:\n")
      (dolist (entry (plist-get operation :files))
        (insert (format "  %s\n" (abbreviate-file-name (car entry)))))
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(defun org-files-db-directory--apply-undo (operation)
  "Restore the files of OPERATION, then move its directory back.
Restore the state before the undo and signal a user error when a step fails."
  (let* ((old (plist-get operation :old))
         (new (plist-get operation :new))
         (files (plist-get operation :files))
         (retargeted (mapcar (lambda (buffer)
                               (cons buffer (buffer-file-name buffer)))
                             (seq-filter
                              (lambda (buffer)
                                (when-let* ((name (buffer-file-name buffer)))
                                  (org-files-db-directory--inside-p name new)))
                              (buffer-list))))
         renamed)
    (condition-case err
        (progn
          (dolist (entry files)
            (org-files-db-directory--write-bytes (nth 1 entry) (car entry))
            (when-let* ((buffer (find-buffer-visiting (car entry))))
              (with-current-buffer buffer
                (revert-buffer t t t))))
          (org-files-db-directory--rename new old)
          (setq renamed t)
          (dolist (entry retargeted)
            (org-files-db-actions--rename-visiting-buffer
             (cdr entry) (org-files-db-directory--moved (cdr entry) new old))))
      (error
       (let ((result (org-files-db-directory--restore
                      (mapcar (lambda (entry) (cons (car entry) (nth 2 entry)))
                              files)
                      new old renamed retargeted)))
         (user-error "Undo failed: %s; restored: %s; not restored: %s"
                     (error-message-string err)
                     (if (car result) (string-join (car result) ", ") "nothing")
                     (if (cdr result) (string-join (cdr result) ", ")
                       "nothing")))))))

;;;###autoload
(defun org-files-db-undo-rename-directory ()
  "Undo the last directory rename or move of this session.
Restore the link text of the edited files and move the directory back. Refuse
and change nothing when the new directory is gone, the old one exists again or
an edited file changed since. Ask for confirmation after showing the plan."
  (interactive)
  (let ((operation org-files-db-directory--last-operation))
    (unless operation
      (user-error "No directory rename to undo"))
    (when-let* ((problems (org-files-db-directory--undo-problems operation)))
      (user-error "Cannot undo the directory rename, nothing was undone: %s"
                  (string-join problems "; ")))
    (org-files-db-directory--show-undo-plan operation)
    (let ((count (length (plist-get operation :files))))
      (if (not (yes-or-no-p
                (format "Undo directory rename and restore %d files? " count)))
          (message "Directory rename not undone")
        (org-files-db-directory--apply-undo operation)
        (setq org-files-db-directory--last-operation nil)
        (message "Directory rename undone, %d files restored" count))
      nil)))

(provide 'org-files-db-directory)

;;; org-files-db-directory.el ends here
