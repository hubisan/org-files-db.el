;;; org-files-db-embark.el --- Optional Embark actions for org-files-db -*- lexical-binding: t; -*-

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

;; Author: Daniel Hubmann <hubisan@gmail.com>
;; Maintainer: Daniel Hubmann <hubisan@gmail.com>
;; URL: https://github.com/hubisan/org-files-db.el

;;; Commentary:

;; Result actions as Embark actions for the `org-files-db-result' completion
;; category, and an exporter that lists the currently filtered rows in an
;; `org-files-db-export-mode' buffer (see `org-files-db-results'). Loading
;; this file does not load Embark. The global minor mode
;; `org-files-db-embark-mode' loads Embark and registers the keymap, the
;; exporter, the target finder and the directory rename action; disabling it
;; removes them again.
;;
;; Two Embark behaviours shape this file:
;;
;; - An action receives the candidate as a plain string. Embark strips the
;;   text properties when it injects a target found outside the minibuffer
;;   (a row of a result buffer), and some completion UIs strip them too and
;;   run the action after the minibuffer exited.
;;   `org-files-db-results--resolve' therefore finds the presentation from
;;   the row or from the last read.
;; - A type keymap in `embark-keymap-alist' does not include the general
;;   actions; `org-files-db-embark-result-map' gets `embark-general-map' as
;;   parent so `E' (export) and the others stay available.

;;; Code:

(require 'org-files-db-actions)
(require 'org-files-db-directory)
(require 'org-files-db-results)

(defvar embark-keymap-alist)
(defvar embark-exporters-alist)
(defvar embark-target-finders)
(defvar embark-file-map)
(defvar embark-general-map)

(defun org-files-db-embark--call (action candidate)
  "Call ACTION with the record of completion CANDIDATE.
Bind the presentation and configuration that reloading actions need."
  (let ((resolved (org-files-db-results--resolve candidate)))
    (org-files-db-results--call-with
     action (car resolved) (cdr resolved))))

(defmacro org-files-db-embark--define-action (name action doc)
  "Define Embark command NAME that runs ACTION on a result candidate.
DOC is the docstring."
  (declare (indent 2))
  `(defun ,name (candidate)
     ,doc
     (interactive "s")
     (org-files-db-embark--call #',action candidate)))

(org-files-db-embark--define-action org-files-db-embark-open-result
    org-files-db-actions-open-result
  "Open the result CANDIDATE.")

(org-files-db-embark--define-action org-files-db-embark-open-directory
    org-files-db-actions-open-directory
  "Open the directory of result CANDIDATE in Dired.
For a file result, open its parent directory.")

(org-files-db-embark--define-action org-files-db-embark-open-link-target
    org-files-db-actions-open-link-target
  "Open the target of the link result CANDIDATE.")

(org-files-db-embark--define-action org-files-db-embark-insert-file-link
    org-files-db-actions-insert-file-link
  "Insert a file link to the result CANDIDATE at point.")

(org-files-db-embark--define-action org-files-db-embark-insert-heading-link
    org-files-db-actions-insert-heading-link
  "Insert a link to the heading result CANDIDATE at point.")

(org-files-db-embark--define-action org-files-db-embark-follow-heading-link
    org-files-db-actions-follow-heading-link
  "Follow the first link in the heading result CANDIDATE.")

(org-files-db-embark--define-action org-files-db-embark-follow-or-open-heading
    org-files-db-actions-follow-or-open-heading
  "Follow the headline link of the result CANDIDATE, or else open it.")

(org-files-db-embark--define-action org-files-db-embark-rename-file
    org-files-db-actions-rename-file
  "Rename the file of the result CANDIDATE.")

(defvar-keymap org-files-db-embark-result-map
  :doc "Embark actions for org-files-db results."
  "o" #'org-files-db-embark-open-result
  "d" #'org-files-db-embark-open-directory
  "t" #'org-files-db-embark-open-link-target
  "f" #'org-files-db-embark-insert-file-link
  "h" #'org-files-db-embark-insert-heading-link
  "l" #'org-files-db-embark-follow-heading-link
  "j" #'org-files-db-embark-follow-or-open-heading
  "r" #'org-files-db-embark-rename-file)

;;; Directory

(defun org-files-db-embark-rename-directory (file)
  "Rename or move the directory FILE and update file links.
Ask only for the destination. Signal a user error when FILE is not a
directory."
  (interactive "f")
  (unless (file-directory-p file)
    (user-error "Not a directory: %s" file))
  (apply #'org-files-db-rename-directory
         (org-files-db-directory--read-arguments file)))

;;; Export

(defun org-files-db-embark--export-target ()
  "Return the Embark target for the export buffer line at point, or nil."
  (when (derived-mode-p 'org-files-db-export-mode)
    (when-let* ((candidate (get-text-property (line-beginning-position)
                                              'org-files-db-candidate)))
      `(org-files-db-result ,candidate
                            ,(line-beginning-position) . ,(line-end-position)))))

(defun org-files-db-embark-export (candidates)
  "Export the filtered completion CANDIDATES to a result buffer.
Insert one line per candidate in the given order in a new buffer in
`org-files-db-export-mode' and switch to it."
  (let ((buffer (generate-new-buffer "*org-files-db export*")))
    (with-current-buffer buffer
      (org-files-db-export-mode)
      (org-files-db-results--insert candidates))
    (pop-to-buffer-same-window buffer)))

(defconst org-files-db-embark--keymap-entry
  '(org-files-db-result . org-files-db-embark-result-map)
  "Entry of `org-files-db-embark-mode' in `embark-keymap-alist'.")

(defconst org-files-db-embark--exporter-entry
  '(org-files-db-result . org-files-db-embark-export)
  "Entry of `org-files-db-embark-mode' in `embark-exporters-alist'.")

(defun org-files-db-embark--enable ()
  "Register the org-files-db keymaps, exporter and target finder in Embark."
  ;; Keep the general actions such as `embark-export' on E.
  (set-keymap-parent org-files-db-embark-result-map embark-general-map)
  (unless (lookup-key embark-file-map "M")
    (keymap-set embark-file-map "M" #'org-files-db-embark-rename-directory))
  (add-to-list 'embark-keymap-alist org-files-db-embark--keymap-entry)
  (add-to-list 'embark-exporters-alist org-files-db-embark--exporter-entry)
  (add-to-list 'embark-target-finders #'org-files-db-embark--export-target))

(defun org-files-db-embark--disable ()
  "Remove what `org-files-db-embark--enable' registered in Embark.
Keep a binding of M in `embark-file-map' that is not ours."
  (set-keymap-parent org-files-db-embark-result-map nil)
  (when (featurep 'embark)
    (when (eq (keymap-lookup embark-file-map "M")
              #'org-files-db-embark-rename-directory)
      (keymap-unset embark-file-map "M" t))
    (setq embark-keymap-alist
          (delete org-files-db-embark--keymap-entry embark-keymap-alist))
    (setq embark-exporters-alist
          (delete org-files-db-embark--exporter-entry embark-exporters-alist))
    (setq embark-target-finders
          (delq #'org-files-db-embark--export-target embark-target-finders))))

;;;###autoload
(define-minor-mode org-files-db-embark-mode
  "Toggle the Embark actions and the Embark export for org-files-db results.
Enabling the mode loads Embark. It binds the actions of
`org-files-db-embark-result-map' to the `org-files-db-result' completion
category, lets `embark-export' list the filtered results in an
`org-files-db-export-mode' buffer and binds M in `embark-file-map' to
`org-files-db-embark-rename-directory' unless M already has a binding.
Disabling the mode removes these again. Without Embark, the mode
stays off and signals a user error."
  :global t
  :group 'org-files-db
  :lighter nil
  (cond
   ((not org-files-db-embark-mode)
    (org-files-db-embark--disable))
   ((require 'embark nil t)
    (org-files-db-embark--enable))
   (t
    (setq org-files-db-embark-mode nil)
    (user-error "Embark is not installed"))))

(provide 'org-files-db-embark)

;;; org-files-db-embark.el ends here
