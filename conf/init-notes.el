;;; init-notes.el --- Notes setup -*- lexical-binding: t -*-

;;; Commentary:

;; Commands:
;;   notes-find              find a notes file, recursive listing by
;;                           default, taken over by helm
;;   notes-grep              search notes, rgrep by default, taken
;;                           over by helm or consult
;;   notes-inbox             open the inbox, at its end the first time
;;   journal-today           open the journal at the end of today's
;;                           entry body, creating the entry when needed;
;;                           with C-u, pick the date
;;   journal-carry-to-today  copy the first line of the list item at
;;                           point to today's entry and mark the date
;;
;; Key bindings:
;;   C-c n g  notes-grep
;;   C-c n f  notes-find
;;   C-c n i  notes-inbox
;;   C-c j    journal-today

;;; Code:


;; Location of notes
(setq-default my/notes-directory (if user-with-dropbox
                                     "~/Dropbox/notes/"
                                   "~/notes/"))

(defvar my/notes-find-function nil
  "Backend function used by `notes-find'.")

(defvar my/notes-grep-function nil
  "Backend function used by `notes-grep'.")


(defun notes-find ()
  "Find my notes."
  (interactive)
  (if my/notes-find-function
      (funcall my/notes-find-function my/notes-directory)
    (let* ((default-directory my/notes-directory)
           (files (seq-remove
                   (lambda (f)
                     (string= (file-name-nondirectory f) ".DS_Store"))
                   (mapcar #'file-relative-name
                           (directory-files-recursively
                            default-directory "" nil
                            (lambda (dir)
                              (not (string= (file-name-nondirectory dir)
                                            ".git"))))))))
      (find-file
       (completing-read "Find Notes: "
                        (lambda (string pred action)
                          (if (eq action 'metadata)
                              '(metadata (category . file))
                            (complete-with-action action files string pred))))))))

(defun notes-grep (&optional initial)
  "Search my notes."
  (interactive)
  (if my/notes-grep-function
      (funcall my/notes-grep-function my/notes-directory initial)
    (rgrep (read-string "Search notes: " initial) "*" my/notes-directory)))

(define-key global-map (kbd "C-c n g") #'notes-grep)
(define-key global-map (kbd "C-c n f") #'notes-find)


;; Open inbox file
(defun notes-inbox ()
  "Open the notes inbox file"
  (interactive)
  (let ((buffer (find-buffer-visiting (concat my/notes-directory "inbox.org"))))
    (if buffer
        (switch-to-buffer buffer)
      (find-file (concat my/notes-directory "inbox.org"))
      (goto-char (point-max)))))
(define-key global-map (kbd "C-c n i") #'notes-inbox)


;; Journal
(defun journal--goto-day (&optional date)
  "Find or create the day entry for DATE in the current journal buffer.
DATE is a list (MONTH DAY YEAR) and defaults to `org-today', the same
day the \"j\" capture uses."
  (require 'org-datetree)
  (org-datetree-find-date-create
   (or date (calendar-gregorian-from-absolute (org-today)))))

(defun journal--goto-body-end ()
  "Move from the heading at point to the end of its body.
That is the end of the last non-blank line before the first child, or
the end of the heading line when the body is empty."
  (let ((heading (point)))
    (outline-next-heading)
    (skip-chars-backward " \t\n" heading)))

(defun journal-today (&optional pick-date)
  "Open the journal at the end of today's entry body.
The entry is created when needed.  With prefix argument PICK-DATE,
prompt for the date to move to."
  (interactive "P")
  (require 'org)
  (let ((date (when pick-date
                (calendar-gregorian-from-absolute
                 (time-to-days (org-read-date nil t))))))
    (find-file (expand-file-name "journal.org" org-directory))
    (journal--goto-day date)
    ;; The entry may be folded, e.g. by #+STARTUP in the file.
    (org-fold-reveal)
    (org-fold-show-entry)
    (journal--goto-body-end)))

(defun journal-carry-to-today ()
  "Copy the plain-list item at point to the end of today's entry body."
  (interactive)
  (unless (and buffer-file-name
               (string= (file-name-nondirectory buffer-file-name)
                        "journal.org"))
    (user-error "This command only works in journal.org"))
  (let ((item (org-in-item-p)))
    (unless item
      (user-error "Point is not in a plain-list item"))
    (goto-char item)
    ;; Drop the indentation, so a nested item lands top-level today.
    (skip-chars-forward " \t")
    (let* ((line-end (line-end-position))
           (item-text (buffer-substring-no-properties (point) line-end))
           (source-end (copy-marker line-end)))
      (save-excursion
        (save-restriction
          (journal--goto-day)
          (journal--goto-body-end)
          (insert "\n" item-text)
          (org-update-checkbox-count)))
      (goto-char source-end)
      (set-marker source-end nil)
      (insert " => " (format-time-string "[%Y-%m-%d %a]"))
      (message "Carried item to today's journal"))))

(define-key global-map (kbd "C-c j") #'journal-today)


(provide 'init-notes)
;;; init-notes.el ends here
