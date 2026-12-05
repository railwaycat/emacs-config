;;; init-org.el --- org mode setup -*- lexical-binding: t -*-

;;; Commentary:

;; Capture templates, refile targets and archive locations are all
;; based on `org-directory'.
;;
;; Custom agenda views: d (daily dashboard), r (weekly review),
;; n (all tasks).
;;
;; Key bindings:
;;   C-c l  org-store-link
;;   C-c b  org-switchb
;;   C-c c  org-capture
;;   C-c a  org-agenda

;;; Code:


;; Default location to search org files, for capture and agenda.
(if user-with-dropbox
    (setq org-directory "~/Dropbox/notes")
  (setq org-directory "~/notes"))


(define-key global-map (kbd "C-c l") #'org-store-link)
(define-key global-map (kbd "C-c b") #'org-switchb)
(define-key global-map (kbd "C-c c") #'org-capture)
(define-key global-map (kbd "C-c a") #'org-agenda)


;; (custom-set-faces '(org-document-title ((t (:height 1 :weight bold)))))

;; styles
;; content indent in headline, but only 1 space.
(setq org-startup-indented t
      org-indent-indentation-per-level 1
      org-indent-mode-turns-on-hiding-stars t)
;; no new line between entries (heading/list)
(setq org-blank-before-new-entry '((heading . nil)
                                   (plain-list-item . nil)))

(setq org-todo-keywords
      '((sequence "TODO(t!)" "NEXT(n!)" "|" "DONE(d@)")
        ;; Defer: not do it now but may in the next days
        ;; Hold: not do it now and may never
        (sequence "DEFER(f!)" "HOLD(h@/!)" "|" "ABORT(a@/!)")))


(setq org-support-shift-select t
      org-startup-folded nil
      org-log-done 'time
      org-log-into-drawer t
      org-log-state-notes-insert-after-drawers nil
      org-adapt-indentation nil)


(setq
 org-edit-src-content-indentation 0
 org-src-tab-acts-natively t)


(setq org-refile-use-outline-path 'file
      org-outline-path-complete-in-steps nil)
(let ((refile-files
       (append (list (concat org-directory "/journal.org")
                     (concat org-directory "/tasks.org")
                     (concat org-directory "/projects.org"))
               (file-expand-wildcards (concat org-directory "/logbook/*.org")))))
  (setq org-refile-targets
        `((,refile-files :maxlevel . 3)
          (nil :maxlevel . 3))))


;; keep org-id's state with the other state files, see init-common
(require 'xdg)
(setq org-id-locations-file
      (expand-file-name "emacs/org-id-locations" (xdg-state-home)))


;; Archive
;; header example 1: #+ARCHIVE: ./logbook/archived.org::datetree/
;; header example 2: #+ARCHIVE: ./archived.org::* Tasks
(setq org-archive-location (concat org-directory "/logbook/archived.org::* Archived")
      org-archive-mark-done nil  ; Preserve TODO state when archiving
      org-archive-save-context-info '(time file ltags itags todo category olpath)
      org-archive-subtree-add-inherited-tags t)  ; Include inherited tags


;; markup 记号前后中文
(setq org-emphasis-regexp-components
      '("-[:space:]('\"{[:nonascii:][:alpha:]"
        "-[:space:].,:!?;'\")}\\[[:nonascii:][:alpha:]"
        "[:space:]"
        "."
        1))
(with-eval-after-load 'org
  (org-set-emph-re 'org-emphasis-regexp-components
                   org-emphasis-regexp-components)
  (setq org-babel-python-command "python3")
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((shell . t)
     (python . t)
     (emacs-lisp . t))))

;; org-capture
(ensure-package 'visual-fill-column)
(use-package visual-fill-column
  :commands visual-fill-column-mode
  :init
  (add-to-list 'minor-mode-alist '(visual-fill-column-mode " ¶"))
  ;; leave room for org-indent's virtual indentation
  (add-hook 'org-mode-hook
            (lambda ()
              (setq-local visual-fill-column-extra-text-width '(0 . 7)))))

(let ((org-capture-file-diary "diary.org")
      (org-capture-file-capture "capture.org")
      (org-capture-file-capture-work "capture_work.org")
      (org-capture-file-inbox "inbox.org")
      (org-capture-file-tasks "tasks.org")
      (org-capture-file-biji "biji.org")
      (org-capture-file-journal "journal.org"))
  (setq org-capture-templates
        `(
          ("c" "Capture :: 他人语"
           plain (file ,org-capture-file-capture)
           "%U\\\\\n%?%i" :kill-buffer t :empty-lines 1)
          ("a" "Capture :: 工作相关"
           plain (file ,org-capture-file-capture-work)
           "%U\\\\\n%?%i" :kill-buffer t :empty-lines 1)
          ("d" "Diary :: 日记"
           entry (file+olp+datetree ,org-capture-file-diary)
           "* %U\n%?" :kill-buffer t
           :hook visual-fill-column-mode)
          ("b" "笔记 :: 小文"
           entry (file ,org-capture-file-biji)
           "* %U\n%?" :kill-buffer t
           :hook visual-fill-column-mode)
          ;; ("i" "Tasks, for Journal"
          ;;  entry (file+olp+datetree ,org-capture-file-inbox)
          ;;  "* TODO %?\n:LOGBOOK:\n- State \"TODO\"       from              %U\n:END:\n")
          ("j" "Journal :: 日志"
           entry (file+olp+datetree ,org-capture-file-journal)
           "* %U :: %?"
           :jump-to-captured t)
          ("t" "Tasks :: 跟踪待办"
           entry (file ,org-capture-file-tasks)
           "* TODO %?\n:LOGBOOK:\n- State \"TODO\"       from              %U\n:END:\n"
           ;; Add an ID for task tracking
           :before-finalize (lambda ()
                              (org-id-get org-capture-last-stored-marker 'create)))
          ;; ("p" "Public Inbox"
          ;;  plain (file ,org-capture-file-public)
          ;;  "%U\\\\\n%?%i" :kill-buffer t :empty-lines 1 :prepend t)
          ("i" "inbox :: 收集想法"
           plain (file ,org-capture-file-inbox)
           "- %U :: %i%?" :kill-buffer t)
          ;; ("w" "Lifelog - timestamp"
          ;;  entry (file+olp+datetree ,org-capture-log-file)
          ;;  "* %U - %^{heading} %^g\n%?")
          )))

;; org-agenda
;; Changes made from agenda update the underlying Org buffers, but are not
;; always saved to disk immediately. Use the built-in
;; `org-save-all-org-buffers' when you want to flush them to files.

;; The actual list lives in org-directory/.agenda-files
(setq org-agenda-files (concat org-directory "/.agenda-files"))
(setq org-agenda-custom-commands
      '(
        ("d" "Dashboard: Daily Overview"
         (
          (agenda ""
                  ((org-agenda-span 'day)
                   (org-deadline-warning-days 7)
                   (org-agenda-overriding-header "今日计划及即将到期")))
          ;; journal
          (tags-todo "FILE={journal.org}/TODO|NEXT"
                     ((org-agenda-overriding-header "TODO和NEXT - journal:")))
          ;; tasks
          (tags-todo "FILE={tasks.org}/NEXT"
                     ((org-agenda-overriding-header "NEXT - tasks")))
          ;; projects
          (tags-todo "FILE={projects.org}/NEXT"
                     ((org-agenda-overriding-header "NEXT - projects")
                      ;; (org-tags-match-list-sublevels 'indented)
                      (org-agenda-prefix-format '((tags . " %i %-12:c %b")))
                      (org-agenda-breadcrumbs-separator " > ")))
          ;; HOLD
          (todo "HOLD"
                ((org-agenda-overriding-header "HOLD:")
                 ;; (org-agenda-block-separator nil)
                 ))
          ))

        ("r" "Weekly Review"
         (
          (agenda ""
                  ((org-agenda-span 8)
                   (org-agenda-start-day "-7d")
                   (org-agenda-start-on-weekday nil)
                   (org-agenda-show-log 'only)
                   (org-agenda-skip-function '(org-agenda-skip-entry-if 'nottodo 'done))
                   (org-agenda-overriding-header "过去七天完成")
                   (org-agenda-archives-mode t)))
          (tags-todo "FILE={journal.org}/TODO|NEXT"
                     ((org-agenda-overriding-header "待评估 - 完成或移动:")))
          (todo "DEFER|HOLD"
                ((org-agenda-overriding-header "回顾:")))
         ))
        ("n" "All tasks"
         ((todo "TODO" ((org-agenda-overriding-header "所有TODO")))
          (todo "NEXT" ((org-agenda-overriding-header "所有NEXT")))
          (todo "HOLD|DEFER" ((org-agenda-overriding-header "所有HOLD和DEFER")))))
       ))

(provide 'init-org)
;;; init-org.el ends here
