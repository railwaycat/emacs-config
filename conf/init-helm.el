;;; init-helm.el --- helm setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-consult.  Shared bindings keep the
;; same muscle memory: C-c v resumes the last session, C-c g searches
;; `default-directory', C-c G / M-s g search the whole project,
;; C-c SPC finds a project file (init-utils).
;;
;; Commands:
;;   my/helm-do-grep                plain recursive grep in
;;                                  `default-directory', C-u for the
;;                                  project (M-x only, like consult-grep)
;;   my/helm-occur-project-buffers  helm-occur in the live buffers of
;;                                  the current project
;;
;; Key bindings:
;;   M-x, C-x C-f, C-x b, M-y, C-x r b  remapped to helm versions
;;   C-c v              helm-resume
;;   C-c g              helm-do-grep-ag
;;   C-c G / M-s g      helm-do-grep-ag-project
;;   M-s G              helm-grep-do-git-grep, C-u for the whole repo
;;   M-g i / M-g I      helm-semantic-or-imenu / helm-imenu-in-all-buffers
;;   M-g p / M-g P      helm-browse-project / helm-projects-history
;;   M-s d              helm-find
;;   M-s o              helm-occur
;;   M-s O              my/helm-occur-project-buffers; in isearch,
;;                      helm-multi-occur-from-isearch
;;   C-c ]              helm-toggle-buffers-details (buffer list)
;;   C-c C-l            helm-minibuffer-history (minibuffer)

;;; Code:


(ensure-package 'helm)
(use-package helm
  :diminish
  :demand t
  :custom
  (helm-grep-default-command "grep --color=always -d skip %e -n%cH -e %p %f")
  (helm-grep-default-recurse-command "grep --color=always -d recurse %e -n%cH -e %p %f")
  (helm-grep-ag-command "rg --color=always --smart-case --no-heading --line-number %s -- %s %s")
  (helm-inherit-input-method nil)
  (helm-move-to-line-cycle-in-source nil)
  (helm-buffer-max-length 40)
  ;; (helm-split-window-inside-p t)
  (helm-ff-search-library-in-sexp t)
  (helm-scroll-amount 8)
  ;; (helm-autoresize-max-height 35)
  ;; (helm-autoresize-min-height 20)
  ;; put visible buffers near the top
  (helm-buffer-list-reorder-fn (lambda (visibles others)
                                 (nconc (list (car others)) (delete-dups visibles) (cdr others))))
  (helm-boring-buffer-regexp-list
   '(
     "\\` "
     "\\`\\*helm"
     "\\`\\*Echo Area"
     "\\`\\*Minibuf"
     "\\`\\*straight-process"
     "\\`\\*Async-native-compile-log"
     ))
  (helm-grep-file-path-style 'basename)
  (helm-display-header-line t)
  (helm-completion-style 'helm-fuzzy)
  :bind
  ([remap execute-extended-command] . helm-M-x)
  ([remap yank-pop] . helm-show-kill-ring)
  ([remap bookmark-jump] . helm-filtered-bookmarks)
  ([remap find-file] . helm-find-files)
  ("C-c v" . helm-resume)
  ("C-c g" . helm-do-grep-ag)
  ("C-c G" . helm-do-grep-ag-project)
  ("M-s g" . helm-do-grep-ag-project)
  ("M-s G" . helm-grep-do-git-grep)

  ("M-g i" . helm-semantic-or-imenu)
  ("M-g I" . helm-imenu-in-all-buffers)
  ("M-g p" . helm-browse-project)
  ("M-g P" . helm-projects-history)
  ("M-s d" . helm-find)
  ("M-s o" . helm-occur)
  ("M-s O" . my/helm-occur-project-buffers)
  ([remap switch-to-buffer] . helm-mini)
  (:map helm-buffer-map
        ("C-c ]" . helm-toggle-buffers-details))
  (:map minibuffer-local-map
        ("C-c C-l" . helm-minibuffer-history))
  (:map isearch-mode-map
        ("M-s o" . helm-occur-from-isearch)
        ("M-s O" . helm-multi-occur-from-isearch))
  :config
  ;; Notes
  (setq my/notes-grep-function
        (lambda (dir initial)
          (helm-grep-ag (expand-file-name dir) initial))
        my/notes-find-function
        (lambda (dir)
          (helm-find-files-1 dir)))
  (defun my/helm-do-grep (arg)
    "Search `default-directory' recursively with plain grep.
With prefix ARG, search the current project root instead, falling
back to `default-directory' outside a project."
    (interactive "P")
    (require 'helm-files)
    (let ((dir (or (and arg
                        (when-let* ((project (project-current)))
                          (project-root project)))
                   default-directory)))
      (helm-do-grep-1 `(,(expand-file-name dir)) t)))
  (defun my/helm-occur-project-buffers ()
    "Run `helm-occur' on the live buffers of the current project.
Buffers matching `helm-boring-buffer-regexp-list' are skipped."
    (interactive)
    (require 'helm-buffers)
    (helm-multi-occur-1
     (mapcar #'get-buffer
             (helm-skip-boring-buffers
              (mapcar #'buffer-name (project-buffers (project-current t)))
              nil))))

  ;; Workaround: C-s in a helm-grep-ag session (parent directory)
  ;; loses the input when it came from thing at point.  Sources in
  ;; `helm-sources-using-default-as-input' search the default without
  ;; putting it in the minibuffer, and async sources reset
  ;; `helm-pattern' to "" after the first update, while `helm-input'
  ;; still holds the default.
  (defun my/helm-grep-ag-parent-keep-default (orig candidate)
    "Call ORIG with CANDIDATE, using `helm-input' if `helm-pattern' is empty."
    (let ((helm-pattern (if (string-empty-p helm-pattern)
                            helm-input
                          helm-pattern)))
      (funcall orig candidate)))
  (with-eval-after-load 'helm-grep
    (advice-add 'helm-grep-ag-grep-parent-directory
                :around #'my/helm-grep-ag-parent-keep-default))

  (setq helm-mini-default-sources '(helm-source-buffers-list
                                    helm-source-recentf
                                    helm-source-bookmarks
                                    helm-source-buffer-not-found))

  (add-to-list 'savehist-additional-variables 'helm-ff-history)

  ;; use with `helm-grep-file-path-style 'basename`', to show filename
  ;; in basename, but with a "popup-tip" at the end of result when
  ;; cursor stops there.
  (helm-popup-tip-mode 1)
  (helm-autoresize-mode 1)
  (helm-mode 1))


;; wgrep-helm
;; C-x C-s to make result to a buffer
;; C-c C-p to start edit with wgrep-helm
;; C-c C-c or C-x C-s when edit finish
(ensure-package 'wgrep-helm)
(with-eval-after-load 'helm
  (require 'wgrep-helm))


(ensure-package 'helm-ls-git)
(with-eval-after-load 'helm
  (require 'helm-ls-git))


(ensure-package 'helm-xref)
(use-package helm-xref
  :after helm
  :init
  (setq xref-show-xrefs-function 'helm-xref-show-xrefs
        xref-show-definitions-function 'helm-xref-show-xrefs
        helm-xref-candidate-formatting-function 'helm-xref-format-candidate-full-path
        ;; helm-xref-candidate-formatting-function 'helm-xref-format-candidate-long
        ))


(ensure-package 'flyspell-correct-helm)
(use-package flyspell-correct-helm
  :after (helm flyspell-correct))


(provide 'init-helm)
;;; init-helm.el ends here
