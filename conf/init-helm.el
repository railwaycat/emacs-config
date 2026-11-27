;;; init-helm.el --- helm setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-consult.  Shared bindings keep the
;; same muscle memory: C-c v resumes the last session, C-c g searches
;; `default-directory' and C-c g again widens to the whole project,
;; C-c SPC opens the projectile switcher.
;;
;; Commands:
;;   my/helm-do-grep                plain recursive grep in
;;                                  `default-directory'
;;   helm-grep-ag-projectile        ripgrep in the projectile project
;;   helm-grep-ag-projectile-again  widen a helm grep session to the
;;                                  whole project
;;
;; Key bindings:
;;   M-x, C-x C-f, C-x b, M-y, C-x r b  remapped to helm versions
;;   C-c v              helm-resume
;;   C-c g              helm-do-grep-ag, C-c g again for the project
;;   C-c G / M-s g      helm-grep-ag-projectile
;;   C-c SPC            helm-projectile
;;   M-g i / M-g I      helm-semantic-or-imenu / helm-imenu-in-all-buffers
;;   M-g p / M-g P      helm-browse-project / helm-projects-history
;;   M-s d              helm-find
;;   M-s o / M-s O      helm-occur, M-s O for multi-occur from isearch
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

  ("M-g i" . helm-semantic-or-imenu)
  ("M-g I" . helm-imenu-in-all-buffers)
  ("M-g p" . helm-browse-project)
  ("M-g P" . helm-projects-history)
  ("M-s d" . helm-find)
  ("M-s o" . helm-occur)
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
  (defun my/helm-do-grep ()
    "Search `default-directory' recursively with plain grep."
    (interactive)
    (require 'helm-files)
    (helm-do-grep-1 `(,(expand-file-name default-directory)) t))

  ;; (helm-autoresize-mode t)
  ;; helm layout -- always shows at bottom
  ;; (setq helm-always-two-windows nil
  ;;       helm-display-buffer-default-height 23
  ;;       helm-default-display-buffer-functions '(display-buffer-in-side-window))

  ;; (setq helm-split-window-in-side-p t)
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


(ensure-package '(helm-swoop :url "https://github.com/emacsattic/helm-swoop.git"))
(use-package helm-swoop
  :after helm
  :demand t
  ;; :bind
  ;; ("M-s o" . helm-swoop)
  ;; ("M-s O" . helm-multi-swoop)
  )


;; helm-ag
;; C-l search in parent directory
;; M-n to insert symbol
;; C-c C-f enable helm-follow-mode
(ensure-package '(helm-ag :url "https://github.com/emacsattic/helm-ag.git"))
(use-package helm-ag
  :after helm
  :custom
  (helm-ag-base-command "rg --smart-case --no-heading --color=never --line-number")
  (helm-ag-insert-at-point 'symbol)
  (helm-ag-fuzzy-match t)
  ;; :bind
  ;; ("M-s g" . helm-ag)
  ;; ("M-s G" . helm-do-ag)
  )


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


(ensure-package 'helm-projectile)
(use-package helm-projectile
  :after (helm projectile helm-files)
  :init
  (helm-projectile-on)
  :config
  (defun helm-grep-ag-projectile ()
    "Search projectile project with ripgrep"
    (interactive)
    (let ((project-root (or (projectile-project-root)
                            (error "You're not in a project"))))
      (helm-grep-ag project-root nil)))
  (defun helm-grep-ag-projectile-again ()
    "Search projectile project with ripgrep, within a helm grep session.
Keep the current pattern as the input of the new session."
    (interactive)
    (let ((project-root (or (projectile-project-root)
                            (error "You're not in a project")))
          (input helm-pattern))
      (with-helm-alive-p
        (helm-run-after-exit
         (lambda ()
           (helm-grep-ag-1 project-root nil input))))))
  :bind
  ;; ("C-c j". helm-grep-ag-projectile)
  (:map projectile-mode-map
        ("C-c G" . helm-grep-ag-projectile)
        ("M-s g" . helm-grep-ag-projectile))
  (:map helm-grep-map
        ("C-c g" . helm-grep-ag-projectile-again)))
;; Add a global-map binding to avoid messy lazy loading dependency.
(define-key global-map (kbd "C-c SPC") 'helm-projectile)


(provide 'init-helm)
;;; init-helm.el ends here
