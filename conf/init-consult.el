;;; init-consult.el --- consult related setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-helm.  Most bindings follow the
;; recommendations in consult's README.  Shared with init-helm: C-c v
;; resumes the last session, C-c g searches `default-directory' and
;; C-c g again widens to the whole project, C-c SPC opens the
;; projectile switcher.
;;
;; consult-line, consult-ripgrep and friends use the symbol at point
;; as shadowed initial input; typing replaces it.
;;
;; Key bindings beyond consult's README:
;;   C-c v              vertico-repeat
;;   C-. / C-c .        embark-act, C-c . for terminals (org-mode
;;                      keeps C-c . for timestamps)
;;   C-h B              embark-bindings
;;   C-c C-o            embark-export (minibuffer)
;;   C-c g              ripgrep `default-directory', C-c g again for
;;                      the project
;;   M-g f              consult-flycheck or consult-flymake, following
;;                      the enabled diagnostics module
;;   C-c SPC            consult-projectile
;;   C-x C-d            consult-dir, opens the chosen directory in dired
;;   z                  consult-dir (dired)

;;; Code:

(ensure-package 'vertico)
(use-package vertico
  :init
  (vertico-mode)
  :hook (minibuffer-setup . vertico-repeat-save)
  :bind
  ("C-c v" . vertico-repeat)
  (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :custom
  (vertico-count 13)
  (vertico-resize t)
  (vertico-cycle nil)
  (vertico-sort-history-duplicate 10)
  (vertico-sort-history-decay 20))

(with-eval-after-load 'vertico
  (require 'vertico-repeat)
  (vertico-multiform-mode)
  (setq vertico-multiform-commands
        '((find-file (vertico-sort-function . vertico-sort-history-alpha))))
  (setq vertico-multiform-categories
        '((file (vertico-sort-function . vertico-sort-directories-first)))))


(ensure-package 'embark)
(use-package embark
  :bind
  (("C-." . embark-act)               ;; act on the thing at point in any buffer
   ("C-c ." . embark-act)             ;; terminals cannot encode C-., org-mode shadows this on purpose
   ("C-h B" . embark-bindings)        ;; alternative for `describe-bindings'
   :map vertico-map
   ("C-." . embark-act)               ;; same key inside the minibuffer
   ("C-c C-o" . embark-export))
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  (setq embark-verbose-indicator-display-action
        '(display-buffer-in-side-window
          (side . bottom)
          (window-height . fit-window-to-buffer)))
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Free up C-. so the global `embark-act' is not shadowed.
(with-eval-after-load 'flyspell
  (define-key flyspell-mode-map [(control ?\.)] nil))
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-.") nil))


(ensure-package 'consult)
(use-package consult
  :defer t
  :preface
  (defun my/consult-ripgrep-here ()
    "Search `default-directory' recursively with ripgrep."
    (interactive)
    (consult-ripgrep default-directory))
  (defun my/consult-ripgrep-project-again ()
    "Search the whole project with ripgrep, within a consult grep session.
Keep the current input as the input of the new session."
    (interactive)
    (let ((input (minibuffer-contents-no-properties)))
      (run-at-time 0 nil #'consult-ripgrep nil input)
      (minibuffer-quit-recursive-edit)))
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ;; ("C-c h" . consult-history)
         ;; ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s f" . consult-fd) ;; use M-x for consult-find
         ("M-s c" . consult-locate)
         ("M-s g" . consult-ripgrep) ;; use M-x for consult-grep
         ("M-s G" . consult-git-grep)
         ("C-c g" . my/consult-ripgrep-here) ;; C-c g again search the project
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  :init
  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (consult-customize
   consult-theme
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.5 any))

  ;; https://emacs-china.org/t/xxx-thing-at-point/18047/18
  (defun consult-delete-default-contents ()
    (remove-hook 'pre-command-hook 'consult-delete-default-contents)
    (cond ((member this-command '(self-insert-command))
           (delete-minibuffer-contents))
          (t (put-text-property (minibuffer-prompt-end) (point-max) 'face 'default))))
  (consult-customize
   consult-line consult-line-multi consult-ripgrep consult-grep
   :initial (when-let* ((string (thing-at-point 'symbol)))
              (add-hook 'pre-command-hook 'consult-delete-default-contents)
              (propertize string 'face 'shadow)))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  (setq my/notes-grep-function
        (lambda (dir initial)
          (consult-ripgrep dir initial)))

  ;; C-c g within a "search here" session widens to the whole project.
  (consult-customize my/consult-ripgrep-here
                     :keymap (define-keymap
                               "C-c g" #'my/consult-ripgrep-project-again))
  )


(cond
 ((featurep 'init-flycheck)
  (ensure-package 'consult-flycheck)
  (use-package consult-flycheck
    :defer t
    :bind ("M-g f" . consult-flycheck)))
 ((featurep 'init-flymake)
  (define-key global-map (kbd "M-g f") #'consult-flymake)))


(ensure-package 'embark-consult)
(use-package embark-consult
  :after consult embark
  :hook
  (embark-collect-mode-hook . embark-consult-preview-minor-mode))


;; make sure wgrep is installed
(ensure-package 'wgrep)
(require 'wgrep)


(ensure-package 'consult-projectile)
(use-package consult-projectile
  :after consult projectile
  :init
  (autoload 'projectile-project-root "projectile")
  :custom
  (consult-project-function (lambda (_) (projectile-project-root))))
;; Add a global-map binding to avoid messy lazy loading dependency.
(define-key global-map (kbd "C-c SPC") 'consult-projectile)


(ensure-package 'consult-dir)
(use-package consult-dir
  :defer t
  :custom
  ;; Act on the chosen directory by opening Dired; the default is to
  ;; prompt for a file with `find-file'.
  (consult-dir-default-command #'consult-dir-dired)
  (consult-dir-project-list-function #'consult-dir-projectile-dirs)
  :bind
  ("C-x C-d" . consult-dir))
(with-eval-after-load 'vertico
  (define-key vertico-map (kbd "C-x C-d") 'consult-dir))
(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "z") 'consult-dir))


(ensure-package 'marginalia)
(use-package marginalia
  :init
  (marginalia-mode)
  :custom
  (marginalia-max-relative-age 0)
  (marginalia-align 'right))


(provide 'init-consult)
;;; init-consult.el ends here
