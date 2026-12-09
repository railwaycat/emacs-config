;;; init-modes.el --- emacs modes setup -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:


(ensure-package 'markdown-mode)
(use-package markdown-mode
  :custom
  (markdown-header-scaling nil)
  (markdown-enable-wiki-links t)
  (markdown-italic-underscore t)
  (markdown-asymmetric-header t)
  (markdown-gfm-uppercase-checkbox t)
  (markdown-fontify-code-blocks-natively t))

(when (fboundp 'visual-wrap-prefix-mode)
  (add-hook 'markdown-mode-hook #'visual-wrap-prefix-mode))

;; built-in since Emacs 31; older versions stay on markdown-mode
(when (>= emacs-major-version 31)
  (use-package markdown-ts-mode
    :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
    :hook (markdown-ts-mode . visual-wrap-prefix-mode)
    :config
    (require 'markdown-ts-mode-x)))


(ensure-package 'visual-fill-column)
(use-package visual-fill-column
  :commands visual-fill-column-mode
  :init
  (add-to-list 'minor-mode-alist '(visual-fill-column-mode " ¶")))

(add-hook 'text-mode-hook
          (lambda ()
            (visual-line-mode)
            (visual-fill-column-mode)
            (flyspell-mode)
            (setq show-trailing-whitespace t)))
;; always on in text-mode, no need for the "Wrap" lighter
(diminish 'visual-line-mode)
;; for wrap: visual line breaking of CJK text.
(setq-default word-wrap-by-category t)
(require 'kinsoku)

;; for fill: hard line breaking and sentence motion.
(setq-default
 sentence-end "\\([，。、！？]\\|……\\|[,.?!][]\"')}]*\\($\\|[ \t]\\)\\)[ \t\n]*"
 sentence-end-double-space nil)


(add-hook 'prog-mode-hook (lambda ()
                            (flyspell-prog-mode)
                            (setq show-trailing-whitespace t)))


(add-to-list 'auto-mode-alist '("\\.cxx\\'" . c++-mode))
(add-hook 'c-mode-common-hook
          (lambda ()
            (setq c-default-style "linux")
            (which-function-mode t)))


(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (setq indent-tabs-mode nil)))
            ;; (with-eval-after-load 'company
            ;;   (add-to-list (make-local-variable 'company-backends)
            ;;                'company-elisp))))

(add-hook 'lisp-interaction-mode-hook
          (lambda ()
            (setq display-line-numbers nil)))


;; sh-mode (shell script)
;; (use-package sh-script
;;   :ensure nil
;;   :bind (:map sh-mode-map
;;               ("C-c C-r" . nil)))


;; comint, shell-mode (M-x shell)
(define-key global-map (kbd "C-x !") #'shell)

(with-eval-after-load 'comint
  (setq comint-prompt-read-only t
        comint-input-ignoredups t
        comint-scroll-to-bottom-on-input t
        comint-pager "cat")
  (add-hook 'comint-output-filter-functions #'comint-osc-process-output))

(setq explicit-shell-file-name "bash"
      explicit-bash-args
      (list "--noediting" "--rcfile"
            (expand-file-name "etc/bashrc" user-emacs-directory)
            "-i"))

;; Let Bash read the remote host's ~/.bashrc in TRAMP shells.
(connection-local-set-profile-variables
 'my-remote-bash
 '((explicit-bash-args . ("--noediting" "-i"))))
(connection-local-set-profiles '(:application tramp) 'my-remote-bash)

;; $EDITOR in M-x shell opens the file in this Emacs; finish with
;; C-c C-c, abort with C-c C-k.
(ensure-package 'with-editor)
(defun my/shell-export-editor ()
  "Point $EDITOR of this shell at the current Emacs, without waiting."
  (require 'with-editor)
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (add-hook 'comint-output-filter-functions
              #'with-editor-output-filter nil t)
    (process-send-string
     proc (format " export EDITOR=%s\n"
                  (shell-quote-argument with-editor-sleeping-editor)))))
(add-hook 'shell-mode-hook #'my/shell-export-editor)


(add-hook 'nxml-mode-hook (lambda ()
                            (flyspell-mode -1)))


(ensure-package 'dockerfile-mode)
(use-package dockerfile-mode
  :mode ("Dockerfile\\'" . dockerfile-mode))


(ensure-package 'yaml-mode)
(use-package yaml-mode
  :mode "\\.ya?ml\\'")


(ensure-package 'go-mode)
(require 'go-mode)


(ensure-package 'beancount)
(use-package beancount
  :defer t)


(provide 'init-modes)
;;; init-modes.el ends here
