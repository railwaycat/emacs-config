;;; init-common.el --- common setup -*- lexical-binding: t -*-

;;; Commentary:

;; Key bindings:
;;   C-x C-b  ibuffer (remaps `list-buffers')
;;   <f5>     goto-line
;;   <f6>     display-line-numbers-mode
;;   <f8>     rename-buffer
;;   <f12>    bookmark-bmenu-list
;;   C-x M-c  save-buffers-kill-emacs

;;; Code:


;; manage backups, auto-saves and locks under xdg-state-home instead
;; of along with the file
(require 'xdg)
(let* ((state-dir (expand-file-name "emacs/" (xdg-state-home)))
       (backup-dir
        (my/ensure-dir-exists (expand-file-name "backups/" state-dir)))
       (auto-save-dir
        (my/ensure-dir-exists (expand-file-name "auto-saves/" state-dir)))
       (lock-dir
        (my/ensure-dir-exists (expand-file-name "locks/" state-dir))))
  (setq backup-by-copying t      ; don't clobber symlinks
        backup-directory-alist `(("." . ,backup-dir))
        delete-old-versions t
        kept-new-versions 6
        kept-old-versions 2
        version-control t
        auto-save-file-name-transforms
        `((".*" ,auto-save-dir t))
        lock-file-name-transforms
        `((".*" ,lock-dir t))))


;; disable lock files
;; (setq create-lockfiles nil)


;; hide startup message
(setq inhibit-startup-message t)


;; visible bell
(setq visible-bell t)
;; disable beep
(setq ring-bell-function '(lambda ()))
;; visible bell on mode line
(ensure-package 'mode-line-bell)
(use-package mode-line-bell
  :hook
  (after-init . mode-line-bell-mode))


;; text-mode as default mode
(customize-set-variable 'major-mode 'text-mode)


;; backspace for delete and delete selected region when continue
;; type-in
(delete-selection-mode t)


;; always use y/n
(setq use-short-answers t)


;; tramp
(customize-set-variable 'tramp-default-method "ssh")


;; scroll
(setq scroll-step 1
      scroll-margin 3
      scroll-conservatively 100)


;; right click for context menu
(context-menu-mode 1)


;; Update buffer whenever file changes
;; Also revert dired buffer.
(add-hook 'after-init-hook 'global-auto-revert-mode)
(setq auto-revert-interval 3
      auto-revert-avoid-polling t
      auto-revert-verbose nil
      auto-revert-remote-files t
      auto-revert-check-vc-info t
      global-auto-revert-non-file-buffers t)


;; setup ls for dired on different system
(when (memq system-type '(darwin berkeley-unix))
  (customize-set-variable 'dired-use-ls-dired nil)
  (customize-set-variable 'dired-listing-switches "-alh"))
(when (eq system-type 'gnu/linux)
  (customize-set-variable 'dired-listing-switches "-alFh"))

;; drag files from dired to other programs
(when (fboundp 'x-begin-drag)
  (customize-set-variable 'dired-mouse-drag-files t))


;; bookmarks
(if user-with-dropbox
    (customize-set-variable 'bookmark-default-file
                            "~/Dropbox/dropbox.bmk")
  (customize-set-variable 'bookmark-default-file
                       (concat user-emacs-directory "bookmarks")))
;; write bookmarks file on every change
(customize-set-variable 'bookmark-save-flag t)
;; jump to end of file, for capture files
(add-hook 'bookmark-after-jump-hook
          (lambda ()
            (when-let* ((file-name buffer-file-name)
                        (base-name (file-name-base file-name)))
              (when (string-prefix-p "capture" base-name)
                (goto-char (point-max))))))


;; trash bin for OS X
(if (eq system-type 'darwin)
    (setq delete-by-moving-to-trash t
          trash-directory "~/.Trash/emacs"))


;; always load the newest el/elc file
(setq load-prefer-newer t)


(when (boundp 'trusted-content)
  (customize-set-variable
   'trusted-content
   (list (file-name-as-directory
          (abbreviate-file-name (file-truename user-emacs-directory))))))


;; ibuffer
(ensure-package 'ibuffer-vc)
(require 'ibuffer-vc)
(global-set-key [remap list-buffers] #'ibuffer)
(add-hook 'ibuffer-hook (lambda ()
                          (ibuffer-auto-mode)

                          (ibuffer-vc-set-filter-groups-by-vc-root)
                          (unless (eq ibuffer-sorting-mode 'filename/process)
                            (ibuffer-do-sort-by-filename/process))))
;; (setq ibuffer-show-empty-filter-groups nil)
(with-eval-after-load 'ibuffer
  ;; Use human readable Size column instead of original one
  (define-ibuffer-column size-h
    (:name "Size" :inline t)
    (file-size-human-readable (buffer-size))))
(setq ibuffer-formats
      '((mark modified read-only vc-status-mini " "
              (name 22 22 :left :elide)
              " "
              (size-h 9 -1 :right)
              " "
              (mode 12 12 :left :elide)
              " "
              vc-relative-file)
        (mark modified read-only vc-status-mini " "
              (name 22 22 :left :elide)
              " "
              (size-h 9 -1 :right)
              " "
              (mode 14 14 :left :elide)
              " "
              (vc-status 12 12 :left)
              " "
              vc-relative-file)))


;; savehist
(setq savehist-file (concat user-emacs-directory "savehist"))
(savehist-mode t)
(setq history-length t)
(setq history-delete-duplicates t)
(setq savehist-save-minibuffer-history t)
(setq savehist-additional-variables
      '(kill-ring
        search-ring
        regexp-search-ring
        extended-command-history))


;; minibuffer 继承调用处 buffer 的输入法（输入法无关；各 IME 的
;; “minibuffer 默认英文” 在各自 init-rime/init-pyim 里设置）。
(add-hook 'minibuffer-setup-hook
          (lambda ()
            (when-let* ((win (minibuffer-selected-window))
                        (im (buffer-local-value 'current-input-method
                                                (window-buffer win))))
              (activate-input-method im))))


;; save cursor location
(save-place-mode t)
;; don't stat files on external disks (mostly for HDD)
(when (eq system-type 'darwin)
  (with-eval-after-load 'saveplace
    (setq save-place-skip-check-regexp
          (concat save-place-skip-check-regexp "\\|\\`/Volumes/"))))


;; recentf
(add-hook 'after-init-hook 'recentf-mode)
(setq-default
 recentf-max-saved-items 300
 recentf-auto-cleanup 'never
 recentf-exclude `(,(expand-file-name package-user-dir)
                   "^/tmp/"
                   "/ssh:"
                   "/su\\(do\\)?:"
                   "/TAGS\\'"
                   "COMMIT_EDITMSG\\'"
                   ,(concat package-user-dir "/.*-autoloads\\.el\\'")))


;; semantic mode
;; (add-hook 'after-init-hook
;;           (lambda ()
;;             (dolist (x (default-value 'completion-at-point-functions))
;;               (when (string-prefix-p "semantic-" (symbol-name x))
;;                 (remove-hook 'completion-at-point-functions x)))))
;; (semantic-mode t)


;; better indicator for buffer with the same name
(require 'uniquify)
(setq uniquify-buffer-name-style 'reverse)
;; (setq uniquify-separator " • ")
(setq uniquify-after-kill-buffer-p t)
(setq uniquify-ignore-buffers-re "^\\*")


;; which-key mode, display keybinding helper automatically in
;; minibuffer.
(when (fboundp 'which-key-mode)
  ;; no mode line indicator
  (setq which-key-lighter "")
  ;; show "n/total keys" on mode line
  ;; (setq which-key-show-remaining-keys t)
  (add-hook 'after-init-hook 'which-key-mode))


;; eldoc
(diminish 'eldoc-mode)
(when (boundp 'eldoc-help-at-pt)
  (customize-set-variable 'eldoc-help-at-pt t))


;; abbrev
(diminish 'abbrev-mode)


;; outline, turned on by some major modes, e.g. markdown-ts-mode
(with-eval-after-load 'outline
  (diminish 'outline-minor-mode))


;; imenu
(customize-set-variable 'imenu-auto-rescan t)


;; follow symlinks to version controlled files instead of asking
(customize-set-variable 'vc-follow-symlinks t)


;; show the current directory when prompting for a shell command
(setq shell-command-prompt-show-cwd t)


;; scroll compilation output, but stop at the first error
(setq compilation-scroll-output 'first-error)


(define-key global-map (kbd "<f5>") 'goto-line)
(define-key global-map (kbd "<f6>") 'display-line-numbers-mode)
(define-key global-map (kbd "<f8>") 'rename-buffer)
(define-key global-map (kbd "<f12>") 'bookmark-bmenu-list)
(define-key global-map (kbd "C-x M-c") 'save-buffers-kill-emacs)


;; tab indent first and then for completion
(setq tab-always-indent 'complete)


;; Orderless may needed by consult and corfu. Leave the config here to
;; reduce duplicate.
(ensure-package 'orderless)
(use-package orderless
  :init
  (setq completion-styles '(orderless basic)
        completion-category-overrides '((eglot (styles . (orderless basic)))
                                        (file (styles basic partial-completion))))
  (setq completion-cycle-threshold 4)
  ;; Emacs 31+: keep partial-completion's substring-like behavior for files.
  (when (boundp 'completion-pcm-leading-wildcard)
    (setq completion-pcm-leading-wildcard t)))


(provide 'init-common)
;;; init-common.el ends here
