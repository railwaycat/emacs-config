;;; init-editor.el --- editor features setup -*- lexical-binding: t -*-

;;; Commentary:

;; Commands:
;;   ffap-vlf  open the file name at point with VLF
;;
;; Key bindings:
;;   M-/                  hippie-expand (remaps `dabbrev-expand')
;;   M-c                  capitalize-dwim
;;   C-<return>           open a new line below and move to it,
;;                        indented outside org-mode
;;   C-c ;                flyspell-correct-wrapper (flyspell-mode)
;;   C-c h                symbol-overlay-put
;;   <f4>                 symbol-overlay-jump-next
;;   C-c d                look up the word at point, macOS dictionary
;;                        or Bing elsewhere
;;   M-g d                dogears-go
;;   M-g M-b / M-g M-f    dogears-back / dogears-forward
;;   M-g M-d / M-g M-D    dogears-list / dogears-sidebar
;;
;; Tab bar:
;;   C-c w    tab-switch, a new name creates a tab with that name
;;   C-c W    tab-bar-close-tab-by-name
;;   C-x t v  tab-recent
;;   C-x t b  switch-to-buffer-other-tab (consult-buffer-other-tab
;;            with init-consult)
;;   C-x t l  tab-list, `q' closes its temporary tab and returns

;;; Code:


(setq-default fill-column 70)


;; column number on mode-bar
(column-number-mode t)

;; squeeze mode line whitespace only when it does not fit the window
(setq mode-line-compact 'long)


;; line spacing, only for GUI. Value aligns with macOS Terminal
;; setting.
;; For >=31, use a cons cell for spacing above and below.
(when window-system
  (if (version<= "31.0.50" emacs-version)
      (setq-default line-spacing '(0.2 . 0.2))
    (setq default-text-properties '(line-spacing 0.3
                                    line-height 1.3))))

;; set "large file" size to 100MB
(setq large-file-warning-threshold 100000000)

(global-so-long-mode 1)

(ensure-package 'vlf)
(use-package vlf
  :config
  (defun ffap-vlf ()
    "Find file at point with VLF."
    (interactive)
    (let ((file (ffap-file-at-point)))
      (unless (file-exists-p file)
        (error "File does not exist: %s" file))
      (vlf file))))


;; indent settings
(setq-default indent-tabs-mode nil)
(setq-default electric-indent-inhibit nil)
(electric-indent-mode t)
(setq backward-delete-char-untabify-method 'hungry)


;; tab width
(setq-default tab-width 2
              perl-indent-level 2
              sh-basic-offset 2
              c-basic-offset 2
              js-indent-level 2)
(with-eval-after-load 'python
  (setq-default python-indent-offset 2))
(with-eval-after-load 'nxml-mode
  (setq nxml-child-indent 2
        nxml-attribute-indent 2))
;; Example `.dir-locals.el':
;; ((nil . ((tab-width . 4)))
;;  (python-mode . ((python-indent-offset . 4))))


;; paren highlight style
(use-package paren
  :custom
  (show-paren-style 'parenthesis)
  :hook
  (after-init . show-paren-mode)
  :config
  (setq show-paren-when-point-inside-paren t
        show-paren-when-point-in-periphery t))


;; show trailing space
;; not globally enabled, turn to hook by mode
;; see misc.el
;; (setq-default show-trailing-whitespace nil)


;; auto pair by electric mode
(require 'elec-pair)
;; 不自动补全弯引号（包括中文和英文）
(customize-set-variable
 'electric-pair-pairs '((?\" . ?\")
                        (?\{ . ?\})
                        (?\「 . ?\」)
                        (?\『 . ?\』)))
(customize-set-variable
 'electric-pair-text-pairs '((?\" . ?\")))
(electric-pair-mode 1)


;; line number
(setq-default display-line-numbers-width 3)
(add-hook 'prog-mode-hook 'display-line-numbers-mode)


(ensure-package 'unfill)
(require 'unfill)


(add-hook 'after-init-hook 'global-subword-mode)
(with-eval-after-load 'subword
  (diminish 'subword-mode))


;; spell
(cond
 ((executable-find "aspell")
  (setq ispell-program-name "aspell")
  (setq ispell-extra-args '("--sug-mode=ultra" "--lang=en_US")))
 ((executable-find "hunspell")
  (setq ispell-program-name "hunspell")
  (setq ispell-extra-args '("-d en_US"))))
(with-eval-after-load 'flyspell
  (diminish 'flyspell-mode))

(ensure-package 'flyspell-correct)
(use-package flyspell-correct
  :after flyspell
  :bind
  (:map flyspell-mode-map
        ("C-c ;" . flyspell-correct-wrapper)))


(define-key global-map [remap dabbrev-expand] #'hippie-expand)
(setq-default hippie-expand-try-functions-list
              '(try-expand-all-abbrevs
                try-complete-file-name-partially
                try-complete-file-name
                try-expand-dabbrev
                try-expand-dabbrev-from-kill
                try-expand-dabbrev-all-buffers
                try-expand-list
                try-expand-line
                try-complete-lisp-symbol-partially
                try-complete-lisp-symbol))
(setq-default dabbrev-friend-buffer-function
              (lambda (other-buffer)
                (< (buffer-size other-buffer) (* 1 1024 1024))))


(ensure-package 'symbol-overlay)
(use-package symbol-overlay
  :hook
  (text-mode . symbol-overlay-mode)
  :diminish
  :bind
  ("C-c h" . symbol-overlay-put)
  ([f4] . symbol-overlay-jump-next))


;; whole-line-or-region: when there is no active region, make common region
;; commands act on the current line. This remaps `comment-dwim`, so `M-;`
;; keeps its usual behavior but comments/uncomments the current line when
;; no region is active. It also remaps kill/copy/delete region commands.
(ensure-package 'whole-line-or-region)
(use-package whole-line-or-region
  :diminish whole-line-or-region-local-mode
  :hook
  (after-init . whole-line-or-region-global-mode))


(ensure-package 'separedit)
(require 'separedit)


(define-key global-map (kbd "M-c") #'capitalize-dwim)


(define-key global-map (kbd "C-<return>")
            (lambda (arg)
              "Move to the end of line, open ARG lines below, and move to the
first newly opened line."
              (interactive "p")
              (end-of-line)
              (open-line arg)
              (forward-line 1)
              (if (not (memq major-mode
                             '(org-mode)))
                  (indent-according-to-mode)
                (beginning-of-line))))


(setq kill-ring-max 1000)


;; Tab bar, default prefix: C-x t.
(customize-set-variable 'tab-bar-show nil)
(setq tab-bar-new-tab-choice #'ibuffer)
(define-key global-map (kbd "C-c w") #'tab-switch)
(define-key global-map (kbd "C-c W") #'tab-bar-close-tab-by-name)
(define-key tab-prefix-map (kbd "v") #'tab-recent)
(define-key tab-prefix-map (kbd "b") #'switch-to-buffer-other-tab)
(define-key tab-prefix-map (kbd "l") #'tab-list)
;; display a Tm/n indicator on mode line
(defun my/mode-line-tab-position ()
  "Return the current tab position for the selected window."
  (when (mode-line-window-selected-p)
    (let ((tabs (tab-bar-tabs)))
      (when (> (length tabs) 1)
        (format " T%d/%d"
                (1+ (tab-bar--current-tab-index tabs))
                (length tabs))))))
(add-to-list 'global-mode-string '(:eval (my/mode-line-tab-position)) t)

(defun my/tab-switcher-quit ()
  "Close the temporary tab created by `tab-switcher'."
  (interactive)
  (quit-window t)
  (when (> (length (tab-bar-tabs)) 1)
    (let ((inhibit-message t)
          (tab-bar-close-tab-select 'recent)
          tab-bar-closed-tabs)
      (tab-bar-close-tab))))
(with-eval-after-load 'tab-bar
  (define-key tab-switcher-mode-map (kbd "q") #'my/tab-switcher-quit))


;; Dogears, cursor position management
(ensure-package 'dogears)
(use-package dogears
  :bind (:map global-map
              ("M-g d" . dogears-go)
              ("M-g M-b" . dogears-back)
              ("M-g M-f" . dogears-forward)
              ("M-g M-d" . dogears-list)
              ("M-g M-D" . dogears-sidebar))
  :init
  (dogears-mode t))


;; dictionary. system dictionary for macOS, Bing for others.
(if (eq system-type 'darwin)
    (progn
      (ensure-package 'osx-dictionary)
      (global-set-key (kbd "C-c d") 'osx-dictionary-search-word-at-point))
  (progn
    (ensure-package 'bing-dict)
    (global-set-key (kbd "C-c d") 'bing-dict-brief)))


;; no warning for narrowing
;; C-x n n : narrow down, region
;; C-x n d : narrow down, current defun
;; C-x n w : widen
(put 'narrow-to-region 'disabled nil)
(put 'narrow-to-defun 'disabled nil)


;; indent bar: visible indention guide
(ensure-package 'indent-bars)
(use-package indent-bars
  :hook
  ((prog-mode org-mode) . indent-bars-mode)
  :custom
  ;; candidates: │┃┋║
  (indent-bars-no-stipple-char ?┋))

(provide 'init-editor)
;;; init-editor.el ends here
