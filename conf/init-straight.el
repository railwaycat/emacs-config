;;; init-straight.el --- setup straight for package manage -*- lexical-binding: t -*-

;;; Commentary:

;; Package management based on straight.  Mutually exclusive with
;; init-elpa; both provide the same interface:
;;
;;   ensure-package        install a package by name, or from a
;;                         `(name :url ... [:branch ...])' recipe
;;   upgrade-all-packages  upgrade all installed packages
;;                         (`straight-pull-all')

;;; Code:


(setq package-enable-at-startup nil)


(setq straight-build-dir (format "build-%s" emacs-version))

;; Straight needs texinfo to build info files, however latest macOS no longer
;; include texinfo. Texinfo installed by Homebrew is "keg-only" and will not in
;; PATH. On macOS I will use this command to bootstrap and upgrade packages for
;; Straight.

;; PATH="$(brew --prefix)/opt/texinfo/bin:$PATH" emacs --batch -l ~/.emacs.d/init.el --eval '(straight-pull-all)'

;; The following two lines add path for texinfo, I feel it may not that
;; necessary.
;; (add-to-list 'exec-path "/opt/homebrew/opt/texinfo/bin")
;; (setenv "PATH" (concat "/opt/homebrew/opt/texinfo/bin:" (getenv "PATH")))

(setq straight-repository-branch "develop")
(setq straight-vc-git-default-clone-depth 1)
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))


;; Recipe overrides: prefer real upstreams over emacs-straight/* mirrors
(setq straight-recipe-overrides
      '((nil . ((xr :type git :host github :repo "mattiase/xr")))))


(defun ensure-package (package)
  "Ensure PACKAGE is installed.
PACKAGE can be a symbol or a recipe (name :url URL [:branch BRANCH])."
  (if (listp package)
      (let* ((name (car package))
             (url (plist-get (cdr package) :url))
             (branch (plist-get (cdr package) :branch)))
        (straight-use-package
         `(,name :type git :host nil :repo ,url ,@(when branch `(:branch ,branch)))))
    (straight-use-package package)))

(defun upgrade-all-packages ()
  "Upgrade all installed packages.
This is the Straight version for the unified interface."
  (interactive)
  (straight-pull-all))


;; use-package
(setq use-package-enable-imenu-support t)
;; packages are installed by `ensure-package', not use-package
(setq straight-use-package-by-default nil)


(ensure-package 'diminish)
(require 'diminish)


(provide 'init-straight)
;;; init-straight.el ends here
