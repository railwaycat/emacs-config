;;; init-company.el --- company mode setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-corfu.  Candidates are sorted by
;; company-prescient.
;;
;; Key bindings:
;;   C-;        company-complete
;;   C-n / C-p  select next / previous candidate (popup)
;;   C-s        company-filter-candidates (popup)
;;   TAB        company-complete-common-or-cycle (popup)
;;   C-h        company-show-doc-buffer (popup)

;;; Code:


(ensure-package 'company)
(use-package company
  :diminish
  :hook
  (after-init . global-company-mode)
  :init
  (setq company-global-modes '(not eshell-mode shell-mode))
  :bind
  (("C-;" . company-complete)
   :map company-active-map
   ("C-n" . company-select-next)
   ("C-p" . company-select-previous)
   ("C-s" . company-filter-candidates)
   ("<tab>" . company-complete-common-or-cycle)
   ("TAB" . company-complete-common-or-cycle)
   ("C-h" . company-show-doc-buffer)
   :map company-search-map
   ("C-n" . company-select-next)
   ("C-p" . company-select-previous))
  :config
  ;; no completion for Chinese
  ;; (advice-add 'company-dabbrev--prefix :around
  ;;             (lambda (orig-fun)
  ;;               "取消中文补全"
  ;;               (let ((string (char-to-string (char-before (point)))))
  ;;                 (if (and (stringp "\\cc")
  ;;                          (stringp string)
  ;;                          (string-match-p "\\cc" string))
  ;;                     nil
  ;;                   (funcall orig-fun)))))
  ;; 只补全 ascii 字符
  ;; (push (apply-partially #'cl-remove-if
  ;;                        (lambda (c)
  ;;                          (or (string-match-p "[^\x00-\x7F]+" c)
  ;;                              (string-match-p "[0-9]+" c)
  ;;                              (if (derived-mode-p 'org-mode)
  ;;                                  (>= (length c) 15)))))
  ;;       company-transformers)
  (defun my/company-good-candidate-p (cand)
    "补全过滤规则：
1. 不补全带中文字符的
2. 不补全4位及以上的纯数字
3. 不补全长度大于30字符的"
    (let* ((s (if (symbolp cand) (symbol-name cand) cand))
           (len (length s)))
      (cond
       ((>= len 30) nil)
       ((string-match-p "\\cc" s) nil)
       ((and (>= len 4) (string-match-p "\\`[0-9]+\\'" s)) nil)
       (t t))))
  (push (apply-partially #'cl-remove-if-not #'my/company-good-candidate-p)
        company-transformers)
  (setq company-backends
        '((company-capf :with company-yasnippet)
          company-files
          company-dabbrev-code
          company-keywords
          company-dabbrev))
  :custom
  (company-idle-delay 0.2)
  ;; cancel selections by typing non-matching characters
  (company-require-match 'never)

  (company-dabbrev-other-buffers 'all)
  (company-dabbrev-code-everywhere t)
  (company-dabbrev-code-other-buffers 'all)
  (company-dabbrev-downcase nil)
  (company-dabbrev-ignore-case nil)

  (company-tooltip-align-annotations t)
  (company-minimum-prefix-length 2)
  (company-tooltip-idle-delay 0.5)
  (company-tooltip-minimum-width 30)
  (company-tooltip-maximum-width 80)
  (company-tooltip-limit 15)
  (company-selection-wrap-around t)
  (company-show-quick-access nil)

  (company-async-redisplay-delay 0.5)
  (company-async-wait 0.5))

(ensure-package 'company-prescient)
(use-package company-prescient
  :after company
  :config
  (company-prescient-mode 1)
  (prescient-persist-mode 1))


;; company for web-mode, not often used, comment for now.
;; (ensure-package 'company-web)
;; (use-package company-web
;;   :after (company web-mode)
;;   :config
;;   (add-hook 'web-mode-hook (lambda ()
;;                              (add-to-list 'company-backends 'company-web-html t))))


(provide 'init-company)
;;; init-company.el ends here
