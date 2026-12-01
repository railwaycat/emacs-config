;;; init-rime.el --- input method setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-pyim.
;;
;; Key bindings (rime-mode):
;;   C-c `  rime-send-menu-keybinding, sends C-` to librime to open
;;          the schema/options menu, which TUI cannot send directly
;;   M-j    rime-force-enable

;;; Code:


(ensure-package 'rime)
;; rime-show-candidate 的 posframe 方式需要
;; (ensure-package 'posframe)

;; A wrapper function to satisfy TUI
(defun rime-send-menu-keybinding ()
  "Send `C-`' to librime to open the Rime schema/options menu."
  (interactive)
  (rime-lib-process-key ?\` 4)          ; ?\` = grave, 4 = control mask (1<<2)
  (rime--redisplay)
  (rime--refresh-mode-state))

(use-package rime
  :defer t
  :bind
  (:map rime-mode-map
        ("C-c `" . 'rime-send-menu-keybinding)
        ("M-j" . 'rime-force-enable))
  :custom
  ;; macOS 用 Homebrew 的 librime；其他平台 nil：librime 在系统路径里。
  (rime-librime-root (when (eq system-type 'darwin)
                       "/opt/homebrew/opt/librime"))
  ;; 完整配置部署在 user dir（默认 ~/.emacs.d/rime/），share 指向同一目录：
  (rime-share-data-dir (locate-user-emacs-file "rime/"))
  (rime-title "[R]")
  (default-input-method "rime")
  (rime-show-candidate 'minibuffer)
  ;; (rime-show-candidate 'posframe)
  ;; 命中任一条则该次输入走英文（默认中文，M-j 可强制中文）。
  ;; 中英之间以空格为界：汉字+空格 → 英文，英文+空格 → 中文。
  ;; 依次：代码区 / 大写字母 / 行首标点(半角) / 字母(及其后数字标点)后 /
  ;; 汉字+空格后 / minibuffer。
  (rime-disable-predicates '(rime-predicate-prog-in-code-p
                             rime-predicate-current-uppercase-letter-p
                             rime-predicate-punctuation-line-begin-p
                             rime-predicate-after-alphabet-char-p
                             rime-predicate-space-after-cc-p
                             ;; minibuffer 默认英文（继承下 rime 仍可用，M-j 切中文）
                             (lambda () (minibufferp)))))

;; Trigger finalize to avoid librime crash
(add-hook 'kill-emacs-hook
          (lambda ()
            (when (and (bound-and-true-p rime--lib-loaded)
                       (fboundp 'rime-lib-finalize))
              (rime-lib-finalize))))


(provide 'init-rime)
;;; init-rime.el ends here
