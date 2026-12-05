;;; init-pyim.el --- input method setup -*- lexical-binding: t -*-

;;; Commentary:

;; 与 init-rime 互斥。默认全拼（清华词库），也装了五笔86词库。
;;
;; 按键绑定：
;;   M-j  pyim-convert-string-at-point，把光标前的拼音转成中文

;;; Code:


;; setup for pyim
(ensure-package 'pyim)
;; pyim-page-tooltip 的 posframe 方式需要
;; (ensure-package 'posframe)

(defun my/pyim-probe-space-delimited-english ()
  "中英之间以空格为界的探针，对应 init-rime 的两条 predicate：
光标前是字母（及其后的数字、ascii 标点）→ 英文，
即 `rime-predicate-after-alphabet-char-p'；
汉字 + 空格后 → 英文，即 `rime-predicate-space-after-cc-p'。
已有拼音输入时返回 nil，不打断当前输入。

用于 `pyim-english-input-switch-functions'。"
  (and (string-empty-p (pyim-process-get-entered 'point-before))
       (> (point) (save-excursion (back-to-indentation) (point)))
       (let ((string (buffer-substring (point) (max (line-beginning-position)
                                                    (- (point) 80)))))
         (or (string-match-p "[a-zA-Z][0-9\x21-\x2f\x3a-\x40\x5b-\x60\x7b-\x7f]*$"
                             string)
             (string-match-p "\\cc +$" string)))))

(use-package pyim
  :defer
  :bind
  ;; ([remap forward-word] . pyim-forward-word)
  ;; ([remap backward-word] . pyim-backward-word)
  ("M-j" . pyim-convert-string-at-point)
  :custom
  (default-input-method "pyim")
  :config
  ;; 候选显示方式，保留一行生效：
  ;; minibuffer           echo area，易被其他消息覆盖
  ;; (posframe minibuffer) childframe；TUI 下 Emacs 31+ 也是 childframe，
  ;;                       更早版本退回 minibuffer
  (setq pyim-page-tooltip 'minibuffer)
  ;; (setq pyim-page-tooltip '(posframe minibuffer))
  (setq pyim-page-length 9)
  ;; 探针：对应 init-rime.el 的规则，命中任一条则走英文（M-j 转中文）。
  ;; 中英之间以空格为界：汉字+空格 → 英文，英文+空格 → 中文。
  ;; 依次：代码区(注释/字符串中文) / 字母(及其后数字标点)后、汉字+空格后 /
  ;; minibuffer。大写字母不在全拼的 first-chars 里，本来就直接上屏。
  (setq-default pyim-english-input-switch-functions
                '(pyim-probe-program-mode
                  my/pyim-probe-space-delimited-english
                  (lambda () (minibufferp))))
  ;; 标点宽度是独立变量：行首标点半角；半角标点后继续半角。
  (setq-default pyim-punctuation-half-width-functions
                '(pyim-probe-punctuation-line-beginning
                  pyim-probe-punctuation-after-punctuation))
  ;; 这些符号不在下方的转换表里，紧跟它们的标点也用半角。
  (setq-default pyim-punctuation-escape-list
                (cl-union (string-to-list "/-+*=&#%@~`")
                          (default-value 'pyim-punctuation-escape-list)))
  ;; 标点表定制
  (setq pyim-punctuation-dict
        '(("'" "‘" "’")
          ("\"" "“" "”")
          ("," "，")
          ("." "。")
          ("?" "？")
          ("!" "！")
          (";" "；")
          (":" "：")
          ("<" "《")
          (">" "》")
          ("(" "（")
          (")" "）")
          ("[" "「")
          ("]" "」")
          ("{" "『")
          ("}" "』")
          ("\\" "、")
          ("|" "·")
          ("$" "￥")
          ("^" "……")
          ("_" "——")))

  ;; 仓颉设置
  ;; (use-package pyim-cangjiedict
  ;;   :config
  ;;   (pyim-cangjie5dict-enable))
  ;; (setq pyim-default-scheme 'cangjie)

  ;; 五笔设置
  (ensure-package 'pyim-wbdict)
  (require 'pyim-wbdict)
  (with-eval-after-load 'pyim-wbdict
    (pyim-wbdict-v86-single-enable))
  ;; (setq pyim-default-scheme 'wubi)

  ;; 拼音设置
  (require 'pyim-tsinghua-dict)
  (with-eval-after-load 'pyim-tsinghua-dict
    (pyim-tsinghua-dict-enable))
  (setq pyim-default-scheme 'quanpin)
  )


(provide 'init-pyim)
;;; init-pyim.el ends here
