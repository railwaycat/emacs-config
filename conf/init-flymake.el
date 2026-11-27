;;; init-flymake.el --- Flymake diagnostics setup -*- lexical-binding: t -*-

;;; Commentary:

;; Mutually exclusive with init-flycheck.
;;
;; Key bindings:
;;   M-n / M-p  flymake-goto-next-error / flymake-goto-prev-error

;;; Code:


(add-hook 'text-mode-hook #'flymake-mode)
(add-hook 'prog-mode-hook #'flymake-mode)

;; shorten "Flymake" on mode line
(setq flymake-mode-line-lighter "F")

(with-eval-after-load 'flymake
  (define-key flymake-mode-map (kbd "M-n") #'flymake-goto-next-error)
  (define-key flymake-mode-map (kbd "M-p") #'flymake-goto-prev-error))


(provide 'init-flymake)
;;; init-flymake.el ends here
