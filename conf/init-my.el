;;; init-my.el --- my functions -*- lexical-binding: t -*-

;;; Commentary:

;; Commands:
;;   my/insert-time               insert the time, full date-time
;;                                with a prefix
;;   my/eshell-here               open eshell below for the current
;;                                directory, reusing a session
;;   my/shell-here                same for shell
;;   my/bookmark-reload           reload `bookmark-default-file'
;;   my/split-window-other        delete other windows, split and
;;                                move over; side by side, C-u for
;;                                stacked
;;   my/split-window-for-writing  delete other windows; at 160
;;                                columns split side by side, 90
;;                                columns on the left, a recent
;;                                buffer on the right
;;
;; Key bindings:
;;   M-] / M-[  my/textmate-shift-right / left, by `tab-width'
;;              (M-】/M-【 work too; C-M-] shifts left in terminals)
;;   C-a        my/smarter-move-beginning-of-line, toggles between
;;              indentation and line start
;;   C-c t      my/split-window-other
;;   C-c T      my/split-window-for-writing

;;; Code:

;;;###autoload
(defun my/insert-time (&optional prefix)
  "Insert current time, or full date-time when PREFIX is non-nil."
  (interactive "P")
  (insert (format-time-string
           (if prefix "%Y-%m-%d %H:%M:%S" "[%H:%M:%S]"))))
;; (define-key global-map (kbd "C-c t t") 'my/insert-time)


;;;###autoload
(defun my/textmate-shift-right (&optional arg)
  "Shift the line or region ARG places to the right.
A place is considered `tab-width' character columns."
  (interactive "p")
  (let ((deactivate-mark nil)
        (beg (or (and (use-region-p) (region-beginning))
                 (line-beginning-position)))
        (end (or (and (use-region-p) (region-end)) (line-end-position))))
    (indent-rigidly beg end (* (or arg 1) tab-width))))
(define-key global-map (kbd "M-]") 'my/textmate-shift-right)
(define-key global-map (kbd "M-】") 'my/textmate-shift-right)


;;;###autoload
(defun my/textmate-shift-left (&optional arg)
  "Shift the line or region ARG places to the left.
A place is considered `tab-width' character columns."
  (interactive "p")
  (my/textmate-shift-right (* -1 (or arg 1))))
(if window-system
    (progn
      (define-key global-map (kbd "M-[") 'my/textmate-shift-left)
      (define-key global-map (kbd "M-【") 'my/textmate-shift-left))
  (progn
    (define-key global-map (kbd "C-M-]") 'my/textmate-shift-left)
    (define-key global-map (kbd "C-M-】") 'my/textmate-shift-left))
  )


;;;###autoload
(defun my/smarter-move-beginning-of-line (arg)
  "Move point back to indentation of beginning of line.

Move point to the first non-whitespace character on this line.
If point is already there, move to the beginning of the line.
Effectively toggle between the first non-whitespace character and
the beginning of the line.

If ARG is not nil or 1, move forward ARG - 1 lines first.  If
point reaches the beginning or end of the buffer, stop there."
  (interactive "^p")
  (setq arg (or arg 1))

  ;; Move lines first
  (when (/= arg 1)
    (let ((line-move-visual nil))
      (forward-line (1- arg))))

  (let ((orig-point (point)))
    (back-to-indentation)
    (when (= orig-point (point))
      (move-beginning-of-line 1))))
;; remap C-a to `smarter-move-beginning-of-line'
(define-key global-map [remap move-beginning-of-line]
  'my/smarter-move-beginning-of-line)


(defun my/shell-here--open (label create-fn)
  (let* ((parent (if (buffer-file-name)
                     (file-name-directory (buffer-file-name))
                   default-directory))
         (height (/ (window-total-height) 2))
         (components (split-string (directory-file-name
                                    (abbreviate-file-name parent)) "/" t))
         (last (car (last components)))
         (prefix-parts (butlast components))
         (prefix (when prefix-parts
                   (mapconcat (lambda (s) (substring s 0 1))
                              prefix-parts "/")))
         (name (if prefix (concat prefix "/" last) last))
         (buffer-name (concat "*" label ": " name "*"))
         (existing (get-buffer buffer-name))
         (existing-dir (when existing
                         (buffer-local-value 'default-directory existing))))
    (when (and existing existing-dir (not (file-equal-p parent existing-dir)))
      (setq buffer-name (generate-new-buffer-name buffer-name))
      (setq existing nil))
    (split-window-vertically (- height))
    (other-window 1)
    (if existing
        (switch-to-buffer existing)
      (let ((default-directory parent))
        (funcall create-fn buffer-name)))))

;;;###autoload
(defun my/eshell-here ()
  "Open an eshell in the directory associated with the current buffer."
  (interactive)
  (my/shell-here--open
   "eshell"
   (lambda (buffer-name)
     (eshell "new")
     (rename-buffer buffer-name))))
;; (define-key global-map (kbd "C-!") 'my/eshell-here)

;;;###autoload
(defun my/shell-here ()
  "Open a shell in the directory associated with the current buffer."
  (interactive)
  (my/shell-here--open
   "shell"
   (lambda (buffer-name)
     (shell buffer-name))))
;; (define-key global-map (kbd "C-!") 'my/shell-here)


;; reload bookmarks from default file
(defun my/bookmark-reload ()
  "Reload bookmarks from `bookmark-default-file'."
  (interactive)
  (bookmark-load bookmark-default-file t t))


;;;###autoload
(defun my/split-window-other (prefix)
  "Split the window.
If called with a prefix argument (C-u), split the window vertically.
If called without a prefix argument, split the window horizontally.
In either case, if the current window is not the only window, delete other windows first."
  (interactive "P")
  (when (not (one-window-p))
    (delete-other-windows))
  (if prefix
      (split-window-below)
    (split-window-right))
  (other-window 1))
(define-key global-map (kbd "C-c t") 'my/split-window-other)


;;;###autoload
(defun my/split-window-for-writing ()
  "Prepare a writing layout for the current buffer.
If the window is wide enough, split right and keep the current
buffer on the left at 100 columns; show the previous buffer on
the right."
  (interactive)
  (delete-other-windows)
  (when (>= (window-total-width) 160)
    (let ((right-window (split-window-right 90)))
      (set-window-buffer right-window (other-buffer (current-buffer) t)))))
(define-key global-map (kbd "C-c T") 'my/split-window-for-writing)


(provide 'init-my)
;;; init-my.el ends here
