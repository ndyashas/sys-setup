;; Keep Customize writes out of this tracked init.el
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

;; Package management (MELPA)
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(when (< emacs-major-version 27)
  (package-initialize))

;; Basic UX
(setq inhibit-startup-screen t)
(setq scroll-conservatively 100)

;; Keep backup (~) files out of working directories
(let ((backup-dir (expand-file-name "~/.emacs.extra/backup/")))
  (make-directory backup-dir t)
  (add-to-list 'backup-directory-alist (cons "." backup-dir)))

;; Line numbers (modern built-in replacement for linum-mode)
(when (fboundp 'global-display-line-numbers-mode)
  (global-display-line-numbers-mode 1))

;; Window resizing
(global-set-key (kbd "S-C-<down>") 'shrink-window)
(global-set-key (kbd "S-C-<up>") 'enlarge-window)
(global-set-key (kbd "S-C-<left>") 'shrink-window-horizontally)
(global-set-key (kbd "S-C-<right>") 'enlarge-window-horizontally)

;; Easy switching between visible windows
(global-set-key (kbd "C-x <up>") 'windmove-up)
(global-set-key (kbd "C-x <down>") 'windmove-down)
(global-set-key (kbd "C-x <left>") 'windmove-left)
(global-set-key (kbd "C-x <right>") 'windmove-right)
