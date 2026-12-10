;;; hooks.el --- Global hooks & mode associations -*- lexical-binding: t; -*-

;; General hooks and mode associations
(add-hook 'after-init-hook (lambda () (advice-add 'yes-or-no-p :override #'y-or-n-p)))

;; On save hook for many modes
(dolist (mode '(c-mode c++-mode go-mode rust-mode python-mode simpc-mode
                      markdown-mode text-mode emacs-lisp-mode jenkinsfile-mode
                      dockerfile-mode makefile-mode rpm-spec-mode ardo-mode))
  (add-hook (intern (format "%s-hook" mode)) #'lr/on_save))

;; Minibuffer setup
(add-hook 'minibuffer-setup-hook #'lr/compile-minibuffer-setup)
(add-hook 'minibuffer-setup-hook #'lr/minibuffer-history-keys)

;; better modes
(add-to-list 'auto-mode-alist '("\\(?:[Mm]akefile\\|\\.mk\\)\\'" . makefile-mode))
(add-to-list 'auto-mode-alist '("\\(?:[Mm]akefile\\|makefile\\..+\\)\\'" . makefile-mode))
(add-to-list 'auto-mode-alist '("\\.log\\'" . syslog-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.ts\\'"  . web-mode))
(add-to-list 'auto-mode-alist '("\\.js\\'"  . web-mode))
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.zsh.*?\\'" . sh-mode))

;; No line numbers or whitespace in dired
(add-hook 'dired-mode-hook (lambda () (display-line-numbers-mode -1)))
(add-hook 'dired-mode-hook (lambda () (whitespace-mode -1)))

;; C Comments
(add-hook 'c-mode-common-hook (lambda () (setq-local comment-start "// ") (setq-local comment-end "")))
(add-hook 'c-ts-mode-hook     (lambda () (setq-local comment-start "// ") (setq-local comment-end "")))

;; Enable visual-line-mode in text buffers by default
(add-hook 'text-mode-hook #'visual-line-mode)

;; Optional: also for programming buffers if you like
(add-hook 'prog-mode-hook #'visual-line-mode)

(setq-default truncate-lines nil)

(provide 'hooks)
;;; hooks.el ends here
