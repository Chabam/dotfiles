;; -*- lexical-binding: t; -*-

(defun chbm/silent-truncate-lines ()
  (setq truncate-lines t))

(use-package minibuffer
  :ensure nil
  :bind (:map minibuffer-visible-completions-up-down-map
		  ("C-n" . minibuffer-next-completion)
		  ("C-p" . minibuffer-previous-completion)
          :map completion-in-region-mode
          ("M-i" . minibuffer-choose-completion)
          ("M-n" . minibuffer-next-completion)
          ("M-p" . minibuffer-previous-completion))
  :hook ((minibuffer-setup . cursor-intangible-mode)
         (completion-list-mode . chbm/silent-truncate-lines)
		 (minibuffer-setup . chbm/silent-truncate-lines))
  :config
  (setq completions-detailed t)
  (setq tab-always-indent 'complete)
  (setq completion-auto-help t)
  (setq completion-auto-select t)
  (setq completion-eager-update t)
  (setq completion-eager-display t)
  (setq minibuffer-visible-completions 'up-down)
  (setq completion-ignore-case t)
  (setq completion-show-help nil)
  (setq completions-format 'one-column)
  (setq completions-max-height 12)
  (setq completions-sort 'historical)
  (setq enable-recursive-minibuffers t)
  (setq read-buffer-completion-ignore-case t)
  (setq read-file-name-completion-ignore-case t)
  (setq read-minibuffer-restore-windows nil)
  (setq minibuffer-prompt-properties
   '(read-only t intangible t cursor-intangible t face minibuffer-prompt))
  (setq minibuffer-depth-indicate-mode t)
  (setq minibuffer-electric-default-mode t)
  (setq completion-styles '(basic substring partial-completion))
  (setq completion-category-defaults nil)
  (setq completion-category-overrides '((file (styles . (basic partial-completion)))
                                        (buffer (styles . (substring)))
                                        (unicode (styles . (basic substring)))
                                        (project-file (styles . (substring partial-completion))))))

(use-package marginalia
  :ensure t
  :hook (after-init . marginalia-mode))

(use-package orderless
  :ensure t
  :config
  (add-to-list 'completion-styles 'orderless)

  (let ((excluded-cat '(unicode)))
  (mapc (lambda (cat)
          (let ((completions-cat (assq 'styles (cdr cat))))
            (unless (or (member (car cat) excluded-cat)
                         (member 'orderless (cdr completions-cat)))
              (setcdr completions-cat (append (cdr completions-cat) '(orderless))))))
        completion-category-overrides))
  (setq orderless-matching-styles '(orderless-literal orderless-regexp)))

(defun chbm/add-cape-funcs (funcs)
  (if-let* ((funcs (reverse funcs))
            (tail (member (cape-capf-trigger #'tempel-complete ?~)
                          completion-at-point-functions)))
      (progn
        (dolist (fn funcs)
          (setcdr tail (cons fn (cdr tail)))))
    (dolist (fn funcs)
      (add-hook 'completion-at-point-functions
                fn
                nil
                'local))))

(use-package cape
  :ensure t
  :hook ((prog-mode . (lambda () (chbm/add-cape-funcs
                                  '(cape-keyword
                                    cape-file
                                    cape-dabbrev))))
         (text-mode . (lambda () (chbm/add-cape-funcs
                                  '(cape-file
                                    cape-dabbrev))))))

(use-package vertico
  :ensure t
  :config
  (setq vertico-count 10))

(use-package corfu
  :ensure t
  :bind (:map corfu-map
          ("RET" . nil))
  :config
  (setq corfu-cycle t)
  (setq corfu-popupinfo-delay 0.5)
  (setq tab-always-indent 'complete))

(defun chbm/completion-preview-only-local-mode ()
  (if (file-remote-p default-directory)
      (completion-preview-mode -1)
    (completion-preview-mode 1)))

(use-package completion-preview
  :hook ((prog-mode . completion-preview-mode))
  :bind (:map completion-preview-active-mode-map
              ("M-i" . completion-preview-insert-word)
              ("M-n" . completion-preview-next-candidate)
              ("M-p" . completion-preview-prev-candidate)
              ("M-<return>" . completion-preview-insert)
              ("<tab>" . completion-preview-complete))
  :config
  (setq completion-preview-ignore-case t)
  (setq completion-preview-idle-delay 0.2))

(defun chbm/setup-tempel-capf (&rest _)
  (setq-local corfu-auto-trigger "~")
  (add-hook 'completion-at-point-functions
            (cape-capf-trigger #'tempel-complete ?~)
            nil
            'local))

(use-package tempel
  :ensure t
  :bind ((:map tempel-map
               ("<tab>" . tempel-next)
               ("<backtab>" . tempel-previous)))
  :hook ((eglot-managed-mode . chbm/setup-tempel-capf)
         (prog-mode . chbm/setup-tempel-capf)
         (org-mode . chbm/setup-tempel-capf))
  :config
  (setq tempel-path (expand-file-name "templates" user-emacs-directory)))

(defcustom chbm/modern-completion t
  "Whether or not to use the \"modern\" Emacs completion stack (`vertico',
`corfu', etc)"
  :type 'boolean)

(when chbm/modern-completion
  (add-hook 'after-init-hook #'global-corfu-mode)
  (add-hook 'after-init-hook #'corfu-popupinfo-mode)
  (add-hook 'after-init-hook #'vertico-mode))

(provide 'chbm-completion)
