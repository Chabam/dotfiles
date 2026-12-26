;; -*- lexical-binding: t; -*-
;; no startup screen

(setq inhibit-startup-screen t)

(setq initial-scratch-message nil)

(setq mouse-yank-at-point t)
(setq mouse-drag-copy-region t)

;; No bells
(setq visible-bell nil)
(setq ring-bell-function #'ignore)

;; Be concise
(setq use-short-answers t)

;; No limit for printing lisp values
(setq eval-expression-print-length nil
      eval-expression-print-level nil)

(setq read-process-output-max (* 4 1024 1024))

;; I know how to work an Emacs client, thanks
(setq server-client-instructions nil)

;; custom.el
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(if (file-exists-p custom-file)
    (load-file custom-file)
  (write-region "" nil custom-file))

(use-package no-littering
  :demand t
  :ensure t
  :config
  (no-littering-theme-backups)
  (let ((dir (no-littering-expand-var-file-name "lock-files/")))
    (make-directory dir t)
    (setq lock-file-name-transforms `((".*" ,dir t)))))

(use-package dired
  :ensure nil
  :commands (dired dired-jump)
  :hook (dired-mode . auto-revert-mode)
  :config
  (setq dired-listing-switches "-aBhlv  --group-directories-first")
  (setq dired-dwim-target t)
  (setq dired-vc-rename-file t)
  (setq dired-vc-rename-file t)
  (setq delete-by-moving-to-trash t)
  (setq wdired-allow-to-change-permissions t)

  (when chbm/emacs-containerized
    (define-key dired-mode-map (kbd "E") #'chbm/dired-do-open-containerized)))

(use-package compat
  :ensure t)

(use-package browse-url
  :if chbm/emacs-containerized
  :config
  (setq browse-url-browser-function
        (lambda (url &optional _)
          (start-process "browse-url-browser" nil "flatpak-xdg-open" url))))

;; Disabling for now
;; (use-package chbm-toolbox-integration
;;   :hook (after-init . chbm/toolbox-integration-mode))

;; https://coredumped.dev/2025/06/18/making-tramp-go-brrrr./
(setq remote-file-name-inhibit-locks t)
(setq tramp-use-scp-direct-remote-copying t)
(setq remote-file-name-inhibit-auto-save-visited t)
(setq tramp-copy-size-limit (* 1024 1024)) ;; 1mb
(setq remote-file-name-inhibit-cache 50)
(setq remote-file-name-inhibit-locks t)
(setq remote-file-name-inhibit-delete-by-moving-to-trash t)
(setq tramp-verbose 1)

(with-eval-after-load 'tramp
  (tramp-enable-toolbox-method)

  (add-to-list 'tramp-methods
               `("host"
                 (tramp-login-program "flatpak-spawn")
                 (tramp-login-args (("--host") ("--watch-bus") ("%l")))
                 (tramp-direct-async ("flatpak-spawn" "--host" "--watch-bus"
                                      ,tramp-default-remote-shell "-c"))
                 (tramp-remote-shell ,tramp-default-remote-shell)
                 (tramp-remote-shell-login ("-l"))
                 (tramp-remote-shell-args ("-i" "-c"))))

  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))

  (connection-local-set-profiles
   '(:application tramp :protocol "scp")
   'remote-direct-async-process))

  (with-eval-after-load 'compile
    (remove-hook 'compilation-mode-hook #'tramp-compile-disable-ssh-controlmaster-options))

(add-hook 'after-init-hook #'global-goto-address-mode)

(use-package gptel
  :ensure t
  :config
  (setq gptel-model 'qwen3.5:9B)
  (setq gptel-backend (gptel-make-ollama "Ollama"
                        :host "localhost:11434"
                        :stream t
                        :models '(qwen3.5:9B))))

(provide 'chbm-core)
