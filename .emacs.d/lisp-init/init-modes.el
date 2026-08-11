;;; init-modes.el --- Setup stuff for modes -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package web-mode
  :mode
  (("\\.php\\'" . web-mode)
   ("\\.php[s34]?\\'" . web-mode)
   ("\\.html?\\'" . web-mode)
   ("\\.html.j2\\'" . web-mode))
  :config
  (setopt web-mode-enable-auto-indentation nil)
  ;; Remove after web-mode loads
  (setq auto-mode-alist (rassq-delete-all 'mhtml-mode auto-mode-alist))
  (setq auto-mode-alist (rassq-delete-all 'html-ts-mode auto-mode-alist))
  )

(use-package yaml-mode
  :mode ("\\.yaml\\'" "\\.yml\\'"))

(setq web-mode-engines-alist
      '(
        ("django" . "/home/echo/projects/website/templates/.*\\.twig.html\\'")
        ("smarty" . "/home/echo/projects/website/templates/.*\\.html\\'")
        )
      )

(setq compilation-always-kill t)
(use-package rust-mode
  :init
  (setq rust-mode-treesitter-derive t))
(use-package rustic
  :after (rust-mode)
  :diminish
  :mode ("\\.rs\\'" . rustic-mode)
  :config
  (setq rustic-format-on-save t)
  (setq auto-mode-alist
        (seq-remove (lambda (entry)
                      (memq (cdr entry) '(rust-mode rust-ts-mode)))
                    auto-mode-alist))
  (add-hook 'elpaca-after-init-hook
            (lambda ()
              (setq auto-mode-alist
                    (seq-remove (lambda (entry)
                                  (memq (cdr entry) '(rust-mode rust-ts-mode)))
                                auto-mode-alist))
              ))
  :custom
  (rustic-cargo-use-last-stored-arguments t))


(use-package csv-mode
  :mode ("\\.csv$" . csv-mode))

(use-package conf-mode
  :ensure nil
  :mode ("\\.env\\..*\\'" . conf-mode))

(use-package markdown-mode
  :mode "\\.md\\'")

;; (use-package python-pytest)
;; (global-set-key (kbd "C-x T") 'python-pytest-dispatch)

(defcustom my/docker-executable 'podman
  "The executable to be used with docker-mode."
  :type '(choice
          (const :tag "docker" docker)
          (const :tag "podman" podman))
  :set (lambda (sym val)
         (set-default sym val)
         (pcase val
           ('docker
            (setq docker-command "docker"
                  docker-compose-command "docker-compose"
                  docker-container-tramp-method "docker"
                  dockerfile-mode-command "docker"))
           ('podman
            (setq docker-command "podman"
                  docker-compose-command "podman-compose"
                  docker-container-tramp-method "podman"
                  dockerfile-mode-command "podman"))))
  :group 'my)
(use-package docker
  :bind ("C-c d" . docker))
(use-package dockerfile-mode
  :mode ("Dockerfile" . dockerfile-mode))

;; would be nice to wrap this in a use-package somehow...
(autoload 'visual-basic-mode "visual-basic-mode" "Visual Basic mode." t)
(push '("\\.\\(?:frm\\|\\(?:ba\\|cl\\|vb\\)s\\)\\'" . visual-basic-mode)
      auto-mode-alist)

(use-package ssh-config-mode
  :defer t)

(use-package systemd)

(use-package git-modes
  :config
  (add-to-list 'auto-mode-alist
               (cons "/.dockerignore\\'" 'gitignore-mode)))

(provide 'init-modes)
;;; init-modes.el ends here
