;;; init-project.el --- Setup project handling -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(defun my/capture-to-project ()
  "Capture a task to the current projectile project's tasks.org."
  (interactive)
  (let* ((root (or (projectile-project-root)
                   (progn (call-interactively #'projectile-switch-project)
                          (projectile-project-root)))))
    (dlet ((org-capture-templates
            `(("t" "Task" entry
               (file ,(concat root "tasks.org"))
               "* TODO %?\n"))))
      (org-capture nil "t"))))
(defun my/agenda-for-project ()
  "Show org agenda for the current projectile project's tasks.org."
  (interactive)
  (let* ((root (or (projectile-project-root)
                   (progn (projectile-switch-project) (projectile-project-root)))))
    (dlet ((org-agenda-files (list (concat root "tasks.org"))))
      (org-agenda nil "a"))))

(use-package projectile
  :diminish projectile-mode
  :demand
  :init
  (setq projectile-project-search-path '("~/projects/"))
  :config
  (projectile-mode +1)
  (define-key projectile-command-map (kbd "a") #'my/agenda-for-project)
  (define-key projectile-command-map (kbd "t") #'my/capture-to-project)
  :custom
  (projectile-auto-cleanup-known-projects t)

  :bind-keymap
  ("C-c p" . projectile-command-map)
  ("C-x p" . projectile-command-map)
  ("s-p" . projectile-command-map))

(use-package consult-projectile
  :after (projectile)
  :bind
  (:map projectile-command-map
        ("f" . consult-projectile)))

(use-package ripgrep)

(use-package treemacs
  :defer t
  :commands (treemacs))
(use-package treemacs-projectile
  :after treemacs)
(use-package treemacs-tab-bar
  :after treemacs
  :config (treemacs-set-scope-type 'Tabs))
(use-package treemacs-nerd-icons
  :after (treemacs nerd-icons))

(use-package dir-config
  :diminish
  :custom
  (dir-config-file-names '(".dir-config.el"))
  (dir-config-allowed-directories '("~/projects"))
  :config
  (dir-config-mode))

(provide 'init-project)
;;; init-project.el ends here
