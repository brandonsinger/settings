;;; init-profile-home.el --- Setup some stuff when at home -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(defvar my/ollama-model 'qwen2.5-coder:7b)
(with-eval-after-load 'gptel
  (setq
   gptel-model my/ollama-model
   gptel-backend (gptel-make-ollama "Ollama"
                   :host "localhost:11434"
                   :stream t
                   :models (list my/ollama-model))))

;; not working:
;; (setq projectile-mode-line-function '(lambda () (format " Proj[%s]" (projectile-project-name))))
;; (setq mode-line-format
;;     '("%e"
;;       (:propertize
;;        ("" mode-line-mule-info mode-line-client mode-line-modified
;;         mode-line-remote)
;;        display (min-width (5.0)))
;;       " "
;;       mode-line-buffer-identification
;;       mode-line-position
;;       projectile-default-mode-line
;;       (vc-mode vc-mode)
;;       mode-line-modes
;;       mode-line-misc-info
;;       ))

(use-package verilog-ext
  :hook ((verilog-mode . verilog-ext-mode))
  :init
  (setq verilog-ext-feature-list
        '(font-lock
          xref
          capf
          hierarchy
          lsp
          ;;lspce
          flycheck
          beautify
          navigation
          template
          formatter
          compilation
          imenu
          which-func
          hideshow
          typedefs
          time-stamp
          block-end-comments
          ports))
  :config
  (verilog-ext-mode-setup))

(setq initial-frame-alist
      '((width . 170)
        (height . 50)
        (left . 1.0)
        (top . 50)))

(setq browse-url-browser-function 'eww-browse-url)
(use-package elfeed
  :bind ("C-c f" . elfeed)
  :commands elfeed
  :config
  (setq elfeed-feeds
        '(
          ("https://sachachua.com/blog/category/emacs-news/feed/index.xml" emacs)
          ("https://archlinux.org/feeds/news/" linux)
          ("http://rss.slashdot.org/Slashdot/slashdotLinux")
          ))
  )

;; (use-package mastodon
;;   :config
;;   (setq mastodon-instance-url "https://techhub.social"
;;         mastodon-active-user "oshecho"))

;; TODO: finish customizing this
(use-package denote
  :hook (dired-mode . denote-dired-mode)
  :bind
  (("C-c n n" . denote)
   ("C-c n r" . denote-rename-file)
   ("C-c n R" . denote-rename-file-using-front-matter)
   ("C-c n l" . denote-link)
   ("C-c n b" . denote-backlinks)
   ("C-c n d" . denote-dired)
   ("C-c n g" . denote-grep)
   :map dired-mode-map
   ("C-c C-d C-i" . denote-dired-link-marked-notes)
   ("C-c C-d C-r" . denote-dired-rename-files)
   ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
   ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter)
   )
  :config
  (denote-rename-buffer-mode 1)
  :custom
  (denote-directory (expand-file-name "~/projects/docs/"))
  (denote-prompts '(template title keywords))
  (denote-date-prompt-use-org-read-date t)
  (denote-known-keywords '("bible" "recipe" "blog" "emacs" "rust" "programming"))
  (denote-infer-keywords nil)
  (denote-templates '(
                      (journal . "")
                      (recipe . "* Ingredients\n** -\n** -\n** -\n** -\n** -\n\n* Directions\n** 1\n** 2\n\n* Notes")
                      (blank . "")
                      )))
(use-package denote-journal
  :commands ( denote-journal-new-entry
              denote-journal-new-or-existing-entry
              denote-journal-link-or-create-entry )
  :hook (calendar-mode . denote-journal-calendar-mode)
  :bind
  (("C-c n j" . denote-journal-new-or-existing-entry)
   ("C-c n J" . denote-journal-new-entry))
  :config
  (setq denote-journal-directory
        (expand-file-name "journal" denote-directory))
  (setq denote-journal-keyword "journal")
  (setq denote-journal-title-format 'day-date-month-year))

;; https://github.com/mplscorwin/card-games.el
(use-package card-games
  :defer t)

(setq echo-install-lsp-servers-list `(html-ls js-ls json-ls css-ls python-ls rs-ls))

(message "'Home desktop' system changes loaded")
(provide 'init-profile-home)
;;; init-profile-home.el ends here
