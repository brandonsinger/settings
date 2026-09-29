;;; init-dired.el --- Setup dired -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package dired
  :ensure nil
  :commands (dired)
  :hook
  (dired-mode . hl-line-mode)
  :custom
  (dired-listing-switches "-lah --group-directories-first --time-style=long-iso")
  :init
  (setopt dired-auto-revert-buffer t))
(use-package dired-subtree
  :after dired
  :bind
  ( :map dired-mode-map
    ("<tab>" . dired-subtree-toggle)
    ("TAB" . dired-subtree-toggle)
    ("<backtab>" . dired-subtree-remove)
    ("S-TAB" . dired-subtree-remove))
  :config
  (setopt dired-subtree-use-backgrounds nil))

;; https://web.archive.org/web/20181107114116/http://iqbalansari.me/blog/2014/12/07/automatically-create-parent-directories-on-visiting-a-new-file-in-emacs
(defun my-create-non-existent-directory ()
  (let ((parent-directory (file-name-directory buffer-file-name)))
    (when (and (not (file-exists-p parent-directory))
               (y-or-n-p (format "Directory `%s' does not exist! Create it?" parent-directory)))
      (make-directory parent-directory t))))
(add-to-list 'find-file-not-found-functions #'my-create-non-existent-directory)


;; Grabbed from https://emacs.dyerdwelling.family/emacs/20260721093224-emacs--borrowing-from-jasspa-microemacs-dired-sort-keybindings/
;; TODO: tweak this a bit, probably change key bindings?
(defun my/dired-sort-by-size ()
  "Sort Dired buffer by file size."
  (interactive)
  (dired-sort-other "-alGghS"))
(defun my/dired-sort-by-date ()
  "Sort Dired buffer by last modification date."
  (interactive)
  (dired-sort-other "-alGght"))
(defun my/dired-sort-by-name ()
  "Sort Dired buffer alphabetically by name."
  (interactive)
  (dired-sort-other "-alGgh"))
(defun my/dired-sort-by-extension ()
  "Sort Dired buffer by file extension."
  (interactive)
  (dired-sort-other "-alGghX"))
(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "3") #'my/dired-sort-by-size)
  (define-key dired-mode-map (kbd "4") #'my/dired-sort-by-date)
  (define-key dired-mode-map (kbd "5") #'my/dired-sort-by-name)
  (define-key dired-mode-map (kbd "6") #'my/dired-sort-by-extension))

(provide 'init-dired)
;;; init-dired.el ends here
