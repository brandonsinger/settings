;;; init-auth.el ---  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;; TODO: https://github.com/FiloSottile/passage ?

;; Create key and encrypt it. (needs age package for age-keygen)
;; age-keygen -pq 2>key.pub | age -p > key.age && sed -i 's/^Public key: //' key.pub

(setq auth-sources '("~/.authinfo.age" "~/.authinfo.gpg" "~/.authinfo"))

(use-package pinentry
  :config
  (pinentry-start))

(my-need-linux-package "rage-encryption")
(my-need-linux-package "age")
(use-package age
  :demand t
  :custom
  (age-program "rage")

  (age-default-identity
   (when (file-directory-p "~/.ssh/private/")
     (directory-files "~/.ssh/private/" t directory-files-no-dot-files-regexp)))
  (age-default-recipient
   (when (file-directory-p "~/.ssh/public/")
     (directory-files "~/.ssh/public/" t directory-files-no-dot-files-regexp)))

  :config
  (setenv "PINENTRY_PROGRAM" "pinentry-emacs")
  (age-file-enable))

;; Might want these?
(defun my/age-open-with-passphrase (file)
  (interactive "fPassphrase encrypted age file: ")
  (cl-letf (((symbol-value 'age-default-identity) nil)
            ((symbol-value 'age-default-recipient) nil))
    (find-file file)))
(defun my/age-save-with-passphrase ()
  (interactive)
  (cl-letf (((symbol-value 'age-default-identity) nil)
            ((symbol-value 'age-default-recipient) nil))
    (save-buffer)))

(provide 'init-auth)
;;; init-auth.el ends here
