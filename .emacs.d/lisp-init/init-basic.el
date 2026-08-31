;;; init-basic --- Some basic settings and configuration of builtins -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;; TODO: the following could use some better organization


(show-paren-mode 1)

(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)

(setq-default fill-column 120)
(setq-default display-fill-column-indicator-column 120)

(column-number-mode)

(setopt use-dialog-box nil)

(global-auto-revert-mode 1)
(setopt global-auto-revert-non-file-buffers t)

;; Emacs 28 and newer: Hide commands in M-x which do not work in the current
;; mode.  Vertico commands are hidden in normal buffers. This setting is
;; useful beyond Vertico.
(setopt read-extended-command-predicate #'command-completion-default-include-p)

(setopt load-prefer-newer t)

(when (featurep 'native-compile)
  ;; Silence compiler warnings as they can be pretty disruptive
  (setopt native-comp-async-report-warnings-errors nil)
  ;; Set the right directory to store the native comp cache
  (add-to-list 'native-comp-eln-load-path (expand-file-name "eln-cache/" user-emacs-directory))
  ;; Ensure JIT compilation is enabled for improved performance by
  ;; native-compiling loaded .elc files asynchronously
  (setq native-comp-jit-compilation t)
  )


(customize-set-variable 'kill-do-not-save-duplicates t)

(customize-set-variable 'display-buffer-base-action
                        '((display-buffer-reuse-window display-buffer-same-window)
                          (reusable-frames . t)))

(customize-set-variable 'even-window-sizes nil)     ; avoid resizing

;; Make scrolling less stuttered
(setq auto-window-vscroll nil)
(customize-set-variable 'fast-but-imprecise-scrolling t)
(customize-set-variable 'scroll-conservatively 101)
(customize-set-variable 'scroll-preserve-screen-position t)

(setopt enable-recursive-minibuffers t)
(setopt completion-auto-help 'always)
(setopt completions-max-height 20)
(setopt completions-format 'one-column)
(setopt completion-auto-select nil)

;;(setopt bookmark-save-flag 1)
(setopt sentence-end-double-space nil)
(setopt delete-selection-mode t)
(setopt global-auto-revert-mode t)
(setopt global-auto-revert-non-file-buffers t)
(setopt confirm-kill-emacs #'y-or-n-p)


(setopt scroll-step 1)
(setopt scroll-margin 5)
(setopt pixel-scroll-precision-mode t)

(setopt truncate-lines t)
;;(setopt global-visual-line-mode t)
(setopt global-visual-wrap-prefix-mode t)
(add-hook 'prog-mode-hook
          (lambda ()
            (visual-line-mode 1)
            (setq truncate-lines nil)))

(setopt vc-follow-symlinks t)

(setopt delete-by-moving-to-trash t)
(setopt dired-recursive-deletes 'always)

;; From https://protesilaos.com/codelog/2024-11-28-basic-emacs-configuration/
(defun prot/keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'.

  The generic `keyboard-quit' does not do the expected thing when
  the minibuffer is open.  Whereas we want it to close the
  minibuffer, even without explicitly focusing it.

  The DWIM behaviour of this command is as follows:

  - When the region is active, disable it.
  - When a minibuffer is open, but not focused, close the minibuffer.
  - When the Completions buffer is selected, close it.
  - In every other case use the regular `keyboard-quit'."
  (interactive)
  (cond
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p 'completion-list-mode)
    (delete-completion-window))
   ((> (minibuffer-depth) 0)
    (abort-recursive-edit))
   (t
    (keyboard-quit))))

(define-key global-map (kbd "C-g") #'prot/keyboard-quit-dwim)
(define-key global-map (kbd "<escape>") 'prot/keyboard-escape-quit)

(save-place-mode 1)
(setopt save-place-forget-unreadable-files nil)

(use-package emacs
  :config
  (defun meain/set-read-only-if-do-not-edit ()
    "Set the buffer to read-only if buffer contents has 'DO NOT EDIT' in it.
  We limit the search to just top 10 lines so as to only check the header."
    (save-excursion
      (goto-char (point-min))
      (let ((content
             (buffer-substring (point)
                               (save-excursion (forward-line 10) (point)))))
        (when (and (not buffer-read-only)
                   (string-match "DO NOT EDIT" content))
          (read-only-mode 1)
          (message "Buffer seems to be generated. Set to read-only mode.")))))
  (add-hook 'find-file-hook 'meain/set-read-only-if-do-not-edit))

(use-package hideshow
  :diminish hs-minor-mode
  :hook ((prog-mode . hs-minor-mode))
  :bind
  ("C-<return>" . toggle-fold)
  ("C-M-<return>" . hs-global-cycle))

(defun hs-cycle (&optional level)
  (interactive "p")
  (let (message-log-max
        (inhibit-message t))
    (if (= level 1)
        (pcase last-command
          ('hs-cycle
           (hs-hide-level 1)
           (setq this-command 'hs-cycle-children))
          ('hs-cycle-children
           ;; TODO: Fix this case. `hs-show-block' needs to be
           ;; called twice to open all folds of the parent
           ;; block.
           (save-excursion (hs-show-block))
           (hs-show-block)
           (setq this-command 'hs-cycle-subtree))
          ('hs-cycle-subtree
           (hs-hide-block))
          (_
           (if (not (hs-already-hidden-p))
               (hs-hide-block)
             (hs-hide-level 1)
             (setq this-command 'hs-cycle-children))))
      (hs-hide-level level)
      (setq this-command 'hs-hide-level))))

(defun hs-global-cycle ()
  (interactive)
  (pcase last-command
    ('hs-global-cycle
     (save-excursion (hs-show-all))
     (setq this-command 'hs-global-show))
    (_ (hs-hide-all))))

;; TODO: bind key to toggle-fold
(defun toggle-fold ()
  (interactive)
  (save-excursion
    (end-of-line)
    (hs-toggle-hiding)))

(repeat-mode 1)

(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

(setq redisplay-skip-fontification-on-input t)

(setq read-process-output-max (* 4 1024 1024)) ; 4MB

(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

(add-hook 'after-save-hook
          #'executable-make-buffer-file-executable-if-script-p)

(setq help-window-select t)
(setq help-window-keep-selected t)

(setq confirm-kill-processes nil)

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-after-kill-buffer-p t)
  (uniquify-strip-common-suffix t)
  (uniquify-buffer-name-style 'post-forward))

(provide 'init-basic)
;;; init-basic.el ends here
