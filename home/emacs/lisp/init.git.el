;; -*- lexical-binding: t; -*-

(use-package magit
  :bind
  ("M-g s" . magit-status)
  ("M-g d" . magit-dispatch)
  ("M-g b" . magit-blame)
  :config
  (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  :init
  (setq magit-save-repository-buffers 'dontask)
  (setq magit-repository-directories '(("~/Projects/" . 1)))
  (setq magit-auto-revert-mode t))

(use-package majutsu
  :bind ("M-g j" . majutsu))

(defun my/smerge-maybe ()
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^<<<<<<< " nil t)
      (smerge-mode 1))))
(add-hook 'find-file-hook #'my/smerge-maybe)

(use-package blamer
  :bind (("M-g B" . blamer-mode))
  :custom
  (blamer-idle-time 0.3)
  (blamer-min-offset 40)
  (blamer-author-formatter " ✎ %s ")
  (blamer-datetime-formatter "[%s]")
  (blamer-commit-formatter " • %s")
  (blamer-max-commit-message-length 30)
  (blamer-self-author-name "You")
  :custom-face
  (blamer-face ((t :foreground "#7a88cf"
                   :background unspecified
                   :italic t
                   :height 0.9))))

(use-package diff-hl
  :hook ((magit-pre-refresh . diff-hl-magit-pre-refresh)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :init
  (global-diff-hl-mode)
  (diff-hl-margin-mode)
  :config
  (setq diff-hl-draw-borders nil))

(use-package git-timemachine
  :bind ("M-g t" . git-timemachine-toggle))

(use-package browse-at-remote
  :bind ("M-g r" . browse-at-remote))

(use-package git-messenger
  :bind ("M-g m" . git-messenger:popup-message)
  :config
  (setq git-messenger:show-detail t
        git-messenger:use-magit-popup t))

(defun my/git-show-current-line-blame ()
  "Show git blame info for the current line."
  (interactive)
  (let* ((line-number (line-number-at-pos))
         (file-name (buffer-file-name))
         (git-output (shell-command-to-string
                      (format "git blame -L %d,%d %s"
                              line-number
                              line-number
                              file-name))))
    (when (string-match "^\\([^ ]+\\) \\([^)]+\\) (\\(.*\\)) \\(.*\\)" git-output)
      (let ((commit-hash (match-string 1 git-output))
            (author (match-string 3 git-output))
            (date (match-string 2 git-output))
            (text (match-string 4 git-output)))
        (message "Line %d: %s committed by %s on %s: %s"
                 line-number
                 (substring commit-hash 0 8)
                 author
                 date
                 text)))))

(global-set-key (kbd "M-g l") 'my/git-show-current-line-blame)

(provide 'init.git)
