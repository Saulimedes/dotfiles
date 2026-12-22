;; -*- lexical-binding: t; -*-

(use-package tab-bar
  :ensure nil
  :custom
  (tab-bar-show 1)
  (tab-bar-tab-hints t)
  (tab-bar-format '(tab-bar-format-tabs tab-bar-separator))
  (tab-bar-close-button-show nil)
  (tab-bar-new-button-show nil)
  :config
  (if (daemonp)
      (add-hook 'server-after-make-frame-hook
                (lambda ()
                  (unless tab-bar-mode
                    (tab-bar-mode 1)
                    (tab-bar-new-tab)
                    (tab-bar-rename-tab "code")
                    (tab-bar-new-tab)
                    (tab-bar-rename-tab "org"))))
    (tab-bar-mode 1)
    (tab-bar-new-tab)
    (tab-bar-rename-tab "code")
    (tab-bar-new-tab)
    (tab-bar-rename-tab "org")))

(global-set-key (kbd "C-c w r") 'tab-bar-rename-tab)
(global-set-key (kbd "C-c w n") 'tab-bar-new-tab)
(global-set-key (kbd "C-c w k") 'tab-bar-close-tab)
(global-set-key (kbd "C-c w p") 'tab-bar-switch-to-prev-tab)
(global-set-key (kbd "C-c w ]") 'tab-bar-switch-to-next-tab)

(use-package desktop
  :ensure nil
  :custom
  (desktop-save t)
  (desktop-load-locked-desktop t)
  (desktop-path (list (expand-file-name "desktop" emacs-cache-directory)))
  (desktop-restore-frames t)
  (desktop-restore-window-configuration t)
  (desktop-modes-not-to-save '(nov-mode pdf-view-mode))
  :config
  (make-directory (expand-file-name "desktop" emacs-cache-directory) t)
  (desktop-save-mode 1))

(use-package winner
  :ensure nil
  :custom
  (winner-boring-buffers '("*Completions*" "*Compile-Log*" "*inferior-lisp*" "*Fuzzy Completions*" "*Apropos*" "*Help*"))
  :config
  (winner-mode 1))

(use-package winum
  :init
  ;; the modeline draws the number itself
  (setq winum-auto-setup-mode-line nil)
  :config
  (winum-mode))

(global-set-key (kbd "M-1") 'winum-select-window-1)
(global-set-key (kbd "M-2") 'winum-select-window-2)
(global-set-key (kbd "M-3") 'winum-select-window-3)
(global-set-key (kbd "M-4") 'winum-select-window-4)
(global-set-key (kbd "M-5") 'winum-select-window-5)

;; for the `ec' shell helper
(defun my/focus-window (n)
  "Select winum window N in a graphical frame; nil if there is none."
  (when-let* ((frame (seq-find (lambda (f) (and (display-graphic-p f) (not (frame-parent f))))
                               (frame-list))))
    (select-frame-set-input-focus frame)
    (winum-select-window-by-number n)
    t))
(global-set-key (kbd "C-c w u") 'winner-undo)
(global-set-key (kbd "C-c w R") 'winner-redo)
(global-set-key (kbd "C-c w v") 'split-window-right)
(global-set-key (kbd "C-c w s") 'split-window-below)
(global-set-key (kbd "C-c w d") 'delete-window)
(global-set-key (kbd "C-c w o") 'delete-other-windows)
(global-set-key (kbd "C-c w =") 'balance-windows)
(global-set-key (kbd "C-c w t r") 'tab-bar-rename-tab)
(global-set-key (kbd "C-c w t n") 'tab-bar-new-tab)
(global-set-key (kbd "C-c w t x") 'tab-bar-close-tab)
(global-set-key (kbd "C-c w t s") 'tab-bar-select-tab-by-name)

(provide 'init.workspace)