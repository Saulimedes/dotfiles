;; -*- lexical-binding: t; -*-

(use-package exec-path-from-shell
  :config
  (when (or (memq window-system '(mac ns x))
            (daemonp))
    (exec-path-from-shell-initialize)))

(use-package vterm
  :commands vterm
  :custom
  (vterm-max-scrollback 10000)
  (vterm-buffer-name-string "vterm: %s")
  (vterm-shell (or (getenv "SHELL") "/bin/sh"))
  (vterm-always-compile-module t)
  :hook (vterm-mode . (lambda () (setq-local display-line-numbers nil)))
  :config
  (define-key vterm-mode-map (kbd "C-S-v") (function vterm-yank))
  (setq vterm-tramp-shells '(("ssh" "/bin/bash")
                             ("ssh" "/usr/bin/zsh")
                             ("ssh" "/usr/bin/fish"))))

;; not t/h under C-c t: meow SPC t t / t h own them
(use-package multi-vterm
  :after vterm
  :bind
  (("C-c t o" . multi-vterm-project)
   ("C-c t n" . multi-vterm-next)
   ("C-c t p" . multi-vterm-prev)))

(use-package fish-mode
  :mode "\\.fish\\'")

(defun split-horizontal-and-run-vterm ()
  "Split the window horizontally and run vterm."
  (interactive)
  (split-window-below)
  (other-window 1)
  (vterm))

(defun split-vertical-and-run-vterm ()
  "Split the window vertically and run vterm."
  (interactive)
  (split-window-right)
  (other-window 1)
  (vterm))

(global-set-key (kbd "C-c t 2") 'split-horizontal-and-run-vterm)
(global-set-key (kbd "C-c t v") 'split-vertical-and-run-vterm)

(defun vterm-project-root ()
  "Open vterm in the project root, or `default-directory' if not in one."
  (interactive)
  (if-let* (((fboundp 'projectile-project-root))
            (root (projectile-project-root)))
      (let ((default-directory root))
        (vterm))
    (vterm)))

(global-set-key (kbd "C-c t r") 'vterm-project-root)

(use-package shell-pop
  :after vterm
  :custom
  (shell-pop-shell-type '("vterm" "*vterm*" (lambda () (vterm))))
  (shell-pop-window-size 30)
  (shell-pop-full-span t)
  (shell-pop-window-position "bottom")
  (shell-pop-restore-window-configuration t)
  (shell-pop-autocd-to-working-dir t))

(provide 'init.term)
