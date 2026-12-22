;; -*- lexical-binding: t; -*-
;; the only projectile config; helpers live in init.project-manager.el
(use-package projectile
  :diminish projectile-mode
  ;; other modules call projectile at startup
  :demand t
  :init
  (setq projectile-project-search-path '("~/Projects")
        ;; dired, not find-file: that prompt was easy to cancel out of
        projectile-switch-project-action #'projectile-dired
        projectile-enable-caching t
        projectile-completion-system 'default
        projectile-indexing-method 'alien
        projectile-sort-order 'recently-active)
  :config
  ;; :config, the defaults are void in :init
  (setq projectile-globally-ignored-directories
        (append '(".git" ".idea" ".vscode" "node_modules" "build" "dist" "target")
                projectile-globally-ignored-directories))
  (setq projectile-globally-ignored-files
        (append '("*.gz" "*.pyc" "*.jar" "*.tar.gz" "*.tgz" "*.zip" "*.png" "*.jpg" "*.gif")
                projectile-globally-ignored-files))
  (projectile-mode +1)

  ;; also used by the dashboard "n" key
  (defun projectile-create-project (dir)
    "Create a new project in DIR."
    (interactive "DCreate project in directory: ")
    (unless (file-exists-p dir)
      (make-directory dir t))
    (let ((default-directory dir))
      (make-directory "src" t)
      (make-directory "docs" t)
      (make-directory "notes" t)
      (find-file (expand-file-name "project.org" dir))
      (insert "#+TITLE: " (file-name-nondirectory (directory-file-name dir)) " Project\n")
      (insert "#+AUTHOR: " user-full-name "\n")
      (insert "#+DATE: " (format-time-string "%Y-%m-%d") "\n\n")
      (insert "* Project Overview\n\n")
      (insert "* Tasks [/]\n")
      (insert "* Notes\n")
      (insert "* Resources\n")
      (save-buffer)
      (set-project-org-file (expand-file-name "project.org" dir)
                             (project-current nil dir))
      (set-project-notes-directory (expand-file-name "notes" dir)
                                    (project-current nil dir)))
    (message "Project created in %s" dir))

  :bind-keymap
  ("C-c p" . projectile-command-map)
  :bind (:map projectile-command-map
         ("f" . projectile-find-file)
         ("d" . projectile-find-dir)
         ("b" . projectile-switch-to-buffer)
         ("p" . projectile-switch-project)
         ("s" . projectile-ripgrep)
         ("a" . projectile-find-other-file)))

(provide 'init.projectile)
