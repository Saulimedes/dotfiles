;; -*- lexical-binding: t; -*-

(require 'package)
(setq package-user-dir (expand-file-name "~/.local/share/emacs/elpa")
      package-gnupghome-dir (expand-file-name "gnupg" package-user-dir))
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(let* ((from-git '((claude-code-ide . "https://github.com/manzaltu/claude-code-ide.el")
                   (majutsu . "https://github.com/0WD0/majutsu")
                   (scan-mode . "https://github.com/PeterMosmans/scan-mode")))
       (list (expand-file-name "packages.txt" (file-name-directory load-file-name)))
       (wanted (with-temp-buffer
                 (insert-file-contents list)
                 (mapcar #'intern (split-string (buffer-string) "\n" t))))
       (missing (seq-remove (lambda (name)
                              (or (assq name from-git) (package-installed-p name)))
                            wanted)))
  (when (or missing (seq-remove (lambda (spec) (package-installed-p (car spec))) from-git))
    (package-refresh-contents))
  (dolist (name missing)
    (with-demoted-errors "Package install: %S"
      (package-install name)))
  (dolist (spec from-git)
    (unless (package-installed-p (car spec))
      (with-demoted-errors "Package install: %S"
        (package-vc-install (cdr spec) nil nil (car spec))))))
