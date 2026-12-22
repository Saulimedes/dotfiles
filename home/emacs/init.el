;; -*- lexical-binding: t; -*-

(defvar emacs-cache-directory (expand-file-name "~/.cache/emacs/"))
(unless (file-exists-p emacs-cache-directory)
  (make-directory emacs-cache-directory t))

(setq package-gnupghome-dir (expand-file-name "~/.gnupg"))
(unless (file-exists-p package-gnupghome-dir)
  (make-directory package-gnupghome-dir t))

(setq custom-file (expand-file-name "custom.el" emacs-cache-directory))
(unless (file-exists-p custom-file)
  (with-temp-buffer (write-file custom-file)))
(load custom-file)

(unless (locate-library "meow")
  (load (expand-file-name "bootstrap.el" (file-name-directory
                                          (or load-file-name user-init-file)))))

(require (quote use-package))
(setq use-package-always-ensure nil)

;; Nix doesn't load *-autoloads.el, so :init calls to autoloads would fail.
(dolist (dir load-path)
  (dolist (autoloads (file-expand-wildcards (expand-file-name "*-autoloads.el" dir) t))
    (load autoloads nil (quote nomessage))))

(when (boundp 'native-comp-eln-load-path)
  (setcar native-comp-eln-load-path
          (expand-file-name "eln-cache/" emacs-cache-directory)))

(setq transient-history-file (expand-file-name "transient/history.el" emacs-cache-directory))
(setq transient-levels-file (expand-file-name "transient/levels.el" emacs-cache-directory))
(setq transient-values-file (expand-file-name "transient/values.el" emacs-cache-directory))

(setq-default
 display-line-numbers 'relative
 indent-tabs-mode nil
 vc-follow-symlinks t
 kill-ring-max 300
 tab-width 4
 fill-column 80
 backup-by-copying t
 version-control t
 delete-old-versions t
 backup-directory-alist `(("." . ,(expand-file-name "backup" emacs-cache-directory)))
 kept-new-versions 6
 kept-old-versions 2
 auto-save-default nil
 column-number-mode t
 inhibit-startup-screen t
 initial-scratch-message nil
 ring-bell-function 'ignore)

(electric-pair-mode 1)
(savehist-mode 1)

(setq select-enable-clipboard t
      select-enable-primary t)

(let ((git-name (string-trim (shell-command-to-string "git config --get user.name")))
      (git-email (string-trim (shell-command-to-string "git config --get user.email"))))
  (unless (string-empty-p git-name)
    (setq user-full-name git-name))
  (unless (string-empty-p git-email)
    (setq user-mail-address git-email)))

(setopt use-short-answers t)
(setq confirm-kill-processes nil)
;; separate from `confirm-kill-processes'
(remove-hook 'kill-buffer-query-functions #'process-kill-buffer-query-function)
;; else a new emacsclient on another terminal hits "Terminal N is locked"
(setq multiple-terminals-merge-keyboards t)
(global-auto-revert-mode t)
(setq context-menu-functions
      '(context-menu-ffap
        occur-context-menu
        context-menu-region
        context-menu-undo
        context-menu-dictionary))
(context-menu-mode 1)

(when (and (fboundp 'treesit-available-p) (treesit-available-p))
  (dolist (entry '((c c-mode c-ts-mode)
                   (cpp c++-mode c++-ts-mode)
                   (css css-mode css-ts-mode)
                   (javascript js-mode js-ts-mode)
                   (java java-mode java-ts-mode)
                   (json json-mode json-ts-mode)
                   (python python-mode python-ts-mode)
                   (typescript typescript-mode typescript-ts-mode)
                   (rust rust-mode rust-ts-mode)))
    (when (treesit-language-available-p (car entry))
      (add-to-list 'major-mode-remap-alist (cons (nth 1 entry) (nth 2 entry)))))
  (when (treesit-language-available-p 'rust)
    (add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))))

(add-hook 'text-mode-hook 'visual-line-mode)

;; not `user-emacs-directory': early-init.el points that at the cache dir
(let ((lisp-dir (expand-file-name "lisp" (file-name-directory
                                          (or load-file-name user-init-file))))
      (failed nil))
  (when (file-directory-p lisp-dir)
    (add-to-list 'load-path lisp-dir)
    (dolist (file (directory-files lisp-dir t "\\.el$"))
      (condition-case err
          (load-file file)
        (error (push (format "%s: %s" (file-name-nondirectory file)
                             (error-message-string err))
                     failed)))))
  ;; one broken file aborts only itself, surface it in *Warnings*
  (when failed
    (display-warning 'init
                     (concat "Failed to load (rest of each file was skipped):\n  "
                             (mapconcat #'identity (nreverse failed) "\n  "))
                     :error)))

(provide 'init)
