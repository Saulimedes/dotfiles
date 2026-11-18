;; -*- lexical-binding: t; -*-
;; Main init file — GC is managed by gcmh in init.performance.el

;; Cache directory
(defvar emacs-cache-directory (expand-file-name "~/.cache/emacs/"))
(unless (file-exists-p emacs-cache-directory)
  (make-directory emacs-cache-directory t))

;; Set the GNUPG home directory for package signatures
(setq package-gnupghome-dir (expand-file-name "~/.gnupg"))
(unless (file-exists-p package-gnupghome-dir)
  (make-directory package-gnupghome-dir t))

;; Custom settings
(setq custom-file (expand-file-name "custom.el" emacs-cache-directory))
(unless (file-exists-p custom-file)
  (with-temp-buffer (write-file custom-file)))
(load custom-file)

;; Packages come from Nix (home/emacs.nix puts every package on load-path and
;; loads their autoloads), so there is no package manager at runtime.
(require (quote use-package))
(setq use-package-always-ensure nil)

;; Nix puts packages on load-path but nothing loads their *-autoloads.el, so
;; :init-time calls to autoloaded functions (e.g. vertico-mode) would fail with
;; "void function". Load every autoloads file on load-path.
(dolist (dir load-path)
  (dolist (autoloads (file-expand-wildcards (expand-file-name "*-autoloads.el" dir) t))
    (load autoloads nil (quote nomessage))))

;; Native compilation cache
(when (boundp 'native-comp-eln-load-path)
  (setcar native-comp-eln-load-path
          (expand-file-name "eln-cache/" emacs-cache-directory)))

;; Transient settings
(setq transient-history-file (expand-file-name "transient/history.el" emacs-cache-directory))
(setq transient-levels-file (expand-file-name "transient/levels.el" emacs-cache-directory))
(setq transient-values-file (expand-file-name "transient/values.el" emacs-cache-directory))

;; Sane defaults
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

;; Enable useful minor modes
(electric-pair-mode 1)
(savehist-mode 1)

;; Clipboard integration
(setq select-enable-clipboard t
      select-enable-primary t)

;; Identity - read from git config rather than duplicating name/email into a
;; second place. git config is already the canonical
;; source (programs.git in home/shell.nix). Magit itself
;; needs no separate setup, it reads git config directly; this is for the
;; two standard Emacs variables that don't: epa-file-encrypt-to and the
;; org #+AUTHOR: templates in init.project-manager.el/init.projectile.el.
(let ((git-name (string-trim (shell-command-to-string "git config --get user.name")))
      (git-email (string-trim (shell-command-to-string "git config --get user.email"))))
  (unless (string-empty-p git-name)
    (setq user-full-name git-name))
  (unless (string-empty-p git-email)
    (setq user-mail-address git-email)))

;; Misc better defaults
(setopt use-short-answers t)
(setq confirm-kill-processes nil)
;; Killing a buffer with a live process (vterm, shell) asks separately; that
;; query is not covered by `confirm-kill-processes' (which is for exiting Emacs).
(remove-hook 'kill-buffer-query-functions #'process-kill-buffer-query-function)
;; Daemon mode + multiple emacsclient frames/terminals: without this, a
;; minibuffer/recursive-edit active on one terminal puts Emacs into
;; "single keyboard" mode, and a *new* emacsclient connecting from another
;; terminal while that's active hits "Terminal N is locked, cannot read
;; from it" instead of just working independently.
(setq multiple-terminals-merge-keyboards t)
(global-auto-revert-mode t)
(setq context-menu-functions
      '(context-menu-ffap
        occur-context-menu
        context-menu-region
        context-menu-undo
        context-menu-dictionary))
(context-menu-mode 1)

;; Tree-sitter support (built-in for Emacs 29+)
(when (fboundp 'treesit-available-p)
  (when (treesit-available-p)
    (setq major-mode-remap-alist
          '((c-mode . c-ts-mode)
            (c++-mode . c++-ts-mode)
            (css-mode . css-ts-mode)
            (js-mode . js-ts-mode)
            (java-mode . java-ts-mode)
            (json-mode . json-ts-mode)
            (python-mode . python-ts-mode)
            (typescript-mode . typescript-ts-mode)
            (rust-mode . rust-ts-mode)))
    (add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))))

;; Better text editing defaults
(add-hook 'text-mode-hook 'visual-line-mode)

;; Loading additional Emacs Lisp files with error handling
;; Not `user-emacs-directory': early-init.el points that at the cache dir.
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
  ;; One broken file must not stop the others, but it aborts the rest of that
  ;; file silently, so surface it in *Warnings* instead of burying it in
  ;; *Messages*.
  (when failed
    (display-warning 'init
                     (concat "Failed to load (rest of each file was skipped):\n  "
                             (mapconcat #'identity (nreverse failed) "\n  "))
                     :error)))

(provide 'init)
