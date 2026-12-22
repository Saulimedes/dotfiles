;; -*- lexical-binding: t; -*-

(use-package dumb-jump
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  (setq dumb-jump-selector 'completing-read))

(use-package hideshow
  :ensure nil
  :hook (prog-mode . hs-minor-mode))

(use-package iedit
  :bind ("C-c ;" . iedit-mode))

(use-package multiple-cursors
  :bind
  (("C->" . mc/mark-next-like-this)
   ("C-<" . mc/mark-previous-like-this)
   ("C-c C->" . mc/mark-all-like-this)
   ("C-c C-SPC" . mc/edit-lines)))

(use-package imenu-list
  :bind ("C-'" . imenu-list-smart-toggle)
  :custom
  (imenu-list-focus-after-activation t)
  (imenu-list-auto-resize t))

(use-package format-all
  :hook (prog-mode . format-all-mode)
  :custom
  (format-all-formatters
   '(("Python" black)
     ("JavaScript" prettier)
     ("TypeScript" prettier)
     ("CSS" prettier)
     ("Rust" rustfmt)
     ("Go" gofmt)
     ("Markdown" prettier)
     ("YAML" prettier))))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package editorconfig
  :config
  (editorconfig-mode 1))

(use-package hl-todo
  :hook (prog-mode . hl-todo-mode)
  :config
  (setq hl-todo-keyword-faces
        '(("TODO"   . "#FF0000")
          ("FIXME"  . "#FF4500")
          ("DEBUG"  . "#A020F0")
          ("NOTE"   . "#1E90FF")
          ("HACK"   . "#FFA500")
          ("BUG"    . "#FF0000")
          ("XXX"    . "#1E90FF"))))

(use-package move-text
  :bind
  (("M-<up>" . move-text-up)
   ("M-<down>" . move-text-down)))

(global-set-key (kbd "C-c z f") 'hs-hide-block)
(global-set-key (kbd "C-c z o") 'hs-show-block)
(global-set-key (kbd "C-c z r") 'hs-show-all)
(global-set-key (kbd "C-c z m") 'hs-hide-all)
(global-set-key (kbd "C-c z t") 'hs-toggle-hiding)
(global-set-key (kbd "C-c c d") 'xref-find-definitions)
(global-set-key (kbd "C-c c r") 'xref-find-references)
(global-set-key (kbd "C-c c i") 'imenu-list-smart-toggle)
(global-set-key (kbd "C-c c e") 'iedit-mode)
(global-set-key (kbd "C-c c ;") 'iedit-mode)
(global-set-key (kbd "C-c c f") 'format-all-buffer)
(global-set-key (kbd "C-c x e") 'eval-last-sexp)
(global-set-key (kbd "C-c x b") 'eval-buffer)
(global-set-key (kbd "C-c x f") 'eval-defun)

(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode))
  :custom
  (markdown-fontify-code-blocks-natively t)
  (markdown-command "multimarkdown")
  (markdown-header-scaling t))

(use-package zig-mode
  :mode "\\.zig\\'"
  :hook (zig-mode . eglot-ensure)
  :custom
  (zig-format-on-save t))

(use-package auctex
  :mode ("\\.tex\\'" . LaTeX-mode)
  :custom
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-master nil)
  (TeX-PDF-mode t)
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(LaTeX-mode . ("texlab")))))

(use-package ansible
  :hook (yaml-mode . (lambda ()
                       (when (or (string-match-p "/\\(roles\\|tasks\\|handlers\\|playbooks\\|group_vars\\|host_vars\\)/" (or buffer-file-name ""))
                                 (string-match-p "\\(playbook\\|site\\|main\\|ansible\\)\\.ya?ml\\'" (or buffer-file-name "")))
                         (ansible 1)))))

(use-package ansible-doc
  :after ansible
  :hook (ansible-hook . ansible-doc-mode))

(use-package dockerfile-mode
  :mode ("Dockerfile\\'" "\\.dockerfile\\'"))

(use-package ebuild-mode
  :mode ("\\.ebuild\\'" "\\.eclass\\'"))

(use-package toml-mode
  :mode ("\\.toml\\'" "Cargo\\.lock\\'"))

(use-package jinja2-mode
  :mode ("\\.j2\\'" "\\.jinja2?\\'"))

(use-package systemd
  :mode ("\\.service\\'" "\\.timer\\'" "\\.socket\\'"
         "\\.target\\'" "\\.mount\\'" "\\.path\\'"
         "\\.slice\\'" "\\.scope\\'"))

(use-package nginx-mode
  :mode ("nginx\\.conf\\'" "/nginx/.+\\.conf\\'" "/sites-\\(available\\|enabled\\)/"))

(use-package apache-mode
  :mode ("\\.htaccess\\'" "httpd\\.conf\\'" "apache2?\\.conf\\'" "/sites-\\(available\\|enabled\\)/.*\\.conf\\'"))

(use-package sql-indent
  :hook (sql-mode . sqlind-minor-mode))

(use-package graphql-mode
  :mode ("\\.graphql\\'" "\\.gql\\'"))

(use-package csv-mode
  :mode ("\\.csv\\'" "\\.tsv\\'")
  :custom
  (csv-separators '("," ";" "\t")))

(use-package ssh-config-mode
  :mode (("/\\.ssh/config\\'" . ssh-config-mode)
         ("/sshd?_config\\'" . ssh-config-mode)
         ("/known_hosts\\'" . ssh-known-hosts-mode)
         ("/authorized_keys\\'" . ssh-authorized-keys-mode)))

(use-package logview
  :mode ("\\.log\\'" "\\.log\\.[0-9]+\\'")
  :custom
  (logview-additional-timestamp-formats
   '(("ISO 8601" (java-pattern . "yyyy-MM-dd HH:mm:ss.SSS")
      (aliases "ISO")))))

(add-hook 'makefile-mode-hook
          (lambda ()
            (setq-local indent-tabs-mode t)))

(use-package restclient
  :mode ("\\.http\\'" "\\.rest\\'")
  :bind (:map restclient-mode-map
              ("C-c C-c" . restclient-http-send-current)
              ("C-c C-r" . restclient-http-send-current-raw)
              ("C-c C-n" . restclient-jump-next)
              ("C-c C-p" . restclient-jump-prev)))

;; store is gopass, outside ~/.password-store
(use-package pass
  :commands (pass)
  :bind ("C-c P" . pass)
  :init
  (setq password-store-dir "~/.local/share/gopass/stores/root"))

(use-package auth-source-pass
  :ensure nil
  :config
  (setq auth-source-pass-filename "~/.local/share/gopass/stores/root")
  (auth-source-pass-enable))

(use-package x509-mode
  :mode ("\\.pem\\'" "\\.crt\\'" "\\.cer\\'" "\\.der\\'"))

(use-package elf-mode
  :magic ("\\^?ELF" . elf-mode))

(use-package flymake-shellcheck
  :hook (sh-mode . flymake-shellcheck-load))

(use-package scan-mode
  :mode ("\\.nmap\\'" "\\.nikto\\'" "\\.testssl\\'"))

(use-package pcap-mode
  :mode ("\\.pcap\\'" "\\.pcapng\\'"))

(use-package epa
  :ensure nil
  :config
  (setq epa-pinentry-mode 'loopback
        epa-file-encrypt-to user-mail-address)
  (epa-file-enable))

(setq epg-gpg-program "gpg2")

;; needs gpg-agent.conf: pinentry-program pinentry-emacs, allow-emacs-pinentry
(use-package pinentry
  :config
  (pinentry-start))

;; emacs-version has an embedded newline
(setenv "INSIDE_EMACS"
        (format "%d.%d,1" emacs-major-version emacs-minor-version))

(use-package hexl
  :ensure nil
  :bind (("C-c X" . hexl-find-file))
  :config
  (setq hexl-bits 8))

(use-package nov
  :mode ("\\.epub\\'" . nov-mode)
  :init
  ;; so nov-mode wins over doc-view
  (setq auto-mode-alist
        (cl-remove-if (lambda (entry)
                        (and (string-match-p "epub" (car entry))
                             (not (eq (cdr entry) 'nov-mode))))
                      auto-mode-alist))
  :custom
  (nov-text-width t)
  (nov-variable-pitch nil)
  (nov-header-line-format nil)
  :config
  (defun my/nov-setup ()
    "Configure nov-mode for comfortable reading."
    (display-line-numbers-mode -1)
    (setq-local line-spacing 0.15)
    (visual-line-mode 1)
    (face-remap-add-relative 'default :family "Fast_Sans" :height 130)
    (face-remap-add-relative 'variable-pitch :family "Fast_Sans" :height 130)
    (face-remap-add-relative 'shr-text :family "Fast_Sans" :height 130)
    (face-remap-add-relative 'fixed-pitch :family "Fast_Mono" :height 120)
    ;; HarfBuzz for calt (Fast Font bold initials)
    (let ((table (make-char-table nil)))
      (set-char-table-parent table composition-function-table)
      (dolist (ch (append (number-sequence ?a ?z) (number-sequence ?A ?Z) (list ?\s)))
        (set-char-table-range table ch
          (list (vector ".+" 0 #'font-shape-gstring))))
      (setq-local composition-function-table table)))

  (add-hook 'nov-mode-hook #'my/nov-setup))

(use-package pdf-tools
  :ensure nil
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :magic ("%PDF" . pdf-view-mode)
  :custom
  (pdf-info-epdfinfo-program (executable-find "epdfinfo"))
  (pdf-view-display-size 'fit-page)
  (pdf-view-use-scaling t)
  (pdf-view-use-imagemagick nil)
  :config
  (pdf-tools-install :no-query)
  (setq pdf-view-midnight-colors '("#c5c8c6" . "#000000"))
  (add-hook 'pdf-view-mode-hook #'pdf-view-midnight-minor-mode)
  (define-key pdf-view-mode-map (kbd "d") #'pdf-view-midnight-minor-mode)
  (define-key pdf-view-mode-map (kbd "j") #'pdf-view-next-line-or-next-page)
  (define-key pdf-view-mode-map (kbd "k") #'pdf-view-previous-line-or-previous-page)
  (define-key pdf-view-mode-map (kbd "h") #'image-backward-hscroll)
  (define-key pdf-view-mode-map (kbd "l") #'image-forward-hscroll)
  (define-key pdf-view-mode-map (kbd "J") #'pdf-view-next-page)
  (define-key pdf-view-mode-map (kbd "K") #'pdf-view-previous-page)
  (define-key pdf-view-mode-map (kbd "g") #'pdf-view-first-page)
  (define-key pdf-view-mode-map (kbd "G") #'pdf-view-last-page))

(use-package calibredb
  :commands (calibredb calibredb-list calibredb-find-counsel)
  :bind ("C-c B" . calibredb)
  :custom
  (calibredb-root-dir "~/Calibre Library")
  (calibredb-db-dir (expand-file-name "metadata.db" calibredb-root-dir))
  (calibredb-library-alist '(("~/Calibre Library")))
  (calibredb-format-all-the-icons nil)
  (calibredb-size-show t)
  (calibredb-date-width 10))

(use-package elfeed
  :bind (("C-c R" . elfeed))
  :custom
  (elfeed-db-directory (expand-file-name "elfeed" emacs-cache-directory))
  (elfeed-search-filter "@2-weeks-ago +unread")
  (elfeed-search-title-max-width 80)
  (elfeed-search-trailing-width 30)
  (elfeed-use-curl t)
  :config
  (setq elfeed-feeds
        '(("https://sachachua.com/blog/category/emacs-news/feed" emacs news)
          ("https://protesilaos.com/codelog.xml" emacs prot)
          ("https://www.masteringemacs.org/feed" emacs mastering)
          ("https://irreal.org/blog/?feed=rss2" emacs irreal)
          ("https://karthinks.com/index.xml" emacs karthink)
          ("https://systemcrafters.net/rss/news.xml" emacs systemcrafters)
          ("https://planet.emacslife.com/rss.xml" emacs planet)
          ("freshrss+https://FRESHRSS_USER@FRESHRSS_HOST"
           :api-url "https://FRESHRSS_HOST/api/greader.php"
           :password (lambda () (auth-source-pick-first-password :host "FRESHRSS_HOST")))))

  (defface elfeed-search-emacs-tag '((t :foreground "#81a2be"))
    "Face for emacs-tagged entries.")

  (defun my/elfeed-setup ()
    "Configure elfeed for comfortable reading."
    (visual-line-mode 1)
    (setq-local shr-width 80))
  (add-hook 'elfeed-show-mode-hook #'my/elfeed-setup))

(use-package elfeed-protocol
  :after elfeed
  :custom
  (elfeed-protocol-enabled-protocols '(freshrss))
  :config
  (elfeed-protocol-enable))

(use-package elfeed-protocol-freshrss
  :after elfeed
  :config
  (elfeed-protocol-freshrss-register-protocol))

(use-package emojify
  :hook (after-init . global-emojify-mode)
  :custom
  (emojify-display-style 'unicode)
  (emojify-emoji-styles '(unicode github))
  :commands (emojify-insert-emoji emojify-describe-emoji-at-point emojify-list-emojis))

(provide 'init.code-tools)