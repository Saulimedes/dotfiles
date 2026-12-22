;; -*- lexical-binding: t; -*-
;; creds: ~/.authinfo.gpg, machine "wallabag" (literal, not the host)

(use-package wallabag
  :commands (wallabag wallabag-find wallabag-add-entry)
  :bind (("C-c W" . wallabag))
  :custom
  (wallabag-db-file (expand-file-name "wallabag/wallabag.sqlite" emacs-cache-directory))
  (wallabag-search-print-items '("title" "domain" "tag" "reading-time" "date"))
  (wallabag-search-page-max-rows 32))

(with-eval-after-load 'elfeed-show
  (define-key elfeed-show-mode-map (kbd "C-c w") #'wallabag-add-entry))

(provide 'init.wallabag)
