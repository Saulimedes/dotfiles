;; -*- lexical-binding: t; -*-

(use-package tramp
  :ensure nil
  :config
  (setq tramp-default-method "ssh"
        tramp-verbose 1
        tramp-auto-save-directory (expand-file-name "tramp-autosave" emacs-cache-directory)
        remote-file-name-inhibit-cache nil
        tramp-completion-reread-directory-timeout nil
        tramp-use-ssh-controlmaster-options t
        tramp-ssh-controlmaster-options
        (concat "-o ControlMaster=auto "
                "-o ControlPath=/tmp/ssh-tramp-%%r@%%h:%%p "
                "-o ControlPersist=1h"))

  (add-to-list 'tramp-default-proxies-alist '(nil "\\`root\\'" "/ssh:%h:"))

  (add-to-list 'tramp-default-proxies-alist
               `(,(regexp-quote (system-name)) nil nil)))

(defun my/tramp-sudo-remote (host file)
  "Open FILE on HOST via sudo through SSH."
  (interactive "sHost: \nsFile: ")
  (find-file (format "/ssh:%s|sudo:%s:%s" host host file)))

(defun my/tramp-shell (host)
  "Open eshell on remote HOST."
  (interactive "sHost: ")
  (let ((default-directory (format "/ssh:%s:" host)))
    (eshell t)))

(provide 'init.tramp)
