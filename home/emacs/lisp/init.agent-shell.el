;; -*- lexical-binding: t; -*-
;; auth via `opencode auth login', nothing stored here

(use-package agent-shell
  :commands (agent-shell-opencode-start-agent)
  :init
  ;; 'prompt hangs: minibuffer read inside an async ACP callback
  (setq agent-shell-session-strategy 'new))

(global-set-key (kbd "C-c A o") #'agent-shell-opencode-start-agent)
(global-set-key (kbd "C-c C-a") #'agent-shell-opencode-start-agent)

(provide 'init.agent-shell)
