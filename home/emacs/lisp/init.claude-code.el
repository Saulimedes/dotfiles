;; -*- lexical-binding: t; -*-
;; C-c C-' is GUI-only, use SPC a a in tty frames

;; drop Claude session env inherited when the daemon starts inside one
(setq process-environment
      (seq-remove
       (lambda (var)
         (string-match-p
          (concat "\\`\\(CLAUDECODE\\|CLAUDE_PID\\|CLAUDE_EFFORT\\|CLAUDE_CODE_"
                  "\\(ENTRYPOINT\\|EXECPATH\\|SESSION_ID\\|SESSION_ATTENDED"
                  "\\|CHILD_SESSION\\|BRIDGE_SESSION_ID\\|MESSAGING_[A-Z_]+\\)\\)=")
          var))
       process-environment))

(use-package claude-code-ide
  :bind ("C-c C-'" . claude-code-ide-menu)
  :custom
  (claude-code-ide-terminal-backend 'vterm)
  (claude-code-ide-window-side 'right)
  (claude-code-ide-window-width 100)
  ;; silence ghostel hint
  (claude-code-ide-show-backend-recommendation nil)
  ;; else Claude can eval arbitrary Elisp, bypassing CLI permissions
  (claude-code-ide-enable-execute-code nil)
  :config
  (claude-code-ide-emacs-tools-setup))

(provide 'init.claude-code)
