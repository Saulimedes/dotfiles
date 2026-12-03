;;; init.ewm.el --- EWM session -*- lexical-binding: t -*-

(with-eval-after-load 'ewm
  (setopt ewm-input-config
          '((touchpad :tap t :dwt t)
            (keyboard :xkb-layouts "us-semi,us-de"
                      :xkb-options "ctrl:nocaps,grp:shifts_toggle")))
  (define-keymap :keymap ewm-mode-map
    "s-SPC" (lambda () (interactive)
              (start-process "noctalia" nil "noctalia" "msg" "panel-toggle" "launcher"))
    "s-<return>" (lambda () (interactive) (start-process "kitty" nil "kitty")))
  (add-hook 'emacs-startup-hook
            (lambda ()
              (run-with-timer 1 nil #'start-process "autoscale" nil
                              (expand-file-name "~/.local/bin/wlr-autoscale") "140" "0.05"))))
