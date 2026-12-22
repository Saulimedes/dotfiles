;; -*- lexical-binding: t; -*-

(use-package gcmh
  :demand t
  :config
  (setq gcmh-idle-delay 5
        gcmh-high-cons-threshold (* 32 1024 1024)
        gcmh-verbose nil)
  (gcmh-mode 1))

(when (and (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (setq native-comp-async-report-warnings-errors 'silent
        native-comp-deferred-compilation t
        native-comp-async-jobs-number 4
        native-compile-prune-cache t))

(setq read-process-output-max (* 4 1024 1024))
(setq process-adaptive-read-buffering nil)

(setq large-file-warning-threshold (* 50 1024 1024))

(setq font-lock-maximum-decoration t
      font-lock-maximum-size (* 1024 1024))
(setq jit-lock-defer-time 0
      jit-lock-stealth-time 0.1
      jit-lock-stealth-nice 0.1)

(setq-default bidi-display-reordering nil
              bidi-paragraph-direction 'left-to-right
              bidi-inhibit-bpa t)

(setq-default truncate-lines t)
(setq truncate-partial-width-windows nil)
(global-so-long-mode 1)

(setq idle-update-delay 0.1
      fast-but-imprecise-scrolling t
      redisplay-skip-fontification-on-input t)

(setq byte-compile-warnings '(not obsolete cl-functions))
(setq warning-suppress-log-types '((comp)))
(setq ad-redefinition-action 'accept)

(use-package benchmark-init
  :defer t
  :commands (benchmark-init/activate benchmark-init/show-durations-tree)
  :config
  (add-hook 'after-init-hook #'benchmark-init/deactivate))

(use-package esup
  :defer t
  :commands esup
  :config
  (setq esup-depth 0))

(add-hook 'emacs-startup-hook
          (lambda ()
            (message "Emacs loaded in %.2fs with %d garbage collections."
                     (float-time (time-subtract after-init-time before-init-time))
                     gcs-done)))

(provide 'init.performance)
