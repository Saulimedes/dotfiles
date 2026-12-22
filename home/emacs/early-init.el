;; -*- lexical-binding: t; -*-

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

(when (featurep 'native-compile)
  (setq native-comp-deferred-compilation nil
        native-comp-async-report-warnings-errors 'silent))

(setq package-enable-at-startup nil)

(defvar my/file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

;; GC is managed by gcmh-mode in init.performance.el
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist my/file-name-handler-alist)))

(setq inhibit-startup-message t
      inhibit-startup-echo-area-message user-login-name
      inhibit-default-init t
      initial-scratch-message nil)

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(horizontal-scroll-bars) default-frame-alist)

;; some terminals need this
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(when (fboundp 'menu-bar-mode) (menu-bar-mode -1))
(when (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(when (fboundp 'tooltip-mode) (tooltip-mode -1))

;; avoid unstyled flash
(setq-default mode-line-format nil)

(setq frame-title-format '("%b - Emacs")
      frame-inhibit-implied-resize t
      frame-resize-pixelwise t)

;; No frame colors here: theme unknown yet, my/setup-frame sets them.

(setq gamegrid-user-score-file-directory "/dev/null"
      tetris-score-file "/dev/null"
      snake-score-file "/dev/null")

(defun my/suppress-game-dir-warning (orig-fn format-string &rest args)
  "Suppress Emacs game dir permission warnings."
  (unless (and (stringp format-string)
               (string-match-p "game dir.*Permission denied" format-string))
    (apply orig-fn format-string args)))
(advice-add 'message :around #'my/suppress-game-dir-warning)

(setq native-comp-async-report-warnings-errors 'silent)
(setq byte-compile-warnings '(not obsolete))

(defvar emacs-cache-directory (expand-file-name "~/.cache/emacs/")
  "Directory for Emacs cache files.")
(make-directory emacs-cache-directory t)

(setq user-emacs-directory emacs-cache-directory)

;; Local variables:
;; no-byte-compile: t
;; End:
