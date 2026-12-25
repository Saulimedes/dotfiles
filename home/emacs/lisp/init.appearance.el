;; -*- lexical-binding: t; -*-
;; push, to keep early-init.el's entries
(push '(width . 130) default-frame-alist)
(push '(height . 40) default-frame-alist)

(setq frame-title-format '("%b - Emacs")
      frame-inhibit-implied-resize t
      frame-resize-pixelwise t)

(use-package fontaine
  :init
  (setq fontaine-presets
        '((regular
           :default-family "OpenMono Nerd"
           :default-weight regular
           :default-height 110
           :variable-pitch-family "OpenMono Nerd"
           :variable-pitch-height 110
           :fixed-pitch-family "OpenMono Nerd"
           :fixed-pitch-weight regular
           :fixed-pitch-height 110
           :line-spacing 0.2))))

(unless (daemonp)
  (when (display-graphic-p)
    (fontaine-set-preset 'regular)))

(setq-default line-spacing 0.2)

;; the daemon's initial frame lacks later faces, so theme switches would abort
(define-advice frame-set-background-mode (:around (orig frame &rest args) my/skip-daemon-initial-frame)
  (unless (equal (terminal-name (frame-terminal frame)) "initial_terminal")
    (apply orig frame args)))

(defvar my/nix-theme-file "~/.config/theme/current/emacs.el"
  "Generated per theme by Nix (theme/default.nix); `theme` switches the symlink.")
(defvar my/nix-theme-dark t "Non-nil when the active Nix theme is dark.")
(defvar my/nix-theme-colors nil "Plist :base00 .. :base0F of the active Nix theme.")

(use-package modus-themes
  :demand t
  :init
  (defvar my/modus-mode-line-overrides
    (quote ((bg-mode-line-active bg-dim)
            (border-mode-line-active bg-dim)
            (bg-mode-line-inactive bg-main)
            (border-mode-line-inactive bg-main)
            (bg-tab-bar bg-dim)
            (bg-tab-current bg-dim)
            (bg-tab-other bg-dim))))
  (setq modus-themes-common-palette-overrides my/modus-mode-line-overrides))

(defun my/blend-hex (fg bg alpha)
  "Mix hex color FG over BG with ALPHA (0-1)."
  (apply #'color-rgb-to-hex
         (append (cl-mapcar (lambda (a b) (+ (* alpha a) (* (- 1 alpha) b)))
                            (color-name-to-rgb fg) (color-name-to-rgb bg))
                 '(2))))

(defun my/nix-theme-overrides ()
  "Map the base16 palette in `my/nix-theme-colors` onto modus palette entries.
Modus colors almost everything (links, prompts, headings, completion matches,
region, mode-line state) from its blue family, so that family becomes the
theme accent; the other hues map to the theme's own hues."
  (cl-flet ((c (k) (plist-get my/nix-theme-colors k)))
    (let* ((bg (c :base00))
           (accent (or (c :accent) (c :base0D)))
           (hues `((red ,(c :base08)) (green ,(c :base0B)) (yellow ,(c :base0A))
                   (blue ,accent) (magenta ,(c :base0E)) (cyan ,(c :base0C)))))
      (append
       my/modus-mode-line-overrides
       `((bg-main ,bg) (bg-dim ,(c :base01)) (bg-alt ,(c :base01))
         (bg-active ,(c :base02)) (bg-inactive ,(c :base01))
         (bg-hover ,(c :base02)) (bg-hover-secondary ,(c :base02))
         (bg-hl-line ,(c :base01)) (bg-region ,(or (c :region) (c :base02)))
         (fg-region ,(or (c :region-fg) (quote unspecified)))
         (bg-completion ,(or (c :region) (c :base02))) (bg-paren-match ,(c :base02))
         (border ,(c :base03))
         (fg-main ,(c :base05)) (fg-dim ,(c :base04)) (fg-alt ,(c :base04))
         (cursor ,accent) (fg-link ,accent) (fg-link-visited ,(c :base0E))
         (fg-prompt ,accent) (fg-completion-match-0 ,accent)
         (modeline-info ,accent) (fg-heading-1 ,accent) (fg-heading-2 ,accent))
       (cl-loop for (hue col) in hues
                append
                `((,hue ,col)
                  (,(intern (format "%s-warmer" hue)) ,col)
                  (,(intern (format "%s-cooler" hue)) ,col)
                  (,(intern (format "%s-faint" hue)) ,(my/blend-hex col (c :base05) 0.75))
                  (,(intern (format "bg-%s-intense" hue)) ,(my/blend-hex col bg 0.40))
                  (,(intern (format "bg-%s-subtle" hue)) ,(my/blend-hex col bg 0.22))
                  (,(intern (format "bg-%s-nuanced" hue)) ,(my/blend-hex col bg 0.09))))))))

(defun my/apply-nix-theme (&rest _)
  "(Re)load the theme the `theme` script selected. Safe to call live."
  (interactive)
  (let ((file (expand-file-name my/nix-theme-file)))
    (when (file-readable-p file)
      (load file nil (quote nomessage)))
    (when my/nix-theme-colors
      (setq modus-themes-common-palette-overrides (my/nix-theme-overrides)))
    (let ((modus-themes-common-palette-overrides
           (if my/nix-theme-dark modus-themes-common-palette-overrides
             my/modus-mode-line-overrides)))
      (load-theme (quote modus-vivendi) t t))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme (if my/nix-theme-dark (quote modus-vivendi) (quote modus-operandi)) t)
    (dolist (f (frame-list))
      (when (display-graphic-p f)
        (set-frame-parameter f (quote background-color) (face-background (quote default) f t))
        (set-frame-parameter f (quote foreground-color) (face-foreground (quote default) f t))))
    (when (fboundp (quote my/tab-hide-brackets)) (my/tab-hide-brackets))
    (when (fboundp (quote my/fix-menu-face)) (my/fix-menu-face))
    (when (fboundp (quote my/ml-window-faces)) (my/ml-window-faces))))
(my/apply-nix-theme)

(defun my/fix-menu-face (&rest _)
  "Lucid toolkit menus don't follow the theme unless `menu' is styled."
  (set-face-attribute 'menu nil
                       :background (face-background 'default nil t)
                       :foreground (face-foreground 'default nil t)))
(my/fix-menu-face)
(add-hook 'after-make-frame-functions #'my/fix-menu-face)

(use-package man
  :ensure nil
  :defer t
  :custom
  (Man-notify-method 'pushy)
  :custom-face
  (Man-overstrike ((t :foreground "#55B5DB" :weight bold)))
  (Man-underline ((t :foreground "#9FCA56" :underline t)))
  (Man-reverse ((t :foreground "#000000" :background "#D4D7D6"))))

(use-package paren
  :ensure nil
  :hook (after-init . show-paren-mode)
  :custom
  (show-paren-when-point-inside-paren t)
  (show-paren-when-point-in-periphery t))

(use-package hl-line
  :ensure nil
  :hook (after-init . global-hl-line-mode))

(use-package pulsar
  :init
  (setq pulsar-pulse t
        pulsar-delay 0.03
        pulsar-iterations 5
        pulsar-face 'pulsar-cyan)
  :config
  (pulsar-global-mode 1))

;; no beacon: flashed on mouse selection, spun CPU in the daemon

(use-package display-line-numbers
  :ensure nil
  :hook ((prog-mode text-mode) . display-line-numbers-mode)
  :config
  (setq display-line-numbers-type 'relative
        display-line-numbers-width-start t))

(use-package highlight-indent-guides
  :hook (prog-mode . highlight-indent-guides-mode)
  :custom
  (highlight-indent-guides-method 'character)
  (highlight-indent-guides-responsive 'top)
  (highlight-indent-guides-delay 0.1))

;; hand-built so each segment's bar and text hover as one

(defface my/ml-hover
  '((t :inherit (bold font-lock-keyword-face)))
  "Recolor for a whole modeline segment (bar and text) under the mouse.")
(defface my/ml-state-normal '((t :inherit link :underline nil :weight bold)) "Meow normal.")
(defface my/ml-state-insert '((t :inherit success :weight bold)) "Meow insert.")
(defface my/ml-state-motion '((t :inherit warning :weight bold)) "Meow motion.")
(defface my/ml-state-keypad '((t :inherit error :weight bold)) "Meow keypad.")
(defface my/ml-state-beacon '((t :inherit font-lock-keyword-face :weight bold)) "Meow beacon.")

(defun my/ml-state-face ()
  (if (bound-and-true-p meow-mode)
      (pcase meow--current-state
        ('insert 'my/ml-state-insert)
        ('motion 'my/ml-state-motion)
        ('keypad 'my/ml-state-keypad)
        ('beacon 'my/ml-state-beacon)
        (_ 'my/ml-state-normal))
    'shadow))

(defun my/ml-bg (active)
  "Modeline background color, for hiding text on it."
  (let ((bg (face-background (if active 'mode-line-active 'mode-line-inactive) nil t)))
    (if (and (stringp bg) (not (string-prefix-p "unspecified" bg)))
        bg
      (if (eq (frame-parameter nil 'background-mode) 'dark) "#000000" "#ffffff"))))

(defun my/ml-seg (text bar-face &optional text-face props)
  "One segment: a thin BAR-FACE bar plus TEXT, hovered as a single unit.
Like the brackets on becker.kiwi links, [ and ] sit in the segment's edge
cells in the background color (invisible, nothing shifts) and the hover face
recolors them into view. TEXT may carry its own faces; TEXT-FACE only fills
in where it has none."
  (let* ((active (mode-line-window-selected-p))
         (hide (list :foreground (my/ml-bg active)))
         (body (copy-sequence text)))
    (cond ((not active) (put-text-property 0 (length body) 'face 'shadow body))
          (text-face (add-face-text-property 0 (length body) text-face t body)))
    (let ((s (concat (propertize "▎" 'face (if active bar-face 'shadow))
                     (propertize "[" 'face hide)
                     body
                     (propertize "]" 'face hide))))
      (add-text-properties 0 (length s) (append '(mouse-face my/ml-hover) props) s)
      ;; plain gap, else neighbors highlight as one region
      (concat s " "))))

(defvar my/ml-buffer-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mode-line mouse-1] #'mode-line-previous-buffer)
    (define-key m [mode-line mouse-3] #'mode-line-next-buffer)
    m))

(defvar my/ml-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mode-line down-mouse-1]
                `(menu-item "Menu Bar" ignore
                            :filter ,(lambda (_) (mouse-menu-major-mode-map))))
    (define-key m [mode-line mouse-2] #'describe-mode)
    m))

(defun my/ml-vcs-click (event)
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (magit-status)))

(defvar my/ml-vcs-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mode-line mouse-1] #'my/ml-vcs-click)
    m))

(defface my/ml-win-number '((t :inherit mode-line-emphasis)) "Window number.")
(defface my/ml-win-name '((t)) "Buffer name.")
(defface my/ml-win-number-inactive '((t :inherit shadow)) "Window number, unselected.")
(defface my/ml-win-name-inactive '((t :inherit shadow)) "Buffer name, unselected.")

(defun my/ml-window-faces ()
  "Color the window block like tmux's window list."
  (when my/nix-theme-colors
    (cl-flet ((c (k) (plist-get my/nix-theme-colors k)))
      (pcase-dolist (`(,face ,fg ,bg ,weight)
                     `((my/ml-win-number ,(c :base00) ,(c :base0B) bold)
                       (my/ml-win-name ,(c :base05) ,(c :base02) normal)
                       (my/ml-win-number-inactive ,(c :base0C) ,(c :base02) normal)
                       (my/ml-win-name-inactive ,(c :base04) unspecified normal)))
        (set-face-attribute face nil :inherit 'unspecified
                            :foreground fg :background bg :weight weight)))))
(my/ml-window-faces)

(defun my/ml-window ()
  "[number]STATE block styled as a tmux window, then buffer and position."
  (let* ((active (mode-line-window-selected-p))
         (name (if active 'my/ml-win-name 'my/ml-win-name-inactive))
         (state (my/ml-state-label))
         (flag (cond (buffer-read-only " \ue0a2")
                     ((and buffer-file-name (buffer-modified-p)) "*")))
         (sep (propertize " | " 'face 'shadow)))
    (concat
     (when (bound-and-true-p winum-mode)
       (propertize (format " %d " (winum-get-number))
                   'face (if active 'my/ml-win-number 'my/ml-win-number-inactive)))
     (unless (string-empty-p state)
       (propertize (concat " " state " ")
                   'face (if active (list (my/ml-state-face) name) name)))
     " "
     (apply #'propertize (buffer-name)
            (list 'face (if active 'bold 'shadow)
                  'mouse-face 'my/ml-hover
                  'help-echo "Buffer name\nmouse-1: Previous buffer\nmouse-3: Next buffer"
                  'local-map my/ml-buffer-map))
     (when flag (propertize flag 'face (if active 'warning 'shadow)))
     sep
     (propertize (format-mode-line "%l:%c %p") 'face 'shadow)
     " ")))

(defun my/ml-state-label ()
  (if (bound-and-true-p meow-mode)
      (pcase meow--current-state
        ('insert "INS") ('motion "MOT") ('keypad "KEY") ('beacon "BCN") (_ "NOR"))
    ""))

(defun my/ml-diagnostics ()
  "Flymake error/warning counts, nil when there are none."
  (when (bound-and-true-p flymake-mode)
    (ignore-errors
      (let ((err 0) (warn 0))
        (dolist (d (flymake-diagnostics))
          (let ((sev (flymake--severity (flymake-diagnostic-type d))))
            (cond ((>= sev (flymake--severity :error)) (cl-incf err))
                  ((>= sev (flymake--severity :warning)) (cl-incf warn)))))
        (when (> (+ err warn) 0)
          (concat (when (> err 0) (propertize (format "✖%d" err) 'face 'error))
                  (when (and (> err 0) (> warn 0)) " ")
                  (when (> warn 0) (propertize (format "▲%d" warn) 'face 'warning))))))))

(defun my/ml-minor-modes ()
  "Names of the active minor modes in the current buffer."
  (let (names)
    (dolist (m minor-mode-alist)
      (let ((sym (car m)))
        (when (and (boundp sym) (symbol-value sym)
                   (not (memq sym '(semantic-minor-modes-format override-global-mode))))
          (push (replace-regexp-in-string "-mode\\'" "" (symbol-name sym)) names))))
    (nreverse names)))

(defvar my/ml-minor-map
  (let ((m (make-sparse-keymap)))
    (define-key m [mode-line down-mouse-1] mode-line-mode-menu)
    m))

(defun my/ml-project ()
  (when (and (bound-and-true-p projectile-mode)
             (not (file-remote-p default-directory))
             (projectile-project-p))
    (projectile-project-name)))

(defun my/ml-encoding ()
  "Coding system name, only when it is not plain UTF-8."
  (let ((cs (symbol-name (or buffer-file-coding-system 'utf-8))))
    (unless (string-match-p "\\`\\(utf-8\\|undecided\\|prefer-utf-8\\)" cs)
      cs)))

(defun my/ml-left ()
  (concat
   (my/ml-window)
   (when-let* ((proj (my/ml-project)))
     (my/ml-seg proj 'shadow))
   (when-let* ((diag (my/ml-diagnostics)))
     (my/ml-seg diag 'error))))

(defun my/ml-right ()
  (concat
   (when defining-kbd-macro (my/ml-seg "REC" 'error 'error))
   (when (use-region-p)
     (my/ml-seg (format "%d sel" (abs (- (region-end) (region-beginning)))) 'warning))
   (when (buffer-narrowed-p) (my/ml-seg "narrow" 'warning))
   (when-let* ((host (file-remote-p default-directory 'host)))
     (my/ml-seg (concat "@" host) 'warning 'warning))
   (when-let* ((proc (and mode-line-process
                          (string-trim (format-mode-line mode-line-process))))
               (_ (not (string-empty-p proc))))
     (my/ml-seg proc 'shadow))
   (when-let* ((enc (my/ml-encoding)))
     (my/ml-seg enc 'warning))
   (when-let* ((clock (bound-and-true-p org-mode-line-string))
               (_ (not (string-empty-p (string-trim (substring-no-properties clock))))))
     (my/ml-seg (string-trim (substring-no-properties clock)) 'warning))
   (when (bound-and-true-p eglot--managed-mode)
     (my/ml-seg "LSP" 'success))
   (when-let* ((minors (my/ml-minor-modes)))
     (my/ml-seg (format "⚙ %d" (length minors)) 'shadow nil
                (list 'help-echo (concat "Minor modes:\n" (string-join minors ", ")
                                         "\nmouse-1: toggle menu")
                      'local-map my/ml-minor-map)))
   (when (and vc-mode buffer-file-name)
     (my/ml-seg (concat "\ue0a0 " (replace-regexp-in-string
                                   "^ *[A-Za-z]+[-:]" "" (substring-no-properties vc-mode)))
                'success nil
                (list 'help-echo "mouse-1: Magit status" 'local-map my/ml-vcs-map)))
   (my/ml-seg (substring-no-properties (format-mode-line mode-name))
              'font-lock-keyword-face nil
              (list 'help-echo "Major mode\nmouse-1: Mode menu\nmouse-2: Describe mode"
                    'local-map my/ml-mode-map))))

(defun my/ml-render ()
  (let ((right (string-trim-right (my/ml-right))))
    (concat (my/ml-left)
            (propertize " " 'display
                        `((space :align-to (- (+ right right-fringe right-margin)
                                              ,(string-width right)))))
            right)))

(setq-default mode-line-format '(:eval (my/ml-render)))

;; theme's dark fg is illegible on its blue bg
(defun my/fix-highlight-face (&rest _)
  (set-face-attribute 'highlight nil :foreground "#ffffff"))
(my/fix-highlight-face)
(add-hook 'after-make-frame-functions #'my/fix-highlight-face)

(use-package spacious-padding
  :config
  (setq spacious-padding-widths
        '(:internal-border-width 0
          :header-line-width 4
          :mode-line-width 0
          :tab-width 4
          :right-divider-width 16
          :scroll-bar-width 0
          :fringe-width 8))
  (unless (daemonp)
    (spacious-padding-mode 1)))

(use-package solaire-mode
  :config
  (unless (daemonp)
    (solaire-global-mode +1)))

(defun my/show-git-blame ()
  "Show git blame info for current line in minibuffer."
  (interactive)
  (when (and buffer-file-name
             (file-exists-p buffer-file-name)
             (not (file-remote-p buffer-file-name))
             (vc-git-root buffer-file-name))
    (let* ((line-number (line-number-at-pos (point)))
           (file-name (buffer-file-name))
           (git-cmd (format "git blame -L %d,%d --porcelain %s"
                            line-number line-number file-name))
           (git-output (with-temp-buffer
                         (call-process-shell-command git-cmd nil t nil)
                         (buffer-string))))
      (if (string-match "^\\([^ ]+\\) \\([^(]*\\)(\\(.*\\)) \\([0-9]+\\) \\([0-9]+\\).*\n.*\nsummary \\(.*\\)" git-output)
          (let ((commit-hash (match-string 1 git-output))
                (author (match-string 3 git-output))
                (summary (match-string 6 git-output)))
            (unless (string= commit-hash "0000000000000000000000000000000000000000")
              (message "Blame: %s - %s (%s)" author summary (substring commit-hash 0 8))))
        (message "No git blame info for this line")))))

(global-set-key (kbd "C-c g b") 'my/show-git-blame)

(use-package ligature
  :config
  (global-ligature-mode t)
  (ligature-set-ligatures 't '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
                             ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
                             "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
                             "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
                             "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
                             "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
                             "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
                             "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
                             ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
                             "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
                             "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
                             "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
                             "\\\\" "://"
                             "/\\" "=:" "\\/" "tt" "!!!" "&&&" "..=" "/**"
                             ";;;" "|->" "|||"
                             "!~" "&=" ":?" "=~" "&&=" "//=" ":?>" "<-|" "<:<" "<=|"
                             "=<=" "=>=" "??=" "???" "|=>" "||-" "--}}" "<#--" "{{--"
                             "<!---" "Ef" "Et" "Hf" "Ht" "ff" "fff"
                             "th" "fi" "fl" "ft" "ffi" "ffl" "ri")))

(use-package page-break-lines
  :if (display-graphic-p))

(defface my/tab-bracket '((t :inherit link :underline nil :weight bold))
  "Brackets of the selected tab.")
(defface my/tab-current '((t :weight bold))
  "Name of the selected tab.")
(defface my/tab-inactive '((t :inherit shadow))
  "Name of other tabs.")
(defface my/tab-hidden '((t))
  "Brackets of other tabs, in the background color until hovered.")

(defun my/tab-hide-brackets (&rest _)
  (dolist (frame (frame-list))
    (let ((bg (face-background 'tab-bar frame 'default)))
      (when (and (stringp bg) (not (string-prefix-p "unspecified" bg)))
        (ignore-errors
          (set-face-attribute 'my/tab-hidden frame :foreground bg))))))
(dolist (hook '(enable-theme-functions after-make-frame-functions))
  (add-hook hook #'my/tab-hide-brackets 90))

(defun my/tab-bracketed (name selected base)
  "Wrap NAME in brackets, visible if SELECTED, on top of face BASE."
  (let* ((s (concat "[" name "]"))
         (end (length s))
         (text (if selected 'my/tab-current 'my/tab-inactive))
         (bracket (if selected 'my/tab-bracket 'my/tab-hidden)))
    (add-face-text-property 0 end base t s)
    (add-face-text-property 1 (1- end) text nil s)
    (add-face-text-property 0 1 bracket nil s)
    (add-face-text-property (1- end) end bracket nil s)
    s))

(defun my/tab-bar-brackets (name tab _i)
  (let* ((selected (eq (car tab) 'current-tab))
         (s (my/tab-bracketed name selected
                              (funcall tab-bar-tab-face-function tab))))
    (unless selected
      (put-text-property 0 (length s) 'mouse-face 'my/ml-hover s))
    s))

(with-eval-after-load 'tab-bar
  (setq tab-bar-tab-name-format-functions
        '(tab-bar-tab-name-format-hints
          tab-bar-tab-name-format-close-button
          my/tab-bar-brackets)))

(defun my/tab-line-brackets (tab tabs)
  (let* ((name (tab-line-tab-name-format-default tab tabs))
         (last (1- (length name)))
         (selected (get-text-property 0 'selected name))
         (s (my/tab-bracketed name selected (get-text-property 0 'face name)))
         (end (length s)))
    ;; brackets need the tab's keymap too
    (dolist (pos (list (cons 0 0) (cons (1- end) last)))
      (let ((props (copy-sequence (text-properties-at (cdr pos) name))))
        (cl-remf props 'face)
        (add-text-properties (car pos) (1+ (car pos)) props s)))
    (put-text-property 0 end 'mouse-face (unless selected 'my/ml-hover) s)
    s))

(use-package tab-line
  :ensure nil
  :init
  (setq tab-line-close-button-show t
        tab-line-new-button-show nil
        tab-line-separator " "
        tab-line-tab-name-format-function #'my/tab-line-brackets
        tab-line-tab-face-functions '(tab-line-tab-face-modified)
        tab-line-tab-name-truncated-max 20)
  :config
  (unless (daemonp)
    (if (display-graphic-p)
        (global-tab-line-mode 1)
      (global-tab-line-mode -1)))
  (setq tab-line-exclude-modes
        '(special-mode completion-list-mode help-mode
          messages-buffer-mode magit-mode))
  (defun my/tab-line-buffer-group (buffer)
    "Group tabs by project."
    (with-current-buffer buffer
      (if-let* ((proj (and (fboundp 'projectile-project-root)
                          (projectile-project-root))))
          proj
        "general")))
  (setq tab-line-tabs-buffer-group-function #'my/tab-line-buffer-group)
  (setq tab-line-tabs-function #'tab-line-tabs-buffer-groups)
)

(use-package breadcrumb
  :config
  (unless (daemonp)
    (breadcrumb-mode 1)))

(use-package symbol-overlay
  :hook (prog-mode . symbol-overlay-mode)
  :bind (:map symbol-overlay-mode-map
              ("M-i" . symbol-overlay-put)
              ("M-n" . symbol-overlay-switch-forward)
              ("M-p" . symbol-overlay-switch-backward)
              ("M-c" . symbol-overlay-remove-all)))

(use-package rainbow-mode
  :diminish
  :hook ((css-mode scss-mode html-mode web-mode) . rainbow-mode))

(use-package visual-fill-column)

(use-package saveplace
  :ensure nil
  :init
  (setq save-place-file (expand-file-name "places" emacs-cache-directory))
  :config
  (save-place-mode 1))

(defun my/terminal-dark-faces (frame)
  "Paint tty FRAME with `modus-vivendi', whatever theme GUI frames use.
Themes are global, faces are not: the dark theme is loaded without enabling
it and its face specs are applied to FRAME only. The kitty window is dark,
so the light theme there means black text on black and a light-gray mode
line. Enabling or disabling a theme recalculates every frame's faces, so this
also runs from the theme hooks below. \"unspecified-bg\" is the Emacs sentinel for
\"use the terminal's own background\"; the symbol `unspecified' would only
inherit."
  (unless (get 'modus-vivendi 'theme-settings)
    (load-theme 'modus-vivendi t t))
  (dolist (entry (get 'modus-vivendi 'theme-settings))
    (when (eq (car entry) 'theme-face)
      (let ((face (nth 1 entry)))
        (face-spec-reset-face face frame)
        (face-spec-set-2 face frame (face-spec-choose (nth 3 entry) frame)))))
  (set-face-attribute 'default frame :background "unspecified-bg")
  (set-frame-parameter frame 'background-mode 'dark)
  ;; modus fakes the border with an underline, drawn under text on a tty
  (dolist (face '(mode-line mode-line-active mode-line-inactive))
    (set-face-attribute face frame :underline nil :box nil)))

(defun my/terminal-refresh-faces (&rest _)
  (dolist (frame (frame-list))
    (when (and (eq (framep frame) t) (frame-parameter frame 'my/tty-dark))
      (my/terminal-dark-faces frame))))
;; disabling the old theme recalculates faces too
(dolist (hook '(enable-theme-functions disable-theme-functions
                modus-themes-after-load-theme-hook))
  (add-hook hook #'my/terminal-refresh-faces))

(defun my/terminal-setup ()
  "Configure Emacs for terminal frames: dark faces on the terminal's background."
  (unless (display-graphic-p)
    (set-frame-parameter nil 'my/tty-dark t)
    (my/terminal-dark-faces (selected-frame))
    ;; hl-line still tints on some terminals
    (global-hl-line-mode -1)
    (when (bound-and-true-p spacious-padding-mode)
      (spacious-padding-mode -1))
    (when (bound-and-true-p breadcrumb-mode)
      (breadcrumb-mode -1))
    (when (bound-and-true-p solaire-global-mode)
      (solaire-global-mode -1))
    (global-tab-line-mode -1)
    (xterm-mouse-mode 1)))

(defun my/setup-frame (frame)
  "Apply GUI/terminal-specific tweaks per frame type.
The graphical branch matches the frame chrome (visible briefly before
the theme paints the buffer) to the current theme's actual colors, read
live rather than hardcoded - stays correct across theme switches.
Both foreground and background: `early-init.el' hard-codes both in
`default-frame-alist' (white-on-black, to avoid a flash-of-white on the
old dark theme) as the very first values a new frame gets, before any
theme loads. A frame's `default' face background does get corrected by
the theme itself once it paints, but the *foreground* half of that
stale pair doesn't reliably get overridden the same way - faces that
plainly inherit `default' (like `my/dashboard-item') were rendering
white-on-light and unreadable under doom-earl-grey until this also
set foreground-color explicitly, not just background-color."
  (if (frame-parameter frame 'window-system)
      (progn
        (set-frame-parameter frame 'background-color
                              (face-background 'default frame t))
        (set-frame-parameter frame 'foreground-color
                              (face-foreground 'default frame t))
        (force-mode-line-update t))
    ;; FRAME, never nil: nil would change every frame
    (with-selected-frame frame
      (my/terminal-setup)
      (force-mode-line-update t))))

(add-hook 'after-make-frame-functions #'my/setup-frame)

(unless (daemonp)
  (add-hook 'window-setup-hook
            (lambda () (my/setup-frame (selected-frame)))))

(when (daemonp)
  (defvar my/daemon-display-initialized nil)
  (add-hook 'server-after-make-frame-hook
            (lambda ()
              (when (and (display-graphic-p)
                         (not my/daemon-display-initialized))
                (setq my/daemon-display-initialized t)
                (fontaine-set-preset 'regular)
                (spacious-padding-mode 1)
                (solaire-global-mode +1)
                (breadcrumb-mode 1)
                (global-tab-line-mode 1)
                (my/setup-frame (selected-frame))))))

(provide 'init.appearance)
