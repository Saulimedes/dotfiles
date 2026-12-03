;; -*- lexical-binding: t; -*-
;; Modern dashboard with project workflow integration

(defgroup my/dashboard nil
  "Dashboard settings."
  :group 'convenience)

(defvar my/dashboard-buffer-name "*Dashboard*"
  "Name of the dashboard buffer.")

;; ============================================================
;; Faces
;; ============================================================
(defface my/dashboard-banner
  '((t :inherit font-lock-keyword-face :height 1.3))
  "Face for dashboard banner.")

(defface my/dashboard-subtitle
  '((t :inherit shadow :height 1.0))
  "Face for dashboard subtitle.")

(defface my/dashboard-heading
  '((t :inherit font-lock-type-face :height 1.1 :weight bold))
  "Face for dashboard section headings.")

(defface my/dashboard-separator
  '((t :inherit shadow))
  "Face for visual separators.")

(defface my/dashboard-item
  '((t :inherit default))
  "Face for dashboard items.")

(defface my/dashboard-shortcut
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for dashboard shortcuts.")

(defface my/dashboard-path
  '((t :inherit shadow :height 0.85))
  "Face for file paths.")

(defface my/dashboard-badge
  '((t :inherit font-lock-builtin-face :weight bold))
  "Face for project badges.")

(defface my/dashboard-dim
  '((t :inherit shadow))
  "Face for de-emphasized text.")

(defface my/dashboard-quote
  '((t :inherit shadow :slant italic))
  "Face for the dashboard quote.")

(defface my/dashboard-quote-bar
  '((t :inherit shadow))
  "Face for the blockquote-style bar to the left of the dashboard quote.")

(defface my/dashboard-quote-author
  '((t :inherit shadow :slant italic))
  "Face for the dashboard quote's attribution line.")

(defvar my/dashboard-quotes-file (expand-file-name "~/.emacs.d/quotes.txt")
  "Path to the newline-delimited quotes file for the dashboard.")

(defvar my/dashboard-banner-image (expand-file-name "~/.emacs.d/snoopy.png")
  "Path to the dashboard banner image, used in GUI frames only.")

(defvar my/dashboard-items
  '((projects . 6)
    (recents . 6)
    (agenda . 4)
    (roam . 5))
  "Items to show on dashboard with counts.")

;; ============================================================
;; Helper functions
;; ============================================================

(defun my/dashboard--insert-centered (text)
  "Insert TEXT centered in the window."
  (let* ((width (window-width))
         (visible-len (string-width text))
         (pad (max 0 (/ (- width visible-len) 4))))
    (insert (make-string pad ?\s))
    (insert text)))

(defconst my/dashboard--footer-text
  "[f] find  [d] files  [p] project  [r] recent  [a] agenda  [m] magit  [t] term  [v] vterm  [c] capture  [s] config  [g] refresh  [q] quit"
  "Plain-text mirror of the footer quick-actions line, for measuring width.")

(defun my/dashboard--insert-separator ()
  "Insert a subtle separator line, as wide as the footer quick-actions line."
  (insert "    ")
  (insert (propertize (make-string (string-width my/dashboard--footer-text) ?─) 'face 'my/dashboard-separator))
  (insert "\n"))

(defun my/dashboard--random-quote ()
  "Return a random line from `my/dashboard-quotes-file', or nil."
  (when (file-exists-p my/dashboard-quotes-file)
    (with-temp-buffer
      (insert-file-contents my/dashboard-quotes-file)
      (let ((lines (split-string (buffer-string) "\n" t)))
        (when lines
          (nth (random (length lines)) lines))))))

(defun my/dashboard--split-quote-attribution (text)
  "Split TEXT into (QUOTE . AUTHOR) if it ends with a \" — Name\" attribution,
else (TEXT . nil). Only em-dash is treated as an attribution marker - plain
hyphens are used too inconsistently elsewhere in the quotes file to trust."
  (if (string-match "\\(.*\\) — \\([A-Z][^—\n]\\{1,40\\}\\)\\'" text)
      (cons (string-trim (match-string 1 text)) (string-trim (match-string 2 text)))
    (cons text nil)))

(defun my/dashboard--insert-quote ()
  "Insert a random quote, wrapped to fit the window, with a single leading
marker glyph on its first line only (no per-line bar to keep visually
connected across wraps). If it has a detected attribution, show it
right-aligned on the line below instead of inline."
  (when-let* ((raw (my/dashboard--random-quote)))
    (let* ((fill-prefix "      ")
           (fill-column (max 40 (- (window-width) 10)))
           (split (my/dashboard--split-quote-attribution raw))
           (quote (car split))
           (author (cdr split))
           (block-start (point)))
      (insert fill-prefix)
      (let ((start (point)))
        (insert (propertize quote 'face 'my/dashboard-quote))
        (fill-region start (point)))
      (when author
        (insert "\n")
        (let* ((label (concat "— " author))
               (pad-width (max 0 (- fill-column (string-width label) (string-width fill-prefix)))))
          (insert fill-prefix)
          (insert (make-string pad-width ?\s))
          (insert (propertize label 'face 'my/dashboard-quote-author))))
      (save-excursion
        (goto-char block-start)
        (forward-char 4)
        (delete-char 1)
        (insert (if (fboundp 'nerd-icons-faicon)
                    (nerd-icons-faicon "nf-fa-quote_left" :face 'my/dashboard-heading :height 1.1)
                  (propertize "❝" 'face 'my/dashboard-heading)))))
    (insert "\n")))

(defun my/dashboard--section-icon (section)
  "Return icon for SECTION if nerd-icons available."
  (if (fboundp 'nerd-icons-mdicon)
      (pcase section
        ('recents (nerd-icons-mdicon "nf-md-file_document_multiple"))
        ('projects (nerd-icons-mdicon "nf-md-folder_multiple"))
        ('agenda (nerd-icons-mdicon "nf-md-calendar_check"))
        ('roam (nerd-icons-mdicon "nf-md-notebook_multiple"))
        ('bookmarks (nerd-icons-mdicon "nf-md-bookmark_multiple"))
        (_ ""))
    ""))

(defun my/dashboard--file-icon (file)
  "Return icon for FILE if nerd-icons available."
  (if (fboundp 'nerd-icons-icon-for-file)
      (concat (nerd-icons-icon-for-file file) " ")
    ""))

;; ============================================================
;; Section renderers
;; ============================================================

(defun my/dashboard--insert-recents (count)
  "Insert COUNT recent files."
  (require 'recentf)
  (recentf-mode 1)
  (when recentf-list
    (let ((files (seq-take (seq-filter #'file-exists-p recentf-list) count))
          (idx 0))
      (dolist (file files)
        (let* ((short-name (abbreviate-file-name file))
               (dir (propertize (file-name-directory short-name) 'face 'my/dashboard-path))
               (name (file-name-nondirectory short-name))
               (key (if (< idx 9) (number-to-string (1+ idx)) nil)))
          (insert "      ")
          (when key
            (insert (propertize (format "%s " key) 'face 'my/dashboard-shortcut))
            (local-set-key (kbd key)
                           (let ((f file)) (lambda () (interactive) (find-file f)))))
          (insert (my/dashboard--file-icon file))
          (insert-text-button name
                              'action (lambda (_) (find-file file))
                              'follow-link t
                              'face 'my/dashboard-item
                              'help-echo file)
          (insert "  ")
          (insert dir)
          (insert "\n")
          (setq idx (1+ idx)))))))

(defun my/dashboard--insert-projects (count)
  "Insert COUNT recent projects with quick actions."
  (let ((projects (cond
                   ((and (fboundp 'projectile-relevant-known-projects)
                         (bound-and-true-p projectile-mode))
                    (seq-take (projectile-relevant-known-projects) count))
                   ((fboundp 'project-known-project-roots)
                    (seq-take (project-known-project-roots) count))
                   (t nil))))
    (if (not projects)
        (progn
          (insert "      ")
          (insert (propertize "No projects yet. Press 'n' to create one." 'face 'shadow))
          (insert "\n"))
      (dolist (proj projects)
        (let* ((name (file-name-nondirectory (directory-file-name proj)))
               (short-path (abbreviate-file-name proj))
               (has-envrc (file-exists-p (expand-file-name ".envrc" proj)))
               (has-flake (file-exists-p (expand-file-name "flake.nix" proj)))
               (has-git (file-exists-p (expand-file-name ".git" proj))))
          (insert "      ")
          (insert (if (fboundp 'nerd-icons-mdicon)
                      (concat (cond
                               (has-flake (nerd-icons-mdicon "nf-md-nix"))
                               (has-git (nerd-icons-mdicon "nf-md-git"))
                               (t (nerd-icons-mdicon "nf-md-folder")))
                              " ")
                    ""))
          (insert-text-button name
                              'action (lambda (_)
                                        (let ((default-directory proj))
                                          (if (fboundp 'projectile-switch-project-by-name)
                                              (projectile-switch-project-by-name proj)
                                            (project-find-file))))
                              'follow-link t
                              'face 'my/dashboard-item
                              'help-echo proj)
          (when has-envrc
            (insert (propertize " env" 'face 'my/dashboard-badge)))
          (when has-flake
            (insert (propertize " nix" 'face 'my/dashboard-badge)))
          (insert "  ")
          (insert (propertize short-path 'face 'my/dashboard-path))
          (insert "\n"))))))

(defun my/dashboard--insert-agenda (count)
  "Insert COUNT agenda items."
  (when (and (fboundp 'org-agenda-get-day-entries)
             (boundp 'org-agenda-files)
             org-agenda-files)
    (require 'org-agenda)
    (let* ((today (calendar-current-date))
           (entries (ignore-errors
                      (org-agenda-get-day-entries
                       (org-agenda-files nil 'ifmode)
                       today))))
      (if entries
          (let ((items (seq-take entries count)))
            (dolist (entry items)
              (let ((txt (get-text-property 0 'txt entry)))
                (insert "      ")
                (insert (if (fboundp 'nerd-icons-mdicon)
                            (concat (nerd-icons-mdicon "nf-md-checkbox_blank_outline") " ")
                          "- "))
                (insert (propertize (or txt "Unknown") 'face 'my/dashboard-item))
                (insert "\n"))))
        (insert "      ")
        (insert (propertize "No agenda items for today" 'face 'shadow))
        (insert "\n")))))

(defun my/dashboard--roam-directory ()
  "Return the org-roam notes directory without loading org-roam.
`org-roam-directory' is only set once org-roam loads, which the dashboard
should not trigger, so fall back to the same path as init.org.el."
  (or (bound-and-true-p org-roam-directory)
      (expand-file-name "roam" (or (bound-and-true-p org-directory)
                                   "~/Documents/org"))))

(defun my/dashboard--roam-title (file)
  "Return the #+title of the org-roam note FILE, or its base name."
  (or (ignore-errors
        (with-temp-buffer
          (insert-file-contents file nil 0 2048)
          (when (re-search-forward "^#\\+title:[ \t]*\\(.+\\)$" nil t)
            (string-trim (match-string 1)))))
      (file-name-base file)))

(defun my/dashboard--roam-recent-notes (count)
  "Return the COUNT most recently modified org-roam notes as (FILE . MTIME).
Reads the files directly instead of the org-roam database, so the dashboard
does not have to load org-roam or open sqlite at startup."
  (let ((dir (my/dashboard--roam-directory)))
    (when (file-directory-p dir)
      (seq-take
       (sort (mapcar (lambda (f)
                       (cons f (file-attribute-modification-time (file-attributes f))))
                     (directory-files-recursively dir "\\`[^.].*\\.org\\'"))
             (lambda (a b) (time-less-p (cdr b) (cdr a))))
       count))))

(defun my/dashboard--insert-roam (count)
  "Insert the COUNT most recently modified org-roam notes."
  (let ((notes (my/dashboard--roam-recent-notes count)))
    (if (not notes)
        (progn
          (insert "      ")
          (insert (propertize "No notes yet. Press 'o' to create one." 'face 'shadow))
          (insert "\n"))
      (dolist (note notes)
        (let ((file (car note)))
          (insert "      ")
          (insert (my/dashboard--file-icon file))
          (insert-text-button (my/dashboard--roam-title file)
                              'action (lambda (_) (find-file file))
                              'follow-link t
                              'face 'my/dashboard-item
                              'help-echo file)
          (insert "  ")
          (insert (propertize (format-time-string "%Y-%m-%d" (cdr note))
                              'face 'my/dashboard-path))
          (insert "\n"))))))

;; ============================================================
;; Celestial / planetary section
;; ============================================================

;; Location: Weilheim in Oberbayern
(setq calendar-latitude 47.84
      calendar-longitude 11.14
      calendar-location-name "Weilheim, DE")

(defvar my/zodiac-signs
  '((0 . "Aries") (30 . "Taurus") (60 . "Gemini") (90 . "Cancer")
    (120 . "Leo") (150 . "Virgo") (180 . "Libra") (210 . "Scorpio")
    (240 . "Sagittarius") (270 . "Capricorn") (300 . "Aquarius") (330 . "Pisces"))
  "Zodiac signs by ecliptic longitude degree.")

(defvar my/zodiac-symbols
  '("Aries" "Taurus" "Gemini" "Cancer" "Leo" "Virgo"
    "Libra" "Scorpio" "Sagittarius" "Capricorn" "Aquarius" "Pisces")
  "Zodiac sign names in order.")

(defvar my/planetary-days
  '((0 . ("Sun" "Sol"))
    (1 . ("Moon" "Luna"))
    (2 . ("Mars" "Tyr"))
    (3 . ("Mercury" "Woden"))
    (4 . ("Jupiter" "Thor"))
    (5 . ("Venus" "Freya"))
    (6 . ("Saturn" "Saturn")))
  "Day of week to ruling planet.")

(defvar my/planetary-hour-sequence
  '("Saturn" "Jupiter" "Mars" "Sun" "Venus" "Mercury" "Moon")
  "Chaldean order of planetary hours.")

(defun my/celestial--sun-sign ()
  "Return current sun zodiac sign."
  (require 'solar)
  (let* ((exact-time (decode-time))
         (day (nth 3 exact-time))
         (month (nth 4 exact-time))
         (year (nth 5 exact-time))
         (lng (ignore-errors
                (solar-longitude
                 (calendar-astro-from-absolute
                  (calendar-absolute-from-gregorian
                   (list month day year)))))))
    (if lng
        (let ((sign "Pisces"))
          (dolist (entry my/zodiac-signs sign)
            (when (>= lng (car entry))
              (setq sign (cdr entry)))))
      "unknown")))

(defun my/celestial--moon-phase-info ()
  "Return (PHASE-NAME DAYS-TO-NEXT NEXT-TYPE) for current moon."
  (require 'lunar)
  (let* ((now (decode-time))
         (month (nth 4 now))
         (year (nth 5 now))
         (today (calendar-absolute-from-gregorian
                 (list month (nth 3 now) year)))
         (phases (lunar-phase-list month year))
         (next-phase nil)
         (prev-phase nil))
    ;; Find surrounding phases
    (dolist (phase phases)
      (let ((phase-abs (calendar-absolute-from-gregorian (car phase))))
        (if (<= phase-abs today)
            (setq prev-phase phase)
          (unless next-phase
            (setq next-phase phase)))))
    ;; If no next phase found, check next month
    (unless next-phase
      (let* ((next-month (if (= month 12) 1 (1+ month)))
             (next-year (if (= month 12) (1+ year) year)))
        (dolist (phase (lunar-phase-list next-month next-year))
          (let ((phase-abs (calendar-absolute-from-gregorian (car phase))))
            (when (and (> phase-abs today) (not next-phase))
              (setq next-phase phase))))))
    (let* ((next-abs (when next-phase
                       (calendar-absolute-from-gregorian (car next-phase))))
           (days-to (when next-abs (- next-abs today)))
           (next-type (when next-phase (nth 2 next-phase)))
           ;; 0=new 1=first-quarter 2=full 3=last-quarter
           (prev-type (if prev-phase (nth 2 prev-phase) 0))
           (phase-name (pcase prev-type
                         (0 "New Moon (waxing)")
                         (1 "First Quarter (waxing)")
                         (2 "Full Moon (waning)")
                         (3 "Last Quarter (waning)")
                         (_ "Unknown")))
           (moon-icon (pcase prev-type
                        (0 "nf-md-moon_new")
                        (1 "nf-md-moon_first_quarter")
                        (2 "nf-md-moon_full")
                        (3 "nf-md-moon_last_quarter")
                        (_ "nf-md-moon_waning_crescent")))
           (next-name (pcase next-type
                        (0 "New Moon")
                        (1 "First Quarter")
                        (2 "Full Moon")
                        (3 "Last Quarter")
                        (_ "?"))))
      (list phase-name days-to next-name moon-icon))))

(defun my/celestial--planetary-hour ()
  "Return (PLANET HOUR-NUM) for current planetary hour."
  (require 'solar)
  (let* ((now (decode-time))
         (month (nth 4 now))
         (day (nth 3 now))
         (year (nth 5 now))
         (dow (nth 6 now))
         (current-minutes (+ (* (nth 2 now) 60) (nth 1 now)))
         (date (list month day year))
         (solar-data (ignore-errors (solar-sunrise-sunset date)))
         (sunrise-time (when solar-data (car (car solar-data))))
         (sunset-time (when solar-data (car (cadr solar-data)))))
    (if (and sunrise-time sunset-time)
        (let* ((sunrise-min (round (* sunrise-time 60)))
               (sunset-min (round (* sunset-time 60)))
               (day-length (- sunset-min sunrise-min))
               (night-length (- 1440 day-length))
               (day-hour-len (/ (float day-length) 12))
               (night-hour-len (/ (float night-length) 12))
               ;; Starting planet index in Chaldean sequence for each day
               ;; Sun=0 Mon=1 Tue=2 etc -> Chaldean start indices
               (day-starts '(3 6 2 5 1 4 0)) ;; Sun Mon Tue Wed Thu Fri Sat
               (start-idx (nth dow day-starts))
               (is-day (and (>= current-minutes sunrise-min)
                            (< current-minutes sunset-min)))
               (hour-num (if is-day
                             (floor (/ (- current-minutes sunrise-min) day-hour-len))
                           (if (>= current-minutes sunset-min)
                               (+ 12 (floor (/ (- current-minutes sunset-min) night-hour-len)))
                             (+ 12 (floor (/ (+ (- 1440 sunset-min) current-minutes)
                                             night-hour-len))))))
               (planet-idx (mod (+ start-idx hour-num) 7))
               (planet (nth planet-idx my/planetary-hour-sequence)))
          (list planet (1+ (mod hour-num 12)) is-day))
      (list "unknown" 0 t))))

;; ============================================================
;; Main dashboard
;; ============================================================

(defvar my/moon-sigils
  ;; Emoji moon-phase glyphs, not plain geometric-shapes-block circles: the
  ;; latter render tiny (BerkeleyMono draws them at bullet-point size), while
  ;; emoji codepoints fall back to a color emoji font at full glyph size,
  ;; matching the zodiac/planet symbols' visual weight.
  '((0 . "🌑")   ; new moon
    (1 . "🌓")   ; first quarter
    (2 . "🌕")   ; full moon
    (3 . "🌗"))  ; last quarter
  "Moon phase sigils.")

(defvar my/zodiac-glyphs
  '(("Aries" . "♈") ("Taurus" . "♉") ("Gemini" . "♊") ("Cancer" . "♋")
    ("Leo" . "♌") ("Virgo" . "♍") ("Libra" . "♎") ("Scorpio" . "♏")
    ("Sagittarius" . "♐") ("Capricorn" . "♑") ("Aquarius" . "♒") ("Pisces" . "♓"))
  "Unicode zodiac glyphs.")

(defvar my/planet-glyphs
  '(("Sun" . "☉") ("Moon" . "☽") ("Mars" . "♂") ("Mercury" . "☿")
    ("Jupiter" . "♃") ("Venus" . "♀") ("Saturn" . "♄"))
  "Unicode planet glyphs.")

(defun my/zodiac-glyph (name)
  "Get zodiac glyph for NAME."
  (or (cdr (assoc name my/zodiac-glyphs)) "?"))

(defun my/planet-glyph (name)
  "Get planet glyph for NAME."
  (or (cdr (assoc name my/planet-glyphs)) "?"))

(defun my/celestial--current-house ()
  "Return the current astrological house (1-12) based on time of day.
Uses the Placidus-like approximation: house 1 starts at sunrise."
  (require 'solar)
  (let* ((now (decode-time))
         (date (list (nth 4 now) (nth 3 now) (nth 5 now)))
         (current-minutes (+ (* (nth 2 now) 60) (nth 1 now)))
         (solar-data (ignore-errors (solar-sunrise-sunset date)))
         (sunrise (when solar-data (round (* (car (car solar-data)) 60))))
         (sunset (when solar-data (round (* (car (cadr solar-data)) 60)))))
    (if (and sunrise sunset)
        (let* ((day-len (- sunset sunrise))
               (night-len (- 1440 day-len))
               (day-house-len (/ (float day-len) 6))
               (night-house-len (/ (float night-len) 6)))
          (cond
           ((and (>= current-minutes sunrise) (< current-minutes sunset))
            (1+ (floor (/ (- current-minutes sunrise) day-house-len))))
           ((>= current-minutes sunset)
            (+ 7 (floor (/ (- current-minutes sunset) night-house-len))))
           (t
            (+ 7 (floor (/ (+ (- 1440 sunset) current-minutes) night-house-len))))))
      1)))

(defun my/show-astrology ()
  "Show the astrology info removed from the dashboard (sign, house, planetary hour)."
  (interactive)
  (let* ((sun-sign (ignore-errors (my/celestial--sun-sign)))
         (p-hour (ignore-errors (my/celestial--planetary-hour)))
         (dow (nth 6 (decode-time)))
         (day-planet (car (cdr (assq dow my/planetary-days))))
         (house (ignore-errors (my/celestial--current-house))))
    (message "%s %s  %s %s  House %s%s"
             (my/zodiac-glyph (or sun-sign "Aries")) (or sun-sign "?")
             (my/planet-glyph (or day-planet "Sun")) (or day-planet "?")
             (if house (number-to-string house) "?")
             (if p-hour
                 (format "  %s h%d %s"
                         (my/planet-glyph (nth 0 p-hour))
                         (nth 1 p-hour)
                         (if (nth 2 p-hour) "day" "night"))
               ""))))
(global-set-key (kbd "C-c D") #'my/show-astrology)

(defun my/dashboard--render ()
  "Render the dashboard content."
  (let ((inhibit-read-only t))
    (erase-buffer)

    ;; Banner - PNG in GUI, braille ASCII art in terminal (an image spec
    ;; is meaningless on a tty anyway).
    (if (and (display-graphic-p) (file-exists-p my/dashboard-banner-image))
        (let* ((image (create-image my/dashboard-banner-image nil nil
                                     :max-width 280
                                     :background (face-background 'default nil t)))
               (cols (ceiling (/ (float (car (image-size image t))) (frame-char-width))))
               (pad (make-string (max 0 (/ (- (window-width) cols) 2)) ?\s)))
          (insert pad)
          (insert-image image)
          (insert "\n"))
      (let* ((banner-lines '("⠀⠀⠀⠀⠀⢀⣀⣀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀"
                             "⠀⠀⠀⠀⠀⠠⠔⠅⠄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀"
                             "⠀⠀⠀⠀⣩⣃⠀⠀⠠⠒⠒⠒⠦⣄⠀⠀⠀⠀⠀⣀⡠⠴⠶⣦⣶⠶⠄⠀⠀"
                             "⠀⠀⠀⢀⠤⠶⠒⡈⠀⠀⠀⠀⣀⣬⣧⠀⠀⠀⣼⡏⠀⠀⠀⠈⢷⠦⡀⠀⠀"
                             "⠀⣠⠎⠀⠀⠀⠀⠉⠁⠀⠀⣾⣿⣿⣿⡄⡠⠾⠛⡠⣼⢆⡀⠀⠈⠂⠈⡆⠀"
                             "⣿⣧⠀⠀⠀⠀⠀⠀⠀⠀⣸⣿⣿⣿⣿⣯⠤⠤⠤⠿⠃⠀⣳⠀⠀⣆⠀⢉⡁"
                             "⠀⠀⠓⠒⠒⠒⠒⠒⠒⢺⣿⣿⡿⣿⣿⡗⠒⠒⠒⠒⠖⠒⠙⠒⠊⠀⠁⠚⠁"))
             (banner-width (apply #'max (mapcar #'string-width banner-lines)))
             (pad (make-string (max 0 (/ (- (window-width) banner-width) 2)) ?\s)))
        (dolist (line banner-lines)
          (insert pad)
          (insert (propertize line 'face 'my/dashboard-banner))
          (insert "\n"))))
    (insert "\n")

    ;; Quote
    (my/dashboard--insert-quote)
    (insert "\n")

    ;; Sections
    (dolist (item my/dashboard-items)
      (let ((section (car item))
            (count (cdr item)))
        (insert "    ")
        (insert (my/dashboard--section-icon section))
        (insert " ")
        (insert (propertize (capitalize (symbol-name section)) 'face 'my/dashboard-heading))
        (insert "\n\n")
        (pcase section
          ('recents (my/dashboard--insert-recents count))
          ('projects (my/dashboard--insert-projects count))
          ('agenda (my/dashboard--insert-agenda count))
          ('roam (my/dashboard--insert-roam count))
          ('bookmarks (my/dashboard--insert-bookmarks count)))
        (insert "\n")))

    (my/dashboard--insert-separator)

    ;; Init stats
    (insert "    ")
    (insert (propertize (format "%.2fs  %d features  %s"
                                (float-time (time-subtract after-init-time before-init-time))
                                (length features)
                                (format "Emacs %s" emacs-version))
                        'face 'my/dashboard-dim))
    (insert "\n\n")

    ;; Quick actions in two lines
    (insert "    ")
    (insert (propertize "[f]" 'face 'my/dashboard-shortcut))
    (insert (propertize " find  " 'face 'my/dashboard-dim))
    (insert (propertize "[d]" 'face 'my/dashboard-shortcut))
    (insert (propertize " files  " 'face 'my/dashboard-dim))
    (insert (propertize "[p]" 'face 'my/dashboard-shortcut))
    (insert (propertize " project  " 'face 'my/dashboard-dim))
    (insert (propertize "[r]" 'face 'my/dashboard-shortcut))
    (insert (propertize " recent  " 'face 'my/dashboard-dim))
    (insert (propertize "[a]" 'face 'my/dashboard-shortcut))
    (insert (propertize " agenda  " 'face 'my/dashboard-dim))
    (insert (propertize "[o]" 'face 'my/dashboard-shortcut))
    (insert (propertize " roam  " 'face 'my/dashboard-dim))
    (insert (propertize "[m]" 'face 'my/dashboard-shortcut))
    (insert (propertize " magit  " 'face 'my/dashboard-dim))
    (insert (propertize "[e]" 'face 'my/dashboard-shortcut))
    (insert (propertize " tree" 'face 'my/dashboard-dim))
    (insert "\n")

    (insert "    ")
    (insert (propertize "[t]" 'face 'my/dashboard-shortcut))
    (insert (propertize " term  " 'face 'my/dashboard-dim))
    (insert (propertize "[v]" 'face 'my/dashboard-shortcut))
    (insert (propertize " vterm  " 'face 'my/dashboard-dim))
    (insert (propertize "[c]" 'face 'my/dashboard-shortcut))
    (insert (propertize " capture  " 'face 'my/dashboard-dim))
    (insert (propertize "[s]" 'face 'my/dashboard-shortcut))
    (insert (propertize " config  " 'face 'my/dashboard-dim))
    (insert (propertize "[g]" 'face 'my/dashboard-shortcut))
    (insert (propertize " refresh  " 'face 'my/dashboard-dim))
    (insert (propertize "[q]" 'face 'my/dashboard-shortcut))
    (insert (propertize " quit" 'face 'my/dashboard-dim))
    (insert "\n")

    ;; Move to first button
    (goto-char (point-min))
    (ignore-errors (forward-button 1 nil nil t))))

(defun my/dashboard--setup-keys ()
  "Set up dashboard keybindings."
  (local-set-key (kbd "f") #'find-file)
  (local-set-key (kbd "d") #'dirvish-dwim)
  (local-set-key (kbd "r") #'consult-recent-file)

  (local-set-key (kbd "p") (lambda () (interactive)
                             (if (fboundp 'projectile-switch-project)
                                 (projectile-switch-project)
                               (project-switch-project))))
  (local-set-key (kbd "n") (lambda () (interactive)
                             (if (fboundp 'projectile-create-project)
                                 (call-interactively 'projectile-create-project)
                               (message "projectile-create-project not available"))))

  (local-set-key (kbd "a") #'org-agenda)
  (local-set-key (kbd "o") #'org-roam-node-find)
  (local-set-key (kbd "c") #'org-capture)
  (local-set-key (kbd "t") #'eshell)
  (local-set-key (kbd "v") #'vterm-project-root)
  (local-set-key (kbd "m") #'magit-status)
  (local-set-key (kbd "e") #'dirvish-side)

  (local-set-key (kbd "s") (lambda () (interactive)
                             (find-file (expand-file-name "~/.emacs.d/init.el"))))
  (local-set-key (kbd "g") #'my/dashboard-refresh)
  (local-set-key (kbd "q") #'save-buffers-kill-terminal)

  ;; Navigation
  (local-set-key (kbd "j") #'forward-button)
  (local-set-key (kbd "k") #'backward-button)
  (local-set-key (kbd "RET") #'push-button)
  (local-set-key (kbd "TAB") #'forward-button)
  (local-set-key (kbd "<backtab>") #'backward-button)
  (local-set-key (kbd "h") #'backward-char)
  (local-set-key (kbd "l") #'forward-char))

(define-derived-mode my/dashboard-mode special-mode "Dashboard"
  "Major mode for the dashboard."
  (setq buffer-read-only t
        cursor-type nil
        truncate-lines t
        line-spacing 0
        default-directory (expand-file-name "~/"))
  (my/dashboard--setup-keys)
  (when (fboundp 'meow-motion-mode) (meow-motion-mode 1)))

(defun my/dashboard-refresh ()
  "Refresh the dashboard."
  (interactive)
  (when (get-buffer my/dashboard-buffer-name)
    (with-current-buffer my/dashboard-buffer-name
      (my/dashboard--render))))

(defun my/create-dashboard ()
  "Create and return the dashboard buffer."
  (let ((buffer (get-buffer-create my/dashboard-buffer-name)))
    (with-current-buffer buffer
      (my/dashboard-mode)
      (my/dashboard--render))
    buffer))

(defun my/show-dashboard ()
  "Show the dashboard."
  (interactive)
  (switch-to-buffer (my/create-dashboard)))

;; ============================================================
;; Startup integration
;; ============================================================

;; initial-buffer-choice is the standard mechanism for this: emacsclient with
;; no target file obeys it directly, and it leaves an explicit file/dir
;; target alone (unlike a hook, which needs a manual "was *scratch* still
;; current" check). Works uniformly for daemon and non-daemon starts.
(setq initial-buffer-choice #'my/create-dashboard)

(defun my/dashboard-retheme (&rest _)
  (when-let* ((buf (get-buffer my/dashboard-buffer-name))
              (frame (seq-find #'display-graphic-p (frame-list))))
    (let ((win (seq-find (lambda (w) (display-graphic-p (window-frame w)))
                         (get-buffer-window-list buf nil t))))
      (with-selected-window (or win (frame-selected-window frame))
        (with-current-buffer buf (my/dashboard--render))))))
(advice-add #'my/apply-nix-theme :after #'my/dashboard-retheme)
(add-hook 'after-make-frame-functions
          (lambda (f) (when (display-graphic-p f) (run-at-time 0 nil #'my/dashboard-retheme))))

(global-set-key (kbd "C-c d") #'my/show-dashboard)

(provide 'init.dashboard)
