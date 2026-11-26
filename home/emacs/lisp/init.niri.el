;; -*- lexical-binding: t; -*-
;; niri integration: window switcher, application launcher, popup frames.
;; Talks to the compositor through `niri msg' (its IPC).

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'xdg)
(require 'cl-lib)

(defun my/niri--socket ()
  "Socket of the running niri: $NIRI_SOCKET, else the newest in $XDG_RUNTIME_DIR."
  (let ((env (getenv "NIRI_SOCKET")))
    (if (and env (file-exists-p env))
        env
      (when-let* ((runtime (getenv "XDG_RUNTIME_DIR"))
                  (socks (directory-files runtime t "\\`niri\\..*\\.sock\\'")))
        (car (sort socks (lambda (a b)
                           (time-less-p (file-attribute-modification-time (file-attributes b))
                                        (file-attribute-modification-time (file-attributes a))))))))))

(defun my/niri--call (&rest args)
  "Run `niri msg ARGS...' against the live instance and return its trimmed output."
  (let* ((socket (my/niri--socket))
         (process-environment
          (if socket (cons (concat "NIRI_SOCKET=" socket) process-environment)
            process-environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process "niri" nil t nil "msg" args)))
        (unless (eq status 0)
          (user-error "niri msg %s: exit %s: %s"
                      (string-join args " ") status (string-trim (buffer-string))))
        (string-trim (buffer-string))))))

(defun my/niri--json (&rest args)
  "Run `niri msg --json ARGS...' and parse the result."
  (json-parse-string (apply #'my/niri--call "--json" args)
                     :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun my/niri-action (action &rest args)
  "Run the niri ACTION, e.g. (my/niri-action \"focus-window\" \"--id\" \"3\")."
  (apply #'my/niri--call "action" action args))

(defconst my/niri--popup-title-regexp
  "\\`emacs-\\(launcher\\|windows\\|capture\\|power\\|clipboard\\|displays\\)\\'")

(defun my/niri--focus-time (window)
  (let ((ts (alist-get 'focus_timestamp window)))
    (if ts
        (+ (* 1000000000 (alist-get 'secs ts)) (alist-get 'nanos ts))
      0)))

(defun my/niri--clients ()
  "Windows, most recently focused first, without our own popups."
  (sort (seq-remove (lambda (w)
                      (string-match-p my/niri--popup-title-regexp
                                      (or (alist-get 'title w) "")))
                    (my/niri--json "windows"))
        (lambda (a b) (> (my/niri--focus-time a) (my/niri--focus-time b)))))

(defun my/niri--window-candidates ()
  "Alist (LABEL . WINDOW-ID) of `my/niri--clients'."
  (let ((seen (make-hash-table :test #'equal))
        (workspaces (mapcar (lambda (w) (cons (alist-get 'id w)
                                              (or (alist-get 'name w)
                                                  (number-to-string (alist-get 'idx w)))))
                            (my/niri--json "workspaces"))))
    (mapcar (lambda (w)
              (let* ((label (format "%-6s %-20s %s"
                                    (or (cdr (assq (alist-get 'workspace_id w) workspaces)) "?")
                                    (truncate-string-to-width
                                     (or (alist-get 'app_id w) "") 20)
                                    (or (alist-get 'title w) "")))
                     (n (puthash label (1+ (gethash label seen 0)) seen)))
                (cons (if (> n 1) (format "%s <%d>" label n) label)
                      (alist-get 'id w))))
            (my/niri--clients))))

(defun my/niri--completing-read-ordered (prompt candidates)
  "`completing-read' over the strings CANDIDATES, keeping their order."
  (completing-read prompt
                   (lambda (string pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action candidates string pred)))
                   nil t))

(defun my/niri-switch-window ()
  "Focus a niri window chosen with completion."
  (interactive)
  (let ((candidates (my/niri--window-candidates)))
    (unless candidates (user-error "No windows"))
    (let ((id (cdr (assoc (my/niri--completing-read-ordered
                           "Window: " (mapcar #'car candidates))
                          candidates))))
      (unless (integerp id)
        (user-error "Unexpected window id %S" id))
      (my/niri-action "focus-window" "--id" (number-to-string id)))))

(global-set-key (kbd "C-c h w") #'my/niri-switch-window)

(defvar my/launcher-extra-data-dirs
  (list "/run/current-system/sw/share"
        (format "/etc/profiles/per-user/%s/share" (user-login-name))
        (expand-file-name "~/.nix-profile/share")
        "/var/lib/flatpak/exports/share"
        (expand-file-name "~/.local/share/flatpak/exports/share"))
  "Data directories searched for applications besides `xdg-data-dirs'.")

(defun my/launcher--entries ()
  "Alist (NAME . DESKTOP-FILE) of launchable applications, sorted by name."
  (let ((seen (make-hash-table :test #'equal))
        (names (make-hash-table :test #'equal))
        entries)
    (dolist (dir (delete-dups (append (list (xdg-data-home))
                                      (xdg-data-dirs)
                                      my/launcher-extra-data-dirs)))
      (let ((appdir (expand-file-name "applications" dir)))
        (when (file-directory-p appdir)
          (dolist (file (directory-files-recursively appdir "\\.desktop\\'"))
            (let ((id (subst-char-in-string ?/ ?- (file-relative-name file appdir))))
              (unless (gethash id seen)
                (puthash id t seen)
                (let* ((desk (ignore-errors (xdg-desktop-read-file file)))
                       (name (and desk (gethash "Name" desk))))
                  (when (and name
                             (equal (gethash "Type" desk) "Application")
                             (gethash "Exec" desk)
                             (not (equal (gethash "NoDisplay" desk) "true"))
                             (not (equal (gethash "Hidden" desk) "true"))
                             (let ((try (gethash "TryExec" desk)))
                               (or (null try) (executable-find try))))
                    (let ((n (puthash name (1+ (gethash name names 0)) names)))
                      (push (cons (if (> n 1) (format "%s (%s)" name id) name) file)
                            entries))))))))))
    (sort entries (lambda (a b) (string-collate-lessp (car a) (car b) nil t)))))

(defun my/launcher--launch (file)
  "Start the application described by the .desktop FILE, through niri, so it is not a child of the Emacs daemon."
  (unless (executable-find "gio")
    (user-error "gio (glib) not found"))
  (my/niri-action "spawn" "--" "gio" "launch" file))

(defun my/popup--notify (message)
  (when (executable-find "notify-send")
    (call-process "notify-send" nil 0 nil "Emacs popup" message)))

(defconst my/popup-specs
  '(("launcher" 90 14 t)
    ("windows" 110 14 t)
    ("clipboard" 110 14 t)
    ("displays" 110 14 t)
    ("power" 50 8 t)
    ("capture" 100 28 nil))
  "Popup kinds: (KIND WIDTH HEIGHT MINIBUFFER-ONLY).
The frame is named emacs-KIND, which the niri window rules match on.")

(defun my/popup--make-frame (kind)
  "Create and focus the popup frame for KIND, after deleting stale ones.
The frame is made here, not by `emacsclient -c': with `--eval' the new frame is
not reliably the selected one (a daemon with other frames, compositor focus
arriving late), so the prompt ended up in the wrong frame and the popup stayed
behind as a window nothing could close. Tagged with `my/popup' (like
Protesilaos' popup frames) so leftovers from an earlier popup, which was closed
from the compositor or died in an error, are found and removed."
  (pcase-let ((`(,_ ,width ,height ,mini) (assoc kind my/popup-specs)))
    (dolist (old (frame-list))
      (when (frame-parameter old 'my/popup)
        (ignore-errors (delete-frame old t))))
    (let* ((params `((name . ,(format "emacs-%s" kind))
                     (title . ,(format "emacs-%s" kind))
                     (my/popup . t)
                     ;; new frames start with stale default colors (black), which
                     ;; the fringes then show as bars left and right of the text
                     ,@(when my/nix-theme-colors
                         `((background-color . ,(plist-get my/nix-theme-colors :base00))
                           (foreground-color . ,(plist-get my/nix-theme-colors :base05))))
                     (width . ,width)
                     (height . ,height)
                     ,@(when mini '((minibuffer . only)))))
           ;; A daemon only has its initial terminal frame, so a plain
           ;; `make-frame' would try a tty ("Unknown terminal type"): name the
           ;; Wayland display. `emacs-popup' passes the compositor's own.
           (display (getenv "WAYLAND_DISPLAY"))
           (frame (if display
                      (make-frame-on-display display params)
                    (make-frame params))))
      (select-frame-set-input-focus frame)
      ;; pgtk minibuffer-only frames: the width takes, but the initial pixel
      ;; height doesn't, falling back to default-frame-alist's height. An
      ;; explicit resize right after creation makes GTK apply the char height.
      (set-frame-size frame width height)
      frame)))

(defun my/popup-close (kind)
  "Close the open popup of KIND, if any; return t when there was one.
Lets the bar button / key that opened a popup also close it. The prompt is aborted
from a timer (the daemon is inside the popup's minibuffer), `my/popup--with-frame'
then deletes the frame."
  (let ((frame (seq-find (lambda (f)
                           (and (frame-parameter f 'my/popup)
                                (equal (frame-parameter f 'name) (format "emacs-%s" kind))))
                         (frame-list))))
    (when frame
      (run-at-time 0 nil
                   (lambda ()
                     (if (minibuffer-window-active-p (minibuffer-window frame))
                         (abort-recursive-edit)
                       (ignore-errors (delete-frame frame t)))))
      t)))

(defmacro my/popup--with-frame (kind &rest body)
  "Run BODY in a fresh popup frame for KIND and delete the frame afterwards.
C-g and errors end up here too, so the frame never outlives its prompt."
  (declare (indent 1))
  (let ((frame (make-symbol "frame")))
    `(let ((,frame (my/popup--make-frame ,kind)))
       (unwind-protect
           (with-selected-frame ,frame
             (condition-case err
                 (progn ,@body)
               (quit nil)
               ;; user-errors ("No windows", a failed niri call) are worth telling
               (user-error (my/popup--notify (error-message-string err)))
               (error (my/popup--notify (error-message-string err)))))
         (when (frame-live-p ,frame)
           (ignore-errors (delete-frame ,frame t)))))))

(defun my/popup-launcher ()
  "Pick an application and start it."
  (my/popup--with-frame "launcher"
    (let* ((entries (my/launcher--entries))
           (choice (my/niri--completing-read-ordered "Run: " (mapcar #'car entries))))
      (my/launcher--launch (cdr (assoc choice entries))))))

(defun my/popup-windows ()
  "Focus a niri window."
  (my/popup--with-frame "windows"
    (my/niri-switch-window)))

(defun my/popup-clipboard ()
  "Pick from the clipboard history and make it the current clipboard."
  (my/popup--with-frame "clipboard"
    (let ((text (my/clipboard-read)))
      ;; kill ring without touching the clipboard: wl-copy sets that, and keeps it
      ;; alive after this frame is gone
      (let ((select-enable-clipboard nil)) (kill-new text))
      (call-process-region text nil "wl-copy" nil 0 nil))))

(defun my/popup-power ()
  "Lock, log out, suspend, reboot or power off."
  (my/popup--with-frame "power"
    (pcase (completing-read "Power: " '("lock" "logout" "suspend" "reboot" "poweroff") nil t)
      ("lock"     (call-process "loginctl" nil 0 nil "lock-session"))
      ("suspend"  (call-process "systemctl" nil 0 nil "suspend"))
      ("logout"   (when (y-or-n-p "Log out of niri? ")
                    (my/niri-action "quit" "--skip-confirmation")))
      ("reboot"   (when (y-or-n-p "Reboot? ")
                    (call-process "systemctl" nil 0 nil "reboot")))
      ("poweroff" (when (y-or-n-p "Power off? ")
                    (call-process "systemctl" nil 0 nil "poweroff"))))))

(defun my/popup-capture ()
  "Run `org-capture' in the popup frame and close it when finished."
  (require 'org-capture)
  (let ((frame (my/popup--make-frame "capture")))
    (letrec ((cleanup (lambda ()
                        (remove-hook 'org-capture-after-finalize-hook cleanup)
                        (when (frame-live-p frame)
                          (ignore-errors (delete-frame frame t))))))
      (add-hook 'org-capture-after-finalize-hook cleanup)
      (condition-case err
          (with-selected-frame frame
            ;; org-mks (template menu) rejects ESC as an invalid key and only
            ;; C-g aborts; here ESC should close the popup like everywhere else.
            (cl-letf* ((read (symbol-function 'read-char-exclusive))
                       ((symbol-function 'read-char-exclusive)
                        (lambda (&rest args)
                          (let ((char (apply read args)))
                            (if (eq char ?\e) (user-error "Abort") char)))))
              (org-capture))
            (delete-other-windows))
        ((quit user-error) (funcall cleanup))
        (error (funcall cleanup)
               (my/popup--notify (error-message-string err)))))))

(defun my/popup-dired ()
  "Open ~ in dirvish, or dired if dirvish is not loaded."
  (let ((dir (expand-file-name "~/")))
    (if (fboundp 'dirvish) (dirvish dir) (dired dir))))

(require 'windmove)

(defun my/niri-frame ()
  "The frame that has compositor focus."
  (or (seq-find (lambda (f) (eq (frame-focus-state f) t)) (frame-list))
      (selected-frame)))

(defun my/niri-windmove (dir)
  "Select the Emacs window in direction DIR; return nil at the frame's edge."
  (with-selected-frame (my/niri-frame)
    (let ((window (windmove-find-other-window dir)))
      (when (and window
                 (or (not (window-minibuffer-p window))
                     (minibuffer-window-active-p window)))
        (select-window window)
        t))))

(defun my/niri-directory ()
  "Local directory of the focused buffer, or nil."
  (with-current-buffer (window-buffer (frame-selected-window (my/niri-frame)))
    (unless (file-remote-p default-directory)
      (expand-file-name default-directory))))

(defun my/niri-buffers ()
  "JSON list of the buffers worth jumping to, most recent first."
  (let ((buffers
         (seq-filter
          (lambda (b)
            (with-current-buffer b
              (let ((name (buffer-name)))
                (and (not (string-prefix-p " " name))
                     (or (not (string-prefix-p "*" name))
                         (equal name "*scratch*")
                         (derived-mode-p 'vterm-mode 'eshell-mode 'shell-mode
                                         'dired-mode 'agent-shell-mode))))))
          (buffer-list))))
    (json-serialize
     (vconcat
      (mapcar (lambda (b)
                `((name . ,(buffer-name b))
                  (modified . ,(if (and (buffer-file-name b) (buffer-modified-p b)) t :false))
                  (shown . ,(if (get-buffer-window b t) t :false))))
              (seq-take buffers 15))))))

(defun my/niri-show-buffer (name)
  "Select the window showing buffer NAME and return its frame's title.
Return nil when no frame shows it."
  (when-let* ((window (get-buffer-window name t))
              (frame (window-frame window))
              (title (frame-parameter frame 'name)))
    (select-window window)
    title))

(defun my/niri-switch-buffer (name)
  "Show buffer NAME in the focused frame."
  (with-selected-frame (my/niri-frame)
    (switch-to-buffer name)
    t))

(provide 'init.niri)
