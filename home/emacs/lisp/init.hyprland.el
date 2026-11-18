;; -*- lexical-binding: t; -*-

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'xdg)
(require 'cl-lib)

(defun my/hypr--instance ()
  "Directory of the newest live Hyprland instance in $XDG_RUNTIME_DIR/hypr, or nil."
  (when-let* ((runtime (getenv "XDG_RUNTIME_DIR"))
              (root (expand-file-name "hypr" runtime))
              ((file-directory-p root)))
    (car (sort (seq-filter (lambda (dir)
                             (file-exists-p (expand-file-name "hyprland.lock" dir)))
                           (directory-files root t "\\`[^.]"))
               (lambda (a b)
                 (time-less-p (file-attribute-modification-time (file-attributes b))
                              (file-attribute-modification-time (file-attributes a))))))))

(defun my/hypr--call (&rest args)
  "Run `hyprctl ARGS...' against the live instance and return its trimmed output."
  (let* ((instance (my/hypr--instance))
         (process-environment
          (if instance
              (cons (concat "HYPRLAND_INSTANCE_SIGNATURE=" (file-name-nondirectory instance))
                    process-environment)
            process-environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process "hyprctl" nil t nil args)))
        (unless (eq status 0)
          (user-error "hyprctl %s: exit %s: %s"
                      (string-join args " ") status (string-trim (buffer-string))))
        (string-trim (buffer-string))))))

(defun my/hypr--json (&rest args)
  "Run `hyprctl -j ARGS...' and parse the result into an alist."
  (json-parse-string (apply #'my/hypr--call "-j" args)
                     :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun my/hypr--lua-string (string)
  "Quote STRING as a Lua long string."
  (when (string-match-p "\\]==\\]" string)
    (user-error "Cannot quote %S for Lua" string))
  (concat "[==[" string "]==]"))

(defun my/hypr-dispatch (dispatcher)
  "Run the Lua dispatcher expression DISPATCHER, e.g. \"hl.dsp.exit()\"."
  (let ((out (my/hypr--call "dispatch" dispatcher)))
    (unless (member out '("" "ok"))
      (message "hyprctl dispatch: %s" out))
    out))

(defconst my/hypr--popup-title-regexp
  "\\`emacs-\\(launcher\\|windows\\|capture\\|power\\)\\'")

(defun my/hypr--clients ()
  "Visible windows, most recently focused first, without our own popups."
  (let ((clients (seq-filter
                  (lambda (c)
                    (and (alist-get 'mapped c)
                         (not (alist-get 'hidden c))
                         (not (string-match-p my/hypr--popup-title-regexp
                                              (or (alist-get 'initialTitle c) "")))))
                  (my/hypr--json "clients"))))
    (sort clients
          (lambda (a b)
            (< (or (alist-get 'focusHistoryID a) most-positive-fixnum)
               (or (alist-get 'focusHistoryID b) most-positive-fixnum))))))

(defun my/hypr--window-candidates ()
  "Alist (LABEL . ADDRESS) of `my/hypr--clients'."
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar (lambda (c)
              (let* ((label (format "%-6s %-20s %s"
                                    (or (alist-get 'name (alist-get 'workspace c)) "?")
                                    (truncate-string-to-width
                                     (or (alist-get 'class c) "") 20)
                                    (or (alist-get 'title c) "")))
                     (n (puthash label (1+ (gethash label seen 0)) seen)))
                (cons (if (> n 1) (format "%s <%d>" label n) label)
                      (alist-get 'address c))))
            (my/hypr--clients))))

(defun my/hypr--completing-read-ordered (prompt candidates)
  "`completing-read' over the strings CANDIDATES, keeping their order."
  (completing-read prompt
                   (lambda (string pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action candidates string pred)))
                   nil t))

(defun my/hypr-switch-window ()
  "Focus a Hyprland window chosen with completion."
  (interactive)
  (let ((candidates (my/hypr--window-candidates)))
    (unless candidates (user-error "No windows"))
    (let ((address (cdr (assoc (my/hypr--completing-read-ordered
                                "Window: " (mapcar #'car candidates))
                               candidates))))
      (unless (and address (string-match-p "\\`0x[0-9a-f]+\\'" address))
        (user-error "Unexpected window address %S" address))
      (my/hypr-dispatch
       (format "hl.dsp.focus({ window = %s })"
               (my/hypr--lua-string (concat "address:" address)))))))

(global-set-key (kbd "C-c h w") #'my/hypr-switch-window)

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
  "Start the application described by the .desktop FILE, through Hyprland."
  (unless (executable-find "gio")
    (user-error "gio (glib) not found"))
  (my/hypr-dispatch
   (format "hl.dsp.exec_cmd(%s)"
           (my/hypr--lua-string (concat "gio launch " (shell-quote-argument file))))))

(defun my/popup--notify (message)
  (when (executable-find "notify-send")
    (call-process "notify-send" nil 0 nil "Emacs popup" message)))

(defconst my/popup-specs
  '(("launcher" 90 14 t)
    ("windows" 110 14 t)
    ("power" 50 8 t)
    ("capture" 100 28 nil))
  "Popup kinds: (KIND WIDTH HEIGHT MINIBUFFER-ONLY).
The frame is named emacs-KIND, which the Hyprland window rules match on.")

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
               ((quit user-error) nil)
               (error (my/popup--notify (error-message-string err)))))
         (when (frame-live-p ,frame)
           (ignore-errors (delete-frame ,frame t)))))))

(defun my/popup-launcher ()
  "Pick an application and start it."
  (my/popup--with-frame "launcher"
    (let* ((entries (my/launcher--entries))
           (choice (my/hypr--completing-read-ordered "Run: " (mapcar #'car entries))))
      (my/launcher--launch (cdr (assoc choice entries))))))

(defun my/popup-windows ()
  "Focus a Hyprland window."
  (my/popup--with-frame "windows"
    (my/hypr-switch-window)))

(defun my/popup-power ()
  "Lock, log out, suspend, reboot or power off."
  (my/popup--with-frame "power"
    (pcase (completing-read "Power: " '("lock" "logout" "suspend" "reboot" "poweroff") nil t)
      ("lock"     (call-process "loginctl" nil 0 nil "lock-session"))
      ("suspend"  (call-process "systemctl" nil 0 nil "suspend"))
      ("logout"   (when (y-or-n-p "Log out of Hyprland? ")
                    (my/hypr-dispatch "hl.dsp.exit()")))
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

(provide 'init.hyprland)
