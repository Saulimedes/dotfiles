;; -*- lexical-binding: t; -*-
;; Monitor management for niri: resolution, scale, rotation, position, main screen,
;; on/off. Changes apply live through `niri msg output'; "Save" writes
;; ~/.config/niri/outputs.kdl (included by config.kdl), keyed by make/model/serial, so
;; niri applies the same layout whenever that monitor is connected again.
;; Needs init.niri.el (IPC helpers), which loads later: only used at call time.

(require 'seq)
(require 'subr-x)

(defconst my/displays-file (expand-file-name "~/.config/niri/outputs.kdl"))

(defun my/displays--outputs ()
  "Outputs as alists, connector name order."
  (sort (mapcar #'cdr (my/niri--json "outputs"))
        (lambda (a b) (string< (alist-get 'name a) (alist-get 'name b)))))

(defun my/displays--output (name)
  (seq-find (lambda (o) (equal (alist-get 'name o) name)) (my/displays--outputs)))

(defun my/displays--mode-string (mode)
  (format "%dx%d@%.3f" (alist-get 'width mode) (alist-get 'height mode)
          (/ (alist-get 'refresh_rate mode) 1000.0)))

(defun my/displays--current-mode (o)
  (nth (alist-get 'current_mode o) (alist-get 'modes o)))

(defun my/displays--description (o)
  "\"Make Model Serial\", what niri matches output config blocks against."
  (string-join (list (alist-get 'make o) (alist-get 'model o)
                     (or (alist-get 'serial o) "Unknown"))
               " "))

(defun my/displays--label (o)
  (let ((logical (alist-get 'logical o))
        (mode (my/displays--current-mode o)))
    (format "%-8s %s  %s  %s"
            (alist-get 'name o)
            (string-trim (format "%s %s" (alist-get 'make o) (alist-get 'model o)))
            (if logical
                (format "%s  x%s  at %d,%d"
                        (my/displays--mode-string mode)
                        (alist-get 'scale logical)
                        (alist-get 'x logical) (alist-get 'y logical))
              "off")
            (if (and logical (eq (alist-get 'x logical) 0) (eq (alist-get 'y logical) 0))
                "[main]" ""))))

(defun my/displays--output! (name &rest args)
  (apply #'my/niri--call "output" name args))

(defun my/displays--pick (prompt candidates)
  (my/niri--completing-read-ordered prompt candidates))

(defun my/displays--set-mode (o)
  (let* ((name (alist-get 'name o))
         (current (my/displays--mode-string (my/displays--current-mode o)))
         (modes (mapcar #'my/displays--mode-string (alist-get 'modes o)))
         (choice (my/displays--pick (format "%s mode (now %s): " name current) modes)))
    (my/displays--output! name "mode" choice)))

(defun my/displays--set-scale (o)
  (let* ((name (alist-get 'name o))
         (choice (completing-read
                  (format "%s scale (now %s): " name (alist-get 'scale (alist-get 'logical o)))
                  '("1" "1.25" "1.5" "1.75" "2" "2.5" "3"))))
    (my/displays--output! name "scale" choice)))

(defun my/displays--set-transform (o)
  (my/displays--output! (alist-get 'name o) "transform"
                        (my/displays--pick "Rotation: " '("normal" "90" "180" "270" "flipped"))))

(defun my/displays--size (o)
  (let ((l (alist-get 'logical o)))
    (cons (alist-get 'width l) (alist-get 'height l))))

(defun my/displays--place (o)
  "Put O left of, right of, above or below another enabled output."
  (let* ((name (alist-get 'name o))
         (others (seq-filter (lambda (x) (and (alist-get 'logical x)
                                              (not (equal (alist-get 'name x) name))))
                             (my/displays--outputs))))
    (unless others (user-error "No other enabled display"))
    (let* ((ref-name (my/displays--pick "Relative to: " (mapcar (lambda (x) (alist-get 'name x)) others)))
           (ref (seq-find (lambda (x) (equal (alist-get 'name x) ref-name)) others))
           (rl (alist-get 'logical ref))
           (side (my/displays--pick (format "%s is: " name)
                                    '("right of" "left of" "above" "below")))
           (mine (my/displays--size o))
           (x (alist-get 'x rl)) (y (alist-get 'y rl)))
      (pcase side
        ("right of" (setq x (+ x (alist-get 'width rl))))
        ("left of"  (setq x (- x (car mine))))
        ("above"    (setq y (- y (cdr mine))))
        ("below"    (setq y (+ y (alist-get 'height rl)))))
      (my/displays--output! name "position" "set" (number-to-string x) (number-to-string y)))))

(defun my/displays--make-main (o)
  "Move O to 0,0 and line the other enabled outputs up to its right."
  (let ((x 0))
    (dolist (out (cons o (seq-remove (lambda (x) (equal (alist-get 'name x) (alist-get 'name o)))
                                     (seq-filter (lambda (x) (alist-get 'logical x))
                                                 (my/displays--outputs)))))
      (my/displays--output! (alist-get 'name out) "position" "set" (number-to-string x) "0")
      (setq x (+ x (alist-get 'width (alist-get 'logical out)))))))

(defun my/displays--transform-name (transform)
  "niri JSON transform (\"_90\", \"Flipped90\") to its config spelling."
  (let ((s (downcase (replace-regexp-in-string "_" "" transform))))
    (cond ((string-match "\\`flipped\\([0-9]+\\)\\'" s) (format "flipped-%s" (match-string 1 s)))
          (t s))))

(defun my/displays-save ()
  "Write the current layout to `my/displays-file'; niri reloads it by itself."
  (let* ((outputs (my/displays--outputs))
         (multi (> (length outputs) 1)))
    (with-temp-file my/displays-file
      (insert "// Written by the Emacs displays popup (Super+P > Save). niri applies a block\n"
              "// whenever a monitor with that make/model/serial is connected.\n")
      (dolist (o outputs)
        (let ((l (alist-get 'logical o)))
          (insert (format "output \"%s\" {\n" (my/displays--description o)))
          (if (null l)
              (insert "    off\n")
            (insert (format "    mode \"%s\"\n    scale %s\n    transform \"%s\"\n    position x=%d y=%d\n"
                            (my/displays--mode-string (my/displays--current-mode o))
                            (alist-get 'scale l)
                            (my/displays--transform-name (alist-get 'transform l))
                            (alist-get 'x l) (alist-get 'y l)))
            (when (and multi (eq (alist-get 'x l) 0) (eq (alist-get 'y l) 0))
              (insert "    focus-at-startup\n")))
          (insert "}\n"))))
    (my/popup--notify (format "Display layout saved (%d output%s)"
                              (length outputs) (if multi "s" "")))))

(defun my/displays ()
  "Menu loop over the connected displays; C-g leaves."
  (let (done)
    (while (not done)
      (let* ((outputs (my/displays--outputs))
             (table (append (mapcar (lambda (o) (cons (my/displays--label o) o)) outputs)
                            '(("Save layout (remembered per monitor)" . save)
                              ("Done" . done))))
             (choice (cdr (assoc (my/displays--pick "Display: " (mapcar #'car table)) table))))
        (cond
         ((eq choice 'done) (setq done t))
         ((eq choice 'save) (my/displays-save))
         (t
          (let* ((on (alist-get 'logical choice))
                 (actions `(("Resolution / refresh" . ,#'my/displays--set-mode)
                            ("Scale" . ,#'my/displays--set-scale)
                            ("Rotation" . ,#'my/displays--set-transform)
                            ("Place relative to another display" . ,#'my/displays--place)
                            ("Make main (position 0,0)" . ,#'my/displays--make-main)
                            (,(if on "Turn off" "Turn on")
                             . ,(lambda (o) (my/displays--output! (alist-get 'name o) (if on "off" "on"))))))
                 (fn (cdr (assoc (my/displays--pick (format "%s: " (alist-get 'name choice))
                                                    (mapcar #'car actions))
                                 actions))))
            (funcall fn choice))))))))

(defun my/popup-displays ()
  "Manage displays in a popup frame."
  (my/popup--with-frame "displays"
    (my/displays)))

(provide 'init.displays)
