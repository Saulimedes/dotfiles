;; -*- lexical-binding: t; -*-
;; One clipboard history for Emacs and the desktop. `cliphist' (fed by a `wl-paste
;; --watch' user unit, home/desktop.nix) records everything copied anywhere; Emacs'
;; own kills reach the Wayland clipboard by themselves (`select-enable-clipboard'),
;; so they land in the same history. Here the history is read back in Emacs.

(require 'subr-x)

(defun my/clipboard--entries ()
  "Alist (PREVIEW . ID) of the text entries in cliphist, newest first."
  (let ((seen (make-hash-table :test #'equal))
        entries)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (when (zerop (call-process "cliphist" nil t nil "list"))
          (goto-char (point-min))
          (while (not (eobp))
            (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
              (when (string-match "\\`\\([0-9]+\\)\t\\(.*\\)\\'" line)
                (let ((id (match-string 1 line))
                      (text (match-string 2 line)))
                  (unless (string-prefix-p "[[ binary data" text)
                    (let* ((preview (truncate-string-to-width
                                     (string-trim (replace-regexp-in-string "[ \t]+" " " text))
                                     110 nil nil "…"))
                           (n (puthash preview (1+ (gethash preview seen 0)) seen)))
                      (push (cons (if (> n 1) (format "%s <%d>" preview n) preview) id)
                            entries)))))
              (forward-line 1))))))
    (nreverse entries)))

(defun my/clipboard--text (id)
  "Full text of the cliphist entry ID."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (unless (zerop (call-process "cliphist" nil t nil "decode" id))
        (user-error "cliphist decode %s failed" id)))
    (buffer-string)))

(defun my/clipboard-read ()
  "Choose an entry of the clipboard history and return its text."
  (let ((entries (my/clipboard--entries)))
    (unless entries (user-error "Clipboard history is empty"))
    (let ((choice (completing-read
                   "Clipboard: "
                   (lambda (string pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action (mapcar #'car entries) string pred)))
                   nil t)))
      (my/clipboard--text (cdr (assoc choice entries))))))

(defun my/clipboard-yank ()
  "Insert an entry of the shared clipboard history at point."
  (interactive)
  (let ((text (my/clipboard-read)))
    (kill-new text)
    (insert text)))

(global-set-key (kbd "C-c y") #'my/clipboard-yank)

(provide 'init.clipboard)
