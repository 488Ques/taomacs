;;; taomacs-lib.el --- General helpers and commands -*- lexical-binding: t -*-

;;; Commentary:

;; Small helper functions and interactive commands used by init.el.

;;; Code:

(require 'package)
(require 'seq)

;;;; Package archives

(defun taomacs-bootstrap-refresh-package-archives ()
  "Refresh package indexes if any configured archive is missing its cache."
  ;; A partial cache cannot resolve dependencies across all archives.
  (unless (seq-every-p
           (lambda (archive)
             (file-exists-p
              (expand-file-name
               (concat "archives/" (car archive) "/archive-contents")
               package-user-dir)))
           package-archives)
    (package-refresh-contents)))

;;;; Files

(defun taomacs-open-init-file ()
  "Open init.el file for editing."
  (interactive)
  (find-file user-init-file))

;;;; Editing

;; Smart line motion (replaces the `mwim' package)
(defun taomacs-beginning-of-line ()
  "Move to first non-whitespace char, or to column 0 if already there."
  (interactive "^")
  (let ((start (point)))
    (back-to-indentation)
    (when (= start (point))
      (beginning-of-line))))

;; VSCode-style backward delete (replaces the `bbww' package).
;; Neither command touches the kill ring, matching VSCode (deleted text does
;; not land on the clipboard).
(defun taomacs-backward-delete-word ()
  "Delete backward one chunk, in the style of the `bbww' package.
A chunk is a maximal run of a single class: whitespace, word/symbol
characters, or punctuation.  Exactly one class is deleted per call, so
it is never greedy and never crosses a class boundary.  In `(foo bar)  |'
it deletes only the trailing whitespace, then `)', then `bar', and so on.
Nothing is saved to the kill ring.  At the beginning of a line it joins
with the previous line."
  (interactive)
  (let ((end (point)))
    (cond
     ((bobp) nil)
     ((bolp) (backward-char))                       ; join with previous line
     (t (pcase (char-syntax (char-before))
          ((or ?\s ?-) (skip-chars-backward " \t")) ; a run of whitespace
          ((or ?w ?_)  (skip-syntax-backward "w_")) ; a run of word/symbol chars
          (_           (skip-syntax-backward "^w_ "))))) ; a run of punctuation
    (delete-region (point) end)))

(defun taomacs-backward-delete-line ()
  "Delete from point back to the beginning of the line, like VSCode's
`deleteAllLeft', without saving to the kill ring.  At the beginning of a
line, join with the previous line."
  (interactive)
  (if (bolp)
      (unless (bobp) (delete-char -1))
    (delete-region (line-beginning-position) (point))))

(defun taomacs-indent-buffer ()
  "Re-indent the entire buffer using the current major mode's rules.
Unlike the naive `indent-region' over point-min/point-max, this widens
first so a narrowed buffer is still fully indented, and restores both the
narrowing and point afterward so the cursor does not jump."
  (interactive)
  (save-excursion
    (save-restriction
      (widen)
      (indent-region (point-min) (point-max)))))

(defun taomacs-yank-without-properties ()
  (interactive)
  (let ((yank-excluded-properties t))
    (yank)))

;;;; Windows and fonts

(defun taomacs-previous-window ()
  "Select the previous window, the reverse of `other-window'."
  (interactive)
  (other-window -1))

(defun taomacs-font-exists-p (font)
  "Check if FONT exists."
  (and (display-graphic-p) (not (null (x-list-fonts font)))))

;;;; Avy

(defvar avy-ring)
(declare-function embark-act "embark" (&optional arg))

(defun taomacs-avy-action-embark (pt)
  "Run Embark at Avy target PT, then return to the original window."
  (unwind-protect
      (save-excursion
        (goto-char pt)
        (embark-act))
    (select-window (cdr (ring-ref avy-ring 0))))
  t)

;;;; Ghostel

(defun taomacs-ghostel-copy-stay ()
  "Copy the region like `ghostel-readonly-copy', but stay in read-only mode."
  (interactive)
  (when (use-region-p)
    (kill-ring-save (region-beginning) (region-end))))

;;;; Instances

;; macOS reuses a running app, so opening Emacs again only raises the
;; running instance.  `taomacs-instance-start' starts a separate one, with
;; its own buffers and session.
(defun taomacs-instance-start ()
  "Start another Emacs instance."
  (interactive)
  (if (eq system-type 'darwin)
      ;; `open -n' asks for a new instance even when Emacs is running.
      (call-process "open" nil 0 nil "-n" "-a"
                    (expand-file-name "../.." invocation-directory)) ; Emacs.app
    (call-process (expand-file-name invocation-name invocation-directory) nil 0))
  (message "Starting a new Emacs"))

(provide 'taomacs-lib)
;;; taomacs-lib.el ends here
