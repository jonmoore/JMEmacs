;;; ediff-helpers.el --- Ediff version labels and comment handling -*- lexical-binding: t -*-

;;; Commentary:

;; Make Ediff sessions on versions of source files easier to read: show which
;; version each buffer holds, and keep changes that touch only comments from
;; getting in the way of changes to code.
;;
;; emacs.el turns both modes on in its ediff block.  Each mode applies to
;; sessions started while it is on, and turning it off restores plain Ediff.
;;
;; Version labels (`jm-ediff-version-labels-mode')
;; - Each buffer of a session gets a header line "SIDE: VERSION · FILE" in
;;   that side's current-difference face (ediff-current-diff-A, -B or -C),
;;   bold and slightly enlarged:
;;   - SIDE is A, B or C;
;;   - VERSION is the short commit hash and subject for a committed revision,
;;     "INDEX (staged)" for the staged version, "WORKING TREE (uncommitted)"
;;     for the file on disk, and the buffer name for a buffer visiting no file;
;;   - FILE is relative to the repository root.
;;   For example "A: a9522f7 Fix rounding · tests/foo.cpp".
;; - When the session ends, each buffer gets back its previous header line.
;;
;; Comments played down (`jm-ediff-comments-mode')
;; - In each session, unless turned off for it:
;;   - inside difference regions, comment text is drawn grey and italic
;;     (face `jm-ediff-comment') over the region's background, and stays so
;;     after Ediff recomputes the differences;
;;   - moving to the next or previous difference skips any that changes only
;;     comments or whitespace in every buffer of the session.
;;   What counts as a comment follows each buffer's major mode.
;; - `#c' in the control panel turns both off, or on again, for that session.
;;
;; Comments removed (`jm-ediff-without-comments', `#C' in the control panel)
;; - Starts a second session comparing read-only copies of buffers A and B with
;;   every comment, trailing whitespace and blank line removed, each in its
;;   original's major mode and named "[no comments] " followed by the version
;;   label of the buffer it copies.  Quitting the second session kills the
;;   copies; the original session stays open.

;;; Code:

(require 'cl-lib)
(require 'newcomment)
(require 'ediff)
(require 'ediff-init)
(require 'ediff-util)

(defvar magit-buffer-revision)
(defvar magit-buffer-file-name)

;;;; Customization

(defgroup jm-ediff nil
  "Ediff version labels and comment handling."
  :group 'ediff
  :prefix "jm-ediff-")

(defface jm-ediff-comment
  '((((background dark)) :foreground "grey55" :slant italic)
    (t :foreground "grey50" :slant italic))
  "Face for comment text inside Ediff difference regions.
It sets only the foreground and slant, so the region's background shows.")

(defvar jm-ediff-version-labels-mode)
(defvar jm-ediff-comments-mode)

;;;; Per-session state, local to the control buffer

(defvar-local jm-ediff--saved-header-lines nil
  "Alist of (BUFFER LOCAL-P . VALUE): each buffer's header line before the session.")

(defvar-local jm-ediff--comments-p nil
  "Non-nil when comments are played down in this session.")

(defvar-local jm-ediff--comments-session-p nil
  "Non-nil when this session was started with `jm-ediff-comments-mode' on.")

(defvar-local jm-ediff--other-skip-function nil
  "The `ediff-skip-diff-region-function' this session had before ours.")

(defvar-local jm-ediff--copies nil
  "Comment-free copies this session compares, killed when it ends.")

;;;; Session buffers

(defun jm-ediff--session-buffers ()
  "Return ((SIDE . BUFFER) ...) for the live buffers of the current session."
  (cl-remove-if-not
   (lambda (b) (buffer-live-p (cdr b)))
   (list (cons 'A ediff-buffer-A)
         (cons 'B ediff-buffer-B)
         (cons 'C (and ediff-3way-job ediff-buffer-C)))))

;;;; Version labels

(defun jm-ediff--repo-root (dir)
  "Return the root of the git repository containing DIR, or nil."
  (when-let* ((root (and dir (locate-dominating-file dir ".git"))))
    (expand-file-name root)))

(defun jm-ediff--commit-label (rev dir)
  "Return \"HASH SUBJECT\" for revision REV of the repository at DIR.
Falls back to REV when git can't describe it."
  (or (ignore-errors
        (let ((default-directory dir))
          (car (process-lines "git" "log" "-1" "--no-color" "--format=%h %s" rev "--"))))
      rev))

(defun jm-ediff--buffer-version (buffer)
  "Return (VERSION . FILE) for BUFFER; FILE is absolute, or nil."
  (with-current-buffer buffer
    (let ((rev (bound-and-true-p magit-buffer-revision))
          (file (or (bound-and-true-p magit-buffer-file-name) buffer-file-name)))
      (cond
       ((equal rev "{index}") (cons "INDEX (staged)" file))
       ((equal rev "{worktree}") (cons "WORKING TREE (uncommitted)" file))
       (rev (cons (jm-ediff--commit-label rev default-directory) file))
       ;; A revision vc wrote to a buffer, e.g. "foo.cpp.~a9522f7~".
       ((and (not buffer-file-name)
             (string-match "\\`\\(.+\\)\\.~\\([^~]+\\)~\\'" (buffer-name)))
        (cons (jm-ediff--commit-label (match-string 2 (buffer-name)) default-directory)
              (expand-file-name (match-string 1 (buffer-name)))))
       (buffer-file-name (cons "WORKING TREE (uncommitted)" file))
       (t (cons (buffer-name) nil))))))

(defun jm-ediff-version-label (buffer)
  "Return \"VERSION · FILE\" for BUFFER, or just VERSION if it has no file."
  (pcase-let* ((`(,version . ,file) (jm-ediff--buffer-version buffer))
               (root (and file (jm-ediff--repo-root (file-name-directory file)))))
    (if file
        (concat version " · " (if root (file-relative-name file root)
                                (file-name-nondirectory file)))
      version)))

(defun jm-ediff--label-face (side)
  "Return the header line face for SIDE, a symbol A, B or C."
  `(:inherit ,(intern (format "ediff-current-diff-%s" side))
             :weight bold :height 1.1))

(defun jm-ediff--install-labels ()
  "Give each buffer of the current session its version label header line."
  (pcase-dolist (`(,side . ,buffer) (jm-ediff--session-buffers))
    (let ((label (concat (symbol-name side) ": " (jm-ediff-version-label buffer))))
      (push (cons buffer (with-current-buffer buffer
                           (cons (local-variable-p 'header-line-format)
                                 header-line-format)))
            jm-ediff--saved-header-lines)
      (with-current-buffer buffer
        (setq-local header-line-format
                    (propertize (concat " " (string-replace "%" "%%" label))
                                'face (jm-ediff--label-face side)))))))

(defun jm-ediff--restore-labels ()
  "Give each buffer of the current session back its previous header line."
  (pcase-dolist (`(,buffer ,local-p . ,value) jm-ediff--saved-header-lines)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if local-p
            (setq-local header-line-format value)
          (kill-local-variable 'header-line-format)))))
  (setq jm-ediff--saved-header-lines nil))

;;;; Comments

(defun jm-ediff--comment-ranges (beg end)
  "Return (START . END) for the comment text between BEG and END.
Uses the current buffer's syntax table, so follows its major mode."
  (save-excursion
    (save-restriction
      (widen)
      (let ((ranges nil)
            (state (syntax-ppss beg)))
        (goto-char beg)
        (while (< (point) end)
          (if (nth 4 state)
              (let ((start (nth 8 state)))
                (goto-char start)
                (unless (and (forward-comment 1) (> (point) start))
                  (goto-char end))
                (push (cons (max beg start) (min end (point))) ranges)
                (setq state (syntax-ppss (point))))
            ;; Stops after the start of a comment or string, or at END.
            (setq state (parse-partial-sexp (point) end nil nil state 'syntax-table))))
        (nreverse ranges)))))

(defun jm-ediff--code-text (beg end)
  "Return the text between BEG and END without comments or whitespace."
  (let ((pos beg)
        (parts nil))
    (pcase-dolist (`(,s . ,e) (jm-ediff--comment-ranges beg end))
      (push (buffer-substring-no-properties pos s) parts)
      (setq pos e))
    (push (buffer-substring-no-properties pos end) parts)
    (replace-regexp-in-string "[[:space:]\n]+" "" (apply #'concat (nreverse parts)))))

(defun jm-ediff--region-code (n side buffer)
  "Return the code text of difference N on SIDE, in BUFFER."
  (let ((overlay (ediff-get-diff-overlay n side)))
    (with-current-buffer buffer
      (jm-ediff--code-text (overlay-start overlay) (overlay-end overlay)))))

(defun jm-ediff--comments-only-p (n)
  "Return non-nil if difference N changes only comments or whitespace."
  (let ((codes (mapcar (lambda (b) (jm-ediff--region-code n (car b) (cdr b)))
                       (jm-ediff--session-buffers))))
    (cl-every (lambda (c) (equal c (car codes))) (cdr codes))))

(defun jm-ediff--skip-p (n)
  "`ediff-skip-diff-region-function' for sessions with comments played down."
  (or (and jm-ediff--other-skip-function
           (funcall jm-ediff--other-skip-function n))
      (and jm-ediff--comments-p
           (ignore-errors (jm-ediff--comments-only-p n)))))

(defun jm-ediff--remove-comment-overlays ()
  "Remove the comment overlays from the buffers of the current session."
  (pcase-dolist (`(,_ . ,buffer) (jm-ediff--session-buffers))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (remove-overlays (point-min) (point-max) 'jm-ediff-comment t)))))

(defun jm-ediff--add-comment-overlays ()
  "Draw comments inside the current session's difference regions grey."
  (jm-ediff--remove-comment-overlays)
  (dotimes (n ediff-number-of-differences)
    (pcase-dolist (`(,side . ,buffer) (jm-ediff--session-buffers))
      (let ((overlay (ediff-get-diff-overlay n side)))
        (with-current-buffer buffer
          (pcase-dolist (`(,s . ,e) (jm-ediff--comment-ranges (overlay-start overlay)
                                                              (overlay-end overlay)))
            (let ((ov (make-overlay s e)))
              (overlay-put ov 'jm-ediff-comment t)
              (overlay-put ov 'face 'jm-ediff-comment)
              ;; Above Ediff's own overlays, so the foreground wins.
              (overlay-put ov 'priority 1000))))))))

(defun jm-ediff--set-comments (on)
  "Play comments down in the current session if ON, else stop."
  (setq jm-ediff--comments-p on)
  (if on
      (progn
        (unless (eq ediff-skip-diff-region-function #'jm-ediff--skip-p)
          (setq jm-ediff--other-skip-function
                (unless (eq ediff-skip-diff-region-function #'ediff-show-all-diffs)
                  ediff-skip-diff-region-function)
                ediff-skip-diff-region-function #'jm-ediff--skip-p))
        (jm-ediff--add-comment-overlays))
    (jm-ediff--remove-comment-overlays)))

(defun jm-ediff-toggle-comments ()
  "Turn playing comments down off, or on again, for this Ediff session."
  (interactive)
  (ediff-barf-if-not-control-buffer)
  (jm-ediff--set-comments (not jm-ediff--comments-p))
  (message "Comments %s" (if jm-ediff--comments-p "played down" "shown as usual")))

(defun jm-ediff--after-update-diffs (&rest _)
  "Redraw comment overlays after Ediff recomputes the differences."
  (when (and (derived-mode-p 'ediff-mode) jm-ediff--comments-p)
    (jm-ediff--add-comment-overlays)))

;;;; Comments removed

(defun jm-ediff--strip-comments ()
  "Remove every comment, trailing whitespace and blank line in the buffer."
  (let ((inhibit-read-only t))
    (dolist (r (reverse (jm-ediff--comment-ranges (point-min) (point-max))))
      (delete-region (car r) (cdr r)))
    (delete-trailing-whitespace (point-min) (point-max))
    (goto-char (point-min))
    (flush-lines "^[[:space:]]*$")))

(defun jm-ediff--comment-free-copy (buffer)
  "Return a read-only copy of BUFFER without comments or blank lines."
  (let* ((mode (buffer-local-value 'major-mode buffer))
         (copy (generate-new-buffer
                (concat "[no comments] " (jm-ediff-version-label buffer)))))
    (with-current-buffer copy
      (insert-buffer-substring-no-properties buffer)
      (setq default-directory (buffer-local-value 'default-directory buffer))
      (funcall mode)
      (jm-ediff--strip-comments)
      (set-buffer-modified-p nil)
      (setq buffer-read-only t))
    copy))

(defun jm-ediff--kill-copies ()
  "Kill the comment-free copies the current session compares."
  (dolist (b jm-ediff--copies)
    (when (buffer-live-p b)
      (with-current-buffer b (set-buffer-modified-p nil))
      (kill-buffer b))))

(defun jm-ediff-without-comments ()
  "Compare copies of buffers A and B without comments in a second session."
  (interactive)
  (ediff-barf-if-not-control-buffer)
  (let ((copies (list (jm-ediff--comment-free-copy ediff-buffer-A)
                      (jm-ediff--comment-free-copy ediff-buffer-B))))
    (ediff-buffers (car copies) (cadr copies)
                   (list (lambda ()
                           (setq jm-ediff--copies copies)
                           (add-hook 'ediff-cleanup-hook #'jm-ediff--kill-copies nil t))))))

;;;; Session start

(defun jm-ediff--setup-keys ()
  "Bind #c and #C in the session's control panel when comments mode is on."
  (when jm-ediff-comments-mode
    (define-key ediff-mode-map "#c" #'jm-ediff-toggle-comments)
    (define-key ediff-mode-map "#C" #'jm-ediff-without-comments)))

(defun jm-ediff--start-labels ()
  "Label the buffers of a session starting with labels mode on."
  (when jm-ediff-version-labels-mode
    (jm-ediff--install-labels)
    (add-hook 'ediff-cleanup-hook #'jm-ediff--restore-labels nil t)))

(defun jm-ediff--start-comments ()
  "Play comments down in a session starting with comments mode on."
  (when jm-ediff-comments-mode
    (setq jm-ediff--comments-session-p t)
    (jm-ediff--set-comments t)
    (add-hook 'ediff-cleanup-hook #'jm-ediff--remove-comment-overlays nil t)))

;;;; Modes

;;;###autoload
(define-minor-mode jm-ediff-version-labels-mode
  "Label each buffer of new Ediff sessions with its version and file."
  :global t
  :group 'jm-ediff
  (if jm-ediff-version-labels-mode
      (add-hook 'ediff-startup-hook #'jm-ediff--start-labels)
    (remove-hook 'ediff-startup-hook #'jm-ediff--start-labels)))

;;;###autoload
(define-minor-mode jm-ediff-comments-mode
  "Play down comments in the difference regions of new Ediff sessions."
  :global t
  :group 'jm-ediff
  (if jm-ediff-comments-mode
      (progn
        (add-hook 'ediff-keymap-setup-hook #'jm-ediff--setup-keys)
        (add-hook 'ediff-startup-hook #'jm-ediff--start-comments)
        (advice-add 'ediff-update-diffs :after #'jm-ediff--after-update-diffs))
    (remove-hook 'ediff-keymap-setup-hook #'jm-ediff--setup-keys)
    (remove-hook 'ediff-startup-hook #'jm-ediff--start-comments)
    ;; Sessions started while it was on keep redrawing their comments.
    (unless (cl-some (lambda (b) (and (buffer-live-p b)
                                      (buffer-local-value 'jm-ediff--comments-session-p b)))
                     ediff-session-registry)
      (advice-remove 'ediff-update-diffs #'jm-ediff--after-update-diffs))))

(provide 'ediff-helpers)
;;; ediff-helpers.el ends here
