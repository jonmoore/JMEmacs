;;; test-units.el --- ERT unit tests for helpers in lisp/  -*- lexical-binding: t -*-

;;; Commentary:

;; Fast tests that need no packages:
;;
;;   emacs -Q --batch -l test/test-units.el
;;
;; Inside Emacs, load this file and run M-x ert RET t RET instead.
;; Add tests here (or in more test-*.el files) as helpers change, and
;; especially before switching a lisp/ file to lexical-binding: t.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defvar jm-test-root
  (file-name-directory
   (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "Root of the JMEmacs checkout.")

(add-to-list 'load-path (expand-file-name "lisp" jm-test-root))

;;;; hexrgb

(require 'hexrgb)

(ert-deftest jm-hexrgb-hex-to-rgb ()
  (should (equal (hexrgb-hex-to-rgb "#FF0000") '(1.0 0.0 0.0)))
  (should (equal (hexrgb-hex-to-rgb "#000000") '(0.0 0.0 0.0))))

(ert-deftest jm-hexrgb-rgb-to-hex ()
  (should (string= (upcase (hexrgb-rgb-to-hex 1.0 0.0 0.0)) "#FFFF00000000"))
  (should (string= (upcase (hexrgb-rgb-to-hex 0.0 1.0 1.0)) "#0000FFFFFFFF")))

;;;; highlight-sexps-helpers

(require 'highlight-sexps-helpers)

(ert-deftest jm-weight-lists ()
  "Linear interpolation between two lists of numbers."
  (should (equal (weight-lists '(0 10) '(10 20) 0.0) '(0.0 10.0)))
  (should (equal (weight-lists '(0 10) '(10 20) 0.5) '(5.0 15.0)))
  (should (equal (weight-lists '(0 10) '(10 20) 1.0) '(10.0 20.0))))

;;;; org-wp-link

(require 'org-wp-link)

(ert-deftest jm-org-wp-path-to-url ()
  (let ((org-wp-language "en"))
    (should (equal (org-wp-path-to-url "Emacs Lisp")
                   "https://en.wikipedia.org/wiki/Emacs_Lisp"))
    (should (equal (org-wp-path-to-url "  Pi (mathematics) ")
                   "https://en.wikipedia.org/wiki/Pi_%28mathematics%29")))
  (let ((org-wp-language "de"))
    (should (equal (org-wp-path-to-url "Emacs")
                   "https://de.wikipedia.org/wiki/Emacs"))))

(ert-deftest jm-org-wp-link-registered ()
  (should (eq (org-link-get-parameter "wp" :follow) #'org-wp-follow)))

;;;; jm-profile

(require 'jm-profile)

(ert-deftest jm-profile-from-environment ()
  (let ((process-environment
         (append '("JM_PROFILE=work" "JM_PROFILE_COLOR=#076678"
                   "EMACS_SOCKET_NAME=server-work")
                 process-environment)))
    (should (equal (jm-profile) "work"))
    (should (equal (string-trim (jm-profile-badge)) "work"))
    (should (equal (plist-get (get-text-property 0 'face (jm-profile-badge)) :background)
                   "#076678"))
    (should (equal (jm-profile-desktop-dir "~/.emacs.d/mac.local")
                   "~/.emacs.d/mac.local-server-work"))))

(ert-deftest jm-profile-none ()
  (let ((process-environment
         (append '("JM_PROFILE" "EMACS_SOCKET_NAME") process-environment)))
    (should-not (jm-profile))
    (should (equal (string-trim (jm-profile-badge)) "no profile"))
    (should (equal (jm-profile-desktop-dir "~/.emacs.d/mac.local")
                   "~/.emacs.d/mac.local"))
    (should-error (jm-profile--require-for-claude) :type 'user-error)
    ;; A machine without profiles can turn the refusal off.
    (let ((jm-profile-require-for-claude nil))
      (should-not (jm-profile--require-for-claude)))))

;;;; buffer-helpers

(require 'buffer-helpers)

(ert-deftest jm-buffer-helpers-skip-special-buffer-p ()
  "Buffers named *...* are skipped unless their mode is switchable."
  (let ((plain (get-buffer-create "plain"))
        (special (get-buffer-create "*special*"))
        (switchable (get-buffer-create "*switchable*"))
        (buffer-helpers-switchable-special-modes '(text-mode)))
    (unwind-protect
        (progn
          (with-current-buffer switchable (text-mode))
          (should-not (buffer-helpers-skip-special-buffer-p nil plain nil))
          (should (buffer-helpers-skip-special-buffer-p nil special nil))
          (should-not (buffer-helpers-skip-special-buffer-p nil switchable nil))
          ;; Modes derived from a switchable mode are switchable too.
          (with-current-buffer switchable (org-mode))
          (should (provided-mode-derived-p 'org-mode 'text-mode))
          (should-not (buffer-helpers-skip-special-buffer-p nil switchable nil)))
      (mapc #'kill-buffer (list plain special switchable)))))

(defun jm-test--window-widths ()
  "Pixel widths of the selected frame's windows, left to right."
  (mapcar #'window-pixel-width (window-list nil 'nomini (frame-first-window))))

(defun jm-test--add-and-remove-window-on-the-right ()
  "Add then remove a window on the right; check the other windows keep
their widths and the frame gets back its width."
  (delete-other-windows)
  (let ((frame-width (frame-pixel-width)))
    (unwind-protect
        (progn
          (split-window-right 30)
          (let ((before (jm-test--window-widths)))
            (add-window-on-the-right)
            (should (jm-test--wait-for (lambda () (= (length (window-list)) 3))))
            (should (= (frame-pixel-width) (+ frame-width (car (last before)))))
            (should (equal (butlast (jm-test--window-widths)) before))
            (should (equal (car (last (jm-test--window-widths))) (car (last before))))
            (remove-window-on-the-right)
            (should (jm-test--wait-for (lambda () (= (frame-pixel-width) frame-width))))
            (should (jm-test--wait-for
                     (lambda () (not (window-preserved-size (frame-first-window) t)))))
            (should (equal (jm-test--window-widths) before))))
      (delete-other-windows)
      (set-frame-width nil frame-width nil t))))

(defun jm-test--wait-for (pred)
  "Process events for up to 3 seconds until PRED returns non-nil."
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(ert-deftest jm-buffer-helpers-window-on-the-right ()
  (jm-test--add-and-remove-window-on-the-right))

(ert-deftest jm-buffer-helpers-window-on-the-right-async ()
  "As under WSLg, where the frame takes its new width after a delay."
  (let ((set-width (symbol-function 'set-frame-width)))
    (cl-letf (((symbol-function 'set-frame-width)
               (lambda (frame width &optional pretend pixelwise)
                 (run-at-time 0.2 nil (lambda ()
                                        (funcall set-width frame width pretend pixelwise)
                                        (redisplay t))))))
      (jm-test--add-and-remove-window-on-the-right))))

(defun jm-test--add-window-when-frame-grows-by (fraction)
  "Add a window on the right while the window manager lets the frame grow
by only FRACTION of the width asked for.  Return (WIDTHS-BEFORE
WIDTHS-AFTER WIDTH-ASKED GAINED).
The frame's width is simulated: a batch frame snaps back to the
terminal's width whenever events are processed."
  (delete-other-windows)
  (let* ((frame-width (frame-pixel-width))
         (simulated frame-width)
         (buffer-helpers-frame-resize-timeout 0.3))
    (unwind-protect
        (progn
          (split-window-right 30)
          (let* ((before (jm-test--window-widths))
                 (asked (car (last before))))
            (cl-letf (((symbol-function 'set-frame-width)
                       (lambda (_frame width &optional _pretend _pixelwise)
                         (setq simulated
                               (+ frame-width (round (* fraction (- width frame-width)))))))
                      ((symbol-function 'frame-pixel-width)
                       (lambda (&optional _frame) simulated)))
              (add-window-on-the-right)
              (jm-test--wait-for
               (lambda () (not (window-preserved-size (frame-first-window) t)))))
            (should-not (window-preserved-size (frame-first-window) t))
            (list before (jm-test--window-widths) asked (- simulated frame-width))))
      (delete-other-windows))))

(ert-deftest jm-buffer-helpers-window-on-the-right-refused ()
  "When the frame doesn't widen, no window is added and none is squeezed."
  (pcase-let ((`(,before ,after . ,_) (jm-test--add-window-when-frame-grows-by 0)))
    (should (equal after before))))

(ert-deftest jm-buffer-helpers-window-on-the-right-partial ()
  "When the frame widens by less than asked, the new window gets what it gained."
  (pcase-let ((`(,before ,after ,asked ,gained)
               (jm-test--add-window-when-frame-grows-by 0.5)))
    (should (< 0 gained asked))
    (should (= (length after) 3))
    (should (= (car after) (car before)))
    (should (= (car (last after)) gained))))

;;;; ediff-helpers

(require 'ediff-helpers)

(defun jm-test--c-buffer (name text)
  "Return a new `c-mode' buffer NAME containing TEXT."
  (with-current-buffer (generate-new-buffer name)
    (insert text)
    (c-mode)
    (current-buffer)))

(defun jm-test--comment-overlays (buffer)
  "The text under BUFFER's comment overlays."
  (with-current-buffer buffer
    (mapcar (lambda (o) (buffer-substring-no-properties (overlay-start o) (overlay-end o)))
            (seq-filter (lambda (o) (overlay-get o 'jm-ediff-comment))
                        (overlays-in (point-min) (point-max))))))

(ert-deftest jm-ediff-code-text ()
  "Comments are found by the buffer's syntax, even starting mid-comment."
  (with-current-buffer (jm-test--c-buffer "t.c" "int a; /* one\n two */ int b; // three\n\"/* no */\";\n")
    (unwind-protect
        (progn
          (should (equal (jm-ediff--code-text (point-min) (point-max))
                         "inta;intb;\"/*no*/\";"))
          (should (equal (jm-ediff--comment-ranges 12 38) '((12 . 22) (30 . 38)))))
      (kill-buffer))))

(ert-deftest jm-ediff-session ()
  "A session labels its buffers, plays comments down, skips comment-only
differences, and compares comment-free copies; quitting undoes it all."
  (let ((ediff-window-setup-function #'ediff-setup-windows-plain)
        (jm-ediff-version-labels-mode t)
        (jm-ediff-comments-mode t)
        (a (jm-test--c-buffer "a.c" "int x = 1; /* old */\n\nint y = 2;\n\nint z = 3;\n"))
        (b (jm-test--c-buffer "b.c" "int x = 1; /* new */\n\nint y = 5;\n\nint z = 3; // added\n")))
    (jm-ediff-comments-mode 1)
    (jm-ediff-version-labels-mode 1)
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore)
                  ((symbol-function 'yes-or-no-p) #'ignore))
          (with-current-buffer (ediff-buffers a b)
            (should (equal (with-current-buffer a (format "%s" header-line-format)) " A: a.c"))
            (should (equal (get-text-property 1 'face (buffer-local-value 'header-line-format b))
                           '(:inherit ediff-current-diff-B :weight bold :height 1.1)))
            (should (equal (jm-test--comment-overlays a) '("/* old */")))
            (should (equal (mapcar #'jm-ediff--comments-only-p '(0 1 2)) '(t nil t)))
            (ediff-next-difference)
            (should (= ediff-current-difference 1))
            (ediff-update-diffs)
            (should (equal (jm-test--comment-overlays a) '("/* old */")))
            ;; #c turns it off for this session.
            (jm-ediff-toggle-comments)
            (should-not (jm-test--comment-overlays a))
            (ediff-next-difference)
            (should (= ediff-current-difference 2))
            (jm-ediff-toggle-comments)
            ;; #C compares comment-free copies in a second session.
            (let ((ctl (current-buffer)))
              (jm-ediff-without-comments)
              (let* ((ctl2 (seq-find (lambda (c) (not (eq c ctl))) ediff-session-registry))
                     (copies (buffer-local-value 'jm-ediff--copies ctl2)))
                (should (equal (mapcar #'buffer-name copies)
                               '("[no comments] a.c" "[no comments] b.c")))
                (should (equal (with-current-buffer (car copies) (buffer-string))
                               "int x = 1;\nint y = 2;\nint z = 3;\n"))
                (should (buffer-local-value 'buffer-read-only (car copies)))
                (with-current-buffer ctl2 (ediff-really-quit nil))
                (should-not (seq-some #'buffer-live-p copies))
                (should (buffer-live-p ctl))))
            (ediff-really-quit nil))
          (should-not (local-variable-p 'header-line-format a))
          (should-not (jm-test--comment-overlays b)))
      (jm-ediff-comments-mode -1)
      (jm-ediff-version-labels-mode -1)
      (mapc #'kill-buffer (list a b)))))

(ert-deftest jm-ediff-version-labels ()
  "Labels name the working tree, a committed revision, or the buffer."
  (let* ((dir (file-name-as-directory (make-temp-file "jm-ediff-" t)))
         (default-directory dir)
         (file (expand-file-name "src/foo.c" dir)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file))
          (with-temp-file file (insert "int x;\n"))
          (dolist (args '(("init" "-q") ("add" ".")
                          ("-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "-m" "Fix rounding")))
            (apply #'call-process "git" nil nil nil args))
          (let ((hash (car (process-lines "git" "log" "-1" "--format=%h")))
                (visiting (find-file-noselect file)))
            (unwind-protect
                (progn
                  (should (equal (jm-ediff-version-label visiting)
                                 "WORKING TREE (uncommitted) · src/foo.c"))
                  (with-current-buffer (get-buffer-create (format "foo.c.~%s~" hash))
                    (setq default-directory (file-name-directory file))
                    (should (equal (jm-ediff-version-label (current-buffer))
                                   (format "%s Fix rounding · src/foo.c" hash)))
                    (kill-buffer))
                  (with-temp-buffer
                    (rename-buffer "scratch-copy" t)
                    (should (equal (jm-ediff-version-label (current-buffer))
                                   (buffer-name)))))
              (kill-buffer visiting))))
      (delete-directory dir t))))

;;;; jm-calm-diff-theme

(ert-deftest jm-calm-diff-theme ()
  "The theme tints changed lines, refines more strongly, and disables cleanly."
  (require 'diff-mode)
  (require 'ediff)
  (let ((custom-theme-load-path (cons (expand-file-name "lisp" jm-test-root)
                                      custom-theme-load-path)))
    (load-theme 'jm-calm-diff t)
    (unwind-protect
        (progn
          (should (equal (face-attribute 'diff-added :background nil t) "#0d3a7a"))
          (should (eq (face-attribute 'diff-added :foreground nil t) 'unspecified))
          (should (equal (face-attribute 'diff-refine-removed :background nil t) "#6e2c8f"))
          (should (equal (face-attribute 'diff-indicator-added :foreground nil t) "#7fdcc0"))
          (should (equal (face-attribute 'ediff-current-diff-C :background nil t) "#334a7a"))
          (should (equal (face-attribute 'ediff-odd-diff-A :background nil t) "#101086"))
          (should (eq (face-attribute 'diff-file-header :weight nil t) 'bold)))
      (disable-theme 'jm-calm-diff))
    (should-not (equal (face-attribute 'diff-added :background nil t) "#0d3a7a"))))

;;;; wsl-helpers

(require 'wsl-helpers)

(ert-deftest jm-wsl-helpers-clean-clipboard-selection ()
  "A selection keeps only the text before its first NUL."
  (let ((clean (lambda (value)
                 (wsl-helpers-clean-clipboard-selection (lambda (&rest _) value)
                                                        'CLIPBOARD 'STRING))))
    (should (equal (funcall clean "pasted\0\377junk") "pasted"))
    (should (equal (funcall clean "plain") "plain"))
    (should (equal (funcall clean "") ""))
    (should-not (funcall clean nil))))

;;;; update-personal-autoloads

(require 'update-personal-autoloads)

(defun jm-test--file-mtime (file seconds-ago)
  "Set FILE's modification time to SECONDS-AGO seconds before now."
  (set-file-times file (time-subtract nil seconds-ago)))

(ert-deftest jm-update-personal-autoloads ()
  "Autoloads are generated, regenerated when stale, and dropped for removed files."
  (let* ((dir (file-name-as-directory (make-temp-file "jm-autoloads-" t)))
         (out (expand-file-name "personal-autoloads.el" dir))
         (foo (expand-file-name "foo.el" dir))
         (bar (expand-file-name "bar.el" dir))
         (default-directory default-directory))
    (unwind-protect
        (progn
          (with-temp-file foo
            (insert ";;; foo.el  -*- lexical-binding: t -*-\n"
                    ";;;###autoload\n(defun foo-cmd () (interactive))\n"))
          (with-temp-file bar
            (insert ";;; bar.el  -*- lexical-binding: t -*-\n"
                    ";;;###autoload\n(defun bar-cmd () (interactive))\n"))
          (update-personal-autoloads-ex dir out)
          (should (file-exists-p out))
          (should-not (update-personal-autoloads--stale-p dir out))
          (with-temp-buffer
            (insert-file-contents out)
            (should (string-match-p "lexical-binding: t" (buffer-string)))
            (should (string-match-p "(autoload 'foo-cmd \"foo\"" (buffer-string)))
            (should (string-match-p "(autoload 'bar-cmd \"bar\"" (buffer-string))))
          ;; Up to date: no change.
          (jm-test--file-mtime foo 100)
          (jm-test--file-mtime bar 100)
          (set-file-times dir (time-subtract nil 100))
          (should-not (update-personal-autoloads--stale-p dir out))
          ;; Removing a file makes it stale, and its autoloads go.
          (delete-file bar)
          (jm-test--file-mtime foo 100)
          (set-file-times dir nil)
          (jm-test--file-mtime out 50)
          (should (update-personal-autoloads--stale-p dir out))
          (update-personal-autoloads-ex dir out)
          (with-temp-buffer
            (insert-file-contents out)
            (should (string-match-p "(autoload 'foo-cmd" (buffer-string)))
            (should-not (string-match-p "bar-cmd" (buffer-string)))))
      (delete-directory dir t))))

(ert-deftest jm-update-personal-autoloads-keeps-default-directory ()
  "Generating autoloads doesn't change `default-directory'."
  (let* ((dir (file-name-as-directory (make-temp-file "jm-autoloads-" t)))
         (before default-directory))
    (unwind-protect
        (progn
          (update-personal-autoloads-ex dir (expand-file-name "personal-autoloads.el" dir))
          (should (equal default-directory before)))
      (delete-directory dir t))))

(when noninteractive
  (ert-run-tests-batch-and-exit))

;;; test-units.el ends here
