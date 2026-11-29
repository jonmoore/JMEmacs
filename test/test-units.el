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
    (should-error (jm-profile--require-for-claude) :type 'user-error)))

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
