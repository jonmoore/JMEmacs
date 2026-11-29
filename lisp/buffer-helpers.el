;;; buffer-helpers.el --- Helpers for working with buffers, files and windows -*- lexical-binding: t -*-

;;; Commentary:

;; Adding and removing a window on the right
;; - `add-window-on-the-right' widens the frame by the width of its right-most
;;   window and fills the new space with a new window, so the existing windows
;;   keep their widths.
;; - `remove-window-on-the-right' deletes the right-most window and narrows
;;   the frame by its width, again leaving the other windows' widths as they
;;   were.
;; - This works on macOS as well as under WSLg, where the frame resizes
;;   asynchronously.  If the frame grows by less than asked, the new window
;;   gets only the width gained, and none if the frame didn't widen, so the
;;   existing windows are never squeezed.
;;
;; Buffers that `previous-buffer' and `next-buffer' skip
;; - emacs.el sets `switch-to-prev-buffer-skip' to
;;   `buffer-helpers-skip-special-buffer-p': switching skips buffers whose
;;   name contains *...*, except those whose major mode is in
;;   `buffer-helpers-switchable-special-modes' (by default Ibuffer, the Magit
;;   repository list and the Org agenda).

;;; Code:

(require 'seq)

(defvar pulse-delay)

;;;###autoload
(defun move-file-and-buffer (dir)
  "Moves both current buffer and file it's visiting to DIR."
  (interactive "DNew directory: ")
  (let* ((name (buffer-name))
	 (filename (buffer-file-name))
	 (dir
	  (if (string-match dir "\\(?:/\\|\\\\)$")
	      (substring dir 0 -1) dir))
	 (newname (concat dir "/" name)))
    (if (not filename)
	(message "Buffer '%s' is not visiting a file!" name)
      (progn
	(copy-file filename newname 1)
	(delete-file filename)
	(set-visited-file-name newname)
	(set-buffer-modified-p nil)
	t))))

;;;###autoload
(defun rename-file-and-buffer (new-name)
  "Renames both current buffer and file it's visiting to NEW-NAME."
  (interactive "sNew name: ")
  (let ((name (buffer-name))
	(filename (buffer-file-name)))
    (if (not filename)
	(message "Buffer '%s' is not visiting a file!" name)
      (if (get-buffer new-name)
	  (message "A buffer named '%s' already exists!" new-name)
	(progn
	  (rename-file name new-name 1)
	  (rename-buffer new-name)
	  (set-visited-file-name new-name)
	  (set-buffer-modified-p nil))))))

;;;###autoload
(defun buffer-file-names-in-selected-frame ()
  "Return the comma-separated names of the buffers displayed in the same
frame as the current buffer, as determined by `get-buffer-window',
searching all frames."
  (mapconcat 'identity
             (delete-dups 
              (mapcar (lambda (w) 
                        (buffer-name  (window-buffer w)))
                      (window-list (window-frame (get-buffer-window (current-buffer) t)))))
             ", "))

;;;###autoload
(defun swap-buffers-previous-window-and-select ()
  "Swap the buffers displayed in the selected window and the previous
window, selecting the previous window."
  (interactive)
  (window-swap-states (selected-window) (previous-window)))

;;;###autoload
(defun swap-buffers-previous-window ()
  "Swap the buffers displayed in the selected window and the previous
window, maintaining the selected window."
  (interactive)
  (window-swap-states (selected-window) (previous-window))
  (other-window 1))

;;;###autoload
(defun swap-buffers-next-window-and-select ()
  "Swap the buffers displayed in the selected and next windows.
The next window is selected afterwards."
  (interactive)
  (window-swap-states (selected-window) (next-window)))

;;;###autoload
(defun swap-buffers-next-window ()
  "Swap the buffers displayed in the selected and next windows.
The selected window stays selected."
  (interactive)
  (window-swap-states (selected-window) (next-window))
  (other-window -1))

;;;###autoload
(defun rotate-buffers-backwards-in-windows-and-select ()
  "Rotate the buffers displayed in the current frame's windows maintaining
window order so that the current buffer is displayed in the previous
window, which is selected."
  (interactive)
  (mapcar
   (lambda (w) (window-swap-states w (previous-window w)))
   (cdr (window-list))))

;;;###autoload
(defun rotate-buffers-backwards-in-windows ()
  "Call `rotate-buffers-backwards-in-windows-and-select' then select
the (then) next window, maintaining the selected window."
  (interactive)
  (rotate-buffers-backwards-in-windows-and-select)
  (other-window 1))

;;;###autoload
(defun rotate-buffers-forwards-in-windows-and-select ()
  "Rotate the buffers displayed in the current frame's windows maintaining
window order so that the current buffer is displayed in the next window,
which is selected."
  (interactive)
  (mapcar 
   (lambda (w) (window-swap-states w (next-window w)))
   (cdr (reverse (window-list)))))

;;;###autoload
(defun rotate-buffers-forwards-in-windows ()
  "Call `rotate-buffers-forwards-in-windows-and-select' then select
the (then) previous window, maintaining the selected window."
  (interactive)
  (rotate-buffers-forwards-in-windows-and-select)
  (other-window -1))

;;;###autoload
(defun delete-unselected-frames ()
  "Delete unselected frames. Useful as emacs may think they are invisible 
even when they are not"
  (mapcar
   (lambda (f)
     (if (not (eq f (selected-frame)))
         (delete-frame f)
       ))
   (frame-list)))

;;;###autoload
(defun cycle-frame-maximized ()
  "Cycle current frame state through maximized and normal."
  (interactive)
  (set-frame-parameter nil 'fullscreen
                       (if (not (eq (frame-parameter nil 'fullscreen) 'maximized))
                           'maximized
                         nil)))

;;;###autoload
(defun buffer-contents (buffer &optional with-properties)
  "Return the contents of BUFFER as a string.  Signal an error if
BUFFER is not live.  If WITH-PROPERTIES is non-nil, return text
with properties."
  (unless (buffer-live-p (get-buffer buffer))
    (error "Error: buffer %s is not live." buffer))
  (with-current-buffer buffer
    (if with-properties
        (buffer-substring (point-min) (point-max))
      (buffer-substring-no-properties (point-min) (point-max)))))

;;;###autoload
(defun apply-function-to-region (fn beg end)
  (interactive "aFunction to apply: \nr")
  (let ((result (funcall fn (buffer-substring-no-properties beg end))))
    (delete-region beg end)
    (insert result)))

;;;###autoload
(defun other-window-pulse-one-line (count &optional all-frames interactive)
  "Run `other-window' and pulse the current line afterwards."
  (interactive "p\ni\np")
  (other-window count all-frames interactive)
  (let ((pulse-delay 0.05))
    (pulse-momentary-highlight-one-line)))

(defun buffer-helpers--rightmost-window ()
  "Return the sole right-most window of the selected frame.  Signal a
`user-error' if the right edge is split vertically."
  (let ((edge (window-at-side-list nil 'right)))
    (when (cdr edge)
      (user-error "Right edge is split vertically"))
    (car edge)))

(defun buffer-windows--preserve-other-widths (window preserve)
  "Set horizontal preserve-size PRESERVE on every window of WINDOW's frame
but WINDOW."
  (dolist (w (window-list (window-frame window) 'exclude-minibuf))
    (unless (eq w window) (window-preserve-size w t preserve))))

(defvar buffer-helpers-frame-resize-timeout 1.0
  "Seconds to wait for a frame to take a width it was asked to take.
Under WSLg the frame resizes some time after `set-frame-width' returns.")

(defun buffer-helpers--set-frame-width-then (width fn)
  "Ask the selected frame to be WIDTH pixels wide, then call FN.
FN is called once the frame has that width, which may be after this
returns, or after `buffer-helpers-frame-resize-timeout' seconds if it
never gets it."
  (let ((frame (selected-frame))
        (deadline (+ (float-time) buffer-helpers-frame-resize-timeout))
        (timer nil))
    (set-frame-width frame width nil t)
    (if (= (frame-pixel-width frame) width)
        (funcall fn)
      (setq timer
            (run-at-time
             0.05 0.05
             (lambda ()
               (when (or (not (frame-live-p frame))
                         (= (frame-pixel-width frame) width)
                         (> (float-time) deadline))
                 (cancel-timer timer)
                 (when (frame-live-p frame)
                   (with-selected-frame frame (funcall fn))))))))))

;;;###autoload
(defun remove-window-on-the-right ()
  "Delete the window on the right of the selected frame and shrink the
frame, leaving the other windows at their original sizes."
  (interactive)
  (let* ((rightmost (buffer-helpers--rightmost-window))
         (width     (window-pixel-width rightmost)))
    (unless (window-parent rightmost)
      (user-error "Only one window"))
    (delete-window rightmost)
    (let ((new-rightmost (car (window-at-side-list nil 'right))))
      (buffer-windows--preserve-other-widths new-rightmost t)
      (buffer-helpers--set-frame-width-then
       (- (frame-pixel-width) width)
       (lambda ()
         (when (window-live-p new-rightmost)
           (buffer-windows--preserve-other-widths new-rightmost nil)))))))

;;;###autoload
(defun add-window-on-the-right ()
  "Add a new window on the right of the selected frame, with the same width
as the current right-most window, widening the frame to make room.
If the frame grows by less than that, the new window gets only the width
gained; if it grows by less than two columns, as when the window manager
refuses or reverts the resize, no window is added."
  (interactive)
  (let* ((rightmost (buffer-helpers--rightmost-window))
         (width     (window-pixel-width rightmost))
         (before    (frame-pixel-width)))
    (buffer-windows--preserve-other-widths rightmost t)
    (buffer-helpers--set-frame-width-then
     (+ before width)
     (lambda ()
       (when (window-live-p rightmost)
         (let ((gained (- (frame-pixel-width) before)))
           (if (< gained (* 2 (frame-char-width)))
               (message "The frame didn't widen, so no window was added")
             (let ((window-combination-resize nil))
               (split-window rightmost (- (min gained width)) 'right t))))
         (buffer-windows--preserve-other-widths rightmost nil))))))

;;;; Buffers that previous-buffer and next-buffer skip

(defcustom buffer-helpers-switchable-special-modes
  '(ibuffer-mode magit-repolist-mode org-agenda-mode)
  "Major modes of buffers named *...* that `previous-buffer' and
`next-buffer' still switch to.  See `buffer-helpers-skip-special-buffer-p'."
  :type '(repeat symbol)
  :group 'windows)

;;;###autoload
(defun buffer-helpers-skip-special-buffer-p (_window buffer _bury-or-kill)
  "Return non-nil if switching to the previous or next buffer should skip BUFFER.
For `switch-to-prev-buffer-skip': skips buffers whose name contains
*...*, unless their major mode is, or derives from, one of
`buffer-helpers-switchable-special-modes'."
  (and (string-match-p "\\*.*\\*" (buffer-name buffer))
       (let ((mode (buffer-local-value 'major-mode buffer)))
         (not (seq-some (lambda (m) (provided-mode-derived-p mode m))
                        buffer-helpers-switchable-special-modes)))))

(provide 'buffer-helpers)
;;; buffer-helpers.el ends here
