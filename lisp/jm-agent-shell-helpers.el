;;; jm-agent-shell-helpers.el --- Hook functions for agent-shell sessions -*- lexical-binding: t -*-

;;; Commentary:

;; Hook functions for agent-shell, wired up in the agent-shell block of
;; emacs.el.  Together with that wiring:
;;
;; - Shell buffers and both viewport modes wrap lines at `fill-column'
;;   (`jm-agent-shell-wrap': `visual-line-mode', which turns on
;;   `visual-fill-column-mode').  C-c w in each toggles
;;   `visual-fill-column-mode', for reading in a wide window.
;; - Switching a viewport between its edit and view modes hides any
;;   completion preview first, so no preview overlay is left behind
;;   (`jm-agent-shell-viewport-hide-preview-on-mode-change').

;;; Code:

(require 'agent-shell)

(declare-function completion-preview-hide "completion-preview" ())

;;;###autoload
(defun jm-agent-shell-wrap ()
  "Wrap the buffer's lines at `fill-column'.
Turn on `visual-line-mode', whose hook in emacs.el turns on
`visual-fill-column-mode'.  For agent-shell's mode hooks."
  (visual-line-mode 1))

;;;###autoload
(defun jm-agent-shell-viewport-hide-preview-on-mode-change ()
  "Hide the completion preview before this buffer changes major mode.
The viewport switches between its edit and view modes in one buffer, and
a preview showing at the switch would otherwise be left behind."
  (add-hook 'change-major-mode-hook #'completion-preview-hide nil t))

(provide 'jm-agent-shell-helpers)
;;; jm-agent-shell-helpers.el ends here
