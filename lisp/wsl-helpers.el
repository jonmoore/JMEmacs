;;; wsl-helpers.el --- Workarounds for Emacs under WSLg -*- lexical-binding: t -*-

;;; Commentary:

;; Under WSLg, text pasted from the Windows clipboard can arrive with stray
;; bytes after a NUL, from a buffer overrun bug.
;; `wsl-helpers-clean-clipboard-selection' installed as :around advice on
;; `gui-backend-get-selection', as emacs.el does when `system-wsl-p', means a
;; paste yields only the text before the first NUL.

;;; Code:

;;;###autoload
(defun wsl-helpers-clean-clipboard-selection (orig &rest args)
  "Call ORIG with ARGS and drop everything from the first NUL in its result.
Around advice for `gui-backend-get-selection'."
  (let ((text (apply orig args)))
    (if-let* (((stringp text))
              (nul (string-search "\0" text)))
        (substring text 0 nul)
      text)))

(provide 'wsl-helpers)
;;; wsl-helpers.el ends here
