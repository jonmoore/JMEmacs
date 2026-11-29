;;; compare-upstream.el --- Diff local JMEmacs against upstream -*- lexical-binding: t; -*-

;;; Code:

(require 'ztree-diff)

;;;###autoload
(defun jm-compare-upstream ()
  "Download upstream JMEmacs and run `ztree-diff' against the local copy"
  (interactive)
  (let* ((lisp-dir (file-name-directory (locate-library "compare-upstream")))
         (local-dir (file-name-directory (directory-file-name lisp-dir)))
         (script (expand-file-name "compare.sh" local-dir))
         (upstream-dir (string-trim (shell-command-to-string script))))
    (if (and (not (string-empty-p upstream-dir))
             (file-directory-p upstream-dir))
        (ztree-diff local-dir upstream-dir)
      (user-error "compare.sh failed : %s" upstream-dir))))

(provide 'compare-upstream)

;;; compare-upstream.el ends here
