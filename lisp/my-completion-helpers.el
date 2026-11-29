;; -*- lexical-binding: nil -*-
(require 'yasnippet)

(defvar in-buffer-completion-capf-p) ; defined in emacs.el

;;;###autoload
(defun try-yas-expand ()
  "Return t iff we successfully expand with `yasnippet'"
  (with-suppressed-warnings ((obsolete yas-fallback-behavior))
    (let ((yas-fallback-behavior 'return-nil))
      (and (looking-at "\\>")                ;; at the end of a word
           (not (nth 4 (syntax-ppss)))       ;; not in a comment
           (yas-expand-from-trigger-key)))))

;;;###autoload
(defun try-completion-at-point ()
  "Try to expand with capf completion. Return t if
this succeeds, otherwise nil."
  (when (and in-buffer-completion-capf-p
             (completion-at-point))
    t))

;;;###autoload
(defun yas-or-complete-or-indent-for-tab ()
  "Do yasnippet expansion if possible, else perform completion
expansion if possible, else call `indent-for-tab-command'"
  (interactive)
  (cond
   ((minibufferp) (minibuffer-complete))
   ((try-yas-expand))
   ((try-completion-at-point))
   (t (indent-for-tab-command))
   ))

;;;; File completion: dated names first

(declare-function vertico-sort-history-length-alpha "vertico" (candidates))

(defconst jm-vertico--dated-regexp "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}"
  "Matches a name beginning YYYY-MM-DD.")

;;;###autoload
(defun jm-vertico-sort-dated-first (candidates)
  "Sort CANDIDATES with names beginning YYYY-MM-DD first, newest date first.
The remaining names follow in vertico's usual order: history, then
length, then alphabetical (`vertico-sort-history-length-alpha').
emacs.el sets this as vertico's sort function for file completion."
  (let (dated others)
    (dolist (c candidates)
      (if (string-match-p jm-vertico--dated-regexp c)
          (push c dated)
        (push c others)))
    (nconc (sort (nreverse dated)
                 (lambda (a b) (string> (substring a 0 10) (substring b 0 10))))
           (vertico-sort-history-length-alpha (nreverse others)))))

(provide 'my-completion-helpers)
