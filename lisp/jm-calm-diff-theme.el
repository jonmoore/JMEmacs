;;; jm-calm-diff-theme.el --- Calm diff colours for a navy background -*- lexical-binding: t -*-

;;; Commentary:

;; Overlay theme for magit, diff-mode, ediff and smerge, enabled by emacs.el
;; on top of word-perfect (background blue4, #00008b).  Changed lines get a
;; faint tint close to the navy background, and only refined (word-level)
;; changes get a stronger one, so syntax highlighting stays readable.
;;
;;   Role                                   Line     Highlighted  Refined  +/- sign
;;   Added, "theirs", ediff B               #0d3a7a  #124689      #1f6a8f  #7fdcc0
;;   Removed, "ours", ediff A               #3a1a7a  #462189      #6e2c8f  #e09ac8
;;   Merge base, ediff C/ancestor           #2a3f6a  #334a7a      #4a6290
;;
;; File and hunk headers, revision summaries, conflict headings and smerge
;; markers: #a8b4ff on #00006e.  Their highlighted forms, and magit's current
;; section: white on #0c0c9e.  diff-mode's file-header, index and
;; nonexistent-file lines: white on #00006e, the file header in bold.
;;
;; Ediff differences other than the current one alternate between #08087a
;; and #101086.  magit diff context: grey80, grey85 on #0c0c9e when
;; highlighted.
;;
;; M-x disable-theme RET jm-calm-diff shows the stock colours.

;;; Code:

(eval-when-compile (require 'cl-lib))

(deftheme jm-calm-diff
  "Calm diff colours for magit, diff-mode, ediff and smerge on a navy background.")

(let* ((added "#0d3a7a") (added-hl "#124689") (added-refined "#1f6a8f") (added-sign "#7fdcc0")
       (removed "#3a1a7a") (removed-hl "#462189") (removed-refined "#6e2c8f") (removed-sign "#e09ac8")
       (base "#2a3f6a") (base-hl "#334a7a") (base-refined "#4a6290")
       (header-fg "#a8b4ff") (header-bg "#00006e") (header-hl "#0c0c9e")
       (even "#08087a") (odd "#101086")
       (specs nil))
  (cl-flet ((faces (names &rest attrs)
              (dolist (name names)
                (push `(,name ((t ,@attrs))) specs))))
    ;; Changed lines
    (faces '(magit-diff-added magit-diff-their diff-added smerge-lower)
           :background added :extend t)
    (faces '(magit-diff-added-highlight magit-diff-their-highlight ediff-current-diff-B)
           :background added-hl :extend t)
    (faces '(diff-refine-added smerge-refined-added ediff-fine-diff-B)
           :background added-refined)
    (faces '(magit-diff-removed magit-diff-our diff-removed smerge-upper)
           :background removed :extend t)
    (faces '(magit-diff-removed-highlight magit-diff-our-highlight ediff-current-diff-A)
           :background removed-hl :extend t)
    (faces '(diff-refine-removed smerge-refined-removed ediff-fine-diff-A)
           :background removed-refined)
    (faces '(magit-diff-base smerge-base)
           :background base :extend t)
    (faces '(magit-diff-base-highlight ediff-current-diff-C ediff-current-diff-Ancestor)
           :background base-hl :extend t)
    (faces '(diff-refine-changed smerge-refined-changed
             ediff-fine-diff-C ediff-fine-diff-Ancestor)
           :background base-refined)
    ;; +/- signs
    (faces '(diff-indicator-added magit-diffstat-added) :foreground added-sign)
    (faces '(diff-indicator-removed magit-diffstat-removed) :foreground removed-sign)
    ;; Headers
    (faces '(magit-diff-hunk-heading magit-diff-revision-summary
             magit-diff-conflict-heading smerge-markers diff-header diff-hunk-header)
           :foreground header-fg :background header-bg :extend t)
    (faces '(magit-diff-file-heading)
           :foreground header-fg :background header-bg :weight 'bold :extend t)
    (faces '(magit-diff-hunk-heading-highlight magit-diff-revision-summary-highlight
             magit-diff-conflict-heading-highlight magit-section-highlight)
           :foreground "white" :background header-hl :extend t)
    (faces '(magit-diff-file-heading-highlight)
           :foreground "white" :background header-hl :weight 'bold :extend t)
    (faces '(diff-file-header) :foreground "white" :background header-bg :weight 'bold :extend t)
    (faces '(diff-index diff-nonexistent) :foreground "white" :background header-bg :extend t)
    ;; Ediff differences other than the current one
    (faces '(ediff-even-diff-A ediff-even-diff-B ediff-even-diff-C ediff-even-diff-Ancestor)
           :background even :extend t)
    (faces '(ediff-odd-diff-A ediff-odd-diff-B ediff-odd-diff-C ediff-odd-diff-Ancestor)
           :background odd :extend t)
    ;; magit context lines
    (faces '(magit-diff-context) :foreground "grey80" :extend t)
    (faces '(magit-diff-context-highlight) :foreground "grey85" :background header-hl :extend t))
  (apply #'custom-theme-set-faces 'jm-calm-diff (nreverse specs)))

(provide-theme 'jm-calm-diff)
;;; jm-calm-diff-theme.el ends here
