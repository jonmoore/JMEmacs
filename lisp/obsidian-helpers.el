;;; obsidian-helpers.el --- Relative links and a command menu for obsidian.el -*- lexical-binding: t -*-

;;; Commentary:

;; Helpers for obsidian.el, wired up in the obsidian block of emacs.el, for
;; vaults that use relative Markdown links and folders:
;;
;; - `jm-obsidian-relative-link', installed as :filter-return advice on
;;   `obsidian-format-link', makes inserted links relative to the current
;;   note, so they work on GitHub and in any editor.
;; - `jm-obsidian-menu', on C-c M-o, lists the commands that suit such
;;   vaults, leaving out obsidian.el's wikilink, capture and daily-note
;;   commands.

;;; Code:

(require 'obsidian)
(require 'transient)

(defun jm-obsidian-relative-link (path)
  "Return vault PATH relative to the current note.
Keeps links as standard relative Markdown links, which work on GitHub
and in any editor, rather than wikilinks or vault-root paths.  External
links (containing a colon) are unchanged."
  (if (or (string-search ":" path) (not buffer-file-name))
      path
    (file-relative-name (expand-file-name path obsidian-directory)
                        (file-name-directory buffer-file-name))))

(transient-define-prefix jm-obsidian-menu ()
  "Obsidian vault commands."
  [["Find"
    ("j" "Jump to note" obsidian-jump)
    ("s" "Search notes" obsidian-search)
    ("t" "Find tag" obsidian-find-tag)]
   ["Links"
    ("l" "Insert link" obsidian-insert-link)
    ("f" "Follow link" obsidian-follow-link-at-point)
    ("b" "Back to previous note" obsidian-jump-back)]
   ["Backlinks"
    ("B" "Jump to backlink" obsidian-backlink-jump)
    ("p" "Toggle backlinks panel" obsidian-backlinks-mode)]
   ["Vault"
    ("r" "Rescan vault" obsidian-rescan-cache)]])

(provide 'obsidian-helpers)
;;; obsidian-helpers.el ends here
