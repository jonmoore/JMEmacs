;;; jm-profile.el --- Follow the shell's profile (personal, work, ...) -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The dotfiles' `profile' bash function picks a profile for a shell and
;; exports, among others:
;;
;;   JM_PROFILE         profile name, e.g. "work"
;;   JM_PROFILE_COLOR   its colour, e.g. "#076678"
;;   CLAUDE_CONFIG_DIR  Claude Code account and settings (unset = ~/.claude)
;;   GH_CONFIG_DIR      gh account, used by git's credential helper
;;   EMACS_SOCKET_NAME  set when the profile has an Emacs of its own
;;
;; Emacs started from that shell inherits them, and so do agent-shell,
;; magit and shells inside Emacs.  `jm-profile-setup' adds the rest:
;;
;; - a badge in the mode line and frame title naming the profile;
;; - when EMACS_SOCKET_NAME is set, a server of that name (for
;;   emacsclient from the same profile) and a desktop file of its own,
;;   so a personal and a work Emacs can run side by side;
;; - agent-shell refuses to start Claude Code without a profile, unless
;;   `jm-profile-require-for-claude' is nil.  A machine that doesn't use the
;;   dotfiles' profiles sets it to nil in its init.el, before loading
;;   emacs.el.

;;; Code:

(defvar server-name)

(defvar jm-profile-require-for-claude t
  "Non-nil means agent-shell refuses to start Claude Code without a profile.
The profile picks the Claude Code account (CLAUDE_CONFIG_DIR), so this
stops an Emacs started outside a profile, e.g. from the Dock, using the
wrong one.  Set it to nil, before loading emacs.el, on a machine that
doesn't use the dotfiles' profiles.")

(defun jm-profile ()
  "Return the active profile's name, or nil when there is none."
  (let ((name (getenv "JM_PROFILE")))
    (and name (not (string-empty-p name)) name)))

(defun jm-profile-badge ()
  "Return the profile badge for the mode line."
  (let ((name (jm-profile))
        (color (getenv "JM_PROFILE_COLOR")))
    (propertize (format " %s " (or name "no profile"))
                'face `(:weight bold :foreground "white"
                        :background ,(if (and name color (not (string-empty-p color)))
                                         color
                                       "#cc241d"))
                'help-echo "Shell profile Emacs was started with (bash `profile')")))

(defun jm-profile-desktop-dir (dir)
  "Return the desktop directory to use instead of DIR.
DIR itself, unless the profile has its own Emacs (EMACS_SOCKET_NAME),
in which case DIR with the socket name appended."
  (let ((socket (getenv "EMACS_SOCKET_NAME")))
    (if (and socket (not (string-empty-p socket)))
        (concat (directory-file-name dir) "-" socket)
      dir)))

(defun jm-profile--require-for-claude (&rest _)
  "Signal an error unless a profile is active or none is required.
See `jm-profile-require-for-claude'."
  (when (and jm-profile-require-for-claude (not (jm-profile)))
    (user-error "No profile: start Emacs from a shell after `profile NAME'")))

(defun jm-profile-setup ()
  "Show the profile and keep this Emacs's server and desktop to it."
  (let ((socket (getenv "EMACS_SOCKET_NAME")))
    (when (and socket (not (string-empty-p socket)))
      (setq server-name socket)))
  (setq-default mode-line-format
                (cons '(:eval (jm-profile-badge))
                      (remove '(:eval (jm-profile-badge))
                              (default-value 'mode-line-format))))
  (setq frame-title-format
        (list (format "[%s] " (or (jm-profile) "no profile")) frame-title-format))
  (with-eval-after-load 'agent-shell-anthropic
    (advice-add 'agent-shell-anthropic-make-claude-client
                :before #'jm-profile--require-for-claude)))

(provide 'jm-profile)
;;; jm-profile.el ends here
