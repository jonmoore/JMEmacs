;;; emacs.el --- my customizations  -*- lexical-binding: nil -*-
;;; Commentary:
;; * Install Emacs.  For Windows, use the standard zip recommended at
;;   https://www.gnu.org/software/emacs/download.html
;; * Clone the repo containing this file
;; * Place the real .emacs.el in the standard location and from there
;;   * load this, e.g. (load "~/git/jonmoore/JMEmacs/emacs.el")
;;
;;   * For git/magit, as I have a note that exec-path should be set
;;   * early, set local-exec-paths to include paths to git.exe and
;;   * sh.exe.  For speed, don't use the wrappers in the cmd directory
;;   * of the official git Windows client.

;; Beware: In a complete WTF, various versions of Windows intercept
;; Ctrl-shift-0 and/or Ctrl-space.  Ctrl-shift-0 is the default binding for
;; sp-forward-slurp-sexp - think "Ctrl-)".
;;
;; For Windows 11
;;
;; Enter "Settings" in the start menu"; search for "Typing"; click "Advanced
;; Keyboard Settings"; click on "Input Language Hotkeys"; click on "Change Key
;; Sequence"; Change these to something other than "Not Assigned"; apply; change
;; to "Not Assigned"; Apply.
;;
;; Verification: After this Ctrl-) should be detected as a key in Emacs,
;; e.g. with C-h k C-)
;;
;; References:
;;
;; https://support.microsoft.com/en-us/kb/967893
;; http://superuser.com/questions/109066/how-to-disable-ctrlshift-keyboard-layout-switch-for-the-same-input-language-i
;; https://superuser.com/questions/327479/ctrl-space-always-toggles-chinese-ime-windows-7
;; https://stackoverflow.com/questions/179119/how-to-prevent-windows-xp-from-stealing-my-input-ctrl-space-which-is-meant-for-e
;; https://www.emacswiki.org/emacs/DisableImeForEmacs
;; https://superuser.com/a/706636
;;

;;; Code:

;; Local settings can be included in the real .emacs.el before or
;; after this file is loaded
(defvar personal-emacs-root
  (file-name-directory (if load-in-progress load-file-name
                         buffer-file-name))
  "*The root of my personal Emacs workspace.")
(message "Running emacs.el with personal-emacs-root %s" personal-emacs-root)

(setq inhibit-default-init t
      inhibit-splash-screen t
      inhibit-startup-screen t
      warning-minimum-level :error ; don't show a warnings window for trivia
      warning-minimum-log-level :warning)

;;; SYSTEM
(defconst system-win32-p (eq system-type 'windows-nt)
  "Are we running on a Windows system?")

(defconst system-linux-p (or (eq system-type 'gnu/linux)
                             (eq system-type 'linux))
  "Are we running on a GNU/Linux system?")

(defconst system-osx-p (eq system-type 'darwin)
  "Are we running on a Darwin (Mac OS X) system?")

(defconst system-wsl-p (and system-linux-p
                            (string-match-p "microsoft.*WSL2" operating-system-release)
                            t)
  "Are we running on WSL2 (Windows Subsystem for Linux 2)?")

;;; LOADING AND PACKAGE SYSTEM
(require 'package)

(setq load-prefer-newer t)
(setq package-archives
      '(("melpa"  . "https://melpa.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("gnu"    . "https://elpa.gnu.org/packages/")))

(setq package-archive-priorities
      '(("nongnu" . 20)
        ("melpa"  . 15)
        ("gnu"    . 10)))

;; basically irrelevant with https and otherwise a source of
;; tricky-to-diagnose issues
(setq package-check-signature nil)

(setopt package-autosuggest-mode t
        package-menu-use-current-if-no-marks nil)

;; nael-lsp's autoloads run (keymap-set nael-mode-map "C-c C-l" #'lsp)
;; before nael is loaded, which signals void-variable while packages are
;; activated.  Give them a throwaway keymap to bind into (early-init.el
;; does the same for activation at startup), then remove it so nael's
;; own `defvar-keymap' still defines the real map.  C-c C-l is bound
;; there in the nael use-package block below.
(defvar nael-mode-map (make-sparse-keymap))

;; The call to package-initialize is needed to stop Emacs trying to
;; install built-in packages from an external repository.  According
;; to the documentation of package-initialize, this call should not be
;; needed, as startup.el should do so before loading the user init
;; file, which loads this file.  However that is not happening
;; successfully on Windows, as evidenced by package--initialized not
;; getting set before this point.
(unless (bound-and-true-p package--initialized)
  (package-initialize))
(unless (featurep 'nael)
  (makunbound 'nael-mode-map))

(setopt use-package-always-ensure t
        use-package-always-defer t
        use-package-enable-imenu-support t
        use-package-compute-statistics t
        use-package-verbose t)

(require 'use-package)

;; `package-selected-packages' records which packages were installed on
;; purpose rather than as dependencies; `package-autoremove' and the
;; package menu rely on it.  The use-package declarations in this file
;; are that record, so build the list from them each session instead of
;; letting package.el save it to `custom-file' after every install.
;; Removing a declaration then lets `package-autoremove' offer to delete
;; the package and any dependencies only it needed.
;;
;; package.el has no option to stop saving the list; see Emacs bug#57503,
;; https://debbugs.gnu.org/57503, and the 2016 thread suggesting this
;; use-package advice:
;; https://lists.gnu.org/archive/html/help-gnu-emacs/2016-07/msg00331.html
(defun jm-package-select-ensured (name args &rest _)
  "Add the packages use-package ensures for NAME to `package-selected-packages'.
ARGS are the block's :ensure values, as passed to `use-package-ensure-elpa'."
  (dolist (ensure args)
    (let ((pkg (if (eq ensure t) (use-package-as-symbol name) ensure)))
      (when (consp pkg)                 ; (PACKAGE . ARCHIVE) from :pin
        (setq pkg (car pkg)))
      (when pkg
        (add-to-list 'package-selected-packages pkg)))))

(advice-add 'use-package-ensure-elpa :before #'jm-package-select-ensured)

(defun jm-package-select-vc (arg &rest _)
  "Add the package a use-package :vc block installs to `package-selected-packages'.
ARG is (PACKAGE SPEC REV), as passed to `use-package-vc-install'."
  (add-to-list 'package-selected-packages (car arg)))

(advice-add 'use-package-vc-install :before #'jm-package-select-vc)

(defun jm-package-set-selected-without-saving (&optional value)
  "Set `package-selected-packages' to VALUE, but don't save it.
Replaces `package--save-selected-packages', which also writes the list
to `custom-file'."
  (when (or value after-init-time)
    (setq package-selected-packages value)))

(advice-add 'package--save-selected-packages
            :override #'jm-package-set-selected-without-saving)

;; Somebody decided that warnings about too-wide docstrings, using package cl, etc. merit
;; opening a *Warnings* buffer with big bright red stop-sign icons by default.  People
;; have no sense sometimes.
(defvar warning-minimum-level :error)

;;; PERSONAL LISP
(mapc
 (lambda (relpath)
   (add-to-list 'load-path (concat personal-emacs-root relpath)))
 '("/lisp"))

(require 'update-personal-autoloads)
(update-personal-autoloads)
(load "personal-autoloads")

(defalias 'url-decode-string 'url-unhex-string)

;;;
;;; ENVIRONMENT, PATHS, ETC

;; use setenv because some functions call getenv, not shell-file-name
(setenv "SHELL" shell-file-name)

(setq user-full-name "Jonathan Moore")

;; Set exec-path early to accommodate magit
(when system-win32-p
  (require 'dos-w32)
  (setq exec-path (append
                   (mapcar 'directory-file-name
                           (bound-and-true-p local-exec-paths))
                   exec-path))
  (setenv "PATH" (mapconcat
                  'identity
                  (append
                   (mapcar (lambda (path) (replace-regexp-in-string "/" "\\" path nil t))
                           (bound-and-true-p local-exec-paths))
                   (list (getenv "PATH")))
                  path-separator)))

(when (or system-osx-p system-linux-p)
  (setq exec-path (append (bound-and-true-p local-exec-paths)
                          exec-path)))

;; Go installs user binaries under $GOPATH/bin.  Ask the Go toolchain itself for GOPATH,
;; but only when `go' is on the path.
(when (executable-find "go")
  (ignore-errors
    (let* ((gopath (with-temp-buffer
                     (when (zerop (call-process "go" nil t nil "env" "GOPATH"))
                       (string-trim (buffer-string)))))
           (go-bin (and gopath (not (string-empty-p gopath))
                        (expand-file-name "bin" gopath))))
      (when (and go-bin (file-directory-p go-bin))
        (add-to-list 'exec-path go-bin)
        (setenv "PATH" (concat go-bin path-separator (getenv "PATH")))))))

(when system-linux-p
  ;; may come back to these - good to be aware of.  WSL is likely to have issues.
  (setq select-enable-clipboard t)
  (setq select-active-regions nil)
  (setq select-enable-primary nil)
  (setq interprogram-cut-function 'gui-select-text))

(when system-wsl-p
  ;; xdg-open falls through to mimeopen which opens HTML with Vim via text/plain inheritance
  (setq browse-url-browser-function 'browse-url-generic
        browse-url-generic-program "wslview")
  ;; Pastes from the Windows clipboard can carry stray bytes after a NUL:
  ;; see lisp/wsl-helpers.el.
  (advice-add 'gui-backend-get-selection :around #'wsl-helpers-clean-clipboard-selection))

(setq backup-directory-alist
      (list
       (cons "." (cond (system-win32-p (concat (getenv "TEMP") "\\emacs_backup"))
                       ((or system-osx-p system-linux-p)   "~/backup")))))

;;; COLORS AND APPEARANCE
(setq frame-title-format  '(:eval (buffer-file-names-in-selected-frame))
      query-replace-highlight t
      search-highlight t)

;; Profile from the shell Emacs was started in (dotfiles' bash `profile'):
;; mode-line badge, frame title, and per-profile server and desktop.
(require 'jm-profile)
(jm-profile-setup)

(cond
 (system-win32-p
  (set-face-attribute 'default nil     :family "Consolas"    :height 120)
  (set-face-attribute 'fixed-pitch nil :family "Consolas"    :height 120))
 (system-osx-p
  (set-face-attribute 'default nil :family "Menlo" :height 180))
 (system-linux-p
  ;; using set-frame-font allows fallback to system fonts for emoji and other characters
  (set-frame-font "DejaVu Sans Mono-14" nil t)
  )
 (t
  (warn "default face not set as no setting was found for the current system.")))

;;; EDITING
(prefer-coding-system 'utf-8)
(setq require-final-newline t)

(put 'upcase-region   'disabled nil)
(put 'downcase-region 'disabled nil)
(put 'narrow-to-page  'disabled nil)
(fset 'yes-or-no-p 'y-or-n-p)

(when system-osx-p
  (setq mac-option-modifier   nil
        mac-command-modifier 'meta
        mac-right-command-modifier 'super
        mac-emulate-three-button-mouse t
        ns-pop-up-frames nil))

(when system-win32-p
  (setq w32-pass-rwindow-to-system nil
        w32-rwindow-modifier 'super
        ;; for when we don't have a right Windows key
        w32-apps-modifier 'super))

(defconst in-buffer-completion-capf-p t
  "Whether to use the native capf in-buffer completions.")

(defun jm-custom-toggle-all-more-hide ()
  "Toggle all \"More/Hide\" widgets in current buffer.  From alphapapa's
https://github.com/alphapapa/unpackaged.el#expand-all-options-documentation"
  (interactive)
  (widget-map-buttons (lambda (widget _)
                        (pcase (widget-get widget :off)
                          ("More" (widget-apply-action widget)))
                        nil)))

(defun jm-custom-toggle-all-custom-variables ()
  (interactive)
  (widget-map-buttons (lambda (widget _)
                        (if (eq (widget-type (widget-get widget :parent)) 'custom-variable)
                            (custom-toggle-hide-variable widget))
                        nil)))

(use-package custom
  :ensure nil
  :after color-theme-modern             ; provides word-perfect
  :init
  (load-theme 'word-perfect t t)
  (enable-theme 'word-perfect)
  ;; Calm diff colours on top: see lisp/jm-calm-diff-theme.el.
  (add-to-list 'custom-theme-load-path (expand-file-name "lisp" personal-emacs-root))
  (load-theme 'jm-calm-diff t)
  (setq
   ;; set to avoid writing back to ~
   custom-file (expand-file-name "emacs-custom.el" personal-emacs-root))
  (load custom-file))

(defun jm-lsp-inhibit-hooks-advice (orig-fn &rest args)
  "Prevent `lsp-on-idle-hook' being run re-entrantly."
  (let ((lsp-inhibit-lsp-hooks t))
    (apply orig-fn args)))

(use-package emacs
  :init
  ;; should think if it's worth separating what we do with completion-at-point and
  ;; hippie-expand an dabbrev-completion
  (setq completion-at-point-functions
        (append
         '(yasnippet-capf cape-file cape-abbrev cape-dabbrev cape-dict)
         completion-at-point-functions))

  :custom
  (Buffer-menu-buffer+size-width 36)
  (Buffer-menu-mode-width 10)
  (Info-additional-directory-list '("~/info"))
  (auto-save-timeout 120)
  (backup-by-copying t)
  (case-fold-search t)
  (column-number-mode t)
  (comment-column 50)
  (confirm-kill-emacs 'yes-or-no-p)
  (compilation-scroll-output 'first-error)
  (completion-auto-select 'second-tab)
  (completion-eager-update t)
  (completion-ignored-extensions '(".o" "~" ".obj" ".elc" ".pyc"))
  (completion-styles '(basic emacs22 flex))
  (completions-detailed t)
  (completions-group t)
  (context-menu-mode t)
  (create-lockfiles nil)
  (delete-selection-mode t)
  (directory-abbrev-alist nil)
  (enable-local-eval t)
  (fill-column 90)
  (find-ls-option '("-exec ls -ld {} ';'" . "-ld") t)
  (frame-resize-pixelwise t)
  (gc-cons-threshold (* 128 1000 1000))
  (history-delete-duplicates t)
  (history-length 100)
  (imenu-auto-rescan t)
  (indent-tabs-mode nil)
  (ispell-complete-word-dict
   (let ((linux-words "/usr/share/dict/words"))
     (cond ((and system-linux-p
                 (file-exists-p linux-words)
                 (file-regular-p linux-words))
            linux-words)
           (t nil))))
  ;; match jinx-languages; enchant has no dictionary for the C.UTF-8 locale
  (ispell-dictionary "en_US")
  ;; share jinx's backend and personal dictionary (~/.config/enchant/en_US.dic),
  ;; else ispell's own choice, e.g. on Windows, where jinx isn't used
  (ispell-program-name
   (if (executable-find "enchant-2")
       "enchant-2"
     (or (executable-find "aspell") (executable-find "ispell")
         (executable-find "hunspell") "ispell")))
  ;; jit lock has had various issues with leaking idle timers and causing lags
  (jit-lock-chunk-size 1024)
  (jit-lock-defer-time 0)
  (jit-lock-context-time 2.0)
  (jit-lock-stealth-load 50)
  (jit-lock-stealth-nice 1.0)
  (jit-lock-stealth-time 1.0)
  (kill-do-not-save-duplicates t)
  (kill-whole-line t)
  (line-move-visual nil)
  (line-number-display-limit-width 400)
  (ls-lisp-dirs-first t)
  (ls-lisp-emulation 'MS-Windows)
  (ls-lisp-ignore-case t)
  (ls-lisp-verbosity nil)
  (minibuffer-prompt-properties
   '(read-only t point-entered minibuffer-avoid-prompt face minibuffer-prompt))
  (minibuffer-visible-completions t)
  (mode-line-compact 'long)
  (next-line-add-newlines nil)
  (read-buffer-completion-ignore-case t)
  (safe-local-variable-values
   '((activate-venv-disabled . t)
     (dired-omit-mode . t)
     (dired-omit-extensions ".html" ".org_archive")
     (electric-indent-mode)
     (flycheck-disabled-checkers emacs-lisp-checkdoc)
     (gptel-org-branching-context . t)
     (org-odd-levels-only)
     (TeX-command-extra-options . "-shell-escape")
     ))
  (set-mark-command-repeat-pop t)
  (shell-command-prompt-show-cwd t)
  (show-trailing-whitespace nil)
  (suggest-key-bindings nil)
  ;; previous-buffer and next-buffer skip *special* buffers, except those in
  ;; `buffer-helpers-switchable-special-modes'
  (switch-to-prev-buffer-skip #'buffer-helpers-skip-special-buffer-p)
  (tab-always-indent 'complete)
  (tab-bar-history-mode t)
  (tab-bar-show 0)
  ;; cape-dict already completes from the system word list
  (text-mode-ispell-word-completion nil)
  (view-read-only t)
  (visual-line-fringe-indicators '(left-curly-arrow nil))
  (window-combination-resize t)
  (window-resize-pixelwise t)

  :custom-face
  (cursor ((t (:background "yellow"))))
  (font-lock-builtin-face ((((class color) (background light)) (:foreground "blue"))))
  (font-lock-comment-face ((t (:foreground "sky blue"))))
  (font-lock-constant-face ((((class color) (background light)) (:foreground "dark green"))))
  (font-lock-function-name-face ((((class color) (background light)) (:foreground "Blue"))))
  (font-lock-string-face ((nil (:foreground "yellow"))))
  (font-lock-type-face ((((class color) (background light)) (:foreground "Blue"))))
  (font-lock-variable-name-face ((((class color) (background light)) (:foreground "blue"))))
  (font-lock-warning-face ((t (:foreground "magenta" :weight bold)))))

;;;
;;;; PACKAGES
;;;==========

(use-package adaptive-wrap              ; Choose wrap prefix automatically
  ;; TODO: replace with the built-in (add-hook 'text-mode-hook #'visual-wrap-prefix-mode).
  )

(use-package agent-shell                ; Integration of Claude Code etc. using agent context protocol
  :config
  (defun jm-agent-shell-follow-link-at-point ()
    "Open the rendered agent-shell link at point else fall back to markdown"
    (interactive)
    (if-let* ((url (agent-shell-markdown-link-url-at-point)))
        (agent-shell-markdown--open-link url)
      (markdown-follow-link-at-point)))

  (defun jm-agent-shell-notice-filter (notice)
    "Drop claude-agent-acp's idle-compaction log lines from NOTICE."
    (let ((text (map-elt notice :text)))
      (unless (string-prefix-p "[idle-compaction]" text)
        text)))

  (setopt agent-shell-inhibit-system-sleep nil ; broken on some WSL2
          agent-shell-notice-filter-function #'jm-agent-shell-notice-filter
          agent-shell-prefer-viewport-interaction nil
          agent-shell-preferred-agent-config 'claude-code)
  (define-keymap :keymap agent-shell-mode-map
    "C-c C-o" #'jm-agent-shell-follow-link-at-point
    "C-c o"   #'agent-shell-other-buffer)
  (define-keymap :keymap agent-shell-viewport-view-mode-map
    "C-c C-o" #'jm-agent-shell-follow-link-at-point
    "C-c o"   #'agent-shell-other-buffer)
  ;; Functions below are in lisp/jm-agent-shell-helpers.el.
  ;; Wrap agent output at `fill-column'; C-c w toggles the fill for a wide
  ;; window.  Tables re-render to the new width when the fill is toggled.
  (dolist (hook '(agent-shell-mode-hook
                  agent-shell-viewport-view-mode-hook
                  agent-shell-viewport-edit-mode-hook))
    (add-hook hook #'jm-agent-shell-wrap))
  (dolist (hook '(agent-shell-viewport-view-mode-hook
                  agent-shell-viewport-edit-mode-hook))
    (add-hook hook #'jm-agent-shell-viewport-hide-preview-on-mode-change))
  (keymap-set agent-shell-mode-map "C-c w" #'visual-fill-column-mode)
  (keymap-set agent-shell-viewport-view-mode-map "C-c w" #'visual-fill-column-mode)
  (keymap-set agent-shell-viewport-edit-mode-map "C-c w" #'visual-fill-column-mode))

(use-package agent-shell-hq             ; dashboard and peek for agent-shell sessions
  ;; Not on MELPA.  The repo has no release tags, so track its default
  ;; branch rather than the :vc default of the latest release.
  :vc (:url "https://github.com/SreenivasVRao/agent-shell-hq" :rev :newest)
  :init
  ;; Extensions in lisp/jm-agent-shell-hq.el.  The package's autoloads may
  ;; load agent-shell-hq-toggle rather than agent-shell-hq, so turn them on
  ;; with it.
  (with-eval-after-load 'agent-shell-hq-toggle (jm-agent-shell-hq-mode 1))
  (advice-add 'agent-shell-hq-label :around #'jm-agent-shell-hq-label-capture-stderr))

(use-package agent-shell-attention      ; track unread replies and permission prompts
  ;; jm-agent-shell-hq marks unread sessions using it.
  :after agent-shell
  :demand t
  :config
  (agent-shell-attention-mode 1))

(use-package align                      ; built-in
  :custom
  (align-to-tab-stop nil))

(use-package ansi-color                 ; ANSI color in compilation buffer
  )

(use-package anzu                       ; Show info on matches in the mode-line in search modes
  :diminish anzu-mode
  :config
  (setq anzu-search-threshold 100)

  ;; Provide a search and replace that works on the whole buffer.  If GNU hasn't provided
  ;; one in 40 years, for whatever bizarre reason, this is unlikely to change.
  (setq jm-anzu-search-replace-whole-buffer t)

  (defun my-anzu--region-begin-advice (use-region thing backward)
    ;; this is the same as `anzu--region-begin' except for the tests.
    (cond (use-region (region-beginning))
          (backward (if jm-anzu-search-replace-whole-buffer (point-max) (point)))
          (thing (anzu--thing-begin thing))
          (current-prefix-arg (line-beginning-position))
          (t (if jm-anzu-search-replace-whole-buffer (point-min) (point)))))

  (advice-add 'anzu--region-begin :override #'my-anzu--region-begin-advice)

  )

(use-package arc-mode                   ; built-in
  :custom
  (archive-zip-extract '("7z" "x" "-so")))

(use-package auctex)                    ; Integrated environment for *TeX*

(use-package auctex-latexmk ; Add LatexMk support to AUCTeX
  :config
  (push
   (cond
    (system-win32-p
     '("Latexmk" "latexmk -pdflatex=\"pdflatex --shell-escape -synctex=1 -file-line-error\" -pdf %s"
       TeX-run-TeX nil t
       :help "Run Latexmk on file"))
    ((or system-osx-p system-linux-p)
     '("latexmk" "latexmk -pdf -synctex=1 %s"
       TeX-run-TeX nil t
       :help "Run latexmk on file")))
   TeX-command-list))

(use-package auto-highlight-symbol      ; Automatic highlighting current symbol minor mode
  :config
  ;; disable aggressive grab of M-left, M-right, etc
  (setq auto-highlight-symbol-mode-map (make-sparse-keymap)))

(defun disable-autorevert-for-network-files ()
  (when (and buffer-file-name
             (string-match "^//" buffer-file-name))
    (message "Disabling global auto revert mode for %s"
             buffer-file-name)
    (setq global-auto-revert-ignore-buffer t)))

(use-package autorevert                 ; built-in
  :ensure nil
  :hook  (find-file . disable-autorevert-for-network-files)
  :custom
  (auto-revert-interval 60))

(use-package bibtex                     ; built-in
  :init
  (setopt bibtex-maintain-sorted-entries 'entry-class
          bibtex-dialect 'biblatex))

(use-package browse-kill-ring           ; Interactively insert items from kill-ring.
  :custom
  (browse-kill-ring-highlight-current-entry t)
  (browse-kill-ring-highlight-inserted-item t))

(use-package cape
  :custom
  ;; complete from the system word list and the enchant personal dictionary.
  ;; Only those that exist: grep's message for a missing file would otherwise
  ;; be offered as a completion.
  (cape-dict-file
   (lambda ()
     (seq-filter #'file-exists-p
                 '("/usr/share/dict/words" "~/.config/enchant/en_US.dic")))))

(defun my-c-mode-common-hook-fn ()

  (setq fill-column 100
        indent-tabs-mode nil
        tab-width 4)

  (c-toggle-auto-newline -1)
  (c-toggle-electric-state -1)
  ;; Enable auto-fill on for comments but not code
  (auto-fill-mode 0)
  ;; call as a hook function since this affects the current buffer
  (set (make-local-variable 'fill-nobreak-predicate)
       (lambda ()
         (not (eq (get-text-property (point) 'face)
                  'font-lock-comment-face))))
  (lsp)
  )

(use-package cc-mode
  :mode
  ("\\.[ch]\\(pp\\|xx\\|c\\)?\\'" . c++-mode)
  :hook (c-mode-common . my-c-mode-common-hook-fn)
  :config
  (setq cc-other-file-alist '(("\\.h\\'"     (".c" ".cc" ".cpp"))
                              ("\\.hpp\\'"   (".cc" ".cpp"))
                              ("\\.c\\'"     (".h"))
                              ("\\.cc\\'"    (".h" ".hpp"))
                              ("\\.cpp\\'"   (".h" ".hpp"))
                              )
        c-default-style '((other . "stroustrup"))
        c-echo-syntactic-information-p nil)
  (define-keymap :keymap c-mode-base-map
    "RET" 'c-context-line-break))

(use-package cdlatex                    ; Fast input methods for LaTeX
  )

(use-package citeproc)

(use-package cmake-mode)                ; Major mode for editing CMake source

(use-package color-theme-modern         ; Ports of color-theme themes to deftheme.
  :demand t)

(use-package comint                     ; built-in
  :ensure nil
  :config
  ;; the absence of -hook prevents using :hook here, while the docs for
  ;; comint-output-filter-functions recommends add-hook
  (add-hook 'comint-output-filter-functions 'comint-strip-ctrl-m))

(use-package compile                    ; built-in
  :ensure nil
  :init
  (defun colorize-compilation-buffer ()
    (read-only-mode -1)
    (ansi-color-apply-on-region (point-min) (point-max))
    (read-only-mode))
  :hook (compilation-filter . colorize-compilation-buffer))

(use-package completion-preview         ; built-in
  :ensure nil
  :config
  (define-keymap :keymap completion-preview-active-mode-map
    "M-i"     'completion-preview-insert-word
    "M-n"     'completion-preview-next-candidate
    "M-p"     'completion-preview-prev-candidate
    "<tab>"   'completion-preview-insert
    "C-<tab>" 'completion-preview-complete ; show *Completions* buffer
    )
  (setopt completion-preview-idle-delay 0.5)
  (with-eval-after-load 'org
    (add-to-list 'completion-preview-commands #'org-self-insert-command)))

(use-package conda                      ; Work with your conda environments.
  :config
  ;; work around conda--get-executable-path only searching for "conda" and not "conda.exe"
  (when system-win32-p
    (setq conda--executable-path (f-join conda-anaconda-home conda-env-executables-dir "conda.exe"))))

(defun consult-line-symbol ()
  "Run `consult-line' in the current buffer, filtering based on
`symbol-at-point.'"
  (interactive)
  (let ((symbol (symbol-at-point)))
    (if symbol
        (consult-line (symbol-name symbol))
      (consult-line))))

(use-package consult                  ; Enhanced completing-read functions
  :init
  (define-keymap :keymap search-map
    "g"   'consult-ripgrep
    "i"   'consult-imenu
    "M-i" 'consult-imenu-multi
    "l"   'consult-line
    "M-l" 'consult-line-multi
    "o"   'consult-outline    ; overrides occur
    "s"   'consult-line-symbol

    "k"   'consult-keep-lines
    "f"   'consult-focus-lines))

(use-package consult-flycheck)

(use-package consult-lsp)

(when in-buffer-completion-capf-p
  (use-package corfu
    :config
    (define-keymap :keymap corfu-map
      "SPC" 'corfu-insert-separator)))

(use-package cov)                       ; Show coverage stats in the fringe.

(use-package css-mode                   ; built-in
  :mode "\\.css\\'")

(use-package csv-mode                   ; Major mode for editing comma/char separated values
  :mode "\\.csv\\'")

(use-package dap-mode                   ; client for Debug Adapter Protocol
  :after lsp-mode
  :hook ((python-mode . dap-ui-mode)
         (python-mode . dap-mode))
  :config
  (require 'dap-python)
  (setq read-process-output-max (* 1024 1024) ; 1MB
        dap-python-debugger 'debugpy)
  (add-hook 'dap-stopped-hook
            (lambda (arg) (call-interactively #'dap-hydra))))

(defun jm-computer-name ()
  "Return a name for this computer that doesn't change with the network.
On macOS, `system-name' can come from the network, so use the computer's
Bonjour name, LocalHostName plus \".local\", which is what `system-name'
returns when no network name overrides it.  On Windows use COMPUTERNAME;
elsewhere, `system-name'."
  (or (getenv "COMPUTERNAME")
      (and system-osx-p
           (let ((name (ignore-errors
                         (car (process-lines "scutil" "--get" "LocalHostName")))))
             (and name (not (string-empty-p name)) (concat name ".local"))))
      (system-name)))

(use-package desktop                    ; built-in
  :config
  ;; One desktop per computer, and per profile with an Emacs of its own
  (let* ((computername (jm-computer-name))
         (local-desktop-dir
          (jm-profile-desktop-dir
           (string-as-unibyte (concat "~/.emacs.d/" computername )))))
    (unless (file-exists-p local-desktop-dir)
      (mkdir local-desktop-dir))
    (setq desktop-lazy-verbose nil
          desktop-load-locked-desktop t
          desktop-path (list local-desktop-dir)))
  ;; Don't save or restore frame colours: the theme sets them.
  (dolist (param '(background-color foreground-color background-mode))
    (push (cons param :never) frameset-filter-alist)))

(use-package diff-hl                    ; highlight uncommitted changes
  :custom
  (diff-hl-bmp-max-width 32)
  :custom-face
  (diff-hl-insert ((t (:foreground "black" :background "#98C379"))))
  (diff-hl-delete ((t (:foreground "black" :background "#E06C75"))))
  (diff-hl-change ((t (:foreground "black" :background "#E5C07B"))))

  (diff-hl-reference-insert ((t (:foreground "lime green" :background "lime green"))))
  (diff-hl-reference-delete ((t (:foreground "IndianRed"  :background "IndianRed"))))
  (diff-hl-reference-change ((t (:foreground "gold"       :background "gold")))))

(use-package diminish)                  ; Provide suppression of modeline display by minor modes.

(use-package dired                      ; built-in
  :ensure nil
  :config
  (require 'dired-column-widths)
  (set-face-foreground 'dired-directory "yellow")
  (setopt dired-dnd-protocol-alist nil
          dired-auto-revert-buffer t
          find-ls-option (quote ("-exec ls -ld {} ';'" . "-ld")))
  (define-keymap :keymap dired-mode-map
    "i"        'dired-subtree-toggle
    "I"        'dired-maybe-insert-subdir
    "j"        'dired-execute-file
    "P"        'dired-do-ps-print
    "C-<up>"   'dired-prev-subdir
    "C-<down>" 'dired-next-subdir))

(use-package dired-preview)             ; Automatically preview file at point in Dired

(use-package dired-subtree)             ; Insert subdirectories in a tree-like fashion.

(use-package dired-x                    ; built-in
  :ensure nil
  :hook (dired-mode . dired-omit-mode)
  :config
  (setq dired-omit-extensions (seq-difference
                               dired-omit-extensions
                               '("~" ".pdf" ".lnk" ".dll" ".dvi" ".lib" ".obj")
                               #'string=)
        dired-clean-confirm-killing-deleted-buffers nil
        dired-omit-files "^\\.?#\\|^\\."))

(use-package disable-mouse)             ; suppress mouse events

(use-package docker                     ; Docker support
  )

(use-package ediff                      ; built-in
  :config
  (setq ediff-custom-diff-options "-c -w"
        ediff-diff-options "-w"
        ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally
        )
  ;; Version labels and comment handling: see lisp/ediff-helpers.el.
  (require 'ediff-helpers)
  (jm-ediff-version-labels-mode 1)
  (jm-ediff-comments-mode 1))

(use-package ebib)                      ; A BibTeX database manager.

(use-package el-patch                   ; override functions in a future-proof way
  )

(use-package eldoc                      ; built-in
  ;; note: using :diminish effectively creates a :config block, and eldoc is
  ;; already loaded when this block is processed, thus the config is executed,
  ;; including the call to diminish, while processing this block.  This can be
  ;; seen in the output of use-package-report

  ;; eldoc's early loading is unusual, before the `user-init-file', perhaps
  ;; related to the eldoc.eln file under the native-lisp directory.  This
  ;; loading seems unaffected by the contents of eldoc.el.
  :diminish eldoc-mode
  :config
  (setq eldoc-echo-area-prefer-doc-buffer t))

(use-package elmacro)                   ; Convert keyboard macros to emacs lisp.

(use-package embark                   ; Provides actions on minibuffer completions.
  :init
  (define-prefix-command 'embark-map nil "embark map")
  (define-keymap :keymap embark-map
    "," 'embark-dwim
    "." 'embark-act
    ";" 'embark-collect
    "'" 'embark-export
    "/" 'embark-live))

(use-package embark-consult           ; Consult integration for embark
  )

(use-package expand-region              ; Increase selected region by semantic units.
)

(use-package esup)                      ; The Emacs StartUp Profiler (ESUP).

(use-package ffap                       ; built-in
  :config
  (setq ffap-machine-p-known 'reject))

(defun adjust-flycheck-automatic-syntax-eagerness ()
  "Adjust how often we check for errors based on if there are any.
This lets us fix any errors as quickly as possible, but in a
clean buffer we delay checking for longer."
  ;; Each buffer gets its own idle-change-delay.
  (setq-local flycheck-idle-change-delay
        (if flycheck-current-errors 5.0 15.0)))

(use-package flycheck                   ; On-the-fly syntax checking
  ;; Note: do not waste time trying to fix flycheck warnings if you turn on flycheck in
  ;; this file for testing.  The elisp byte compiler reports many warnings that won't
  ;; generate any runtime failures (at the least, it doesn't know about personal autoloads
  ;; and may also have issues with conditionals), and the flycheck wrapping of the byte
  ;; compiler doesn't provide a way to selectively disable classes of warnings. Also, the
  ;; gain from applying defvar and declare-function everywhere is not worth the cost.
  :hook  (flycheck-after-syntax-check . adjust-flycheck-automatic-syntax-eagerness)
  :config
  (setq flycheck-check-syntax-automatically '(save idle-change mode-enabled)
        flycheck-display-errors-function nil
        flycheck-idle-change-delay 1.0
        flycheck-pylintrc "pylintrc")

  (setopt flycheck-keymap-prefix (kbd "C-c F"))
  ;; Display "flycheck" rather than "prefix" when typing C-c, which occurs after the
  ;; preceding setopt as the `custom-set' form does not provide a string.  We use the
  ;; legacy define-key as the existing prefix uses kbd, which keymap-set does not support.
  (define-key flycheck-mode-map flycheck-keymap-prefix '("flycheck" . flycheck-command-map))

  ;; Fix the completely mad (too narrow) defaults
  (setq flycheck-error-list-format
  `[("File" 30)
    ("Line" 5 flycheck-error-list-entry-< :right-align t)
    ("Col" 3 nil :right-align t)
    ("Level" 20 flycheck-error-list-entry-level-<)
    ("ID" 20 t)
    (,(flycheck-error-list-make-last-column "Message" 'Checker) 0 t)])

  ;; Stop spamming "mouse-1, RET: goto error" when navigating
  (define-button-type 'flycheck-error-list
  'action #'flycheck-error-list-goto-error
  'help-echo nil ; disable the spam messages
  'face nil)
  )

;; Do not install forge! Impenetrable code, binary deps, and external serialization

(use-package free-keys                  ; Show free keybindings for modkeys or prefixes
  )

(use-package git-gutter-fringe          ; Show git diff information in fringe
  :diminish)

(use-package goto-addr                  ; buttonize URLs and e-mail addresses
  :hook ((prog-mode . goto-address-prog-mode)
         (text-mode . goto-address-mode)))

(defun gptel-send-t ()
  "Call `gptel-send' with a prefix so the configuration menu is shown."
  (interactive)
  (gptel-send t))

(use-package gptel                      ; Interact with ChatGPT or other LLMs.
  :pin melpa
  :init
  (define-prefix-command 'gptel-dispatch-map)
  (define-keymap :keymap gptel-dispatch-map
    "c" 'gptel
    "s" 'gptel-send
    "g" 'gptel-send-t
    "r" 'gptel-rewrite)
  :config
  (setq gptel-expert-commands t
        gptel-use-curl nil
        gptel-model 'gpt-4o
        )
  (require 'jm-gptel-tools))

(use-package graphviz-dot-mode          ; Mode for the dot-language used by graphviz (att).
  :mode "\\.dot\\'")

(use-package grip-mode                  ; live md previews
  :after markdown-mode
  :if (executable-find "go-grip")
  :config
  ;; go-grip renders HTML itself, separately from markdown-export
  (setq grip-command 'go-grip
        grip-real-time-refresh nil
        ;; localhost for WSL2
        grip-preview-host "localhost"))

(use-package haskell-mode               ; A Haskell editing mode
  :hook (haskell-mode . turn-on-haskell-indentation)
  :config
  (define-keymap :keymap haskell-mode-map
    "C-c C-l" 'haskell-process-load-or-reload
    "C-`" 'haskell-interactive-bring
    "C-c C-i" 'haskell-process-do-info
    "M-." 'haskell-mode-jump-to-def)
  (setq haskell-process-auto-import-loaded-modules t
        haskell-process-log t
        haskell-process-suggest-hoogle-imports t
        haskell-process-suggest-remove-import-lines t
        haskell-process-use-presentation-mode t))

(use-package hideshow                   ; built-in
  :diminish hs-minor-mode
  :hook (prog-mode . hs-minor-mode)
  :init
  (define-prefix-command 'hs-dispatch-map)
  (define-keymap :keymap hs-dispatch-map
              "l" 'hs-hide-level
              "t" 'hs-toggle-hiding
              "h" 'hs-hide-block
              "s" 'hs-show-block
              "M-h" 'hs-hide-all
              "M-s" 'hs-show-all
              )
  :config
  (define-keymap :keymap hs-minor-mode-map
    "C-c <right>" #'hs-show-block
    "C-c <left>"  #'hs-hide-block
    "C-c h"       '("hide-show" . hs-dispatch-map)
    "C-c @"       nil))

(use-package highlight-sexps            ; built-in.  highlight an expanding set of surrounding
  :ensure nil
  :config
  (setq hl-sexp-background-colors (create-hl-sexp-background-colors)))

(use-package htmlize)                   ; convert buffer and text decorations to HTML

(use-package hydra)                     ; Make bindings that stick around.

(use-package ibuffer                    ; built-in.
  :hook (ibuffer-mode . (lambda ()
                          (ibuffer-switch-to-saved-filter-groups "my-default-filter-groups")))
  :config
  (define-keymap :keymap ibuffer-mode-map
    "s p" #'ibuffer-do-sort-by-filename-or-dired
    ;; avoid M-o clash
    "M-o"         nil
    )
  (setq ibuffer-saved-filter-groups (quote (("my-default-filter-groups"
                                             ("C++"     (mode . c++-mode))
                                             ("dired"   (mode . dired-mode))
                                             ("org"     (mode . org-mode))
                                             ("script"  (mode . sh-mode))
                                             ("py"      (mode . python-mode))
                                             ("elisp"   (mode . emacs-lisp-mode))
                                             ("emacs"   (name . "^\\*")))))
        ibuffer-never-show-predicates (list "\\*Completions\\*"))

  (define-ibuffer-sorter filename-or-dired
    "Sort the buffers by their pathname."
    (:description "filenames plus dired")
    (string-lessp
     (with-current-buffer (car a)
       (or buffer-file-name
           (if (eq major-mode 'dired-mode)
               (expand-file-name dired-directory))
           ;; so that all non pathnames are at the end
           "~"))
     (with-current-buffer (car b)
       (or buffer-file-name
           (if (eq major-mode 'dired-mode)
               (expand-file-name dired-directory))
           ;; so that all non pathnames are at the end
           "~")))))

(use-package info                       ; built-in.
  :config
  (define-keymap :keymap Info-mode-map
    ";"         'Info-search-next
    ":"         'Info-search-backward
    "<backtab>" 'Info-prev-reference))

(use-package isearch                    ; built-in
  :ensure nil
  :config
  (define-keymap :keymap isearch-mode-map
    "M-%"   'anzu-isearch-query-replace ;; instead of isearch-query-replace
    "C-M-%"  'anzu-isearch-query-replace-regexp))

(use-package jq-mode)                   ; edit jq scripts

(use-package jinx                       ; spell-checker
  :custom
  ;; The default follows the locale, and enchant has no dictionary for WSL's
  ;; C.UTF-8.  `ispell-dictionary' matches this.
  (jinx-languages "en_US")
  :init
  (defun jinx-check-dependencies ()
    "Check for Jinx build dependencies and warn about missing items."
    (cond
     ((not (executable-find "pkg-config"))
      (display-warning 'jinx
                       "Jinx dependency missing: `pkg-config` executable was not found in PATH."
                       :warning)
      nil)
     ((not (zerop (process-file "pkg-config" nil nil nil "--exists" "enchant-2")))
      (display-warning 'jinx
                       "Jinx dependency missing: `enchant-2` development headers (libenchant-2-dev / enchant2-devel) are not installed."
                       :warning)
      nil)
     (t)))
  :config
  ;; suggested settings to show more completions
  (require 'vertico-multiform)
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 10) (vertico-count . 4)))
  ;; skip table.el cells: the keymap on jinx's misspelling overlay overrides
  ;; table-cell-map, so typing in a flagged word bypasses table.el and breaks
  ;; the table
  (add-to-list 'jinx-exclude-properties '(t table-cell)))

(use-package jiralib                    ; Jira REST client, part of org-jira
  :ensure org-jira
  :after org
  :config
  (org-link-set-parameters "jira" :follow
                           (lambda (key _)
                             "Visit the Jira given by KEY in the default browser"
                             (browse-url (concat jiralib-url "/browse/" key)))))

(use-package json-mode)                 ; Major mode for editing JSON files.

(use-package js2-mode                   ; Improved JavaScript editing mode.
  :mode "\\.js\\'")

(defun latex-sumatra-scroll-down ()
  (interactive)
  (scroll-down-command)
  (sumatra-jump-to-line))

(defun latex-sumatra-scroll-up ()
  (interactive)
  (scroll-up-command)
  (sumatra-jump-to-line))

(use-package latex                      ; part of AUCTeX
  :ensure auctex
  :hook (LaTeX-mode . LaTeX-math-mode)
  :custom-face
  (font-latex-verbatim-face ((t (:inherit nil :foreground "burlywood"))))
  :config
  (when system-win32-p
    (define-keymap :keymap LaTeX-mode-map
      "<prior>" 'latex-sumatra-scroll-down
      "<next>"  'latex-sumatra-scroll-up)
    ))

(unless system-osx-p
  ;; For Lean, nael-mode seems like the best option.
  ;;
  ;; See https://github.com/leanprover-community/lean4-mode/issues/112 for an overview of
  ;; the relation between lean4-mode and nael.
  ;;
  ;; lean4-mode is not on MELPA.  Its main repos are:
  ;; - https://github.com/leanprover-community/lean4-mode inactive
  ;;   - https://github.com/bustercopley/lean4-mode forked from the above in Oct 2023
  ;;     - https://github.com/ultronozm/lean4-mode forked from the above in Fen 2026, a few commits ahead
  (use-package lean4-mode
    :vc (:url "https://github.com/leanprover-community/lean4-mode"
              :lisp-dir "." ; Replaces :files mapping if code is in the root
              :rev :newest)
    :config
    (setq lean4-info-buffer-debounce-delay-sec       0.5
          lean4-info-buffer-debounce-upper-bound-sec 1.0)
    (require 'unicode-fonts)))

(use-package live-py-mode)              ; live coding in Python

(use-package lorem-ipsum
  :config
  (setq-default lorem-ipsum-list-bullet "- "))

(use-package lsp-inline-completion      ; part of lsp-mode
  :ensure nil
  :after lsp-mode
  :config
  (add-hook 'lsp-before-inline-completion-hook
            (lambda ()
              (recenter-top-bottom 4)
              (require 'spinner)
              (spinner-start 'triangle 10)
              (message "Asking for suggestions ...")))
  (add-hook 'lsp-after-inline-completion-hook #'spinner-stop))

(defun my-lsp--warn-around (orig-fun &rest args)
  "Stop lsp warning about things it shouldn't"
  (let ((message (car args))
        (skip-substring "but automatic download"))
    (unless (string-match-p (regexp-quote skip-substring) message)
      (apply orig-fun args))))

;; lsp-mode over-enthusiastically displays the hints returned from the lsp server
;; (e.g. basedpyright) as issues.  See discussion at
;; https://github.com/emacs-lsp/lsp-mode/issues/3104. Here are some relevant variables and
;; functions (fwiw Gemini reported garbage when asked about this.
;;
;; Variables: flycheck-error-list-minimum-level, flycheck-navigation-minimum-level,
;; lsp-diagnostic-filter

;; Functions: flycheck-error-list-set-filter, flycheck-error-list-reset-filter,
;; flycheck-error-level-p
(defun my-lsp-diagnostic-filter (params _workspace)
  "Filter diagnostics to exclude reportUnusedFunction from basedpyright.
PARAMS is a PublishDiagnosticsParams object (plist or hash-table)."
  (let ((diagnostics (lsp:publish-diagnostics-params-diagnostics params)))
    (lsp:set-publish-diagnostics-params-diagnostics
     params
     (cl-remove-if (lambda (diagnostic)
                     (and (equal (lsp:diagnostic-code? diagnostic) "reportUnusedFunction")
                          (equal (lsp:diagnostic-source? diagnostic) "basedpyright")))
                   diagnostics))
    params))

(use-package lsp-mode                   ; Language Server Protocol support
  ;; https://emacs-lsp.github.io/lsp-mode/page/installation/#use-package

  :init
  ;; must set this before loading lsp
  (setq lsp-keymap-prefix "C-c l")
  (define-prefix-command 'lsp-command-map nil "lsp-mode command map")
  ;; might be able to only show available commands by calling
  ;; lsp-define-conditional-key in config
  (define-keymap :keymap lsp-command-map
    "d" 'lsp-find-definition
    "r" 'lsp-find-references
    "t" 'lsp-find-type-definition
    "l" 'lsp-document-highlight

    "g" 'lsp-ui-doc-glance
    "h" 'lsp-describe-thing-at-point
    "s" 'lsp-signature-activate

    "F" 'lsp-format-buffer
    "R" 'lsp-rename

    "w D" 'lsp-disconnect
    "w d" 'lsp-describe-session
    "w b" 'lsp-workspace-blocklist-remove
    "w a" 'lsp-workspace-folders-add
    "w r" 'lsp-workspace-folders-remove
    "w S" 'lsp-workspace-restart
    "w Q" 'lsp-workspace-shutdown)
  :commands lsp
  :config
  ;; lsp-enable-dap-auto-configure uses dap iff dap-mode is loaded
  (require 'dap-mode)
  (keymap-set lsp-mode-map lsp-keymap-prefix 'lsp-command-map)

  ;; we enable and disable features explicitly as the lsp-mode devs have no taste.
  ;; Naturally, lsp-mode uses a mix of lsp-enable-*, lsp-*-enable-* and lsp-*-enable
  ;; variables.
  ;;
  ;; Most (all?) configuration happens through lsp-managed-mode, which is called for all
  ;; buffers with lsp enabled.  We set lsp-auto-configure to t as without that the
  ;; variables to enable and disable features do not get used and activating them manually
  ;; would require duplicating code to test e.g. if the lsp server supports the features
  ;; and to decide where to place hooks.
  (setq lsp-auto-configure t

        lsp-enable-dap-auto-configure                       nil ; todo: explicit configuration
        lsp-enable-file-watchers                            t   ;
        lsp-enable-folding                                  t   ;
        lsp-enable-imenu                                    t   ;
        lsp-enable-indentation                              nil ; leave to programming modes
        lsp-enable-links                                    t   ;
        lsp-enable-on-type-formatting                       nil ;
        lsp-enable-relative-indentation                     nil ; leave to programming modes
        lsp-enable-snippet                                  nil ; leave to yasnippet
        lsp-enable-suggest-server-download                  nil ; insanely, this is t by default
        lsp-enable-symbol-highlighting                      t   ;
        lsp-enable-text-document-color                      t   ;
        lsp-enable-xref                                     t   ;

        lsp-completion-enable                               t   ;
        lsp-completion-enable-additional-text-edit          t   ;
        lsp-eldoc-enable-hover                              nil ;
        lsp-headerline-breadcrumb-enable                    t   ;
        lsp-headerline-breadcrumb-enable-diagnostics        nil ;
        lsp-headerline-breadcrumb-enable-symbol-numbers     nil ;
        lsp-headerline-breadcrumb-icons-enable              t   ;
        lsp-inlay-hint-enable                               nil ; can we 1) insert the hints 2) toggle?
        lsp-inline-completion-enable                        t   ;
        lsp-lens-enable                                     t   ;
        lsp-modeline-code-action-icons-enable               nil ;
        lsp-modeline-code-actions-enable                    nil ;
        lsp-modeline-diagnostics-enable                     nil ;
        lsp-modeline-workspace-status-enable                t   ;
        lsp-semantic-tokens-enable                          t   ;
        lsp-semantic-tokens-enable-multiline-token-support  t   ;

        ;; This variable is a custom but doesn't have a setter to ensure
        ;; lsp--update-signature-help-hook gets called.
        lsp-signature-auto-activate                         nil ;
        lsp-before-save-edits                               nil ; insanely, this is t by default

        lsp-imenu-index-symbol-kinds '(File Module Namespace Package Class Method Property Field Constructor Enum Interface Function Constant TypeParameter)
        lsp-imenu-sort-methods                 '(kind position)

        ;; for more information see
        ;; https://emacs-lsp.github.io/lsp-mode/tutorials/how-to-turn-off/
        lsp-completion-show-detail                            t ;
        lsp-completion-show-kind                              t ;
        lsp-diagnostics-provider                          :auto ;
        lsp-signature-doc-lines                              10
        lsp-signature-function          'lsp-signature-posframe
        lsp-signature-render-documentation                  nil
        )
  (when in-buffer-completion-capf-p
    (setq lsp-completion-provider                    :none) ; TODO: document if this is right and why
    (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
          '(orderless)))

  ;; Don't let desktop turn lsp-mode back on: that calls `lsp' directly.
  ;; Python buffers start lsp through python-helpers (after conda) when
  ;; they are first shown; other modes need M-x lsp.  Leave lsp-ui's
  ;; modes to lsp too, which turns them on when it starts.
  (with-eval-after-load 'desktop
    (dolist (mode '(lsp-mode lsp-ui-mode lsp-ui-sideline-mode lsp-ui-doc-mode))
      (add-to-list 'desktop-minor-mode-table (list mode nil))))

  ;; suppress info-level messages from lsp.
  ;; related feature request https://github.com/emacs-lsp/lsp-mode/issues/1884
  ;; (advice-add 'lsp--info :around #'jm-advice-to-shut-up)

  (setq lsp-file-watch-ignored-directories
        (append
         '("[/\\\\]\\.hypothesis\\'" "[/\\\\]\\.pixi\\'" "[/\\\\]\\.ruff_cache\\'")
         lsp-file-watch-ignored-directories
         ))

  ;; suppress excessive warning-level messages from lsp
  (advice-add 'lsp--warn :around #'my-lsp--warn-around)

  ;; The advice below is a workaround for a problem when using lsp-signature-posframe for
  ;; lsp-signature-function, i.e. the first part of the signature may not be readable.
  ;; This happens because the string passed to lsp-signature-function may have a face
  ;; property lsp-signature-highlight-function-argument.  To avoid that we pass through
  ;; the string without properties.
  (defun my-lsp-signature-posframe--no-properties (args)
    ;; When calling to show the signature, args is a list of one string and we want to
    ;; remove properties.  When calling to hide the signature posframe, args is a list
    ;; containing nil.
    (mapcar (lambda (s) (when s (substring-no-properties s))) args))
  (advice-add 'lsp-signature-posframe :filter-args #'my-lsp-signature-posframe--no-properties)

  ;; Set and try requiring the lsp server packages we are likely to use.  When
  ;; `lsp-auto-configure' is set, this is done from `lsp'.
  (setopt lsp-client-packages
          '(lsp-haskell lsp-idris lsp-javascript lsp-jq lsp-json
                        lsp-latex lsp-lisp lsp-ltex lsp-ltex-plus
                        lsp-markdown
                        lsp-pyright
                        lsp-r lsp-racket lsp-ruff lsp-rust
                        lsp-sql lsp-sqls
                        lsp-tex lsp-toml lsp-xml lsp-yaml)
          lsp-auto-guess-root t
          lsp-restart 'auto-restart
          lsp-ruff-multi-root nil
          lsp-ruff-server-command '("ruff" "server" "--color=never")
          )
  (setq lsp-diagnostic-filter #'my-lsp-diagnostic-filter)

  ;; `lsp-method-requirements' keys semantic tokens as
  ;; "textDocument/semanticTokensFull" etc., not the method names actually
  ;; sent, so these requests skip the capability check and go to every
  ;; workspace, including one still starting.  ruff >= 0.17 exits when it
  ;; gets a request before `initialized', and `auto-restart' then loops.
  (dolist (method '("textDocument/semanticTokens/full"
                    "textDocument/semanticTokens/full/delta"
                    "textDocument/semanticTokens/range"))
    (setf (alist-get method lsp-method-requirements nil nil #'equal)
          '(:capability :semanticTokensProvider)))

  ;; Work around an issue in lsp-headerline, which includes
  ;; lsp-headerline-check-breadcrumb in lsp-on-idle-hook.  This causes issues with remote
  ;; buffers as the check uses TRAMP, hence external processes, allowing idle timers to
  ;; fire reentrantly.
  (advice-add 'lsp-headerline-check-breadcrumb :around #'jm-lsp-inhibit-hooks-advice))

(defun jm-pyright-sync-venv-from-conda-env ()
  "Sync the pyright venv to the current conda-env"
  (setq-local lsp-pyright-venv-path conda-env-current-path))

(use-package lsp-pyright
  :hook (conda-postactivate . jm-pyright-sync-venv-from-conda-env)
  ;; basedpyright is working although the setup is fragile to errors.
  ;;
  ;; The most common issue has been not finding the executable when lsp-package-path calls
  ;; lsp--system-path to look for a :system installation, which looks on exec-path. This
  ;; should have been updated by a previous activation (in emacs) of the conda environment
  ;; using the conda package.  See the *lsp-log* buffer for diagnostics.
  ;;
  ;; gotcha: much of lsp-pyright's setup is global and done once at init-time only, so
  ;; changing variables may produce confusing results.
  ;;
  ;; lsp-before-initialize-hook is called too late to help with conda activation.  The lsp
  ;; function calls, in order 1) lsp--filter-clients, which indirectly calls
  ;; lsp--system-path 2) lsp--try-project-root-workspaces, which indirectly calls
  ;; lsp-before-initialize-hook

  :custom
  (lsp-pyright-langserver-command
   (cond ((not (bound-and-true-p jm-pyright-langserver-path))
          "basedpyright")
         ((not (file-exists-p jm-pyright-langserver-path))
          (error "jm-pyright-langserver-path set but no file exists at %s" jm-pyright-langserver-path))
         (t jm-pyright-langserver-path)))
  :config
  (setq jm-pyright-stub-path (concat (getenv "HOME") "/src/python-type-stubs"))
  (setopt lsp-pyright-multi-root nil)
  (when (file-directory-p jm-pyright-stub-path)
    (setq lsp-pyright-use-library-code-for-types t ; set to nil if getting too many false positive type errors
          lsp-pyright-stub-path jm-pyright-stub-path)))

(use-package lsp-treemacs) ; lsp-mode/treemacs integration with treeview controls

(use-package lsp-ui
  :config
  (setopt lsp-ui-doc-enable                              nil
          lsp-ui-doc-delay                               1.0
          lsp-ui-doc-max-height                           40
          lsp-ui-doc-max-width                            90
          lsp-ui-doc-include-signature                     t
          lsp-ui-doc-show-with-cursor                      t
          lsp-ui-doc-show-with-mouse                     nil

          lsp-ui-imenu-enable                              t

          lsp-ui-peek-enable                               t

          lsp-ui-sideline-enable                           t
          lsp-ui-sideline-delay                          1.0
          lsp-ui-sideline-show-code-actions              nil
          lsp-ui-sideline-show-diagnostics               nil
          lsp-ui-sideline-show-hover                     nil
          lsp-ui-sideline-show-symbol                    nil
          )
  ;; A bug with lsp-ui
  ;;
  ;; Reported at https://github.com/emacs-lsp/lsp-ui/issues/761
  ;;
  ;; While editing Python files when using lsp-mode together with pyright, lsp-ui,
  ;; lsp-ui-sideline and flycheck, warning messages like "Invalid face reference:
  ;; lsp-flycheck-info-unnecessary" occur repeatedly in the "*Messages*" buffer.
  ;;
  ;; This can be seen by e.g. creating a buffer with an unused import, saving it, and moving
  ;; the cursor on and off the import line when the sideline is in use.
  ;;
  ;; It occurs because lsp-flycheck-info-unnecessary is not a face (the corresponding face
  ;; is lsp-flycheck-info-unnecessary-face) but is treated as such by
  ;; lsp-ui-sideline--diagnostics.
  ;;
  ;; Both are generated by lsp--diagnostics-flycheck-level, which generates a "level" from
  ;; an original flycheck level (e.g. 'error, 'warning) and a list of tags.
  ;;
  ;; Some of the levels returned from lsp-diagnostics--flycheck-calculate-level are
  ;; themselves faces but those constructed with tags are not.  See
  ;; https://github.com/emacs-lsp/lsp-mode/blob/51ef3c5b62d41d4b280e4bc9fe9487c7e3a7cbcf/lsp-diagnostics.el#L132
  ;;
  ;; However lsp-ui-sideline--diagnostics sets a face variable directly from a level and
  ;; passes it to add-face-text-property.  See
  ;; https://github.com/emacs-lsp/lsp-ui/blob/0dd39900c8ed8145d207985cb2f65cedd1ffb410/lsp-ui-sideline.el#L473
  ;;
  ;; When passed a level that is not a face this triggers the "invalid face" warnings.
  ;;
  ;; This can be fixed by line 470 of lsp-ui-sideline.el, i.e.
  ;;
  ;; (face (if (eq level 'info) 'success level))
  ;;
  ;; by
  ;;
  ;; (face (let ((local-face
  ;;              (flycheck-error-level-error-list-face
  ;;               (if (eq level 'info) 'success level))))
  ;;         (if (facep local-face)
  ;;             local-face
  ;;           (error "Could not determine face for %s" level))))
  )

(use-package macrostep ; Interactively expand macros in code
  :after elisp-mode
  :init
  (define-keymap :keymap emacs-lisp-mode-map
                  "C-c C-m" 'macrostep-expand)
  (define-keymap :keymap lisp-interaction-mode-map
                  "C-c C-m" 'macrostep-expand))

(use-package magit
  :hook
  (magit-diff-mode . visual-line-mode)
  :config
  (setq magit-define-global-key-bindings nil
        magit-git-environment (cons (format "HOME=%s" (getenv "HOME")) magit-git-environment)
        magit-log-margin '(t "%Y-%m-%d %H:%M" magit-log-margin-width t 18)
        magit-log-show-refname-after-summary t
        magit-popup-use-prefix-argument 'default
        magit-wip-after-apply-mode nil
        magit-wip-after-save-mode nil
        magit-wip-before-change-mode nil)
  (setopt
   magit-diff-refine-hunk 'all
   magit-diff-fontify-hunk nil
   magit-diff-specify-hunk-foreground nil
   magit-diff-use-indicator-faces t
   magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1)

  (when system-win32-p
    ;; reduce the amount of information reported by magit-status, hence the time this
    ;; requires
    (remove-hook 'magit-status-sections-hook 'magit-insert-merge-log)
    (remove-hook 'magit-status-sections-hook 'magit-insert-stashes)
    (remove-hook 'magit-status-sections-hook 'magit-insert-unpulled-from-upstream)
    (remove-hook 'magit-status-sections-hook 'magit-insert-unpushed-to-upstream-or-recent)
    (remove-hook 'magit-status-headers-hook 'magit-insert-upstream-branch-header)
    (remove-hook 'magit-status-headers-hook 'magit-insert-push-branch-header)
    (remove-hook 'magit-status-headers-hook 'magit-insert-tags-header))

  ;; This is a hack to speed up magit status refresh, as I don't use
  ;; submodules.
  ;;
  ;; Make `magit-ignore-submodules-p' always return nil, presuming this corresponds to git
  ;; diff's default setting for diff.ignoreSubmodules of "all".  Consistently with this,
  ;; `magit-ignore-submodules-p' returns nil when called for a git repo with no config
  ;; set.
  (advice-add 'magit-ignore-submodules-p
              :override
              (lambda (&rest _args) nil)
              '((name . "always-nil")))

  ;; This is a hack for a marginalia/vertico/magit issue
  ;;
  ;; It addresses slowdowns that arise because
  ;; 1. Marginalia decorates variable names based on marginalia--symbol-class
  ;; 2. This checks if custom variables have been set to non-standard values
  ;; 3. defcustom stores standard values un-eval'd so marginalia--symbol-class evals
  ;;    the definitions of standard values
  ;; 4. The standard value of magit-git-executable invokes git twice using process-lines
  ;; 5. magit uses some caching but the caching only applies to the second call
  ;; 6. marginalia's cache is cleared by vertico advice each time a completing read
  ;;    function sets up the minibuffer
  (require 'magit)
  (setq my-mge magit-git-executable)
  (defcustom magit-git-executable
    my-mge
    "A hacked version of magit-git-executable from magit-git.el.
On remote machines `magit-remote-git-executable' is used instead."
    :package-version '(magit . "3.2.0")
    :group 'magit-process
    :type 'string)

  (require 'magit-repo-sorting)
  (magit-repo-sorting-enable))

(use-package magit-blame-color-by-age   ; color magit-blame output by commit age
  :vc (:url "https://github.com/jdtsmith/magit-blame-color-by-age"))

(defun jm-magit-hunk-line-at-point ()
  "Return the new-file line number corresponding to point in a magit diff hunk."
  (when (magit-section-match 'hunk)
    (let ((target (line-beginning-position)))
      (save-excursion
        (goto-char (oref (magit-current-section) start))
        (when (looking-at "@@ -[0-9,]+ \\+\\([0-9]+\\)")
          (let ((line-num (string-to-number (match-string 1))))
            (forward-line 1)
            (while (< (point) target)
              (unless (eq (char-after) ?-)
                (cl-incf line-num))
              (forward-line 1))
            line-num))))))

(defun jm-magit-auto-preview-file (&rest _)
  "Visit the worktree version of the file at the current magit section.
Enable `diff-hl' against the diff's base revision and move to the line
corresponding to point in the hunk.
"
  (when-let ((file (magit-file-at-point)))
    (let ((line (jm-magit-hunk-line-at-point))
          (ref (when (bound-and-true-p magit-buffer-range)
                 (or (car (magit-split-range magit-buffer-range))
                     magit-buffer-range))))
      (save-selected-window
        (with-current-buffer (find-file-other-window file)
          (diff-hl-mode 1)
          (when ref
            (when (bound-and-true-p diff-hl-amend-mode)
              (diff-hl-amend-mode -1))
            (setq-local diff-hl-reference-revision ref)
            (setq-local diff-hl-highlight-reference-function
                        #'diff-hl-highlight-on-fringe))
          (diff-hl-update)
          (when line
            (goto-char (point-min))
            (forward-line (1- line))
            (recenter)))))))

(define-minor-mode jm-magit-auto-preview-mode
  "Preview the file at point as you navigate magit sections."
  :global t
  :group 'magit
  (if jm-magit-auto-preview-mode
      (add-hook 'magit-section-movement-hook #'jm-magit-auto-preview-file)
    (remove-hook 'magit-section-movement-hook #'jm-magit-auto-preview-file)))

(use-package marginalia         ; Provides annotations for completion candidates.
  )

(defvar jm-mermaid-html-script
  "<script src='https://cdn.jsdelivr.net/npm/mermaid@11/dist/mermaid.min.js'></script>
<script>
mermaid.initialize({ startOnLoad: false, theme: 'default', suppressErrors: false });
document.querySelectorAll('pre > code.language-mermaid').forEach(el => {
  const div = document.createElement('div');
  div.className = 'mermaid';
  div.textContent = el.textContent;
  el.parentElement.replaceWith(div);
});
mermaid.run().catch(err => {
  console.error('Mermaid Runtime Error:', err);
});
</script>"

  "HTML script block to render Mermaid diagrams in markdown previews.")

(defun jm-set-markdown-command ()
  "Set `markdown-command' for HTML export, preferring cmark-gfm"
  (setq-local markdown-command
              (cond
               ((executable-find "cmark-gfm")
                "cmark-gfm -e table -e strikethrough -e autolink -e tasklist")
               ((executable-find "pandoc")
                "pandoc")
               ((executable-find "markdown")
                "markdown")
               (t "markdown"))))

(use-package markdown-mode
  :config
  (setq markdown-css-paths '("https://cdnjs.cloudflare.com/ajax/libs/github-markdown-css/5.6.1/github-markdown.min.css")
        markdown-xhtml-body-preamble "<div class =\"markdown-body\">"
        markdown-xhtml-body-epilogue (concat "</div>" jm-mermaid-html-script))
  (add-hook 'gfm-mode-hook #'jm-set-markdown-command))

(use-package maxframe)

(use-package mediawiki
  :mode ("\\.wiki\\'" . mediawiki-mode)
  :config
  (define-keymap :keymap mediawiki-mode-map
    "RET" 'newline-and-indent
    "M-<left>" 'mediawiki-simple-outline-promote
    "M-<right>" 'mediawiki-simple-outline-demote
    "M-<up>" 'outline-move-subtree-up
    "M-<down>" 'outline-move-subtree-down)
  ;; workaround for bug https://github.com/hexmode/mediawiki-el/issues/36
  (remove-hook 'outline-minor-mode-hook 'mediawiki-outline-magic-keys)
  (setq mediawiki-draft-data-file "~/draft.txt"))

(use-package minimap                    ; Sidebar showing a "mini-map" of a buffer
  :custom
  (minimap-minimum width       20)
  (minimap-window-location 'right)
  (minimap-major-modes '(prog-mode org-mode)))

(use-package mermaid-mode)

(use-package multiple-cursors)

;; nael is an alternative to lean4-mode created by a former maintainer.
;; - https://codeberg.org/mekeor/nael , although codeberg often seems to be down
;; - https://github.com/bustercopley/nael : mirror of the above

;; nael-lsp's autoloads bind C-c C-l before nael is loaded; see the
;; workaround near `package-initialize'.  Bind it here instead.
(use-package nael
  :config
  (keymap-set nael-mode-map "C-c C-l" #'lsp))

(use-package nael-lsp)

(use-package nxml-mode
  :ensure nil
  :config
  (setq nxml-child-indent 4))

(defun in-a-jira-buffer ()
  "Return if the current buffer is a Jira one, created with
`org-jira-get-issues'."
  (when (string-match "jira" buffer-file-name)
    t))

(defun headline-is-for-jira (headline)
  "Return if HEADLINE is for a buffer created by
`org-jira-get-issues'."
  (org-with-point-at
   (get-text-property 1 'org-hd-marker headline)
   (in-a-jira-buffer)))

(defun jira-priority-from-jira-headline (headline)
  "Return the Jira priority for HEADLINE, as a string, as
reported by Jira, e.g. \"Major\".  This is needed because of the
conflict between the use of \"priority\" for `org-mode'
properties and Jira properties."
  (org-with-point-at
   (get-text-property 1 'org-hd-marker headline)
   (let ((org-special-properties nil))
     (cdr (assoc "PRIORITY" (org-entry-properties nil "priority"))))))

(defvar jira-priority-alist
  '(("Blocker"  . ?A)
    ("Critical" . ?A)
    ("Major"    . ?B)
    ("Minor"    . ?C))
  "Alist of Jira priorities vs `org-mode' single-characters
  priorities.")

(defun priority-from-jira-headline (headline)
  "Get the priority from an org headline from an `org-mode' file
created with `org-jira-get-issues'."
  (let ((jira-priority (jira-priority-from-jira-headline headline)))
    (or (cdr (assoc jira-priority jira-priority-alist))
        org-default-priority)))

(defun priority-from-normal-headline-tags (headline)
  "Get the priority from the org headline HEADLINE using org tags
- #A etc. Defaults to `org-default-priority', converted to a
string.  We use tags as pseudo-priorities to allow for priority
inheritance, which I want."
  (if (string-match "#\\([ABC]\\)" headline)
      (string-to-char (match-string 1 headline))
    org-default-priority))

(defun jm-priority-from-headline (headline)
  "Return the priority from an org `agenda-mode' headline
HEADLINE as a string, e.g. \"A\", calling either
`priority-from-normal-headline-tags' or `priority-from-jira-headline'
according to `headline-is-for-jira'."
  (priority-from-normal-headline-tags headline))

(defun jm-org-agenda-cmp-headline-priorities (a b)
  "Compare the priorities in two org headlines using
`jm-priority-from-headline'"
  (let* ((pa (jm-priority-from-headline a))
         (pb (jm-priority-from-headline b)))
    (cond
     ((> pa pb) 1)
     ((< pa pb) -1)
     (t nil))))

(defun jm-org-agenda-open-jira ()
  "From org-agenda, open the current Jira in a web browser."
  (interactive)
  (let* ((tags (org-get-at-bol 'tags))
         (plain-tags (mapcar #'substring-no-properties tags))
         (jira-tags (seq-filter (lambda (tag)
                                  (string-match-p "^[A-Z]+_[0-9]+" tag))
                                plain-tags)))
    (cond
     ((null jira-tags)
      (message "No Jir ticket found for this item"))
     ((> (length jira-tags) 1)
      (error "Multiple Jira tickets found in tags: %s" jira-tags))
     (t
      (let ((jira-id
             (replace-regexp-in-string "_" "-" (car jira-tags))))
        (message "Opening Jira ticket: %s" jira-id)
        (browse-url
         (concat (replace-regexp-in-string "/*$" "" jiralib-url) "/browse/"
                 jira-id)))))))

(use-package ob-mermaid
  :config
  (message "jm: configuring ob-mermaid. Note that svg display is broken in emacs 29.x: https://debbugs.gnu.org/cgi/bugreport.cgi?bug=64908")
  )

(use-package ob-powershell
  :config
  (setq org-babel-powershell-os-command "powershell.exe"))

(use-package ob-restclient)

(defvar jm-obsidian-vault nil
  "Obsidian vault directory for `obsidian', or nil to not use it.
Set it before loading this file, e.g. in ~/.emacs.d/init.el.")

(use-package obsidian                   ; Obsidian vaults: jump, links, backlinks, tags
  ;; Setting `obsidian-directory' signals an error if it doesn't exist.
  :if (and jm-obsidian-vault (file-directory-p jm-obsidian-vault))
  :after markdown-mode
  :demand t
  :custom
  (obsidian-directory jm-obsidian-vault)
  (obsidian-templates-directory "meta/templates")
  (obsidian-include-hidden-files nil)
  ;; obsidian.el only skips dot *files*, not files in dot directories.  A
  ;; large agent-shell transcript there took a minute to index and froze Emacs.
  (obsidian-excluded-directories
   (mapcar (lambda (d) (expand-file-name d jm-obsidian-vault))
           '("scripts/" ".github/" ".agent-shell/")))
  (obsidian-create-unfound-files-in-inbox nil)
  ;; Paths from the vault root; `jm-obsidian-relative-link' makes them relative.
  (obsidian-links-use-vault-path t)
  :bind (:map obsidian-mode-map
              ("C-c C-l" . obsidian-insert-link)
              ("C-c C-p" . obsidian-jump)
              ("C-c C-b" . obsidian-backlink-jump)
              ("C-c M-o" . jm-obsidian-menu))
  :config
  (defun jm-obsidian-relative-link (path)
    "Return vault PATH relative to the current note.
Keeps links as standard relative Markdown links, which work on GitHub
and in any editor, rather than wikilinks or vault-root paths.  External links (containing a colon) are unchanged."
    (if (or (string-search ":" path) (not buffer-file-name))
        path
      (file-relative-name (expand-file-name path obsidian-directory)
                          (file-name-directory buffer-file-name))))
  (advice-add 'obsidian-format-link :filter-return #'jm-obsidian-relative-link)
  ;; Leaves out obsidian.el's wikilink, capture and daily-note commands, which
  ;; don't suit vaults that use relative Markdown links and folders.
  (require 'transient)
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
  (global-obsidian-mode 1))

(defun jm-sub-directory-if-present (parent-path sub-dir-path)
  "Return the path to SUB-DIR-PATH within PARENT-PATH if it is a
directory, otherwise return nil."
  (when parent-path
    (let ((candidate (concat parent-path sub-dir-path)))
      (when (file-directory-p candidate)
        candidate))))

(use-package orderless          ; Provides flexible completion style.
  :custom
  (completion-styles '(orderless))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(defun jm-dropbox-directory ()
  "Return the path to my Dropbox directory if present"
  (let ((candidate
         (cond
          ((or system-osx-p system-linux-p)
           "~/Dropbox")
          (system-win32-p
           (concat (getenv "USERPROFILE") "\\Dropbox"))
          )))
    ;; nil if there's no such directory
    (when (and candidate
               (file-directory-p candidate))
      candidate)))

;; in case of issues with C-c C-e h o, there is this mess in ox-html.el.gz
;; (?o "As HTML file and open"
;;     (lambda (a s v b)
;;       (if a (org-html-export-to-html t s v b)
;; 	(org-open-file (org-html-export-to-html nil s v b)))))))
;; checking docs for org-html-export-to-html we infer
;; a - async, s - subtreep, v - visible-only, b - body-only


(use-package org
  :mode "\\.org'"
  :hook
  (org-mode . visual-line-mode)
  :init
  ;; set up org-mobile here as we may want to update after-init-hook
  (if (not (boundp 'org-directory))
      (setq org-directory
            (if (jm-dropbox-directory) (concat (jm-dropbox-directory) "/org")
              "~/org")))

  (setq org-mobile-directory
        (jm-sub-directory-if-present (jm-dropbox-directory) "/Apps/MobileOrg"))

  (define-prefix-command 'org-babel-tangled-map)  ;; for use in tangled files

  (define-prefix-command 'org-mode-timer-clock-map nil "org-mode timer map")
  (setq org-mode-timer-clock-prefix "C-c C-x C-t")

  :config
  ;; move various org-timer and org-clock commands to their own prefix, and remove them
  ;; and some others from org-mode map to declutter "C-c C-x".
  (define-keymap
    :keymap org-mode-map
    org-mode-timer-clock-prefix 'org-mode-timer-clock-map
    "C-<tab>"     'org-cycle-global
    "<backtab>"   'org-shifttab
    "C-S-<down>"  'outline-next-visible-heading
    "C-S-<up>"    'outline-previous-visible-heading
    "C-c ?"       'outline-mark-subtree
    "C-c C-b"     'org-back-to-heading-or-backward-heading

    ;; unset these two, to keep the global-map bindings active'
    "C-S-<left>"  nil
    "C-S-<right>" nil

    "C-c C-x ,"   nil ; org-timer-pause-or-continue
    "C-c C-x -"   nil ; org-timer-item
    "C-c C-x ."   nil ; org-timer
    "C-c C-x 0"   nil ; org-timer-start
    "C-c C-x ;"   nil ; org-timer-set-timer
    "C-c C-x _"   nil ; org-timer-stop
    "C-c C-x C-q" nil ; org-clock-cancel
    "C-c C-x C-d" nil ; org-clock-display
    "C-c C-x C-j" nil ; org-clock-goto
    "C-c C-x TAB" nil ; org-clock-in
    "C-c C-x C-x" nil ; org-clock-in-last
    "C-c C-x C-e" nil ; org-clock-modify-effort-estimate
    "C-c C-x C-o" nil ; org-clock-out
    "C-c C-x G"   nil ; org-feed-goto-inbox
    "C-c C-x g"   nil ; org-feed-update-all
    "C-c C-x C-z" nil ; org-resolve-clocks
    )
  (define-keymap :keymap org-mode-timer-clock-map
    "," 'org-timer-pause-or-continue
    "-" 'org-timer-item
    "." 'org-timer
    "0" 'org-timer-start
    ";" 'org-timer-set-timer
    "_" 'org-timer-stop
    "C-q" 'org-clock-cancel
    "C-d" 'org-clock-display
    "C-j" 'org-clock-goto
    "TAB" 'org-clock-in
    "C-x" 'org-clock-in-last
    "C-e" 'org-clock-modify-effort-estimate
    "C-o" 'org-clock-out
    "C-z" 'org-resolve-clocks
    )
  (define-keymap :keymap org-babel-map
    "t" 'org-babel-goto-tangled
    )
  (define-keymap :keymap org-babel-tangled-map
    "j" 'org-babel-tangle-jump-to-org
    "d" 'org-babel-detangle
    "s" 'org-babel-detangle-stay-in-tangled-buffer
    "y" 'org-babel-detangle-directory
    )

  ;; The "jira" link type is set up in the `jiralib' block.
  ;; provides completion for links referenced using "id".
  (org-link-set-parameters "id" :complete
                           'org-id-complete-link)
  ;; Set org-link-make-description-function, to target internal links using #. This is a
  ;; workaround -- we'd prefer using org-link-set-parameters with :insert-description but
  ;; that has no effect because when a link is prefixed only by # without a : its type is
  ;; not recognized.
  (setopt org-link-make-description-function #'jm-org-link-custom-id-insert-description)
  (org-link-set-parameters
   "#"
   :complete #'jm-org-link-custom-id-complete
   ;; :insert-description #'jm-org-link-custom-id-insert-description
   )

  (defalias 'ob-temp-file 'org-babel-temp-file)
  (setq org-adapt-indentation nil
        org-agenda-cmp-user-defined 'jm-org-agenda-cmp-headline-priorities
        org-agenda-clockreport-parameter-plist (quote (:link t :maxlevel 4))
        org-agenda-custom-commands '(("X" alltodo "" nil ("todo.html"))
                                     ("L" "timeline"
                                      ((todo
                                        "TODO"
                                        ((org-agenda-overriding-header "=== TODO tasks without scheduled date ===")
                                         (org-agenda-skip-function '(org-agenda-skip-entry-if 'scheduled))
                                         (org-agenda-prefix-format '((todo . " %1c ")))))
                                       (agenda
                                        ""
                                        ((org-agenda-overriding-header "=== Scheduled tasks ===")
                                         (org-agenda-span 22)
                                         (org-agenda-prefix-format '((agenda . " %1c %?-12t %s")))))))
                                     ("R" "review"
                                      ((agenda
                                        ""
                                        ((org-agenda-start-day "-14d")
                                         (org-agenda-span 28)
                                         (org-agenda-prefix-format '((agenda . " %1c %?-12t %s"))))))))
        org-agenda-files (or org-agenda-files (list org-directory))
        org-agenda-prefix-format '((agenda . " %i %-18:c%-12,t%-13s")
                                   (todo . " %i %-15c")
                                   (tags . " %i %-15c")
                                   (search . " %i %-15c"))
        org-agenda-sorting-strategy (quote ((agenda time-up category-keep priority-down)
                                            (todo user-defined-up)
                                            (tags category-keep priority-down)
                                            (search category-keep)))
        org-agenda-start-with-clockreport-mode nil
        org-agenda-tags-column -120
        org-tags-column org-agenda-tags-column
        org-agenda-todo-ignore-scheduled 31
        org-agenda-todo-keyword-format "%-4s"
        org-capture-templates `(("c" "Cookbook" entry (file ,(concat org-directory "/cookbook.org"))
                                 "%(org-chef-get-recipe-from-url)"
                                 :empty-lines 1)
                                ("m" "Manual Cookbook" entry (file ,(concat org-directory "/cookbook.org"))
                                 "* %^{Recipe title: }\n  :PROPERTIES:\n  :source-url:\n  :servings:\n  :prep-time:\n  :cook-time:\n  :ready-in:\n  :END:\n** Ingredients\n   %?\n** Directions\n\n")
                                ("o" "Outlook messages to convert to task" entry (file "~/org/misc.org")
                                 "* TODO %^{task}\n%a\n:  From:    %:sender\n:  Subject: %:title\n\n %?\n  -----------"
                                 :jump-to-captured t :empty-lines-before 1)
                                ("t" "Task" entry
                                 (file+headline "" "Tasks")
                                 "* TODO %?\n  %u\n  %a"))
        org-checkbox-hierarchical-statistics nil
        org-clock-persist t
        org-clock-in-resume t
        org-confirm-babel-evaluate nil
        org-disputed-keys '(([(control shift right)] . [(meta shift +)])
                            ([(control shift left)]  . [(meta shift -)]))
        org-drawers '("PROPERTIES" "CLOCK" "LOGBOOK" "RESULTS" "EMAIL")
        org-enforce-todo-checkbox-dependencies  t
        org-enforce-todo-dependencies           t
        org-export-allow-bind-keywords t
        org-export-backends '(ascii html latex)
        org-export-headline-levels       3
        org-export-mark-todo-in-toc      t
        org-export-with-creator          nil
        org-export-with-email            nil
        org-export-with-emphasize        t
        org-export-with-fixed-width      t
        org-export-with-priority         t
        org-export-with-section-numbers  nil
        org-export-with-special-strings  t
        org-export-with-sub-superscripts t
        org-export-with-tables           t
        org-export-with-tags             'not-in-toc
        org-export-with-timestamp        t
        org-export-with-toc              t
        ;; workaround - see https://www.reddit.com/r/orgmode/comments/1c9wm8x/weird_issue_sometimes_headline_wont_expand/
        org-fast-tag-selection-single-key       nil
        org-fold-core-style                     'overlays
        org-format-latex-options                (plist-put org-format-latex-options :scale 2.5)
        org-hide-emphasis-markers               t
        org-hide-leading-stars                  t
        org-hierarchical-todo-statistics        nil
        org-html-htmlize-output-type            'css
        org-html-inline-images                  t
        org-html-link-org-files-as-html         t
        org-html-preamble                       t
        org-html-postamble                      'auto
        org-html-validation-link                nil
        org-imenu-depth                         4
        org-id-link-to-org-use-id               'create-if-interactive-and-no-custom-id
        org-list-allow-alphabetical             t
        org-log-done                            t
        org-log-into-drawer                     t
        org-log-reschedule                      'time
        org-log-redeadline                      'time
        org-odd-levels-only                     nil
        org-outline-path-complete-in-steps      nil ; https://github.com/minad/vertico?tab=readme-ov-file#org-refile
        org-priority-default                    68
        org-replace-disputed-keys               t
        org-refile-allow-creating-parent-nodes  'confirm
        org-refile-targets                      '((org-agenda-files :maxlevel . 5))
        org-refile-use-outline-path             'file
        org-safe-remote-resources '("\\`https://fniessen\\.github\\.io\\(?:/\\|\\'\\)")
        org-src-lang-modes '(("ipython" . python)
                             ("elisp" . emacs-lisp)
                             ("ditaa" . artist)
                             ("dot" . graphviz-dot)
                             ("sqlite" . sql)
                             ("calc" . fundamental)
                             ("C" . c)
                             ("cpp" . c++)
                             ("C++" . c++)
                             ("screen" . shell-script)
                             ("shell" . sh)
                             ("bash" . sh))
        org-src-window-setup 'current-window
        org-startup-indented t
        org-tags-column -80
        org-use-fast-tag-selection t
        org-use-speed-commands     t)

  ;; org-tempo supports the expansion of <s to src blocks etc.
  (require 'org-tempo)
  (org-clock-persistence-insinuate)

  (add-hook 'org-babel-after-execute-hook 'org-display-inline-images 'append)
  (org-babel-do-load-languages 'org-babel-load-languages '((dot . t)
                                                           (emacs-lisp . t)
                                                           (mermaid . t)
                                                           (python . t)
                                                           (restclient . t)))

  (set-face-foreground 'org-hide (face-background 'default))
  (require 'ox-md))

(use-package org-chef)

(defun jm-insert-org-jira-todo-keywords ()
  "Insert a SEQ_TODO line for org keywords we use with Jira at the top of the file if
one doesn't already exist.  Then restart org-mode to ensure this gets picked up."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (unless (re-search-forward "^#\\+SEQ_TODO:" nil t)
      (insert "#+SEQ_TODO: TODO(t) HOLD(h) WIP(w) | DONE(d)\n"))
    (goto-char (point-min))
    (org-ctrl-c-ctrl-c)))

(use-package org-hide-drawers           ; Hide drawers in org-mode buffers using overlays
  ;; Using this instead of org-tidy, which had significant bugs related to keymaps.
  ;; https://github.com/jxq0/org-tidy/issues/30
  )

(use-package org-jira
  :config
  (setq org-jira-download-comments nil
        org-jira-jira-status-to-org-keyword-alist '(("Open"        . "TODO")
                                                    ("Reopened"    . "TODO")
                                                    ("On hold"     . "HOLD")
                                                    ("In Progress" . "WIP"))

        org-jira-worklog-sync-p nil)
  :hook (org-jira-mode . jm-insert-org-jira-todo-keywords))

(use-package org-ref
  :after (citeproc org)                 ; citeproc for dependency issue
  :init
  ;; org-ref can be slow to load.  The messages about creating
  ;; links are from org-ref-link-set-parameters.
  (setq org-ref-show-broken-links nil)
  :config
  (setq org-ref-clean-bibtex-entry-hook '(org-ref-bibtex-format-url-if-doi orcb-key-comma org-ref-replace-nonascii orcb-& orcb-% org-ref-title-case-article orcb-clean-year orcb-clean-doi orcb-clean-pages orcb-check-journal org-ref-sort-bibtex-entry orcb-fix-spacing)
        org-ref-insert-cite-key "C-c )"
        org-ref-show-citation-on-enter nil)
  (setq bibliography-directory
        (jm-sub-directory-if-present (jm-dropbox-directory) "/Bibliography"))
  (when (bound-and-true-p bibliography-directory)
    (setq reftex-default-bibliography (list (concat bibliography-directory "/jonmoore.bib"))
          org-ref-bibliography-notes (concat bibliography-directory "/notes.org")
          org-ref-default-bibliography reftex-default-bibliography
          org-ref-pdf-directory (concat bibliography-directory "/bibtex-pdfs/"))))

(use-package org-super-agenda)

(use-package org-transclusion)

(use-package outline
  :config
  (setq outline-minor-mode-cycle 1))

(use-package ox-jira) ;; transforms org files to JIRA markup

(use-package ox-mediawiki)

(use-package ox-pandoc)

(use-package ox-reveal
  :config
  (setq ox-reveal-root "./reveal.js"
        org-reveal-hlevel 2
        org-reveal-root "https://cdnjs.cloudflare.com/ajax/libs/reveal.js/3.2.0/"))

(use-package ox-rst)

(use-package paren
  :custom
  (show-paren-style 'expression))

(use-package powershell)

(use-package pretty-column
  :ensure nil
  :init
  (setq pcol-str-separator " "
        pcol-column-separator "[ \t]+"))

(use-package projectile
  :config
  (setq projectile-globally-ignored-directories
        '(".idea" ".git" ".tox" "_tcp" ".*__pycache__" "__pycache__" "*__pycache__" ".pixi" ".hypothesis" ".ruff_cache")
        projectile-globally-ignored-file-suffixes '(".pyc")
        projectile-mode-line-prefix " Proj"
        projectile-project-root-files '("requirements.txt" "setup.py" "tox.ini")))

(use-package ps-print                   ; built-in
  :config
  (setq ps-bottom-margin       36
        ps-top-margin          36
        ps-right-margin        36
        ps-left-margin         36
        ps-header-offset       36
        ps-inter-column        18
        ps-n-up-margin         18
        ps-landscape-mode     nil
        ps-line-number          t
        ps-n-up-printing        1
        ps-number-of-columns    1
        ps-print-color-p       t))

(defun jm-inferior-python-mode-hook ()
  (define-keymap :keymap inferior-python-mode-map
    "TAB" 'indent-for-tab-command
    ;; This uses the inferior process, not lsp, for completion.
    "C-M-i" 'python-shell-completion-complete-or-indent))

(use-package python
  ;; we don't hook python-mode but use a call to python-helpers-enable-lsp-everywhere
  ;; elsewhere so that conda and lsp get initialized correctly.
  :ensure nil
  :hook (inferior-python-mode . jm-inferior-python-mode-hook)

  :config
  (define-keymap :keymap python-mode-map
    ;; maybe apply this more widely? Emacs binds both TAB and C-M-i, to
    ;; `completion-at-point' by default in simple.el See also karthink's
    ;; comments on a setup using `tab-always-indent' and `tab-first-completion'
    ;; at https://www.reddit.com/r/emacs/comments/t4u2a8/comment/hz0rrwi/
    "C-c d"       '("detangle" . org-babel-tangled-map)
    "TAB"         'indent-for-tab-command
    "C-M-i"       'yas-or-complete-or-indent-for-tab
    "M-S-<left>"  'python-indent-shift-left
    "M-S-<right>" 'python-indent-shift-right)

  ;; TODO: check if the comments / workarounds in the rest of this comment are still
  ;; recent Windows / Python versions.
  ;;
  ;; On Windows we use non-native completion because there are unresolved issues with
  ;; python.el's support for native Python completion on Windows: see the comment where
  ;; python-shell-completion-native-disabled-interpreters is defined.  The call to
  ;; python-shell-completion-native-try fails even though the Python code testing readline
  ;; can be run by python and ipython when called outside Emacs
  ;;
  ;; Possibly related: sometimes we see the message "SyntaxError: invalid non-printable
  ;; character U+0008", a failure when trying to print backspace characters (aka ctrl H)
  ;; which Emacs sends when trying to test the functionality.
  ;;
  ;; https://emacs.stackexchange.com/a/35969
  ;; https://github.com/jorgenschaefer/elpy/issues/887
  ;; https://github.com/jorgenschaefer/elpy/issues/1550#issuecomment-574512892
  ;; https://github.com/jorgenschaefer/elpy/blob/7ff8ffa918411887d165764f7a5a12bc46646e73/elpy-shell.el#L546
  ;; https://debbugs.gnu.org/cgi/pkgreport.cgi?include=subject%3Apython+;package=emacs
  ;;
  ;; With non-native completion there is a gotcha that TAB fails to work on the first
  ;; IPython prompt as python-shell-completion-complete-or-indent is thrown off by an
  ;; empty line and ends up calling indent-for-tab-command instead of completion-at-point.
  ;; After this it works.
  (setq python-guess-indent nil
        python-shell-interpreter "ipython"
        python-fill-docstring-style 'pep-257-nn ; no blank line at the end
        )
  (pcase python-shell-interpreter
    ("ipython"
     ;; A note on the warn_venv configuration.  I removed it as it doesn't seem to be
     ;; needed anymore, at least on Linux, but have left the comments for reference.
     ;;
     ;; This suppressed a warning that was triggered as follows: 1) conda.el and
     ;; pythonic.el set python-shell-virtualenv-root which in turn led 2)
     ;; python-shell-calculate-process-environment to set VIRTUAL_ENV which 3) ipython
     ;; reported as an issue because it assumed a directory layout that did not match
     ;; conda's and 4) warned that we had started it outside a virtualenv.
     (setq python-shell-interpreter-args
           (mapconcat #'identity
                      '("-i"
                        "--simple-prompt"
                        ;; "--TerminalInteractiveShell.warn_venv=False"  ; not needed?
                        "--InteractiveShell.display_page=True")
                      " ")))
    ("python"
     (setq python-shell-interpreter-args "-i")))

  ;; this is quite heavy, as it requires loading python and conda
  (python-helpers-enable-lsp-everywhere))

(unless system-win32-p                  ; vterm is not supported on Windows
  (use-package vterm                    ; terminal emulator using libvterm
    :init
    (setq vterm-always-compile-module t)
    ;; On a fresh install, load vterm (building its module) before
    ;; py-vterm-interaction is installed: if vterm builds the module
    ;; while that package is being byte-compiled, the compiler writes a
    ;; truncated .elc.  Once it is installed, vterm stays deferred.
    (unless (package-installed-p 'py-vterm-interaction)
      (require 'vterm)))

  (use-package py-vterm-interaction     ; vterm-based mode for ipython and Python repls
    :after vterm))

(use-package racket-mode                ; preferred over geiser for racket
  :mode (("\\.rkt\\'" . racket-mode)
         ("\\.rktl\\'" . racket-mode)
         ("\\.rktd\\'" . racket-mode)))

(use-package rainbow-delimiters)

(use-package rainbow-mode)              ; colorize color names

(use-package realgud)

(use-package reftex
  :custom
  (reftex-bibpath-environment-variables '("BIBINPUTS" "TEXBIB"))
  (reftex-toc-split-windows-horizontally t))

(use-package restclient
  :mode ("\\.rcl\\'" . restclient-mode))

(use-package rst                        ; ReStructuredText
  :config
  (define-keymap :keymap rst-mode-map
    "C-="   nil
    "M-RET" 'rst-insert-list))

;;; Scrolling: point keeps its screen position (formerly scroll-in-place.el)
(setopt scroll-preserve-screen-position 'always ; point keeps its screen row when scrolling
        scroll-error-top-bottom t)              ; at the ends, move to top/bottom instead of erroring

(defun jm-scroll-up-one-line ()
  "Scroll the text up one line, keeping point's screen position."
  (interactive)
  (scroll-up-command 1))

(defun jm-scroll-down-one-line ()
  "Scroll the text down one line, keeping point's screen position."
  (interactive)
  (scroll-down-command 1))

(defun shell-cycle-backward-through-command-history ()
  (interactive)
  (if (comint-after-pmark-p)
      (comint-previous-input 1)
    (previous-line 1)))
(defun shell-cycle-forward-through-command-history ()
  (interactive)
  (if (comint-after-pmark-p)
      (comint-previous-input 1)
    (forward-line 1)))

(use-package server
  :custom
  (kill-buffer-query-functions
   (remq
    'server-kill-buffer-query-function
    kill-buffer-query-functions)))

(use-package sgml-mode
  :custom
  (sgml-basic-offset 8))

(use-package shell
  :config
  (define-keymap :keymap shell-mode-map
    "<home>"  'comint-bol
    "<up>"    'shell-cycle-backward-through-command-history
    "<down>"  'shell-cycle-forward-through-command-history))

(use-package show-font)                 ; preview fonts

(use-package shut-up)                   ; redirects `message' and stdout

(use-package sicp)

(use-package simple-call-tree)

(use-package smartparens
  :diminish smartparens-mode
  :hook (emacs-lisp-mode . smartparens-mode)
  :config
  (define-keymap :keymap smartparens-strict-mode-map
    "M-q" 'sp-indent-defun)
  (define-keymap :keymap smartparens-mode-map
    ;; Navigating
    "C-M-b"          'sp-backward-sexp
    "C-M-f"          'sp-forward-sexp

    "C-M-<left>"     'sp-backward-sexp
    "C-M-<right>"    'sp-forward-sexp
    ;; The key bindings below are so that the up/down pairs correspond to actions and
    ;; their inverses, at least roughly.
    "C-<up>"         'sp-backward-up-sexp
    "C-<down>"       'sp-down-sexp
    "C-S-<up>"       'sp-up-sexp
    "C-S-<down>"     'sp-backward-down-sexp

    "C-M-p"          'sp-previous-sexp
    "C-M-n"          'sp-next-sexp
    "M-a"            'sp-beginning-of-sexp
    "M-e"            'sp-end-of-sexp

    "M-B"            'sp-backward-symbol
    "M-F"            'sp-forward-symbol

    ;; Selecting and copying
    "C-M-]"          'sp-select-next-thing-exchange
    "C-M-w"          'sp-copy-sexp

    ;; Editing, but not deleting sexp contents
    "C-M-s"          'sp-splice-sexp
    "C-M-?"          'sp-convolute-sexp
    "C-M-S-s"        'sp-split-sexp
    "C-M-S-j"        'sp-join-sexp
    "C-M-t"          'sp-transpose-sexp
    "M-<delete>"     'sp-unwrap-sexp
    "M-<backspace>"  'sp-backward-unwrap-sexp

    ;; Slurp and barf, respectively, push and pop sexps onto and off the current
    ;; list.  See http://www.emacswiki.org/emacs/WThirtyTwoCtrlShiftNotWorking for
    ;; the first setting; not using "C-)" because Microsoft have broken this.  Search
    ;; for "WTF" in this file.
    "C-M-0"          'sp-forward-slurp-sexp
    "C-}"            'sp-forward-barf-sexp
    "C-M-9"          'sp-backward-slurp-sexp
    "C-{"            'sp-backward-barf-sexp

    ;; Deleting and killing
    "<remap> <backward-delete-char>" 'sp-backward-delete-char
    "<remap> <backward-kill-word>"   'sp-backward-kill-word
    "<remap> <delete-forward-char>"  'sp-delete-char
    "<remap> <kill-line>"            'sp-kill-hybrid-sexp
    "<remap> <kill-word>"            'sp-kill-word

    "C-M-k"    'sp-kill-sexp
    "C-M-S-k"  'sp-backward-kill-sexp

    "C-M-<backspace>"  'sp-splice-sexp-killing-backward
    "C-M-<delete>"     'sp-splice-sexp-killing-forward
    )

  ;; smartparens-config provides sensible defaults for smartparens in different
  ;; languages.  It's especially important for lisp as otherwise smartparens
  ;; will double up insertion of single quotes.
  (require 'smartparens-config))

(use-package speedbar
  :hook (speedbar-mode . (lambda ()
                           (speedbar-add-supported-extension ".org")
                           (auto-raise-mode)))
  :custom
  (speedbar-vc-do-check nil))

(use-package sphinx-doc)

(use-package svg-lib)

(use-package table                      ; built-in
  :ensure nil
  :config
  ;; redraw cells as soon as Emacs is idle; the 0.2s default hides typing
  ;; until a pause
  (setq table-time-before-update 0
        table-time-before-reformat 0))

(use-package tex-site
  :ensure auctex                        ; tex-site.el comes from auctex
  :config
  (setq TeX-source-correlate-method 'synctex
        TeX-source-correlate-mode t
        TeX-source-correlate-start-server t
        TeX-PDF-mode t
        TeX-auto-save t
        TeX-parse-self t)
  (setq reftex-plug-into-AUCTeX t)
  (setq-default TeX-master nil)
  (cond
   (system-win32-p
    (setq
     TeX-view-program-selection '((output-pdf "Sumatra PDF") (output-html "start"))
     TeX-view-program-list '(("Sumatra PDF" "SumatraPDF.exe -reuse-instance %o")))
    (add-hook 'latex-mode-hook
              ;; defer calling require as tex-site itself gets required by auctex-autoloads.el
              (lambda ()
                ((require 'tex-mik)
                 (require 'sumatra-forward)))))
   (system-osx-p
    ;; use Skim as default pdf viewer. Skim's displayline is used for
    ;; forward search from .tex to .pdf
    (setq
     TeX-view-program-selection '((output-pdf "Skim PDF Viewer"))
     TeX-view-program-list '(("Skim PDF Viewer"
                              "/Applications/Skim.app/Contents/SharedSupport/displayline -b %n %o %b"))
     TeX-command-default "latexmk"))))

(use-package text-mode
  :ensure nil
  :config
  (define-keymap :keymap text-mode-map
    "S-<return>"  'newline-and-indent))

(use-package toc-org
  :hook (org-mode . toc-org-mode))

(defun my-vterm-tramp-term-setup ()
  (when (file-remote-p default-directory)
    (setenv "TERM" "xterm-256color")))

(use-package tramp                      ; built-in
  :config
  (when system-win32-p
    (setq tramp-default-method "plink"))
  (push (cons "docker"
              '((tramp-login-program "docker")
                (tramp-login-args (("exec" "-it") ("%h") ("/bin/bash"))) ;; Force bash and interactive TTY
                (tramp-remote-shell "/bin/bash")
                (tramp-remote-shell-args ("-i") ("-c"))))
        tramp-methods)
  (add-hook 'vterm-mode-hook #'my-vterm-tramp-term-setup)
  )

(use-package transpose-frame)           ; Switch between horizontal and vertically split frames

;; todo: to see if lsp-treemacs justifies keeping this
(use-package treemacs ; A tree style file explorer package
  :config
  (setq treemacs-width 24)
  ;; Oddly, just requiring treemacs turns on the modes below.  Spacemacs handles this
  ;; "feature" similarly.
  (treemacs-follow-mode -1)
  (treemacs-fringe-indicator-mode -1)
  (treemacs-filewatch-mode -1))

(use-package treemacs-projectile) ; projectile integration for treemacs

;; not adding treesitter until the integration is robust, at least Emacs 31

(use-package undo-tree
  :diminish undo-tree-mode
  :config
  (define-keymap :keymap undo-tree-visualizer-mode-map
    "RET"  'undo-tree-visualizer-quit)
  (setq undo-tree-auto-save-history t
        ;; place history files in one location rather than scattering them everywhere
        undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo-tree")))

  ;; Suppress messages about writing about undo-tree files.  Also ingore errors,
  ;; which can occur when exceeding Windows 260-char limits, as undo-tree is not
  ;; critical
  (advice-add 'undo-tree-save-history :around 'jm-advice-to-shut-up-and-ignore-errors)
  (advice-add 'undo-tree-load-history :around 'jm-advice-to-shut-up-and-ignore-errors)

  ;; Use the old format to avoid hangs when timestamps have been updated
  (setq undo-tree-save-format-version 0))

(defun jm-undo-tree-reset-corrupted-tree ()
  "Work-around for undo-tree bugs that cause crashes when saving
files.  This persists across sessions"
  (interactive)
  (setq buffer-undo-tree nil))

(use-package unfill)                    ; unfill-paragraph/region

(use-package unicode-fonts
  :config
  (unicode-fonts-setup))

(use-package vc ;; built-in support for version-control systems
  :config
  (setopt vc-auto-revert-mode t
          vc-deduce-backend-nonvc-modes t
          vc-dir-save-some-buffers-on-revert t
          vc-find-revision-no-save t
          vc-follow-symlinks t
          vc-use-incoming-outgoing-prefixes t)

  ;; Conserve space on the mode line.  This is based on
  ;; https://emacs.stackexchange.com/a/10957 but optimized to not call vc-backend as that
  ;; can cause noticeable slowdowns for git on Windows in the presence of anti-virus, etc.
  (advice-add
   'vc-mode-line
   :after
   (lambda (file &optional backend)
     (when (eq backend 'Git)
       (setq vc-mode (replace-regexp-in-string (format "^ %s" backend) "" vc-mode)))))
  (when system-win32-p
    (delete 'Git vc-handled-backends)
    (remove-hook 'find-file-hook 'vc-refresh-state)))

(use-package vertico            ; Provides a vertical completion U.I.
  :init
  (setopt vertico-cycle t)
  :config
  (define-keymap :keymap vertico-map
    "C-M-n"   'vertico-next-group
    "C-M-p"   'vertico-previous-group)
  (vertico-multiform-mode)
  ;; In file completion, list YYYY-MM-DD-prefixed names newest first: see
  ;; lisp/my-completion-helpers.el.
  (add-to-list 'vertico-multiform-categories
               '(file (vertico-sort-function . jm-vertico-sort-dated-first))))

(defun jm-show-display-fill-column-indicator-character-candidates ()
  "Insert some characters and associated info at point showing
candidates for display-fill-column-indicator-character."
  (mapcar (lambda (char)
            (insert (format "%c ;; %x (%d) %s %s\n"
                            char char char (char-to-name char) (char-displayable-p char))))
          (append '(#x2502 124 69 73 #x23B8 #x23D0 #x2503 #x25AE #xFF5C )
                  (number-sequence #x2380 #x23FF)
                  (number-sequence #x2500 #x257F)
                  (number-sequence #xFF00 #xFF7F))))

(use-package visual-fill-column         ; Fill column wrapping for Visual Line Mode
  ;; This makes lines display wrapped at fill-column.  It is typically used together with
  ;; visual-line-mode.

  ;; Known issues
  ;;
  ;; 1) Fill-indicator-truncation. There is a conflict between
  ;; display-fill-column-indicator-mode and visual-fill-column-mode, at least on WSL.
  ;; Turning on visual-fill-column-mode results in truncating the display of the
  ;; display-fill-column-indicator-character, showing just the left-most part of the
  ;; character.
  ;;
  ;; https://codeberg.org/joostkremers/visual-fill-column/issues/14

  ;;
  ;; Workaround ideas
  ;;
  ;; Change display-fill-column-indicator-character, for which #x2502 and 124 are the
  ;; defaults, to one that shows a visible glyph with visual-fill-column-mode
  ;;
  ;; Change the font family of fill-column-indicator to one that shows a visible glyph
  ;; with visual-fill-column-mode
  ;;
  ;; Set display-fill-column-indicator-column to one less than fill-column (it is
  ;; typically set to t, which is the same as fill-column).
  ;;
  ;; Set visual-fill-column-extra-text-width to '(0 . 1)
  ;;
  ;; Set visual-fill-column-width, which is used in a similar way
  ;;
  ;; Find a way to use the margin area to display the fill-column-indicators.
  ;;
  ;; Check visual-fill-column--use-min-margins
  ;;
  ;; Check if visual-fill would work instead of visual-fill-column-mode.  Very few updates
  ;; although it's by Stefan Monnier, on ELPA and an update was made in 2024.
  ;; https://elpa.gnu.org/packages/visual-fill.html

  ;; Notes
  ;;
  ;; See jm-show-display-fill-column-indicator-character-candidates for a helper to show
  ;; different candidates.
  ;;
  ;; Most non-ascii characters that look promising according to their glyphs are displayed
  ;; as boxes if you just set display-fill-column-indicator-character but are displayed
  ;; with proper glyphs if you run a modified version of
  ;; display-fill-column-indicator-mode (replacing ?\u2502 by a variable).  There is a
  ;; clue that this is font-related in the call to char-displayable-p.
  ;;
  ;; The non-display of glyphs with visual-fill-column-mode is not just a matter of
  ;; truncation as these characters' glyphs extend further left than those for E and I,
  ;; while the latter /are/ partially displayed in visual-fill-column-mode.
  ;;
  ;; Using visual-fill-column-mode expands the margins and reduces the available space for
  ;; display which causes truncation on the right of the
  ;; display-fill-column-indicator-character.
  ;;
  ;; The (window-margins) function can be used to check margin widths.
  ;;

  ;; Best candidates:
  ;;
  ;; Set visual-fill-column-extra-text-width to '(0 . 1)
  ;;
  ;; Change display-fill-column-indicator-character to 124 (VERTICAL LINE) and use
  ;; FreeSerif as the font family for fill-indicator-mode face.  Other font families might
  ;; work too.
  ;;
  ;; Change display-fill-column-indicator-character to 73 (I) - This is adequate
  ;; with/without visual-fill-column-mode although a full "I" is displayed without.
  :hook
  (visual-line-mode . visual-fill-column-for-vline)
  :custom
  (visual-fill-column-extra-text-width '(0 . 1))
  (visual-fill-column-enable-sensible-window-split t)
  )

(use-package warnings
  :custom
  (warning-suppress-types '((undo discard-info))))

(use-package which-func                 ; built-in: print current function in mode line
  :hook (prog-mode . which-function-mode)
  :custom
  (which-func-modes
   '(c-mode perl-mode cperl-mode python-mode makefile-mode sh-mode diff-mode))
  :custom-face
  (which-func ((t (:foreground "Yellow")))))

(use-package wgrep)

(use-package which-key                  ; Display available keybindings in popup
  :diminish which-key-mode
  :config
  (setq which-key-idle-delay 0.4
        which-key-sort-order 'which-key-prefix-then-key-order))

(use-package whitespace                 ; Highlight bad whitespace
  :diminish (whitespace-mode . " ⓦ")
  :config
  (setq whitespace-style '(face tabs trailing missing-newline-at-eof)
        whitespace-line-column nil))

(use-package windmove                   ; Select windows with arrows
  :init
  (define-prefix-command 'windmove-map nil "windmove map")
  (define-keymap :keymap windmove-map
    "<left>"   'windmove-left
    "<right>"  'windmove-right
    "<up>"     'windmove-up
    "<down>"   'windmove-down))

(use-package winner                     ; Undo and redo window configurations
  :init
  (setq winner-dont-bind-my-keys t))

(use-package writeroom-mode)

(use-package yaml-mode
  ;; treat yaml-mode as a programming mode even though it is derived from
  ;; text-mode
  :hook (yaml-mode . (lambda ()
                       (run-hooks 'prog-mode-hook))))

(use-package yasnippet
  :init
  (define-prefix-command 'yasnippet-dispatch-map)
  (define-keymap :keymap yasnippet-dispatch-map
    "s"  #'yas-insert-snippet
    "n"  #'yas-new-snippet
    "v"  #'yas-visit-snippet-file
    "e"  #'yas-expand
    "d"  #'yas-describe-tables)
  :config
  (define-keymap :keymap yas-minor-mode-map
    "C-c &"   nil
    "C-c y"   'yas-expand
    "C-c M-y" '("yasnippet" . yasnippet-dispatch-map))
  (setq yas-verbosity 2)
  (yas-reload-all))

(use-package yasnippet-capf)

(use-package yasnippet-snippets)        ; Official snippets

(use-package zop-to-char                ; Better zapping
)

(use-package ztree)                     ; recursive directory-tree diff

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; KEY BINDINGS

;; Do this after the main use-package configuration so that we can refer to keymap variables
;; created in that.

;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Key-Binding-Conventions.html
;; Note that sequences consisting of C-c and a letter, either upper or lower case, are
;; reserved for users, as are the function keys F5-F9.

;; Preferred approaches
;;
;; Use native commands rather than bind-keys for ease of understanding
;; Use newer commands e.g. define-keymap and keymap-set rather than define-key
;; Use bulk commands when setting many keys, e.g. define-keymap
;; Use define-prefix-command and define-keymap in use-package to define keymaps for packages
;; To set prefixes, use define-kaymap or keymap-set with a (string-description . defn) cons to
;;   add better string descriptions for which-key

(define-prefix-command 'file-dispatch-map)
(define-keymap
  :keymap file-dispatch-map
  "m"        'move-file-and-buffer
  "r"        'rename-file-and-buffer
  )

(define-keymap
  :keymap global-map

  "<remap> <just-one-space>"  'cycle-spacing
  "<remap> <fill-paragraph>"  'unfill-toggle
  ;; single commands
  "C-c a"        'org-agenda
  "C-c b"        'browse-url-at-point
  "C-c x"        'er/expand-region

  ;; prefix maps
  "C-c e"        '("embark"     . embark-map)
  "C-c f"        '("file"       . file-dispatch-map)
  "C-c g"        '("gptel"      . gptel-dispatch-map)
  "C-c m"        '("magit-file" . magit-file-dispatch)
  "C-c M"        '("magit-repo" . magit-dispatch)
  ;; "C-c s"        '("spell"      . flyspell-dispatch-map)
  "C-c w"        '("window"     . windmove-map)

  "C-h b"        'describe-bindings
  "C-h B"        'embark-bindings

  "C-x b"        'consult-buffer
  "C-x g"        'magit-status

  "C-x C-o"      'delete-blank-lines-around-point-or-in-region
  "C-x LFD"      'dired-jump

  "C-n"          'jm-scroll-up-one-line
  "C-p"          'jm-scroll-down-one-line

  "C-r"          'isearch-backward-regexp
  "C-s"          'isearch-forward-regexp
  "C-M-r"        'isearch-backward
  "C-M-s"        'isearch-forward

  "C-M-g"        'gptel-send-t

  "C-,"          'embark-dwim
  "C-."          'embark-act
  "C-;"          'embark-collect
  "C-'"          'embark-export

  "M-%"          'anzu-query-replace         ;; instead of query-replace
  "C-M-%"        'anzu-query-replace-regexp  ;; instead of query-replace-regexp

  "M-."          'find-function
  "M-["          'undo-tree-visualize
  "M-]"          'repeat
  "M-g g"        'consult-goto-line
  "M-g M-g"      'consult-goto-line

  "M-y"          'browse-kill-ring

  "M-Z"          'zop-to-char
  "M-z"          'zop-up-to-char

  "<home>"       'beginning-of-buffer
  "<end>"        'end-of-buffer

  "C-S-<right>"  'previous-buffer
  "C-S-<left>"   'next-buffer

  "M-o"          'other-window-pulse-one-line
  "M-O"          'swap-buffers-previous-window-and-select
  "C-M-o"        'rotate-buffers-backwards-in-windows

  "<f8>"         'cycle-frame-maximized
  )

;; Stop repeat-mode treating a bare left or right as another buffer switch
;; after C-S-<left> or C-S-<right>.
(put 'next-buffer 'repeat-map nil)
(put 'previous-buffer 'repeat-map nil)

;;; START GLOBAL MODES AND LOAD DESKTOP
(defun jm-enable-jit-lock-stealth ()
  (interactive)
  (when (and buffer-file-name
             font-lock-mode)
    (setq-local jit-lock-stealth-time 2)))

(use-package emacs
  :config
  ;; requiring magit-process because consult previews break without it
  (require 'magit-process)
  (require 'orderless)

  (global-anzu-mode)
  (global-auto-highlight-symbol-mode)
  (global-auto-revert-mode)
  (global-completion-preview-mode 1)
  (when in-buffer-completion-capf-p
    (global-corfu-mode))
  (global-disable-mouse-mode)
  (global-display-fill-column-indicator-mode)
  (global-font-lock-mode)
  (when (jinx-check-dependencies)
    (global-jinx-mode 1)
    (keymap-global-set "M-$" #'jinx-correct))
  (global-undo-tree-mode)
  (global-xref-mouse-mode t)
  (magit-auto-revert-mode)
  (marginalia-mode)
  (pixel-scroll-mode t)
  (recentf-mode t)
  (repeat-mode t)
  (save-place-mode)
  (savehist-mode)
  (show-paren-mode)
  (tool-bar-mode -1)
  (transient-mark-mode)
  (vertico-mode)
  (which-key-mode)
  (winner-mode)
  (yas-global-mode)

  (when org-mobile-directory
    (require 'org-mobile)
    (setq org-mobile-inbox-for-pull (concat org-directory "/from-mobile.org"))
    (add-hook 'after-init-hook 'org-mobile-pull)
    (add-hook 'kill-emacs-hook 'org-mobile-push))

  (add-hook 'prog-mode-hook #'jm-enable-jit-lock-stealth)
  (add-hook 'text-mode-hook #'jm-enable-jit-lock-stealth)

  (desktop-save-mode)
  (server-start))

(message "Finished emacs.el")

;; Local Variables:
;; outline-regexp: ";;;;* "
;; End:
