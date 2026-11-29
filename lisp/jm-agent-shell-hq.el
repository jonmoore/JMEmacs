;;; jm-agent-shell-hq.el --- Extensions to the agent-shell-hq sidebar -*- lexical-binding: t -*-

;; Package-Requires: ((emacs "29.1") (agent-shell) (agent-shell-hq))

;;; Commentary:

;; Extensions to the agent-shell-hq sidebar (M-x agent-shell-hq-toggle), which
;; lists agent-shell sessions grouped by project and previews the selected one
;; in a main window.  They make it a place to watch and reach many sessions.
;;
;; All of the behaviour below except the label fix belongs to the global minor
;; mode `jm-agent-shell-hq-mode', which emacs.el turns on when
;; `agent-shell-hq-toggle' loads.  Turning the mode off restores the package's
;; own behaviour.
;;
;; Opening and closing
;; - Opening the sidebar records the frame's window configuration; closing it
;;   restores that configuration.  persp-mode is not turned on.
;; - The sidebar window keeps its width when the frame is resized.
;; - Previews still work after the main window has been deleted.
;;
;; Session status line
;; - Under each session row, an indented line in the `shadow' face shows these
;;   fields, separated by " · ":
;;   - context used and context size in compact form, e.g. "376k/1m", in the
;;     face of `jm-agent-shell-hq-context-colours' for the percentage used;
;;   - the number of turns;
;;   - while a turn runs, "▶ " and the time since its prompt was submitted;
;;     otherwise the time since the session's last activity;
;;   - the model name without any parenthesised suffix, e.g. "opus 5.5";
;;   - the session mode name.
;;   Times are whole units of the largest that fits: "45s", "12m", "3h", "2d".
;; - The key legend stays at the bottom of the window.
;;
;; Unread marker and attention
;; - A session whose reply `agent-shell-attention-unread-p' counts unread has
;;   " ●", in the `warning' face, at the end of its row.
;; - A session needs attention when it has such a reply or is waiting for a
;;   permission answer.  f previews the next session row below the selection
;;   that needs attention, wrapping from the last row to the first.
;;
;; Keys and numbering
;; - The first nine session rows show their number, in the `shadow' face, in
;;   place of their leading indentation.  1-9 select and preview that row, as
;;   n and p do; M-1 to M-9 open it, as RET does.
;; - u and d move the selected session up or down within its project group.
;;   At the edge of the group, or on a group header row, they move the whole
;;   group past the neighbouring group.  The selection follows the moved row.
;;   The order lasts until Emacs exits: sessions and groups that were never
;;   moved follow the moved ones, in the package's order.
;; - The key legend at the bottom lists "focus" (f) and "move" (u/d) after its
;;   first entry, and is laid out in two columns, the first half of the
;;   entries down the left.
;;
;; Re-rendering
;; - The sidebar, when visible, is re-rendered without changing the preview
;;   when a turn starts or ends, when the set of unread sessions changes after
;;   a window shows a different buffer, and every 60 seconds.
;;
;; API for other code
;; - `jm-agent-shell-hq-heading-functions': functions called with no
;;   arguments after each render; each returned string is appended to the
;;   heading line after two spaces, in list order.
;; - `jm-agent-shell-hq-refresh': the re-render described above.
;; - `jm-agent-shell-hq-context-face': the face for a context-use percentage.
;;
;; Label fix
;; - `jm-agent-shell-hq-label-capture-stderr', installed by emacs.el as advice
;;   on `agent-shell-hq-label', sends the labelling command's standard error
;;   to the buffer " *agent-shell-hq-label stderr*", so warnings it prints do
;;   not end up in the generated session title.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-shell)
(require 'agent-shell-hq-toggle)

(declare-function agent-shell-attention-unread-p "agent-shell-attention" (buffer))

;;;; Customization

(defgroup jm-agent-shell-hq nil
  "Extensions to the agent-shell-hq sidebar."
  :group 'agent-shell-hq-peek
  :prefix "jm-agent-shell-hq-")

(defcustom jm-agent-shell-hq-context-colours
  '((0   . (:foreground "#5fd787"))
    (20  . (:foreground "#87b97d"))
    (40  . (:foreground "#af9b73"))
    (55  . (:foreground "#d77d69"))
    (70  . (:foreground "#ff5f5f"))
    (85  . (:foreground "#ff5f87" :weight bold))
    (100 . (:foreground "#ff5f87" :weight bold)))
  "Faces for the context used by a session, by percentage used.
Each element is (PERCENT . FACE), where FACE is a face name or a list of
face attributes.  A percentage uses the FACE of the element with the
largest PERCENT at or below it, or of the element with the smallest
PERCENT if there is none.  The default goes from green to red in even
steps up to 70%, then bold pink from 85%."
  :type '(alist :key-type number
                :value-type (choice face (plist :tag "Face attributes"))))

(defvar jm-agent-shell-hq-heading-functions nil
  "Functions called with no arguments after each render of the sidebar.
Each non-nil string returned is appended to the heading line after two
spaces, in list order.")

;;;; State

(defvar jm-agent-shell-hq-mode)

(defvar jm-agent-shell-hq--saved-window-configuration nil
  "Window configuration recorded when the sidebar was opened.")

(defvar jm-agent-shell-hq--subscriptions (make-hash-table :test #'eq :weakness 'key)
  "Shell buffer to the token of this file's subscription to its events.")

(defvar jm-agent-shell-hq--turns (make-hash-table :test #'eq :weakness 'key)
  "Shell buffer to the number of turns it has completed.")

(defvar jm-agent-shell-hq--turn-start (make-hash-table :test #'eq :weakness 'key)
  "Shell buffer to the time its running turn's prompt was submitted.")

(defvar jm-agent-shell-hq--group-order nil
  "Project roots in the order the user arranged them with u and d.")

(defvar jm-agent-shell-hq--session-order nil
  "Alist of project root to its sessions in the order the user arranged them.")

(defvar jm-agent-shell-hq--unread nil
  "Unread sessions at the last render.")

(defvar jm-agent-shell-hq--timer nil
  "Timer that re-renders the sidebar every 60 seconds.")

(defconst jm-agent-shell-hq--label-stderr-buffer " *agent-shell-hq-label stderr*"
  "Buffer that receives the labelling command's standard error.")

(defconst jm-agent-shell-hq--keys
  '(("1" . jm-agent-shell-hq-preview-number)
    ("2" . jm-agent-shell-hq-preview-number)
    ("3" . jm-agent-shell-hq-preview-number)
    ("4" . jm-agent-shell-hq-preview-number)
    ("5" . jm-agent-shell-hq-preview-number)
    ("6" . jm-agent-shell-hq-preview-number)
    ("7" . jm-agent-shell-hq-preview-number)
    ("8" . jm-agent-shell-hq-preview-number)
    ("9" . jm-agent-shell-hq-preview-number)
    ("M-1" . jm-agent-shell-hq-open-number)
    ("M-2" . jm-agent-shell-hq-open-number)
    ("M-3" . jm-agent-shell-hq-open-number)
    ("M-4" . jm-agent-shell-hq-open-number)
    ("M-5" . jm-agent-shell-hq-open-number)
    ("M-6" . jm-agent-shell-hq-open-number)
    ("M-7" . jm-agent-shell-hq-open-number)
    ("M-8" . jm-agent-shell-hq-open-number)
    ("M-9" . jm-agent-shell-hq-open-number)
    ("f" . jm-agent-shell-hq-focus-attention)
    ("u" . jm-agent-shell-hq-move-up)
    ("d" . jm-agent-shell-hq-move-down))
  "Keys this mode adds to `agent-shell-hq-toggle-map'.")

(defconst jm-agent-shell-hq--advice
  '((agent-shell-hq-toggle :override jm-agent-shell-hq--toggle)
    (agent-shell-hq-toggle--render :override jm-agent-shell-hq--render)
    (agent-shell-hq-toggle--preview-current :before jm-agent-shell-hq--ensure-main-window)
    (agent-shell-hq-toggle-select :before jm-agent-shell-hq--ensure-main-window)
    (agent-shell-hq-toggle-new-shell :before jm-agent-shell-hq--ensure-main-window)
    (agent-shell-hq-toggle-fork-current :before jm-agent-shell-hq--ensure-main-window))
  "(FUNCTION HOW ADVICE) for each piece of advice this mode installs.")

;;;; Formatting

(defun jm-agent-shell-hq--compact (n)
  "Return N in compact form, e.g. \"376k\" or \"1m\"."
  (cond ((>= n 1000000000) (format "%.0fb" (/ n 1e9)))
        ((>= n 1000000) (format "%.0fm" (/ n 1e6)))
        ((>= n 1000) (format "%.0fk" (/ n 1e3)))
        (t (format "%d" n))))

(defun jm-agent-shell-hq--duration (seconds)
  "Return SECONDS as whole units of the largest that fits, e.g. \"12m\"."
  (let ((s (max 0 (floor seconds))))
    (cond ((< s 60) (format "%ds" s))
          ((< s 3600) (format "%dm" (/ s 60)))
          ((< s 86400) (format "%dh" (/ s 3600)))
          (t (format "%dd" (/ s 86400))))))

(defun jm-agent-shell-hq--since (time)
  "Return the time since TIME, or nil if TIME is nil."
  (when time
    (jm-agent-shell-hq--duration (float-time (time-subtract nil time)))))

(defun jm-agent-shell-hq-context-face (percent)
  "Return the face from `jm-agent-shell-hq-context-colours' for PERCENT."
  (let ((colours (sort (copy-sequence jm-agent-shell-hq-context-colours)
                       (lambda (a b) (> (car a) (car b))))))
    (cdr (or (seq-find (lambda (c) (>= percent (car c))) colours)
             (car (last colours))))))

(defun jm-agent-shell-hq--model-name (name)
  "Return model NAME without any parenthesised suffix."
  (when name
    (string-trim-right (replace-regexp-in-string "([^()]*)\\s-*\\'" "" name))))

;;;; Session status

(defun jm-agent-shell-hq--unread-p (buffer)
  "Return non-nil when BUFFER's session has an unread reply."
  (and (fboundp 'agent-shell-attention-unread-p)
       (agent-shell-attention-unread-p buffer)))

(defun jm-agent-shell-hq--unread-sessions ()
  "Return the sessions with unread replies."
  (seq-filter #'jm-agent-shell-hq--unread-p (agent-shell-buffers)))

(defun jm-agent-shell-hq--needs-attention-p (buffer)
  "Return non-nil when BUFFER has an unread reply or awaits a permission answer."
  (or (jm-agent-shell-hq--unread-p buffer)
      (eq (agent-shell-hq-peek--buffer-state buffer) 'blocked)))

(defun jm-agent-shell-hq--status-line (buffer)
  "Return the status line for session BUFFER, without indentation."
  (with-current-buffer buffer
    (let* ((state agent-shell--state)
           (usage (map-elt state :usage))
           (used (or (map-elt usage :context-used) 0))
           (size (or (map-elt usage :context-size) 0))
           (busy (eq (agent-shell-hq-peek--buffer-state buffer) 'busy))
           (start (gethash buffer jm-agent-shell-hq--turn-start))
           (fields
            (list
             (when (> size 0)
               (propertize (format "%s/%s" (jm-agent-shell-hq--compact used)
                                   (jm-agent-shell-hq--compact size))
                           'face (jm-agent-shell-hq-context-face
                                  (/ (* 100.0 used) size))))
             (let ((turns (gethash buffer jm-agent-shell-hq--turns 0)))
               (format "%d turn%s" turns (if (= turns 1) "" "s")))
             (if busy
                 (concat "▶" (when start (concat " " (jm-agent-shell-hq--since start))))
               (jm-agent-shell-hq--since
                (agent-shell-last-activity-time :shell-buffer buffer)))
             (jm-agent-shell-hq--model-name
              (ignore-errors (agent-shell-get-model-name state)))
             (ignore-errors (agent-shell-get-mode-name state)))))
      (mapconcat (lambda (f)
                   ;; Keep a field's own face, e.g. the context colour.
                   (if (get-text-property 0 'face f) f (propertize f 'face 'shadow)))
                 (delq nil (mapcar (lambda (f) (and (stringp f) (not (string-empty-p f)) f))
                                   fields))
                 (propertize " · " 'face 'shadow)))))

;;;; Ordering

(defun jm-agent-shell-hq--apply-order (items order key)
  "Return ITEMS with those whose KEY is in ORDER first, in ORDER's order."
  (let ((moved (delq nil (mapcar (lambda (o)
                                   (seq-find (lambda (it) (equal (funcall key it) o)) items))
                                 order))))
    (append moved (seq-remove (lambda (it) (memq it moved)) items))))

(defun jm-agent-shell-hq--groups ()
  "Return the package's session groups in the user's order.
Each is (ROOT PROJECT-NAME BUFFERS), as `agent-shell-hq-peek--grouped-buffers'."
  (mapcar (lambda (g)
            (list (car g) (cadr g)
                  (jm-agent-shell-hq--apply-order
                   (caddr g)
                   (alist-get (car g) jm-agent-shell-hq--session-order nil nil #'equal)
                   #'identity)))
          (jm-agent-shell-hq--apply-order (agent-shell-hq-peek--grouped-buffers)
                                          jm-agent-shell-hq--group-order #'car)))

(defun jm-agent-shell-hq--swap (list i j)
  "Return a copy of LIST with the elements at I and J swapped."
  (let ((v (vconcat list)))
    (cl-rotatef (aref v i) (aref v j))
    (append v nil)))

;;;; Rendering

(defun jm-agent-shell-hq--legend ()
  "Return the key legend as (KEY-STRING . DESCRIPTION) pairs."
  (let ((hints (append (list (car agent-shell-hq-toggle--hints)
                             '(jm-agent-shell-hq-focus-attention . "focus")
                             '((jm-agent-shell-hq-move-up jm-agent-shell-hq-move-down) . "move"))
                       (cdr agent-shell-hq-toggle--hints))))
    (mapcar (lambda (h) (cons (agent-shell-hq-toggle--format-hint-key (car h)) (cdr h)))
            hints)))

(defun jm-agent-shell-hq--insert-legend ()
  "Insert the key legend in two columns, flush with the window's bottom."
  (let* ((items (mapcar (lambda (h)
                          (concat " " (propertize (car h) 'face 'agent-shell-hq-toggle-hint-key)
                                  " " (propertize (cdr h) 'face 'agent-shell-hq-toggle-hint-desc)))
                        (jm-agent-shell-hq--legend)))
         (rows (/ (1+ (length items)) 2))
         (left (seq-take items rows))
         (right (seq-drop items rows))
         (width (+ 2 (apply #'max 0 (mapcar #'string-width left))))
         (win (get-buffer-window (current-buffer) t))
         (used (line-number-at-pos (point))))
    (when win
      (insert (make-string (max 0 (- (window-body-height win) used rows)) ?\n)))
    (dotimes (i rows)
      (let ((l (nth i left)) (r (nth i right)))
        (insert l)
        (when r
          (insert (make-string (- width (string-width l)) ?\s) r))
        (insert "\n")))))

(defun jm-agent-shell-hq--render ()
  "Render the sidebar buffer and rebuild its entries.
Replaces `agent-shell-hq-toggle--render' while `jm-agent-shell-hq-mode' is on."
  (let ((groups (jm-agent-shell-hq--groups))
        (number 0)
        (entries nil))
    (with-current-buffer (get-buffer-create agent-shell-hq-toggle--sidebar-name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize " Agent Shell HQ"
                            'face '(:inherit font-lock-function-name-face :weight bold))
                "\n\n")
        (pcase-dolist (`(,root ,pname ,bufs) groups)
          (let ((collapsed (member root agent-shell-hq-toggle--collapsed)))
            (push (list :type 'project :root root) entries)
            (insert (propertize (concat " " (if collapsed "▸ " "▾ ") pname "\n")
                                'face 'agent-shell-hq-toggle-project
                                'agent-shell-hq-toggle-root root))
            (unless collapsed
              (dolist (buf bufs)
                (cl-incf number)
                (push (list :type 'buffer :buffer buf :root root) entries)
                (insert (propertize
                         (concat (if (<= number 9)
                                     (propertize (format "  %d " number) 'face 'shadow)
                                   "    ")
                                 (agent-shell-hq--icon (agent-shell-hq-peek--buffer-state buf))
                                 " " (buffer-name buf)
                                 (when (jm-agent-shell-hq--unread-p buf)
                                   (propertize " ●" 'face 'warning))
                                 "\n")
                         'agent-shell-hq-toggle-buffer buf)
                        "      " (jm-agent-shell-hq--status-line buf) "\n")))
            (insert "\n")))
        (jm-agent-shell-hq--insert-legend)
        (setq agent-shell-hq-toggle--entries (nreverse entries))
        (let ((extras (delq nil (mapcar #'funcall jm-agent-shell-hq-heading-functions))))
          (when extras
            (goto-char (point-min))
            (end-of-line)
            (insert (mapconcat (lambda (s) (concat "  " s)) extras ""))))
        (setq buffer-read-only t)
        (setq-local cursor-type nil))
      (use-local-map agent-shell-hq-toggle-map)
      (add-hook 'window-size-change-functions #'jm-agent-shell-hq--on-resize nil t))
    (setq agent-shell-hq-toggle--state-snapshot (agent-shell-hq-toggle--capture-states)
          jm-agent-shell-hq--unread (jm-agent-shell-hq--unread-sessions))))

(defun jm-agent-shell-hq-refresh ()
  "Re-render the sidebar, if visible, keeping its selection and the preview."
  (when (and jm-agent-shell-hq-mode
             (get-buffer-window agent-shell-hq-toggle--sidebar-name 'visible))
    (let ((entry (nth agent-shell-hq-toggle--current-idx agent-shell-hq-toggle--entries)))
      (agent-shell-hq-toggle--render)
      (agent-shell-hq-toggle--populate-perspective)
      (jm-agent-shell-hq--select-entry entry)
      (agent-shell-hq-toggle--highlight agent-shell-hq-toggle--current-idx))))

(defun jm-agent-shell-hq--select-entry (entry)
  "Set the selection to the rendered entry matching ENTRY, a previous entry."
  (if (eq (plist-get entry :type) 'project)
      (setq agent-shell-hq-toggle--current-idx
            (or (cl-position-if (lambda (e) (and (eq (plist-get e :type) 'project)
                                                 (equal (plist-get e :root)
                                                        (plist-get entry :root))))
                                agent-shell-hq-toggle--entries)
                0))
    (agent-shell-hq-toggle--restore-idx (plist-get entry :buffer))))

(defun jm-agent-shell-hq--on-resize (_frame)
  "Re-render the sidebar so the key legend stays at the window's bottom."
  (jm-agent-shell-hq-refresh))

;;;; Opening, closing and the main window

(defun jm-agent-shell-hq--sidebar-window ()
  "Return the sidebar's window on the selected frame, or nil."
  (get-buffer-window agent-shell-hq-toggle--sidebar-name))

(defun jm-agent-shell-hq--toggle ()
  "Open or close the agent-shell HQ sidebar on the selected frame.
Replaces `agent-shell-hq-toggle' while `jm-agent-shell-hq-mode' is on."
  (interactive)
  (if (jm-agent-shell-hq--sidebar-window)
      (jm-agent-shell-hq--close)
    (when (timerp agent-shell-hq-toggle--refresh-timer)
      (cancel-timer agent-shell-hq-toggle--refresh-timer))
    (setq jm-agent-shell-hq--saved-window-configuration (current-window-configuration))
    (agent-shell-hq-toggle--setup (current-buffer))
    (when-let* ((win (jm-agent-shell-hq--sidebar-window)))
      (window-preserve-size win t t))))

(defun jm-agent-shell-hq--close ()
  "Close the sidebar and restore the window configuration it replaced."
  (let ((config jm-agent-shell-hq--saved-window-configuration))
    (setq jm-agent-shell-hq--saved-window-configuration nil)
    (agent-shell-hq-toggle--teardown)
    (when (window-configuration-p config)
      (set-window-configuration config))))

(defun jm-agent-shell-hq--ensure-main-window (&rest _)
  "Make the main window a live window next to the sidebar.
When the main window has been deleted, use the most recently used other
window on the sidebar's frame."
  (unless (window-live-p agent-shell-hq-toggle--main-window)
    (when-let* ((sidebar (get-buffer-window agent-shell-hq-toggle--sidebar-name t))
                (others (seq-remove (lambda (w) (window-parameter w 'window-side))
                                    (window-list (window-frame sidebar) 'nomini))))
      (setq agent-shell-hq-toggle--main-window
            (car (sort others (lambda (a b) (> (window-use-time a)
                                               (window-use-time b)))))))))

;;;; Commands

(defun jm-agent-shell-hq--select-index (idx)
  "Select and preview entry IDX of the sidebar."
  (setq agent-shell-hq-toggle--current-idx idx)
  (agent-shell-hq-toggle--highlight idx)
  (agent-shell-hq-toggle--preview-current))

(defun jm-agent-shell-hq--number-index (n)
  "Return the entry index of session row N, counting from 1, or nil."
  (let ((count 0))
    (cl-position-if (lambda (e) (and (eq (plist-get e :type) 'buffer)
                                     (= (cl-incf count) n)))
                    agent-shell-hq-toggle--entries)))

(defun jm-agent-shell-hq--event-number ()
  "Return the digit of the key that invoked the current command."
  (- (event-basic-type last-command-event) ?0))

(defun jm-agent-shell-hq-preview-number ()
  "Select and preview the session row numbered by the digit typed."
  (interactive)
  (if-let* ((idx (jm-agent-shell-hq--number-index (jm-agent-shell-hq--event-number))))
      (jm-agent-shell-hq--select-index idx)
    (user-error "No session row %d" (jm-agent-shell-hq--event-number))))

(defun jm-agent-shell-hq-open-number ()
  "Open the session row numbered by the digit typed, as RET does."
  (interactive)
  (jm-agent-shell-hq-preview-number)
  (agent-shell-hq-toggle-select))

(defun jm-agent-shell-hq-focus-attention ()
  "Preview the next session row below the selection that needs attention.
Wraps from the last row to the first."
  (interactive)
  (let* ((entries agent-shell-hq-toggle--entries)
         (len (length entries))
         (idx (cl-loop for i from 1 to len
                       for j = (mod (+ agent-shell-hq-toggle--current-idx i) len)
                       for e = (nth j entries)
                       when (and (eq (plist-get e :type) 'buffer)
                                 (jm-agent-shell-hq--needs-attention-p (plist-get e :buffer)))
                       return j)))
    (if idx
        (jm-agent-shell-hq--select-index idx)
      (message "No session needs attention"))))

(defun jm-agent-shell-hq--move (step)
  "Move the selected session, or its group, by STEP rows."
  (when-let* ((entry (nth agent-shell-hq-toggle--current-idx agent-shell-hq-toggle--entries)))
    (let* ((groups (jm-agent-shell-hq--groups))
           (roots (mapcar #'car groups))
           (root (plist-get entry :root))
           (buf (plist-get entry :buffer))
           (bufs (caddr (assoc root groups)))
           (i (and buf (seq-position bufs buf)))
           (j (and i (+ i step))))
      (if (and j (<= 0 j) (< j (length bufs)))
          (setf (alist-get root jm-agent-shell-hq--session-order nil nil #'equal)
                (jm-agent-shell-hq--swap bufs i j))
        (let* ((g (seq-position roots root))
               (h (and g (+ g step))))
          (unless (and h (<= 0 h) (< h (length roots)))
            (user-error "Can't move further"))
          (setq jm-agent-shell-hq--group-order (jm-agent-shell-hq--swap roots g h))))
      (agent-shell-hq-toggle--render)
      (jm-agent-shell-hq--select-entry entry)
      (agent-shell-hq-toggle--highlight agent-shell-hq-toggle--current-idx))))

(defun jm-agent-shell-hq-move-up ()
  "Move the selected session up in its group, or its group up at the edge."
  (interactive)
  (jm-agent-shell-hq--move -1))

(defun jm-agent-shell-hq-move-down ()
  "Move the selected session down in its group, or its group down at the edge."
  (interactive)
  (jm-agent-shell-hq--move 1))

;;;; Session events

(defun jm-agent-shell-hq--refresh-soon ()
  "Re-render the sidebar once the current event has been handled.
Other subscribers, such as agent-shell-attention, update first."
  (run-at-time 0 nil #'jm-agent-shell-hq-refresh))

(defun jm-agent-shell-hq--on-event (buffer event)
  "Record turns of session BUFFER from agent-shell EVENT."
  (pcase (map-elt event :event)
    ('input-submitted
     (puthash buffer (current-time) jm-agent-shell-hq--turn-start)
     (jm-agent-shell-hq--refresh-soon))
    ('turn-complete
     (remhash buffer jm-agent-shell-hq--turn-start)
     (puthash buffer (1+ (gethash buffer jm-agent-shell-hq--turns 0)) jm-agent-shell-hq--turns)
     (jm-agent-shell-hq--refresh-soon))))

(defun jm-agent-shell-hq--subscribe (&optional buffer)
  "Subscribe to the events of shell BUFFER, by default the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (when (and (buffer-live-p buffer)
               (with-current-buffer buffer (derived-mode-p 'agent-shell-mode))
               (not (gethash buffer jm-agent-shell-hq--subscriptions)))
      (puthash buffer
               (with-current-buffer buffer
                 (agent-shell-subscribe-to
                  :shell-buffer buffer
                  :on-event (lambda (event)
                              (when (buffer-live-p buffer)
                                (jm-agent-shell-hq--on-event buffer event)))))
               jm-agent-shell-hq--subscriptions))))

(defun jm-agent-shell-hq--unsubscribe-all ()
  "Remove this file's subscriptions to session events."
  (maphash (lambda (buffer token)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (ignore-errors (agent-shell-unsubscribe :subscription token)))))
           jm-agent-shell-hq--subscriptions)
  (clrhash jm-agent-shell-hq--subscriptions))

(defun jm-agent-shell-hq--on-window-buffer-change (_frame)
  "Re-render the sidebar when the set of unread sessions has changed."
  (when (and (get-buffer-window agent-shell-hq-toggle--sidebar-name 'visible)
             (not (equal (jm-agent-shell-hq--unread-sessions) jm-agent-shell-hq--unread)))
    (jm-agent-shell-hq-refresh)))

;;;; Label fix

;;;###autoload
(defun jm-agent-shell-hq-label-capture-stderr (orig &rest args)
  "Call ORIG with ARGS, sending its subprocesses' stderr to a separate buffer.
Advice for `agent-shell-hq-label', whose command's warnings on stderr
otherwise end up in the generated session title."
  (let ((make-process (symbol-function 'make-process)))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (apply make-process
                        (if (plist-member plist :stderr)
                            plist
                          (append plist
                                  (list :stderr (get-buffer-create
                                                 jm-agent-shell-hq--label-stderr-buffer))))))))
      (apply orig args))))

;;;; Mode

;;;###autoload
(define-minor-mode jm-agent-shell-hq-mode
  "Extend the agent-shell-hq sidebar; see the commentary of jm-agent-shell-hq.el."
  :global t
  :group 'jm-agent-shell-hq
  (let ((open (jm-agent-shell-hq--sidebar-window)))
    ;; The sidebar was opened by the other implementation: close it with that.
    (when open
      (if jm-agent-shell-hq-mode
          (agent-shell-hq-toggle--teardown)
        (jm-agent-shell-hq--close)))
    (if jm-agent-shell-hq-mode
        (progn
          (pcase-dolist (`(,fn ,how ,advice) jm-agent-shell-hq--advice)
            (advice-add fn how advice))
          (pcase-dolist (`(,key . ,cmd) jm-agent-shell-hq--keys)
            (keymap-set agent-shell-hq-toggle-map key cmd))
          (add-hook 'agent-shell-mode-hook #'jm-agent-shell-hq--subscribe)
          (add-hook 'window-buffer-change-functions
                    #'jm-agent-shell-hq--on-window-buffer-change)
          (mapc #'jm-agent-shell-hq--subscribe (agent-shell-buffers))
          (setq jm-agent-shell-hq--timer
                (run-at-time 60 60 #'jm-agent-shell-hq-refresh)))
      (pcase-dolist (`(,fn ,_how ,advice) jm-agent-shell-hq--advice)
        (advice-remove fn advice))
      (pcase-dolist (`(,key . ,_cmd) jm-agent-shell-hq--keys)
        (keymap-unset agent-shell-hq-toggle-map key t))
      (remove-hook 'agent-shell-mode-hook #'jm-agent-shell-hq--subscribe)
      (remove-hook 'window-buffer-change-functions
                   #'jm-agent-shell-hq--on-window-buffer-change)
      (jm-agent-shell-hq--unsubscribe-all)
      (when (timerp jm-agent-shell-hq--timer)
        (cancel-timer jm-agent-shell-hq--timer))
      (setq jm-agent-shell-hq--timer nil))))

(provide 'jm-agent-shell-hq)
;;; jm-agent-shell-hq.el ends here
