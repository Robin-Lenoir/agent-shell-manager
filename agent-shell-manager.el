;;; agent-shell-manager.el --- Buffer manager for agent-shell -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Jethro Kuan

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:
;;
;; Provides a buffer manager with tabulated list view of all open agent-shell buffers,
;; showing buffer name, session status, and other details.  Supports ibuffer-style
;; marking for bulk operations.
;;
;; Features:
;; - View all agent-shell buffers in a tabulated list
;; - See real-time status (ready, working, waiting, initializing, killed)
;; - Mark buffers for bulk operations (kill, restart, set mode/model)
;; - Flag buffers for deletion with d/x workflow
;; - Predicate marks: mark by status (* k = killed, * w = working, etc.)
;; - Auto-refresh every 2 seconds
;; - Killed processes are displayed at the bottom in red
;;
;; Usage:
;;   M-x agent-shell-manager-toggle
;;
;; Key bindings in the manager buffer:
;;
;;   Marking:
;;   m     - Mark buffer at point and advance
;;   u     - Unmark buffer at point and advance
;;   U     - Unmark all
;;   t     - Toggle all marks
;;   * k   - Mark all killed buffers
;;   * w   - Mark all working buffers
;;   * r   - Mark all ready buffers
;;
;;   Flag & execute:
;;   d     - Flag buffer for deletion
;;   x     - Execute: kill flagged processes
;;
;;   Operations (act on marked, or at point if none marked):
;;   k     - Kill agent-shell process(es)
;;   D     - Delete buffer(s) (killed ones only)
;;   r     - Restart agent-shell(s)
;;   s     - Set session mode
;;   S     - Set session model
;;   C-c C-c - Interrupt agent
;;
;;   Permissions (act on marked, or at point if none marked):
;;   y     - Approve (allow once)
;;   !     - Approve always (allow always)
;;   n     - Reject (reject once)
;;
;;   Other:
;;   RET   - Switch to agent-shell buffer
;;   g     - Refresh buffer list
;;   c     - Create new agent-shell
;;   v     - View traffic logs
;;   l     - Toggle logging
;;   q     - Quit manager window

;;; Code:

(require 'agent-shell)
(require 'tabulated-list)

(defgroup agent-shell-manager nil
  "Buffer manager for `agent-shell'."
  :group 'agent-shell)

(defcustom agent-shell-manager-side 'bottom
  "Side of the frame to display the `agent-shell' manager.
Can be `left', `right', `top', `bottom', or nil.  When nil, buffer display
is controlled by the user's `display-buffer-alist'."
  :type '(choice (const :tag "Left" left)
          (const :tag "Right" right)
          (const :tag "Top" top)
          (const :tag "Bottom" bottom)
          (const :tag "User-controlled" nil))
  :group 'agent-shell-manager)

(defcustom agent-shell-manager-transient nil
  "When non-nil, automatically hide the manager window after actions.
This includes switching to a shell buffer with RET.  When enabled,
the manager window can also be closed by `delete-other-windows' (C-x 1)."
  :type 'boolean
  :group 'agent-shell-manager)

;;; Permission tracking
;;
;; Intercepts `agent-shell-permission-responder-function' to stash
;; permission options and respond callbacks.  The original function (if
;; any) is preserved and called afterwards.

(defvar agent-shell-manager--permission-cache (make-hash-table :test 'equal)
  "Maps (buffer . request-id) to permission data.
Each value is a plist (:options OPTIONS :respond RESPOND-FN).")

(defun agent-shell-manager--stash-permission (permission)
  "Stash PERMISSION data for later use from the manager.
Returns nil so the normal permission UI still renders."
  (when-let* ((tool-call (map-elt permission :tool-call))
              (request-id (map-elt tool-call :permission-request-id))
              (options (map-elt permission :options))
              (respond (map-elt permission :respond)))
    (puthash (cons (current-buffer) request-id)
             (list :options options :respond respond)
             agent-shell-manager--permission-cache))
  nil)

(defun agent-shell-manager--install-permission-hook ()
  "Install permission stashing hook, preserving any existing responder."
  (let ((orig agent-shell-permission-responder-function))
    (setq agent-shell-permission-responder-function
          (lambda (permission)
            ;; Always stash for manager access
            (agent-shell-manager--stash-permission permission)
            ;; Chain to original if set
            (when (functionp orig)
              (funcall orig permission))))))

(defun agent-shell-manager--pending-permissions (buffer)
  "Return list of (request-id . tool-call-data) for pending permissions in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (boundp 'agent-shell--state)
                 (map-elt agent-shell--state :tool-calls))
        (let (result)
          (map-do
           (lambda (_tc-id tc-data)
             (when (map-elt tc-data :permission-request-id)
               (push (cons (map-elt tc-data :permission-request-id) tc-data) result)))
           (map-elt agent-shell--state :tool-calls))
          result)))))

(defun agent-shell-manager--respond-permissions (buffers kind)
  "Respond to all pending permissions in BUFFERS with option of KIND.
KIND is one of \"allow_once\", \"allow_always\", or \"reject_once\"."
  (let ((responded 0)
        (skipped 0))
    (dolist (buf buffers)
      (dolist (perm (agent-shell-manager--pending-permissions buf))
        (let* ((request-id (car perm))
               (key (cons buf request-id))
               (cached (gethash key agent-shell-manager--permission-cache)))
          (if cached
              (let* ((options (plist-get cached :options))
                     (respond (plist-get cached :respond))
                     (option (seq-find (lambda (o) (equal (map-elt o :kind) kind))
                                       options)))
                (if option
                    (progn
                      (funcall respond (map-elt option :option-id))
                      (remhash key agent-shell-manager--permission-cache)
                      (cl-incf responded))
                  (cl-incf skipped)))
            (cl-incf skipped)))))
    (agent-shell-manager-refresh)
    (cons responded skipped)))

(defun agent-shell-manager-approve ()
  "Approve (allow once) pending permissions for marked buffers or buffer at point."
  (interactive)
  (let* ((buffers (agent-shell-manager--marked-or-at-point))
         (result (agent-shell-manager--respond-permissions buffers "allow_once"))
         (responded (car result))
         (skipped (cdr result)))
    (if (= responded 0)
        (message "No pending permissions to approve%s"
                 (if (> skipped 0) (format " (%d without cached data)" skipped) ""))
      (message "Approved %d permission%s%s"
               responded (if (= responded 1) "" "s")
               (if (> skipped 0) (format ", %d skipped" skipped) "")))))

(defun agent-shell-manager-approve-always ()
  "Approve always (allow always) pending permissions for marked buffers or buffer at point."
  (interactive)
  (let* ((buffers (agent-shell-manager--marked-or-at-point))
         (result (agent-shell-manager--respond-permissions buffers "allow_always"))
         (responded (car result))
         (skipped (cdr result)))
    (if (= responded 0)
        (message "No pending permissions to approve%s"
                 (if (> skipped 0) (format " (%d without cached data)" skipped) ""))
      (message "Approved always %d permission%s%s"
               responded (if (= responded 1) "" "s")
               (if (> skipped 0) (format ", %d skipped" skipped) "")))))

(defun agent-shell-manager-reject ()
  "Reject pending permissions for marked buffers or buffer at point."
  (interactive)
  (let* ((buffers (agent-shell-manager--marked-or-at-point))
         (result (agent-shell-manager--respond-permissions buffers "reject_once"))
         (responded (car result))
         (skipped (cdr result)))
    (if (= responded 0)
        (message "No pending permissions to reject%s"
                 (if (> skipped 0) (format " (%d without cached data)" skipped) ""))
      (message "Rejected %d permission%s%s"
               responded (if (= responded 1) "" "s")
               (if (> skipped 0) (format ", %d skipped" skipped) "")))))

;;; Mark tracking

(defvar-local agent-shell-manager--marks nil
  "Hash table mapping buffer objects to mark characters.
A mark of ?> means \"marked\" (ibuffer `m').
A mark of ?D means \"flagged for deletion\" (ibuffer `d').")

(defun agent-shell-manager--ensure-marks ()
  "Ensure the marks hash table exists."
  (unless agent-shell-manager--marks
    (setq agent-shell-manager--marks (make-hash-table :test 'eq))))

(defun agent-shell-manager--get-mark (buffer)
  "Return the mark character for BUFFER, or ?\\s (space) if unmarked."
  (agent-shell-manager--ensure-marks)
  (gethash buffer agent-shell-manager--marks ?\s))

(defun agent-shell-manager--set-mark (buffer mark)
  "Set MARK character for BUFFER.  Use ?\\s to unmark."
  (agent-shell-manager--ensure-marks)
  (if (= mark ?\s)
      (remhash buffer agent-shell-manager--marks)
    (puthash buffer mark agent-shell-manager--marks)))

(defun agent-shell-manager--marked-buffers (&optional mark-char)
  "Return list of buffers with MARK-CHAR (default ?>).
If MARK-CHAR is t, return all marked buffers regardless of mark type."
  (agent-shell-manager--ensure-marks)
  (let (result)
    (maphash (lambda (buf mark)
               (when (and (buffer-live-p buf)
                          (if (eq mark-char t)
                              t
                            (= mark (or mark-char ?>))))
                 (push buf result)))
             agent-shell-manager--marks)
    (nreverse result)))

(defun agent-shell-manager--marked-or-at-point ()
  "Return marked buffers (with `>' mark), or a list of the buffer at point."
  (or (agent-shell-manager--marked-buffers ?>)
      (when-let* ((buf (tabulated-list-get-id)))
        (if (buffer-live-p buf)
            (list buf)
          (user-error "Buffer no longer exists")))))

(defun agent-shell-manager--clean-marks ()
  "Remove marks for dead buffers."
  (agent-shell-manager--ensure-marks)
  (let (dead)
    (maphash (lambda (buf _mark)
               (unless (buffer-live-p buf)
                 (push buf dead)))
             agent-shell-manager--marks)
    (dolist (buf dead)
      (remhash buf agent-shell-manager--marks))))

;;; Mark column display

(defun agent-shell-manager--mark-string (buffer)
  "Return the mark indicator string for BUFFER."
  (let ((mark (agent-shell-manager--get-mark buffer)))
    (cond
     ((= mark ?>) (propertize ">" 'face 'font-lock-keyword-face))
     ((= mark ?D) (propertize "D" 'face 'error))
     (t " "))))

;;; Interactive mark commands

(defun agent-shell-manager-mark ()
  "Mark the buffer at point and advance to next line."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (agent-shell-manager--set-mark buffer ?>)
    (agent-shell-manager-refresh)
    (forward-line 1)))

(defun agent-shell-manager-unmark ()
  "Unmark the buffer at point and advance to next line."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (agent-shell-manager--set-mark buffer ?\s)
    (agent-shell-manager-refresh)
    (forward-line 1)))

(defun agent-shell-manager-unmark-all ()
  "Unmark all buffers."
  (interactive)
  (agent-shell-manager--ensure-marks)
  (clrhash agent-shell-manager--marks)
  (agent-shell-manager-refresh)
  (message "All marks removed"))

(defun agent-shell-manager-toggle-marks ()
  "Toggle marks on all buffers.
Unmarked buffers become marked, marked buffers become unmarked.
Deletion flags are not affected."
  (interactive)
  (agent-shell-manager--ensure-marks)
  (let* ((buffers (agent-shell-buffers))
         (buffers (if (listp buffers) buffers (list buffers)))
         (buffers (seq-filter #'buffer-live-p buffers)))
    (dolist (buf buffers)
      (let ((mark (agent-shell-manager--get-mark buf)))
        (cond
         ((= mark ?>) (agent-shell-manager--set-mark buf ?\s))
         ((= mark ?D) nil)  ; leave deletion flags alone
         (t (agent-shell-manager--set-mark buf ?>))))))
  (agent-shell-manager-refresh))

(defun agent-shell-manager-flag-deletion ()
  "Flag the buffer at point for deletion, advance to next line."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (agent-shell-manager--set-mark buffer ?D)
    (agent-shell-manager-refresh)
    (forward-line 1)))

(defun agent-shell-manager-execute ()
  "Execute flagged deletions.
Kill processes and delete buffers flagged with `d'."
  (interactive)
  (let ((flagged (agent-shell-manager--marked-buffers ?D)))
    (if (null flagged)
        (message "No buffers flagged for deletion")
      (when (yes-or-no-p (format "Kill %d flagged agent-shell%s? "
                                 (length flagged)
                                 (if (= (length flagged) 1) "" "s")))
        (dolist (buffer flagged)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (and (boundp 'agent-shell--state)
                         (map-nested-elt agent-shell--state '(:client :process)))
                (let ((proc (map-nested-elt agent-shell--state '(:client :process))))
                  (when (process-live-p proc)
                    (comint-send-eof)))))
            (agent-shell-manager--set-mark buffer ?\s)))
        (message "Killed %d agent-shell%s"
                 (length flagged)
                 (if (= (length flagged) 1) "" "s"))
        (run-with-timer 0.1 nil #'agent-shell-manager-refresh)))))

;;; Predicate marks

(defun agent-shell-manager-mark-by-status (target-status)
  "Mark all buffers whose status matches TARGET-STATUS."
  (let* ((buffers (agent-shell-buffers))
         (buffers (if (listp buffers) buffers (list buffers)))
         (buffers (seq-filter #'buffer-live-p buffers))
         (count 0))
    (dolist (buf buffers)
      (when (string= (agent-shell-manager--get-status buf) target-status)
        (agent-shell-manager--set-mark buf ?>)
        (cl-incf count)))
    (agent-shell-manager-refresh)
    (message "Marked %d %s buffer%s" count target-status
             (if (= count 1) "" "s"))))

(defun agent-shell-manager-mark-killed ()
  "Mark all killed buffers."
  (interactive)
  (agent-shell-manager-mark-by-status "killed"))

(defun agent-shell-manager-mark-working ()
  "Mark all working buffers."
  (interactive)
  (agent-shell-manager-mark-by-status "working"))

(defun agent-shell-manager-mark-ready ()
  "Mark all ready buffers."
  (interactive)
  (agent-shell-manager-mark-by-status "ready"))

(defun agent-shell-manager-mark-waiting ()
  "Mark all buffers waiting on permissions."
  (interactive)
  (agent-shell-manager-mark-by-status "waiting"))

;;; Keymap

(defvar agent-shell-manager-mark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "k") #'agent-shell-manager-mark-killed)
    (define-key map (kbd "w") #'agent-shell-manager-mark-working)
    (define-key map (kbd "r") #'agent-shell-manager-mark-ready)
    (define-key map (kbd "p") #'agent-shell-manager-mark-waiting)
    map)
  "Keymap for predicate mark commands, bound under `*'.")

(defvar agent-shell-manager-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    ;; Marking
    (define-key map (kbd "m") #'agent-shell-manager-mark)
    (define-key map (kbd "u") #'agent-shell-manager-unmark)
    (define-key map (kbd "U") #'agent-shell-manager-unmark-all)
    (define-key map (kbd "t") #'agent-shell-manager-toggle-marks)
    (define-key map (kbd "d") #'agent-shell-manager-flag-deletion)
    (define-key map (kbd "x") #'agent-shell-manager-execute)
    (define-key map (kbd "*") agent-shell-manager-mark-map)
    ;; Operations
    (define-key map (kbd "RET") #'agent-shell-manager-goto)
    (define-key map (kbd "g") #'agent-shell-manager-refresh)
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "k") #'agent-shell-manager-kill)
    (define-key map (kbd "D") #'agent-shell-manager-delete-buffers)
    (define-key map (kbd "c") #'agent-shell-manager-new)
    (define-key map (kbd "r") #'agent-shell-manager-restart)
    (define-key map (kbd "s") #'agent-shell-manager-set-mode)
    (define-key map (kbd "S") #'agent-shell-manager-set-model)
    (define-key map (kbd "C-c C-c") #'agent-shell-manager-interrupt)
    (define-key map (kbd "v") #'agent-shell-manager-view-traffic)
    (define-key map (kbd "l") #'agent-shell-manager-toggle-logging)
    ;; Permission responses
    (define-key map (kbd "y") #'agent-shell-manager-approve)
    (define-key map (kbd "!") #'agent-shell-manager-approve-always)
    (define-key map (kbd "n") #'agent-shell-manager-reject)
    map)
  "Keymap for `agent-shell-manager-mode'.")

;;; Internal state

(defvar-local agent-shell-manager--refresh-timer nil
  "Timer for auto-refreshing the buffer list.")

(defvar agent-shell-manager--global-buffer nil
  "The global manager buffer for `agent-shell' buffer list.")

;;; Major mode

(define-derived-mode agent-shell-manager-mode tabulated-list-mode "Agent-Shell-Buffers"
  "Major mode for listing `agent-shell' buffers.

Supports ibuffer-style marking: use \\[agent-shell-manager-mark] to mark
buffers, then run operations on all marked buffers at once.  If no buffers
are marked, operations act on the buffer at point.

Marking:
\\[agent-shell-manager-mark] - Mark buffer at point
\\[agent-shell-manager-unmark] - Unmark buffer at point
\\[agent-shell-manager-toggle-marks] - Toggle all marks
\\[agent-shell-manager-unmark-all] - Unmark all
\\[agent-shell-manager-flag-deletion] - Flag for deletion
\\[agent-shell-manager-execute] - Execute flagged deletions

Operations (marked or at point):
\\[agent-shell-manager-kill] - Kill process(es)
\\[agent-shell-manager-delete-buffers] - Delete buffer(s)
\\[agent-shell-manager-restart] - Restart
\\[agent-shell-manager-set-mode] - Set session mode
\\[agent-shell-manager-set-model] - Set session model

Permissions (marked or at point):
\\[agent-shell-manager-approve] - Approve pending permissions (allow once)
\\[agent-shell-manager-approve-always] - Approve always (allow always)
\\[agent-shell-manager-reject] - Reject pending permissions

Other:
\\[agent-shell-manager-goto] - Switch to buffer
\\[agent-shell-manager-new] - Create new agent-shell
\\[agent-shell-manager-view-traffic] - View traffic logs
\\[agent-shell-manager-toggle-logging] - Toggle logging
\\[agent-shell-manager-refresh] - Refresh
\\[quit-window] - Quit

\\{agent-shell-manager-mode-map}"
  (setq tabulated-list-format
        [(" " 1 nil)
         ("Buffer" 40 t)
         ("Status" 15 t)
         ("Mode" 15 t)
         ("Model" 21 t)
         ("Pending Permissions" 20 t)
         ("Path" 20 t)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-sort-key (cons "Buffer" nil))
  (tabulated-list-init-header)

  (agent-shell-manager--ensure-marks)
  (agent-shell-manager--install-permission-hook)

  (when agent-shell-manager--refresh-timer
    (cancel-timer agent-shell-manager--refresh-timer))

  ;; Set up auto-refresh timer (refresh every 2 seconds)
  (setq agent-shell-manager--refresh-timer
        (run-with-timer 2 2 #'agent-shell-manager-refresh))

  ;; Cancel timer when buffer is killed
  (add-hook 'kill-buffer-hook
            (lambda ()
              (when agent-shell-manager--refresh-timer
                (cancel-timer agent-shell-manager--refresh-timer)
                (setq agent-shell-manager--refresh-timer nil)))
            nil t))

;;; Status helpers

(defun agent-shell-manager--get-status (buffer)
  "Get the current status of `agent-shell' BUFFER.
Returns one of: waiting, ready, working, killed, or unknown."
  (with-current-buffer buffer
    (if (not (boundp 'agent-shell--state))
        "unknown"
      (let* ((state agent-shell--state)
             (acp-proc (map-nested-elt state '(:client :process)))
             (acp-process-alive (and acp-proc
                                     (processp acp-proc)
                                     (process-live-p acp-proc)
                                     (memq (process-status acp-proc) '(run open listen connect stop))))
             (comint-proc (get-buffer-process (current-buffer)))
             (comint-process-alive (and comint-proc
                                        (processp comint-proc)
                                        (process-live-p comint-proc)
                                        (memq (process-status comint-proc) '(run open listen connect stop))))
             (process-alive (and acp-process-alive comint-process-alive)))
        (cond
         ((or (not comint-proc)
              (and (processp comint-proc)
                   (not comint-process-alive)))
          "killed")
         ((and (map-elt state :client)
               (or (not acp-proc)
                   (and (processp acp-proc)
                        (not acp-process-alive))))
          "killed")
         ((and process-alive
               (map-elt state :tool-calls)
               (> (length (map-elt state :tool-calls)) 0))
          (let ((has-pending-permission
                 (seq-find (lambda (tool-call)
                             (map-elt (cdr tool-call) :permission-request-id))
                           (map-elt state :tool-calls))))
            (if has-pending-permission
                "waiting"
              "working")))
         ((and process-alive
               (fboundp 'shell-maker-busy)
               (shell-maker-busy))
          "working")
         ((and process-alive
               (map-nested-elt state '(:session :id)))
          "ready")
         ((not (map-elt state :initialized))
          "initializing")
         (t "unknown"))))))

(defun agent-shell-manager--get-buffer-name (buffer)
  "Get the buffer name for BUFFER."
  (buffer-name buffer))

(defun agent-shell-manager--get-session-status (buffer)
  "Get session status for BUFFER."
  (with-current-buffer buffer
    (let ((status (agent-shell-manager--get-status buffer)))
      (if (string= status "killed")
          "none"
        (if (and (boundp 'agent-shell--state)
                 (map-nested-elt agent-shell--state '(:session :id)))
            "active"
          "none")))))

(defun agent-shell-manager--get-combined-status (buffer)
  "Get combined status for BUFFER that merges operational and session state.
Returns a user-friendly status string with appropriate face."
  (with-current-buffer buffer
    (let ((status (agent-shell-manager--get-status buffer))
          (session (agent-shell-manager--get-session-status buffer)))
      (cond
       ((string= status "killed")
        (propertize "Killed" 'face 'error))
       ((and (string= status "initializing")
             (string= session "none"))
        (propertize "Starting..." 'face 'font-lock-comment-face))
       ((and (string= status "ready")
             (string= session "none"))
        (propertize "No Session" 'face 'font-lock-comment-face))
       ((and (string= status "ready")
             (string= session "active"))
        (propertize "Ready" 'face 'success))
       ((string= status "working")
        (propertize "Working" 'face 'warning))
       ((string= status "waiting")
        (propertize "Waiting" 'face 'font-lock-keyword-face))
       (t
        (propertize "Unknown" 'face 'font-lock-comment-face))))))

(defun agent-shell-manager--get-session-mode (buffer)
  "Get the current session mode for BUFFER."
  (with-current-buffer buffer
    (if (and (boundp 'agent-shell--state)
             (map-nested-elt agent-shell--state '(:session :mode-id)))
        (or (agent-shell--resolve-session-mode-name
             (map-nested-elt agent-shell--state '(:session :mode-id))
             (map-nested-elt agent-shell--state '(:session :modes)))
            "-")
      "-")))

(defun agent-shell-manager--get-agent-kind (buffer)
  "Get the agent kind for BUFFER by parsing the buffer name."
  (with-current-buffer buffer
    (let ((buffer-name (buffer-name)))
      (if (string-match "^\\(.*?\\) Agent @ " buffer-name)
          (match-string 1 buffer-name)
        "-"))))

(defun agent-shell-manager--get-model-id (buffer)
  "Get the current model ID for BUFFER."
  (with-current-buffer buffer
    (if (and (boundp 'agent-shell--state)
             (map-nested-elt agent-shell--state '(:session :model-id)))
        (let* ((model-id (map-nested-elt agent-shell--state '(:session :model-id)))
               (models (map-nested-elt agent-shell--state '(:session :models)))
               (model-info (seq-find (lambda (model)
                                       (string= (map-elt model :model-id) model-id))
                                     models)))
          (or (and model-info (map-elt model-info :name))
              model-id))
      "-")))

(defun agent-shell-manager--count-pending-permissions (buffer)
  "Count the number of pending permission requests for BUFFER.
Returns a propertized string with yellow/warning face for non-zero counts."
  (with-current-buffer buffer
    (if (and (boundp 'agent-shell--state)
             (map-elt agent-shell--state :tool-calls))
        (let ((count 0))
          (map-do
           (lambda (_tool-call-id tool-call-data)
             (when (and (map-elt tool-call-data :permission-request-id)
                        (let ((status (map-elt tool-call-data :status)))
                          (equal status "pending")))
               (setq count (1+ count))))
           (map-elt agent-shell--state :tool-calls))
          (if (> count 0)
              (propertize (number-to-string count)
                          'face 'warning
                          'font-lock-face 'warning)
            "-"))
      "-")))

(defun agent-shell-manager--status-face (status)
  "Return face for STATUS string."
  (cond
   ((string= status "ready") 'success)
   ((string= status "working") 'warning)
   ((string= status "waiting") 'font-lock-keyword-face)
   ((string= status "initializing") 'font-lock-comment-face)
   ((string= status "killed") 'error)
   (t 'default)))

(defun agent-shell-manager--get-cwd (buffer)
  "Get the current session directory for BUFFER."
  (with-current-buffer buffer
    default-directory))

;;; Entry generation

(defun agent-shell-manager--entries ()
  "Return list of entries for tabulated-list."
  (agent-shell-manager--clean-marks)
  (let* ((buffers (agent-shell-buffers))
         (buffers (if (listp buffers) buffers (list buffers)))
         (buffers (seq-filter #'buffer-live-p buffers))
         (entries (mapcar
                   (lambda (buffer)
                     (let* ((mark (agent-shell-manager--mark-string buffer))
                            (buffer-name (buffer-name buffer))
                            (status (agent-shell-manager--get-combined-status buffer))
                            (mode (agent-shell-manager--get-session-mode buffer))
                            (model (agent-shell-manager--get-model-id buffer))
                            (perms (agent-shell-manager--count-pending-permissions buffer))
                            (path (abbreviate-file-name (agent-shell-manager--get-cwd buffer))))
                       (list buffer
                             (vector
                              mark
                              buffer-name
                              status
                              mode
                              model
                              perms
                              path))))
                   buffers)))
    ;; Sort entries: killed processes go to the bottom
    (sort entries
          (lambda (a b)
            (let ((status-a (aref (cadr a) 2))
                  (status-b (aref (cadr b) 2)))
              (setq status-a (substring-no-properties status-a))
              (setq status-b (substring-no-properties status-b))
              (cond
               ((and (string= status-a "Killed") (string= status-b "Killed")) nil)
               ((and (not (string= status-a "Killed")) (not (string= status-b "Killed"))) nil)
               ((string= status-a "Killed") nil)
               (t t)))))))

;;; Refresh

(defun agent-shell-manager-refresh ()
  "Refresh the buffer list."
  (interactive)
  (when (and agent-shell-manager--global-buffer
             (buffer-live-p agent-shell-manager--global-buffer))
    (with-current-buffer agent-shell-manager--global-buffer
      (setq tabulated-list-entries (agent-shell-manager--entries))
      (tabulated-list-print t))))

(defun agent-shell-manager--hide-window ()
  "Hide the manager window if `agent-shell-manager-transient' is non-nil."
  (when agent-shell-manager-transient
    (when-let* ((buffer agent-shell-manager--global-buffer)
                (window (and (buffer-live-p buffer)
                             (get-buffer-window buffer))))
      (delete-window window))))

;;; Buffer navigation

(defun agent-shell-manager-goto ()
  "Go to the `agent-shell' buffer at point.
If `agent-shell-manager-transient' is non-nil, hide the manager window.
If the buffer is already visible, switch to it.
Otherwise, if another `agent-shell' window is open, reuse it."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (if (buffer-live-p buffer)
        (let ((buffer-window (get-buffer-window buffer t))
              (agent-shell-window nil))
          (cond
           ;; If the buffer is already visible, just switch to it
           (buffer-window
            (select-window buffer-window)
            (select-frame-set-input-focus (window-frame buffer-window)))

           ;; Otherwise, find an existing agent-shell window to reuse
           (t
            (walk-windows
             (lambda (win)
               (when (and (not agent-shell-window)
                          (not (eq win (selected-window)))
                          (with-current-buffer (window-buffer win)
                            (derived-mode-p 'agent-shell-mode)))
                 (setq agent-shell-window win)))
             nil t)

            (if agent-shell-window
                ;; Reuse the existing agent-shell window
                (progn
                  (set-window-buffer agent-shell-window buffer)
                  (select-window agent-shell-window)
                  (select-frame-set-input-focus (window-frame agent-shell-window)))
              ;; No existing agent-shell window, use default behavior
              (agent-shell--display-buffer buffer))))
          (agent-shell-manager--hide-window))
      (user-error "Buffer no longer exists"))))

;;; Process operations (mark-aware)

(defun agent-shell-manager--kill-buffer-process (buffer)
  "Send EOF to the agent-shell process in BUFFER."
  (with-current-buffer buffer
    (when (and (boundp 'agent-shell--state)
               (map-elt agent-shell--state :client)
               (map-nested-elt agent-shell--state '(:client :process)))
      (let ((proc (map-nested-elt agent-shell--state '(:client :process))))
        (when (process-live-p proc)
          (comint-send-eof))))))

(defun agent-shell-manager-kill ()
  "Kill agent-shell process(es).
Acts on marked buffers if any are marked, otherwise on buffer at point."
  (interactive)
  (let ((buffers (agent-shell-manager--marked-or-at-point)))
    (when buffers
      (let ((count (length buffers)))
        (when (yes-or-no-p (format "Kill %d agent-shell process%s? "
                                   count (if (= count 1) "" "es")))
          (dolist (buf buffers)
            (when (buffer-live-p buf)
              (agent-shell-manager--kill-buffer-process buf)))
          (agent-shell-manager-unmark-all)
          (message "Killed %d process%s" count (if (= count 1) "" "es"))
          (run-with-timer 0.1 nil #'agent-shell-manager-refresh))))))

(defun agent-shell-manager-delete-buffers ()
  "Delete agent-shell buffer(s).
Acts on marked buffers if any are marked, otherwise on buffer at point.
Only deletes buffers whose process is already killed."
  (interactive)
  (let* ((buffers (agent-shell-manager--marked-or-at-point))
         (dead (seq-filter
                (lambda (buf)
                  (and (buffer-live-p buf)
                       (string= (agent-shell-manager--get-status buf) "killed")))
                buffers))
         (skipped (- (length buffers) (length dead))))
    (if (null dead)
        (message "No killed buffers to delete%s"
                 (if (> skipped 0)
                     (format " (%d live buffer%s skipped)"
                             skipped (if (= skipped 1) "" "s"))
                   ""))
      (when (yes-or-no-p (format "Delete %d killed buffer%s? "
                                 (length dead) (if (= (length dead) 1) "" "s")))
        (dolist (buf dead)
          (agent-shell-manager--set-mark buf ?\s)
          (kill-buffer buf))
        (agent-shell-manager-refresh)
        (message "Deleted %d buffer%s%s"
                 (length dead) (if (= (length dead) 1) "" "s")
                 (if (> skipped 0)
                     (format " (%d live skipped)" skipped)
                   ""))))))

(defun agent-shell-manager-new ()
  "Create a new `agent-shell'."
  (interactive)
  (agent-shell t)
  (if agent-shell-manager-transient
      (agent-shell-manager--hide-window)
    (agent-shell-manager-refresh)))

(defun agent-shell-manager--get-buffer-config (buffer)
  "Try to determine the config used for BUFFER.
Returns nil if config cannot be determined."
  (with-current-buffer buffer
    (when (derived-mode-p 'agent-shell-mode)
      (let ((buffer-name-prefix (replace-regexp-in-string " Agent @ .*$" "" (buffer-name))))
        (seq-find (lambda (config)
                    (string= buffer-name-prefix (map-elt config :buffer-name)))
                  agent-shell-agent-configs)))))

(defun agent-shell-manager-restart ()
  "Restart agent-shell(s).
Acts on marked buffers if any are marked, otherwise on buffer at point."
  (interactive)
  (let ((buffers (agent-shell-manager--marked-or-at-point)))
    (when buffers
      (let ((count (length buffers)))
        (when (yes-or-no-p (format "Restart %d agent-shell%s? "
                                   count (if (= count 1) "" "s")))
          (dolist (buf buffers)
            (when (buffer-live-p buf)
              (let ((config (agent-shell-manager--get-buffer-config buf))
                    (name (buffer-name buf)))
                ;; Kill the current process
                (with-current-buffer buf
                  (when (and (boundp 'agent-shell--state)
                             (map-nested-elt agent-shell--state '(:client :process)))
                    (let ((proc (map-nested-elt agent-shell--state '(:client :process))))
                      (when (process-live-p proc)
                        (kill-process proc)))))
                (agent-shell-manager--set-mark buf ?\s)
                (kill-buffer buf)
                (if config
                    (agent-shell-start :config config)
                  (agent-shell t))
                (message "Restarted %s" name))))
          (agent-shell-manager-refresh))))))

(defun agent-shell-manager-set-mode ()
  "Set session mode for agent-shell(s).
Acts on marked buffers if any are marked, otherwise on buffer at point."
  (interactive)
  (let ((buffers (agent-shell-manager--marked-or-at-point)))
    (when buffers
      ;; Prompt once, apply to all
      (let ((first-buf (car buffers)))
        (with-current-buffer first-buf
          (unless (derived-mode-p 'agent-shell-mode)
            (user-error "Not an agent-shell buffer"))
          (agent-shell-set-session-mode))
        ;; For multiple buffers, get the mode that was just set and apply
        (when (> (length buffers) 1)
          (let ((mode-id (with-current-buffer first-buf
                           (map-nested-elt agent-shell--state '(:session :mode-id)))))
            (dolist (buf (cdr buffers))
              (when (buffer-live-p buf)
                (with-current-buffer buf
                  (when (derived-mode-p 'agent-shell-mode)
                    ;; Use the same mode-id for all
                    (agent-shell-set-session-mode)))))))
        (agent-shell-manager-refresh)))))

(defun agent-shell-manager-set-model ()
  "Set session model for the `agent-shell' at point."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (unless (buffer-live-p buffer)
      (user-error "Buffer no longer exists"))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agent-shell-mode)
        (user-error "Not an agent-shell buffer"))
      (agent-shell-set-session-model))
    (agent-shell-manager-refresh)))

(defun agent-shell-manager-interrupt ()
  "Interrupt the `agent-shell' at point."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (unless (buffer-live-p buffer)
      (user-error "Buffer no longer exists"))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agent-shell-mode)
        (user-error "Not an agent-shell buffer"))
      (agent-shell-interrupt))
    (agent-shell-manager-refresh)))

(defun agent-shell-manager-view-traffic ()
  "View traffic logs for the `agent-shell' at point."
  (interactive)
  (when-let* ((buffer (tabulated-list-get-id)))
    (unless (buffer-live-p buffer)
      (user-error "Buffer no longer exists"))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agent-shell-mode)
        (user-error "Not an agent-shell buffer"))
      (agent-shell-view-traffic))))

(defun agent-shell-manager-toggle-logging ()
  "Toggle logging for `agent-shell'."
  (interactive)
  (agent-shell-toggle-logging)
  (agent-shell-manager-refresh))

;;; Toggle entry point

;;;###autoload
(defun agent-shell-manager-toggle ()
  "Toggle the `agent-shell' buffer list window.
Shows buffer name, agent type, status (ready/waiting/working), session info, and mode.
The position of the window is controlled by `agent-shell-manager-side'.
When `agent-shell-manager-transient' is non-nil, the window can be closed
by `delete-other-windows' (C-x 1)."
  (interactive)
  (let* ((buffer (get-buffer-create "*Agent-Shell Buffers*"))
         (window (get-buffer-window buffer)))
    (if (and window (window-live-p window))
        ;; Window is visible, hide it
        (delete-window window)
      ;; Window is not visible, show it
      (let ((window (if agent-shell-manager-side
                        ;; Use side window with configured position
                        (let ((size-param (if (memq agent-shell-manager-side
                                                    '(left right))
                                              'window-width
                                            'window-height)))
                          (display-buffer-in-side-window
                           buffer
                           `((side . ,agent-shell-manager-side)
                             (slot . 0)
                             (,size-param . 0.3)
                             (preserve-size . ,(if (memq
                                                    agent-shell-manager-side
                                                    '(left right))
                                                   '(t . nil)
                                                 '(nil . t)))
                             ,@(unless agent-shell-manager-transient
                                 '((window-parameters .
                                    ((no-delete-other-windows . t))))))))
                      ;; Use regular window, let user's config control display
                      (display-buffer buffer))))
        (setq agent-shell-manager--global-buffer buffer)
        (with-current-buffer buffer
          (agent-shell-manager-mode)
          (agent-shell-manager-refresh))
        ;; Make the window dedicated so it can't be used for other buffers
        (set-window-dedicated-p window t)
        (select-window window)))))

(provide 'agent-shell-manager)

;;; agent-shell-manager.el ends here
