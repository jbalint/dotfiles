;;; activity.el --- append-only Emacs session & buffer activity log -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jess Balint
;; Author: Jess Balint
;; Keywords: files, convenience

;;; Commentary:

;; Records what you look at in Emacs into an append-only, human-readable log,
;; so you can later answer questions like "what was I looking at on Oct 3
;; around 2pm?" or "when did I last see FILE?".
;;
;; Design
;; ======
;;
;; * One log file per Emacs process (one "session"), written under
;;   `activity-log-dir' (default ~/tmp/emacs-activity/).  Concurrent Emacs
;;   instances never share a file, so there is no locking and no interleaving.
;;   A crash is represented simply by the file ending.
;;
;; * Each distinct subject -- a file, a remote/tramp file, a dired directory,
;;   or a non-file buffer -- is registered once per session and afterwards
;;   referred to by a small integer id, so full names are not repeated on
;;   every focus change.
;;
;; * At session start (when `activity-register-existing-buffers' is non-nil)
;;   every already-loaded, loggable buffer is registered too, so loading this
;;   file late still accounts for what was already open.  Those `reg'
;;   timestamps are the session start, not the true open time.
;;
;; * Lines are TAB-delimited and append-only:
;;
;;       TIMESTAMP <TAB> TYPE <TAB> FIELDS...
;;
;;   TIMESTAMP is ISO-8601 local time with a numeric UTC offset and
;;   millisecond precision, e.g. 2026-10-13T14:30:05.120-05:00.
;;
;;   TYPE    FIELDS
;;   ----    ------
;;   start   SID  EMACS-VERSION  HOSTNAME  USER  CWD
;;   reg     ID  KIND  MAJOR-MODE  SUBJECT      ; first time a subject is seen
;;   open    ID                                 ; a file/dir that was (re)read
;;   focus   ID                                 ; buffer in the selected window
;;   stop    (none)                             ; clean exit only
;;
;;   KIND is one of `file', `tramp', `dir', or `buffer'.  For file, tramp and
;;   dir, SUBJECT is a path; for `buffer' it is the buffer name.
;;
;; * Stop time: a clean exit writes `stop'.  After a crash there is no `stop'
;;   and the timestamp of the last event is the effective end of the session.
;;
;; Example session file, activity-20261013T143005-42421.log
;; (tabs shown as spaces for readability):
;;
;;   2026-10-13T14:30:05.120-05:00  start  20261013T143005-42421  emacs-31.1  host  jess  /Users/jess/sw
;;   2026-10-13T14:30:12.884-05:00  reg  1  file   python-mode  /Users/jess/sw/app/main.py
;;   2026-10-13T14:30:12.885-05:00  focus  1
;;   2026-10-13T14:30:40.101-05:00  reg  2  file   emacs-lisp-mode  /Users/jess/sw/dotfiles/configs/emacs.d/activity.el
;;   2026-10-13T14:30:40.102-05:00  focus  2
;;   2026-10-13T14:31:30.002-05:00  focus  1
;;   2026-10-13T14:40:00.000-05:00  stop
;;
;; Query tool (planned, not implemented here): read every activity-*.log,
;; resolve each file's ids, merge on timestamp, and answer "what was I looking
;; at around DATE/TIME" and "when did I last see FILE".
;;
;; Usage: (load "~/.emacs.d/activity.el") -- logging starts on load.

;;; Code:

(require 'cl-lib)

(defgroup activity nil
  "Append-only log of Emacs sessions and the buffers you look at."
  :group 'external
  :prefix "activity-")

(defun activity--default-exclude-buffer-p (buffer)
  "Default exclusion policy for BUFFER: minibuffers and hidden buffers."
  (with-current-buffer buffer
    (or (minibufferp)
        (string-prefix-p " " (buffer-name)))))

(defcustom activity-enabled t
  "When non-nil, record activity to the log."
  :type 'boolean
  :group 'activity)

(defcustom activity-log-dir (expand-file-name "~/tmp/emacs-activity/")
  "Directory where per-session activity logs are written."
  :type 'directory
  :group 'activity)

(defcustom activity-log-open-events t
  "When non-nil, emit an `open' event when a file or directory is (re)read.

Packages that visit files in the background may also produce these; set to
nil if that turns out to be too noisy."
  :type 'boolean
  :group 'activity)

(defcustom activity-log-buffer-kind t
  "When non-nil, record non-file buffers such as *scratch*, shell and mail."
  :type 'boolean
  :group 'activity)

(defcustom activity-register-existing-buffers t
  "When non-nil, register every already-loaded buffer when a session starts.

Those `reg' events carry the session-start timestamp, since Emacs does not
record when a buffer was originally opened.  At a normal startup this is
nearly a no-op; it mainly makes late loading complete."
  :type 'boolean
  :group 'activity)

(defcustom activity-exclude-buffer-predicate #'activity--default-exclude-buffer-p
  "Predicate called with a buffer; return non-nil to skip that buffer."
  :type '(choice (const :tag "Default (minibuffer, hidden)"
                        activity--default-exclude-buffer-p)
                 (function :tag "Custom predicate"))
  :group 'activity)

(defvar activity--session-id nil
  "Session id of the current session, or nil.")
(defvar activity--log-file nil
  "Absolute name of the current session's log file, or nil.")
(defvar activity--next-id 0
  "Next subject id to hand out in this session.")
(defvar activity--id-by-subject (make-hash-table :test #'equal)
  "Map of \"KIND\\tSUBJECT\" to id for the current session.")
(defvar activity--last-focus-id nil
  "Id most recently emitted as `focus', for consecutive dedup.")
(defvar activity--disabled nil
  "Non-nil once logging has failed and been turned off for this session.")
(defvar activity--started nil
  "Non-nil while a session is active.")

;;; Writing events

(defun activity--timestamp (&optional time)
  "Return TIME (defaulting to now) as an ISO-8601 local timestamp with offset."
  (concat (format-time-string "%Y-%m-%dT%H:%M:%S" time)
          "." (substring (format-time-string "%N" time) 0 3)
          (format-time-string "%:z" time)))

(defun activity--emit (type &rest fields)
  "Append one event line of TYPE with FIELDS to the session log.

Never signals: a write failure just disables logging for this session."
  (when (and activity-enabled (not activity--disabled) activity--log-file)
    (let ((line (concat (activity--timestamp)
                        "\t" type
                        (mapconcat (lambda (field) (concat "\t" (format "%s" field)))
                                   fields ""))))
      (condition-case err
          (write-region (concat line "\n") nil activity--log-file t 'silent)
        (error
         (setq activity--disabled t)
         (message "activity: logging disabled after write error: %s"
                  (error-message-string err)))))))

;;; Subjects

(defun activity--should-log-buffer-p (buffer)
  "Non-nil if BUFFER is live and not excluded."
  (and (buffer-live-p buffer)
       (not (funcall activity-exclude-buffer-predicate buffer))))

(defun activity--subject (buffer)
  "Describe BUFFER as (KIND MODE SUBJECT), or nil if it should be skipped.

For a dired buffer SUBJECT is the directory it is browsing; for a file or
tramp buffer it is the file name; otherwise (when non-file buffers are
logged) it is the buffer name."
  (with-current-buffer buffer
    (let ((mode (symbol-name major-mode)))
      (cond
       ((derived-mode-p 'dired-mode)
        (let ((dir (cond ((consp dired-directory) (car dired-directory))
                         (dired-directory)
                         (t default-directory))))
          (and dir (list "dir" mode
                         (file-name-as-directory (expand-file-name dir))))))
       ((buffer-file-name)
        (let ((name (buffer-file-name)))
          (list (if (file-remote-p name) "tramp" "file") mode name)))
       (activity-log-buffer-kind
        (list "buffer" mode (buffer-name)))
       (t nil)))))

(defun activity--register (kind mode subject)
  "Register SUBJECT; return its id, emitting `reg' the first time it is seen."
  (let* ((key (concat kind "\t" subject))
         (id (gethash key activity--id-by-subject)))
    (unless id
      (setq id (cl-incf activity--next-id))
      (puthash key id activity--id-by-subject)
      (activity--emit "reg" id kind mode subject))
    id))

(defun activity--record-subject (buffer)
  "Note that BUFFER was opened/read: `reg' if new, else `open'."
  (when (and activity-enabled activity--started (not activity--disabled)
             (activity--should-log-buffer-p buffer))
    (let ((subject (activity--subject buffer)))
      (when subject
        (let* ((kind (nth 0 subject))
               (mode (nth 1 subject))
               (name (nth 2 subject))
               (id (gethash (concat kind "\t" name) activity--id-by-subject)))
          (if id
              (when activity-log-open-events
                (activity--emit "open" id))
            (activity--register kind mode name)))))))

;;; Event handlers

(defun activity--sync-focus (&rest _)
  "Record the buffer shown in the selected window as the current focus."
  (when (and activity-enabled activity--started (not activity--disabled))
    (let ((window (selected-window)))
      (unless (window-minibuffer-p window)
        (let ((buffer (window-buffer window)))
          (when (activity--should-log-buffer-p buffer)
            (let ((subject (activity--subject buffer)))
              (when subject
                (let ((id (activity--register (nth 0 subject)
                                              (nth 1 subject)
                                              (nth 2 subject))))
                  (unless (equal id activity--last-focus-id)
                    (setq activity--last-focus-id id)
                    (activity--emit "focus" id)))))))))))

(defun activity--on-find-file ()
  "Record the file just read by `find-file'."
  (activity--record-subject (current-buffer)))

(defun activity--on-dired ()
  "Record the dired directory, and refresh the focus if it is on screen."
  (activity--record-subject (current-buffer))
  (activity--sync-focus))

;;; Session lifecycle

(defun activity--hooks-remove ()
  (remove-hook 'window-buffer-change-functions #'activity--sync-focus)
  (remove-hook 'window-selection-change-functions #'activity--sync-focus)
  (remove-hook 'find-file-hook #'activity--on-find-file)
  (remove-hook 'dired-after-readin-hook #'activity--on-dired)
  (remove-hook 'kill-emacs-hook #'activity--stop))

(defun activity--hooks-add ()
  (add-hook 'window-buffer-change-functions #'activity--sync-focus)
  (add-hook 'window-selection-change-functions #'activity--sync-focus)
  (add-hook 'find-file-hook #'activity--on-find-file)
  (add-hook 'dired-after-readin-hook #'activity--on-dired)
  (add-hook 'kill-emacs-hook #'activity--stop))

(defun activity--sweep-buffers ()
  "Register every currently-loaded, loggable buffer."
  (dolist (buffer (buffer-list))
    (when (activity--should-log-buffer-p buffer)
      (let ((subject (activity--subject buffer)))
        (when subject
          (activity--register (nth 0 subject)
                              (nth 1 subject)
                              (nth 2 subject)))))))

(defun activity--stop ()
  "Write the `stop' event for a clean exit (idempotent)."
  (when (and activity-enabled activity--started (not activity--disabled))
    (activity--emit "stop")
    (setq activity--started nil)))

;;;###autoload
(defun activity-start ()
  "Start a new activity session and install the logging hooks."
  (interactive)
  (activity--hooks-remove)
  (when activity-enabled
    (let* ((now (current-time))
           (sid (format "%s-%d"
                        (format-time-string "%Y%m%dT%H%M%S" now)
                        (emacs-pid))))
      (setq activity--session-id sid
            activity--log-file (expand-file-name (concat "activity-" sid ".log")
                                                 activity-log-dir)
            activity--next-id 0
            activity--last-focus-id nil
            activity--disabled nil
            activity--started t)
      (clrhash activity--id-by-subject)
      (condition-case err
          (make-directory activity-log-dir t)
        (error
         (setq activity--disabled t activity--started nil)
         (message "activity: cannot create %s: %s"
                  activity-log-dir (error-message-string err))))
      (unless activity--disabled
        (activity--emit "start" sid emacs-version (system-name)
                        (user-login-name) default-directory)
        (if activity--disabled
            (setq activity--started nil)
          (ignore-errors (set-file-modes activity--log-file #o600))
          (when activity-register-existing-buffers
            (activity--sweep-buffers))
          (activity--hooks-add)
          (activity--sync-focus))))))

(defun activity-stop ()
  "Stop logging: write a `stop' event and remove the hooks."
  (interactive)
  (activity--stop)
  (activity--hooks-remove)
  (setq activity--started nil))

;; Start logging as soon as this file is loaded.
(when activity-enabled
  (activity-start))

(provide 'activity)

;;; activity.el ends here
