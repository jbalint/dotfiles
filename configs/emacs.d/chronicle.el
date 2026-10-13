;;; chronicle.el --- append-only log of Emacs sessions and buffer focus -*- lexical-binding: t; -*-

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
;;   `chronicle-log-dir' (default ~/tmp/chronicle/).  Concurrent Emacs
;;   instances never share a file, so there is no locking and no interleaving.
;;   A crash is represented simply by the file ending.
;;
;; * Each distinct subject -- a file, a remote/tramp file, a dired directory,
;;   or a non-file buffer -- is registered once per session and afterwards
;;   referred to by a small integer id, so full names are not repeated on
;;   every focus change.
;;
;; * At session start (when `chronicle-register-existing-buffers' is non-nil)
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
;; Example session file, chronicle-20261013T143005-42421.log
;; (tabs shown as spaces for readability):
;;
;;   2026-10-13T14:30:05.120-05:00  start  20261013T143005-42421  emacs-31.1  host  jess  /Users/jess/sw
;;   2026-10-13T14:30:12.884-05:00  reg  1  file   python-mode  /Users/jess/sw/app/main.py
;;   2026-10-13T14:30:12.885-05:00  focus  1
;;   2026-10-13T14:30:40.101-05:00  reg  2  file   emacs-lisp-mode  /Users/jess/sw/dotfiles/configs/emacs.d/chronicle.el
;;   2026-10-13T14:30:40.102-05:00  focus  2
;;   2026-10-13T14:31:30.002-05:00  focus  1
;;   2026-10-13T14:40:00.000-05:00  stop
;;
;; Query tool (planned, not implemented here): read every chronicle-*.log,
;; resolve each file's ids, merge on timestamp, and answer "what was I looking
;; at around DATE/TIME" and "when did I last see FILE".
;;
;; Usage: (load "~/.emacs.d/chronicle.el") -- logging starts on load.

;;; Code:

(require 'cl-lib)

(defgroup chronicle nil
  "Append-only log of Emacs sessions and the buffers you look at."
  :group 'external
  :prefix "chronicle-")

(defun chronicle--default-exclude-buffer-p (buffer)
  "Default exclusion policy for BUFFER: minibuffers and hidden buffers."
  (with-current-buffer buffer
    (or (minibufferp)
        (string-prefix-p " " (buffer-name)))))

(defcustom chronicle-enabled t
  "When non-nil, log what you look at."
  :type 'boolean
  :group 'chronicle)

(defcustom chronicle-log-dir (expand-file-name "~/tmp/chronicle/")
  "Directory where per-session logs are written."
  :type 'directory
  :group 'chronicle)

(defcustom chronicle-log-open-events t
  "When non-nil, emit an `open' event when a file or directory is (re)read.

Packages that visit files in the background may also produce these; set to
nil if that turns out to be too noisy."
  :type 'boolean
  :group 'chronicle)

(defcustom chronicle-log-buffer-kind t
  "When non-nil, record non-file buffers such as *scratch*, shell and mail."
  :type 'boolean
  :group 'chronicle)

(defcustom chronicle-register-existing-buffers t
  "When non-nil, register every already-loaded buffer when a session starts.

Those `reg' events carry the session-start timestamp, since Emacs does not
record when a buffer was originally opened.  At a normal startup this is
nearly a no-op; it mainly makes late loading complete."
  :type 'boolean
  :group 'chronicle)

(defcustom chronicle-exclude-buffer-predicate #'chronicle--default-exclude-buffer-p
  "Predicate called with a buffer; return non-nil to skip that buffer."
  :type '(choice (const :tag "Default (minibuffer, hidden)"
                        chronicle--default-exclude-buffer-p)
                 (function :tag "Custom predicate"))
  :group 'chronicle)

(defvar chronicle--session-id nil
  "Session id of the current session, or nil.")
(defvar chronicle--log-file nil
  "Absolute name of the current session's log file, or nil.")
(defvar chronicle--next-id 0
  "Next subject id to hand out in this session.")
(defvar chronicle--id-by-subject (make-hash-table :test #'equal)
  "Map of \"KIND\\tSUBJECT\" to id for the current session.")
(defvar chronicle--last-focus-id nil
  "Id most recently emitted as `focus', for consecutive dedup.")
(defvar chronicle--disabled nil
  "Non-nil once logging has failed and been turned off for this session.")
(defvar chronicle--started nil
  "Non-nil while a session is active.")

;;; Writing events

(defun chronicle--timestamp (&optional time)
  "Return TIME (defaulting to now) as an ISO-8601 local timestamp with offset."
  (concat (format-time-string "%Y-%m-%dT%H:%M:%S" time)
          "." (substring (format-time-string "%N" time) 0 3)
          (format-time-string "%:z" time)))

(defun chronicle--emit (type &rest fields)
  "Append one event line of TYPE with FIELDS to the session log.

Never signals: a write failure just disables logging for this session."
  (when (and chronicle-enabled (not chronicle--disabled) chronicle--log-file)
    (let ((line (concat (chronicle--timestamp)
                        "\t" type
                        (mapconcat (lambda (field) (concat "\t" (format "%s" field)))
                                   fields ""))))
      (condition-case err
          (write-region (concat line "\n") nil chronicle--log-file t 'silent)
        (error
         (setq chronicle--disabled t)
         (message "chronicle: logging disabled after write error: %s"
                  (error-message-string err)))))))

;;; Subjects

(defun chronicle--should-log-buffer-p (buffer)
  "Non-nil if BUFFER is live and not excluded."
  (and (buffer-live-p buffer)
       (not (funcall chronicle-exclude-buffer-predicate buffer))))

(defun chronicle--subject (buffer)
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
       (chronicle-log-buffer-kind
        (list "buffer" mode (buffer-name)))
       (t nil)))))

(defun chronicle--register (kind mode subject)
  "Register SUBJECT; return its id, emitting `reg' the first time it is seen."
  (let* ((key (concat kind "\t" subject))
         (id (gethash key chronicle--id-by-subject)))
    (unless id
      (setq id (cl-incf chronicle--next-id))
      (puthash key id chronicle--id-by-subject)
      (chronicle--emit "reg" id kind mode subject))
    id))

(defun chronicle--record-subject (buffer)
  "Note that BUFFER was opened/read: `reg' if new, else `open'."
  (when (and chronicle-enabled chronicle--started (not chronicle--disabled)
             (chronicle--should-log-buffer-p buffer))
    (let ((subject (chronicle--subject buffer)))
      (when subject
        (let* ((kind (nth 0 subject))
               (mode (nth 1 subject))
               (name (nth 2 subject))
               (id (gethash (concat kind "\t" name) chronicle--id-by-subject)))
          (if id
              (when chronicle-log-open-events
                (chronicle--emit "open" id))
            (chronicle--register kind mode name)))))))

;;; Event handlers

(defun chronicle--sync-focus (&rest _)
  "Record the buffer shown in the selected window as the current focus."
  (when (and chronicle-enabled chronicle--started (not chronicle--disabled))
    (let ((window (selected-window)))
      (unless (window-minibuffer-p window)
        (let ((buffer (window-buffer window)))
          (when (chronicle--should-log-buffer-p buffer)
            (let ((subject (chronicle--subject buffer)))
              (when subject
                (let ((id (chronicle--register (nth 0 subject)
                                               (nth 1 subject)
                                               (nth 2 subject))))
                  (unless (equal id chronicle--last-focus-id)
                    (setq chronicle--last-focus-id id)
                    (chronicle--emit "focus" id)))))))))))

(defun chronicle--on-find-file ()
  "Record the file just read by `find-file'."
  (chronicle--record-subject (current-buffer)))

(defun chronicle--on-dired ()
  "Record the dired directory, and refresh the focus if it is on screen."
  (chronicle--record-subject (current-buffer))
  (chronicle--sync-focus))

;;; Session lifecycle

(defun chronicle--hooks-remove ()
  (remove-hook 'window-buffer-change-functions #'chronicle--sync-focus)
  (remove-hook 'window-selection-change-functions #'chronicle--sync-focus)
  (remove-hook 'find-file-hook #'chronicle--on-find-file)
  (remove-hook 'dired-after-readin-hook #'chronicle--on-dired)
  (remove-hook 'kill-emacs-hook #'chronicle--stop))

(defun chronicle--hooks-add ()
  (add-hook 'window-buffer-change-functions #'chronicle--sync-focus)
  (add-hook 'window-selection-change-functions #'chronicle--sync-focus)
  (add-hook 'find-file-hook #'chronicle--on-find-file)
  (add-hook 'dired-after-readin-hook #'chronicle--on-dired)
  (add-hook 'kill-emacs-hook #'chronicle--stop))

(defun chronicle--sweep-buffers ()
  "Register every currently-loaded, loggable buffer."
  (dolist (buffer (buffer-list))
    (when (chronicle--should-log-buffer-p buffer)
      (let ((subject (chronicle--subject buffer)))
        (when subject
          (chronicle--register (nth 0 subject)
                               (nth 1 subject)
                               (nth 2 subject)))))))

(defun chronicle--stop ()
  "Write the `stop' event for a clean exit (idempotent)."
  (when (and chronicle-enabled chronicle--started (not chronicle--disabled))
    (chronicle--emit "stop")
    (setq chronicle--started nil)))

;;;###autoload
(defun chronicle-start ()
  "Start a new chronicle session and install the logging hooks."
  (interactive)
  (chronicle--hooks-remove)
  (when chronicle-enabled
    (let* ((now (current-time))
           (sid (format "%s-%d"
                        (format-time-string "%Y%m%dT%H%M%S" now)
                        (emacs-pid))))
      (setq chronicle--session-id sid
            chronicle--log-file (expand-file-name (concat "chronicle-" sid ".log")
                                                  chronicle-log-dir)
            chronicle--next-id 0
            chronicle--last-focus-id nil
            chronicle--disabled nil
            chronicle--started t)
      (clrhash chronicle--id-by-subject)
      (condition-case err
          (make-directory chronicle-log-dir t)
        (error
         (setq chronicle--disabled t chronicle--started nil)
         (message "chronicle: cannot create %s: %s"
                  chronicle-log-dir (error-message-string err))))
      (unless chronicle--disabled
        (chronicle--emit "start" sid emacs-version (system-name)
                         (user-login-name) default-directory)
        (if chronicle--disabled
            (setq chronicle--started nil)
          (ignore-errors (set-file-modes chronicle--log-file #o600))
          (when chronicle-register-existing-buffers
            (chronicle--sweep-buffers))
          (chronicle--hooks-add)
          (chronicle--sync-focus))))))

(defun chronicle-stop ()
  "Stop logging: write a `stop' event and remove the hooks."
  (interactive)
  (chronicle--stop)
  (chronicle--hooks-remove)
  (setq chronicle--started nil))

;; Start logging as soon as this file is loaded.
(when chronicle-enabled
  (chronicle-start))

(provide 'chronicle)

;;; chronicle.el ends here
