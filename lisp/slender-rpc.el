;;; slender-rpc.el --- JSON-RPC transport for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; LSP base protocol over a pipe.  Bytes accumulate in a unibyte buffer and are parsed
;; in place by the C JSON parser, so no intermediate strings are decoded.  One response
;; with 200k semantic tokens costs about 30 ms on the reference machine, which is why
;; no external worker sits in front of Emacs.

;;; Code:

(require 'cl-lib)

(defgroup slender nil
  "Lean 4 integration."
  :group 'languages
  :prefix "slender-")

(defcustom slender-rpc-log-size 0
  "Number of messages kept in the event log.  Zero disables logging.
Logging allocates for every message, which adds up during checking."
  :type 'natnum)

(cl-defstruct (slender-conn (:constructor slender-conn--make) (:copier nil))
  process inbox root
  (next-id 0)
  (pending (make-hash-table :test #'eql))
  capabilities
  on-notification on-request on-exit
  (log nil) (log-count 0)
  plist)

(defvar slender-rpc-errors nil
  "Handler errors seen so far, newest first, as (METHOD . ERROR).
A failing handler must not take the connection down, but it must not
disappear either: this is what test scenarios assert to be empty.")

(defun slender-rpc--log (conn dir method &optional detail)
  "Record one event of direction DIR for METHOD on CONN."
  (when (eq dir '!)
    (push (cons method detail) slender-rpc-errors)
    (message "slender: %s failed: %S" method detail))
  (when (> slender-rpc-log-size 0)
    (push (list (float-time) dir method detail) (slender-conn-log conn))
    (when (> (cl-incf (slender-conn-log-count conn)) (* 2 slender-rpc-log-size))
      (setcdr (nthcdr (1- slender-rpc-log-size) (slender-conn-log conn)) nil)
      (setf (slender-conn-log-count conn) slender-rpc-log-size))))

(defun slender-rpc-show-log (conn)
  "Display the event log of CONN."
  (with-current-buffer (get-buffer-create "*slender-log*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (e (reverse (slender-conn-log conn)))
        (insert (format "%.3f %s %s %s\n" (nth 0 e) (nth 1 e) (nth 2 e)
                        (or (nth 3 e) "")))))
    (special-mode)
    (display-buffer (current-buffer))))

(defun slender-rpc--send (conn message)
  "Write MESSAGE to CONN, or hold it while the handshake of CONN is open.
Lean's watchdog takes nothing but `initialize' and `initialized' until
both have passed, and quits on anything else: a request for tokens from
a buffer that already knows its connection was enough.  A connection
whose plist has `:handshake' holds every other message until `:ready'
is set and `slender-rpc-release' sends them."
  (let ((plist (slender-conn-plist conn)))
    (if (and (plist-get plist :handshake) (not (plist-get plist :ready))
             (not (member (plist-get message :method) '("initialize" "initialized"))))
        (setf (slender-conn-plist conn)
              (plist-put plist :held (cons message (plist-get plist :held))))
      (slender-rpc--write conn message))))

(defun slender-rpc-release (conn)
  "Send what CONN held back during its handshake, in the order it came."
  (let ((held (reverse (plist-get (slender-conn-plist conn) :held))))
    (setf (slender-conn-plist conn) (plist-put (slender-conn-plist conn) :held nil))
    (dolist (message held) (slender-rpc--write conn message))))

(defun slender-rpc--write (conn message)
  "Serialize MESSAGE and write it to CONN."
  (let* ((body (json-serialize message :null-object :null :false-object :false))
         (proc (slender-conn-process conn)))
    (when (process-live-p proc)
      (process-send-string
       proc (concat (format "Content-Length: %d\r\n\r\n" (string-bytes body)) body)))))

(defun slender-rpc-notify (conn method &optional params)
  "Send notification METHOD with PARAMS on CONN.  Without CONN, do nothing."
  (when conn
    (slender-rpc--log conn '-> method)
    (slender-rpc--send conn (if params
                                (list :jsonrpc "2.0" :method method :params params)
                              (list :jsonrpc "2.0" :method method)))))

(cl-defun slender-rpc-request (conn method params on-ok &optional on-err)
  "Send request METHOD with PARAMS on CONN and return its id.
ON-OK receives the result, ON-ERR the error object."
  (unless conn
    (user-error "No Lean server for this buffer: see M-x slender-doctor"))
  (let ((id (cl-incf (slender-conn-next-id conn))))
    (puthash id (list method on-ok on-err (float-time)) (slender-conn-pending conn))
    (slender-rpc--log conn '-> method id)
    (slender-rpc--send conn (list :jsonrpc "2.0" :id id :method method
                                  :params (or params (make-hash-table))))
    id))

(defun slender-rpc-cancel (conn id)
  "Cancel request ID on CONN.  Its continuations are never called."
  (when (gethash id (slender-conn-pending conn))
    (remhash id (slender-conn-pending conn))
    (slender-rpc-notify conn "$/cancelRequest" (list :id id))))

(defun slender-rpc-request-sync (conn method params &optional timeout)
  "Send METHOD with PARAMS on CONN and wait up to TIMEOUT seconds for the result.
Signal an error when the server fails or time runs out."
  (let* ((done nil) (value nil) (err nil)
         (id (slender-rpc-request conn method params
                                  (lambda (r) (setq value r done t))
                                  (lambda (e) (setq err e done t))))
         (deadline (+ (float-time) (or timeout 10))))
    (while (and (not done) (< (float-time) deadline)
                (process-live-p (slender-conn-process conn)))
      ;; Keys win.  Emacs must never sit in here while the user wants something else.
      (when (input-pending-p)
        (slender-rpc-cancel conn id)
        (user-error "%s: cancelled by input" method))
      (accept-process-output (slender-conn-process conn) 0.01))
    (cond (err (error "%s: %s" method (plist-get err :message)))
          (done value)
          (t (slender-rpc-cancel conn id)
             (error "%s: timed out" method)))))

(defun slender-rpc--dispatch (conn msg)
  "Route the parsed MSG received on CONN."
  (let ((id (plist-get msg :id))
        (method (plist-get msg :method)))
    (cond
     ((and id method)
      (slender-rpc--log conn '<- method id)
      (let ((result (condition-case e
                        (funcall (slender-conn-on-request conn) conn method
                                 (plist-get msg :params))
                      (error (slender-rpc--log conn '! method e) :null))))
        (slender-rpc--send conn (list :jsonrpc "2.0" :id id :result result))))
     (method
      (slender-rpc--log conn '<- method)
      (condition-case e
          (funcall (slender-conn-on-notification conn) conn method
                   (plist-get msg :params))
        (error (slender-rpc--log conn '! method e))))
     (id
      (let ((entry (gethash id (slender-conn-pending conn))))
        (when entry
          (remhash id (slender-conn-pending conn))
          (pcase-let ((`(,name ,on-ok ,on-err ,start) entry))
            (when (> slender-rpc-log-size 0)
              (slender-rpc--log conn '<- name
                                (format "%d %.1fms" id (* 1000 (- (float-time) start)))))
            (condition-case e
                (if (plist-member msg :error)
                    (when on-err (funcall on-err (plist-get msg :error)))
                  (when on-ok (funcall on-ok (plist-get msg :result))))
              (error (slender-rpc--log conn '! name e))))))))))

(defun slender-rpc--drain (conn)
  "Parse every complete message in the inbox of CONN, which must be current."
  (let ((case-fold-search t) (more t))
    (while more
      (goto-char (point-min))
      (setq more nil)
      (when (search-forward "\r\n\r\n" nil t)
        (let* ((body (point))
               (len (progn
                      (goto-char (point-min))
                      (unless (re-search-forward "^Content-Length: *\\([0-9]+\\)" body t)
                        (error "Bad LSP header"))
                      (string-to-number (match-string 1))))
               (stop (+ body len)))
          (when (<= stop (point-max))
            (goto-char body)
            (let ((msg (json-parse-buffer :object-type 'plist :array-type 'array
                                          :null-object nil :false-object nil)))
              (delete-region (point-min) stop)
              (setq more t)
              ;; A handler may switch buffers or re-enter the filter.
              (save-current-buffer (slender-rpc--dispatch conn msg)))))))))

(defun slender-rpc--filter (proc chunk)
  "Accumulate CHUNK from PROC and dispatch complete messages."
  (let ((conn (process-get proc 'slender-conn)))
    (with-current-buffer (slender-conn-inbox conn)
      (goto-char (point-max))
      (insert chunk)
      (slender-rpc--drain conn))))

(defun slender-rpc--sentinel (proc _event)
  "Report the exit of PROC."
  (unless (process-live-p proc)
    (let ((conn (process-get proc 'slender-conn)))
      (when (buffer-live-p (slender-conn-inbox conn))
        (kill-buffer (slender-conn-inbox conn)))
      (when (slender-conn-on-exit conn)
        (funcall (slender-conn-on-exit conn) conn)))))

(cl-defun slender-rpc-connect (&key name command root on-notification on-request on-exit)
  "Start COMMAND in directory ROOT and return a connection named NAME."
  (let* ((inbox (generate-new-buffer (format " *%s-inbox*" name) t))
         (default-directory root)
         (stderr (get-buffer-create (format " *%s-stderr*" name)))
         (proc (make-process :name name :command command :noquery t
                             :connection-type 'pipe :coding 'binary
                             :stderr stderr :buffer nil
                             :filter #'slender-rpc--filter
                             :sentinel #'slender-rpc--sentinel))
         (conn (slender-conn--make :process proc :inbox inbox :root root
                                   :on-notification on-notification
                                   :on-request on-request :on-exit on-exit)))
    (with-current-buffer inbox
      (set-buffer-multibyte nil)
      (setq buffer-undo-list t))
    (process-put proc 'slender-conn conn)
    conn))

(provide 'slender-rpc)
;;; slender-rpc.el ends here
