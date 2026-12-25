;;; slender-download.el --- the released server, downloaded  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; When a Lean file opens and there is no `slender' binary, slender offers the one of its
;; release on GitHub.  It is checked against the SHA-256 sum published beside it and unpacked
;; under `slender-download--root', where it is found from then on.  Download and unpacking
;; run in the background, and Lean's own server serves meanwhile.
;;
;; A server reads the .olean files of the user's Lean, and official builds of Lean refuse
;; those of any other build.  So the offer is made only where the project's Lean is the
;; official one the release was built with; elsewhere slender builds itself, see
;; `slender-build-for-pinned-lean'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar slender-program)
(defvar url-http-response-status)
(defvar url-redirect-buffer)
(declare-function slender--pin-of "slender")
(declare-function slender--lean-commit "slender")
(declare-function slender--server-found "slender")

(defconst slender-version "0.2.0"
  "The version of this package, which names the release it downloads from.")

(defconst slender-release-lean '("4.37.1" . "6be762c4573d467cf3159beda61a8e74cc269a36")
  "Version and commit of the Lean the released server is built with.")

(defcustom slender-download-server 'ask
  "What to do when a Lean file opens and there is no `slender' binary.
`ask' offers the server of this version from the GitHub release of the
project, t downloads it without asking, and nil never does.  Loading
slender downloads nothing, and neither does a batch Emacs."
  :type '(choice (const :tag "Ask" ask) (const :tag "Download without asking" t)
                 (const :tag "Never" nil))
  :group 'slender)

(defcustom slender-release-url "https://github.com/cypl0x/slender/releases/download"
  "Where the releases are.  The files of one are under vVERSION/.
Only HTTPS is accepted."
  :type 'string :group 'slender)

(defvar slender-download--running nil "Non-nil while a server is downloaded or unpacked.")
(defvar slender-download--asked nil "Non-nil once the offer was made in this session.")

(defun slender-download--root ()
  "Return the directory downloaded servers are unpacked in."
  (let ((data (getenv "XDG_DATA_HOME")))
    (expand-file-name "slender/servers/"
                      (if (and data (file-name-absolute-p data)) data "~/.local/share"))))

(defun slender-download--system ()
  "Return what the archives call this system, or nil when there is none for it."
  (let ((machine (car (split-string system-configuration "-"))))
    (pcase (list system-type machine)
      ('(gnu/linux "x86_64") "x86_64-linux")
      ('(gnu/linux "aarch64") "aarch64-linux")
      (`(darwin ,(or "aarch64" "arm64")) "aarch64-darwin"))))

(defun slender-download--name ()
  "Return the name of the archive for this system, or nil."
  (when-let* ((system (slender-download--system)))
    (format "slender-%s-%s" slender-version system)))

(defun slender-download-program ()
  "Return the downloaded server of this version, or nil."
  (when-let* ((name (slender-download--name))
              (file (expand-file-name (concat name "/bin/slender") (slender-download--root)))
              ((file-executable-p file)))
    file))

(defun slender-download--fail (format &rest args)
  "End the download and say why, from FORMAT and ARGS."
  (setq slender-download--running nil)
  (message "slender: %s.  M-x slender-download tries again" (apply #'format format args)))

(defun slender-download--body (status url)
  "Return the body of the answer to URL in this buffer, given its STATUS.
Signal an error unless the server sent all of it."
  (when-let* ((err (plist-get status :error)))
    (if (equal (last err 2) '(http 404))
        (error "%s does not exist" url)
      (error "%s: %s" url (string-join (mapcar (lambda (e) (format "%s" e)) (cdr err)) " "))))
  (when-let* ((to (plist-get status :redirect))
              ((not (string-prefix-p "https://" to))))
    (error "Refused %s, which is not over HTTPS" to))
  (unless (eql url-http-response-status 200)
    (error "%s answered %s" url url-http-response-status))
  (set-buffer-multibyte nil)
  (goto-char (point-min))
  (unless (re-search-forward "\r?\n\r?\n" nil t) (error "%s sent nothing" url))
  (buffer-substring-no-properties (point) (point-max)))

(defvar slender-download--patience 30
  "Seconds without a byte after which a download is given up.")

(defun slender-download--watch (buffer finished give-up)
  "Call GIVE-UP once nothing has come to BUFFER for a while.
Without a network, and when a connection dies, `url-retrieve' may never
call back.  FINISHED says that it did."
  (let ((size nil) (since (float-time)) timer)
    (setq timer
          (run-with-timer
           1 1
           (lambda ()
             ;; A redirect goes on in another buffer.
             (while (and (buffer-live-p buffer)
                         (buffer-local-value 'url-redirect-buffer buffer))
               (setq buffer (buffer-local-value 'url-redirect-buffer buffer)))
             (let ((now (and (buffer-live-p buffer) (buffer-size buffer))))
               (unless (equal now size) (setq size now since (float-time))))
             (cond ((funcall finished) (cancel-timer timer))
                   ((> (- (float-time) since) slender-download--patience)
                    (cancel-timer timer)
                    (when (buffer-live-p buffer)
                      (when-let* ((process (get-buffer-process buffer)))
                        (set-process-sentinel process #'ignore)
                        (delete-process process))
                      (kill-buffer buffer))
                    (funcall give-up))))))))

(defun slender-download--fetch (url then)
  "Fetch URL in the background and call THEN with its body, a unibyte string."
  (unless (string-prefix-p "https://" url)
    (error "Refused %s, which is not over HTTPS" url))
  (let* ((done nil)
         (buffer
          (url-retrieve
           url
           (lambda (status)
             (let ((buffer (current-buffer)))
               (unless done
                 (setq done t)
                 (condition-case err
                     (let ((body (slender-download--body status url)))
                       (kill-buffer buffer)
                       (funcall then body))
                   (error (when (buffer-live-p buffer) (kill-buffer buffer))
                          (slender-download--fail "%s" (error-message-string err)))))))
           nil t t)))
    (slender-download--watch
     buffer (lambda () done)
     (lambda ()
       (setq done t)
       (slender-download--fail "nothing came from %s for %d seconds"
                               url slender-download--patience)))))

(defun slender-download--check (archive sum name)
  "Signal an error unless ARCHIVE, the bytes of NAME, matches SUM.
SUM is the text of its .sha256 file."
  (let ((expected (downcase (or (car (split-string sum)) "")))
        (actual (secure-hash 'sha256 archive)))
    (unless (equal expected actual)
      (error "%s does not match its SHA-256 sum: %s, expected %s" name actual expected))))

(defun slender-download--unpack (archive name)
  "Unpack ARCHIVE, the checked bytes of NAME.tar.xz, and use the server in it.
It goes to a scratch directory first and is renamed into place, so that
an interrupted run leaves no half server."
  (unless (executable-find "tar") (error "Unpacking the server needs tar"))
  (let* ((root (slender-download--root))
         (scratch (progn (make-directory root t)
                         (make-temp-file (expand-file-name ".unpack-" root) t)))
         (file (expand-file-name "archive.tar.xz" scratch))
         (coding-system-for-write 'no-conversion)
         (default-directory root))
    (write-region archive nil file nil 'silent)
    (make-process
     :name "slender-unpack" :noquery t
     :buffer (generate-new-buffer " *slender-unpack*")
     :command (list "tar" "-xJf" file "-C" scratch)
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (condition-case err
             (unwind-protect
                 (slender-download--installed process scratch name)
               (kill-buffer (process-buffer process))
               (delete-directory scratch t))
           (error (slender-download--fail "%s" (error-message-string err)))))))))

(defun slender-download--installed (process scratch name)
  "Move server NAME from SCRATCH into place once PROCESS unpacked it there."
  (unless (eql 0 (process-exit-status process))
    (error "tar could not unpack %s: %s" name
           (with-current-buffer (process-buffer process) (string-trim (buffer-string)))))
  (let ((new (expand-file-name name scratch))
        (target (expand-file-name name (slender-download--root))))
    (unless (file-executable-p (expand-file-name "bin/slender" new))
      (error "%s has no server in it" name))
    (when (file-exists-p target) (delete-directory target t))
    (rename-file new target)
    (setq slender-download--running nil
          slender-program (expand-file-name "bin/slender" target))
    (message "slender %s is ready" slender-version)
    (slender--server-found)))

;;;###autoload
(defun slender-download ()
  "Download the released server of this version and use it.
It comes from the GitHub release of the project, is checked against the
SHA-256 sum published beside it, and is kept in
~/.local/share/slender/servers."
  (interactive)
  (let ((name (or (slender-download--name)
                  (user-error "There is no released server for %s: build it as the manual says"
                              system-configuration))))
    (when slender-download--running (user-error "The server is already being downloaded"))
    (let ((url (format "%s/v%s/%s.tar.xz" (string-remove-suffix "/" slender-release-url)
                       slender-version name)))
      (setq slender-download--running t)
      (message "Downloading %s in the background" url)
      (condition-case err
          (slender-download--fetch
           (concat url ".sha256")
           (lambda (sum)
             (slender-download--fetch
              url
              (lambda (archive)
                (slender-download--check archive sum name)
                (slender-download--unpack archive name)))))
        (error (setq slender-download--running nil)
               (signal (car err) (cdr err)))))))

(defun slender-download-fits-p (root)
  "Return non-nil when the released server can serve ROOT on this machine."
  (and (slender-download--system)
       (not (file-remote-p root))
       (member (slender--pin-of root) (list nil (car slender-release-lean)))
       (equal (slender--lean-commit root) (cdr slender-release-lean))))

(defun slender-download--ask ()
  "Ask whether to download the server, in the echo area."
  ;; A question of a timer would open a dialog, which holds all of Emacs.  The key is `y', since
  ;; whoever goes on typing begins with `def' or `theorem', and must not agree by that.
  (let ((use-dialog-box nil))
    (eq ?y (car (read-multiple-choice
                 (format "There is no slender server yet.  Download %s from GitHub?"
                         (slender-download--name))
                 '((?y "yes" "Download it, check its SHA-256 sum and use it")
                   (?n "not now" "Stay without it; M-x slender-download does it later")))))))

(defun slender-download-offer (otherwise)
  "Offer to download the server, or call OTHERWISE when that is declined.
`slender-download-server' may answer for the user."
  (cond (slender-download--running)
        ((eq slender-download-server t)
         (if slender-download--asked (funcall otherwise)
           (setq slender-download--asked t)
           (slender-download)))
        (slender-download--asked (funcall otherwise))
        (t
         (setq slender-download--asked t)
         ;; Opening a file does not wait for the answer, and a file nobody sees asks nothing.
         (let ((buffer (current-buffer)) timer)
           (setq timer
                 (run-with-idle-timer
                  0.3 t
                  (lambda ()
                    (cond ((not (buffer-live-p buffer))
                           (cancel-timer timer)
                           (setq slender-download--asked nil))
                          ((and (get-buffer-window buffer 'visible)
                                (not (active-minibuffer-window)))
                           (cancel-timer timer)
                           (if (slender-download--ask) (slender-download)
                             (funcall otherwise)))))))))))

(provide 'slender-download)
;;; slender-download.el ends here
