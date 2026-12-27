;;; slender.el --- Lean 4 integration  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;; Author: Wolfhard Prell
;; URL: https://github.com/cypl0x/slender
;; Keywords: languages, tools
;; Package-Requires: ((emacs "30.1"))
;; Version: 0.2.1

;;; Commentary:

;; Major mode and connection management.  The mode works without a server: syntax,
;; comments, strings and keywords are all available the moment a file opens, and
;; semantic data arrives later.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'slender-rpc)
(require 'slender-doc)
(require 'slender-tokens)
(require 'slender-download)

(defvar slender-progress)
(declare-function slender-diag-enable "slender-diag")
(declare-function slender-nav-enable "slender-nav")
(declare-function slender-panel-enable "slender-panel")
(declare-function slender-live-enable "slender-live")
(declare-function slender-beginning-of-defun "slender-craft")
(declare-function slender-end-of-defun "slender-craft")
(declare-function slender-current-defun "slender-craft")
(defvar slender--outline-regexp)
(declare-function slender--outline-level "slender-craft")

(defcustom slender-server-command nil
  "Command list starting the language server.  Nil selects automatically.
Automatic selection prefers the `slender' binary, then `lake serve'
inside a Lake project, then `lean --server'."
  :type '(choice (const :tag "Automatic" nil) (repeat string))
  :group 'slender)

(defcustom slender-program "slender"
  "The `slender' binary: a name on `exec-path' or an absolute file.
When there is no such file, the one `slender-download' got takes its place."
  :type 'string :group 'slender)

(defcustom slender-start-server t
  "When nil, Lean files get the lexer tier only and no server is started."
  :type 'boolean :group 'slender)

(defvar slender--connections (make-hash-table :test #'equal)
  "Live connections by project root.")

(defvar slender--root-markers '("lakefile.lean" "lakefile.toml" "lean-toolchain")
  "Files marking a Lean project root.")

(defun slender--library-root ()
  "Return the root serving this buffer if it is library source, or nil.
A definition in the toolchain or in a Lake package belongs to the project
that jumped there: one more server for it would know nothing of that."
  (let ((file (or buffer-file-name default-directory)))
    (cond
     ((string-match "\\`\\(.*?/\\)\\.lake/packages/" file)
      (match-string 1 file))
     ((string-match-p "\\`/nix/store/\\|/\\.elan/toolchains/" file)
      ;; The project of the window jumped from, else any open project.
      (or (with-current-buffer (window-buffer (old-selected-window))
            (and slender--conn (slender-conn-root slender--conn)))
          (catch 'found
            (maphash (lambda (root _) (throw 'found root)) slender--connections)))))))

(defun slender--root ()
  "Return the project root of the current file."
  (expand-file-name
   (or (slender--library-root)
       (locate-dominating-file
        default-directory
        (lambda (dir)
          (cl-some (lambda (f) (file-exists-p (expand-file-name f dir)))
                   slender--root-markers)))
       default-directory)))

(defvar slender--binary-lean nil
  "The Lean of the `slender' binary, as (PROGRAM VERSION COMMIT).")

(defun slender--binary-lean ()
  "Return version and commit of the Lean the `slender' binary was built with.
The commit is empty when that Lean reads the oleans of every build of its
version."
  (unless (equal (car slender--binary-lean) slender-program)
    (setq slender--binary-lean
          (cons slender-program
                (mapcar (lambda (question)
                          (with-temp-buffer
                            (call-process slender-program nil '(t nil) nil question)
                            (string-trim (buffer-string))))
                        '("lean-version" "lean-commit")))))
  (cdr slender--binary-lean))

(defvar slender--lean-commits (make-hash-table :test #'equal)
  "Answers of `slender--lean-commit'.")

(defun slender--lean-commit (root)
  "Return the commit the Lean of ROOT was built from, or nil if it names none.
Only official builds do.  The Lean is the one a `slender' binary finds.
It gets three seconds, for elan may have to download it first."
  (when-let* ((sysroot (or (getenv "LEAN_SYSROOT") ""))
              (lean (if (string-empty-p sysroot) (executable-find "lean")
                      (expand-file-name "bin/lean" sysroot)))
              (key (list root lean (slender--pin-of root))))
    (let ((known (gethash key slender--lean-commits 'unknown)))
      (if (not (eq known 'unknown)) known
        (with-temp-buffer
          (setq default-directory (file-name-as-directory root))
          (let ((process (ignore-errors
                           (make-process :name "slender-lean-version" :noquery t
                                         :buffer (current-buffer) :sentinel #'ignore
                                         :command (list lean "--version"))))
                (end (+ (float-time) 3)))
            (when process
              (while (and (< (float-time) end)
                          (or (accept-process-output process 0.05) (process-live-p process))))
              (unless (process-live-p process)
                (goto-char (point-min))
                (puthash key (and (re-search-forward "commit \\([0-9a-f]\\{40\\}\\)" nil t)
                                  (match-string 1))
                         slender--lean-commits)))))))))

(defun slender--binary-matches-p (root)
  "Return non-nil when the `slender' binary can read the oleans of ROOT.
A project pinning another toolchain needs its own Lean: oleans are not
portable across versions, and an official Lean refuses even those of
another build of the same version."
  (let ((file (expand-file-name "lean-toolchain" root)))
    (pcase-let ((`(,version ,commit) (slender--binary-lean)))
      (and (or (not (file-exists-p file))
               (string-suffix-p version (with-temp-buffer (insert-file-contents file)
                                                          (string-trim (buffer-string)))))
           (or (string-empty-p commit)
               (equal commit (slender--lean-commit root)))))))

(defun slender-info ()
  "Read the manual of slender-mode in Info."
  (interactive)
  (let ((file (expand-file-name "doc/slender.info" (slender--source-root))))
    (info file)))

;; What it was called up to 0.2.1.
(defalias 'slender-manual #'slender-info)

;;; A server for each Lean

(defcustom slender-build-for-pinned-lean t
  "Build the slender server for a project that pins another Lean.
This happens once for each Lean, in the background, with the Lean of the
project.  The stock server of that Lean serves until it is done."
  :type 'boolean :group 'slender)

(defvar slender--pin-builds (make-hash-table :test #'equal)
  "Directories whose build is running.")

(defun slender--source-root ()
  "Return the checkout holding the Lean sources of the server, or nil.
Package managers link the Lisp files into a directory of their own, and
only the link leads back here."
  (when-let* ((lib (locate-library "slender.el"))
              (root (file-name-directory
                     (directory-file-name
                      (file-name-directory (file-truename lib))))))
    (and (file-exists-p (expand-file-name "Slender/Server/Host.lean" root)) root)))

(defun slender--source-files (root)
  "Return the files of ROOT that a build of the server needs, sorted."
  (sort (append (mapcar (lambda (f) (expand-file-name f root))
                        '("lakefile.lean" "Main.lean"))
                (directory-files-recursively (expand-file-name "Slender" root) "\\.lean\\'"))
        #'string<))

(defun slender--pin-of (root)
  "Return the version ROOT pins, as a safe file name, or nil."
  (let ((file (expand-file-name "lean-toolchain" root)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (when (re-search-forward "\\([0-9][-.0-9a-zA-Z]*\\)\\s-*\\'" nil t)
          (match-string 1))))))

(defun slender--pin-directory (root)
  "Return where the server for the Lean of ROOT is built, or nil.
Its name has a hash of the sources, so an update of slender rebuilds it."
  (when-let* ((pin (slender--pin-of root))
              (source (slender--source-root)))
    (let ((hash (with-temp-buffer
                  (mapc #'insert-file-contents-literally (slender--source-files source))
                  (substring (sha1 (current-buffer)) 0 12))))
      (expand-file-name
       (format "slender/%s-%s/" pin hash)
       (or (getenv "XDG_CACHE_HOME") "~/.cache")))))

(defun slender--project-prefix (root)
  "Return how to run a command with the Lean of ROOT, a list, or nil for none.
A project that pins its own Lean usually brings it in a flake."
  (let ((flake (and (executable-find "nix")
                    (locate-dominating-file root "flake.nix"))))
    (cond (flake (list "nix" "develop" (expand-file-name flake) "--command"))
          ((executable-find "lake") (list "env")))))

(defun slender--pinned-command (root)
  "Return the command of a server built for the Lean of ROOT, or nil."
  (when-let* ((dir (slender--pin-directory root))
              (binary (expand-file-name ".lake/build/bin/slender" dir))
              ((file-executable-p binary))
              (prefix (slender--project-prefix root)))
    (append prefix (list binary "serve"))))

(defun slender--pin-finished (root process)
  "Use the server built for ROOT, or report why PROCESS failed."
  (if (= 0 (process-exit-status process))
      (let ((buffer (cl-find-if
                     (lambda (b)
                       (and (eq (buffer-local-value 'major-mode b) 'slender-mode)
                            (buffer-file-name b)
                            (with-current-buffer b (equal (slender--root) root))))
                     (buffer-list))))
        (message "Built the slender server for this Lean")
        (when buffer
          (with-current-buffer buffer (slender-restart-server))))
    (message "Could not build slender for this Lean, see %s"
             (buffer-name (process-buffer process)))))

(defun slender--pin-build (root)
  "Build the server for the Lean of ROOT in the background, unless it exists."
  (when-let* ((slender-build-for-pinned-lean)
              ((not slender-server-command))
              ((not (and (executable-find slender-program)
                         (slender--binary-matches-p root))))
              ((not (slender--pinned-command root)))
              (dir (slender--pin-directory root))
              ((not (gethash dir slender--pin-builds)))
              (prefix (slender--project-prefix root))
              (source (slender--source-root)))
    (puthash dir t slender--pin-builds)
    (dolist (file (slender--source-files source))
      (let ((target (expand-file-name (file-relative-name file source) dir)))
        (make-directory (file-name-directory target) t)
        (copy-file file target t)
        (set-file-modes target #o644)))
    (message "Building the slender server for this Lean in the background")
    (let ((default-directory dir))
      (make-process
       :name "slender-build" :noquery t
       :buffer (get-buffer-create "*slender-build*")
       :command (append prefix (list "lake" "build" "slender"))
       :sentinel (lambda (process _event)
                   (unless (process-live-p process)
                     (remhash dir slender--pin-builds)
                     (slender--pin-finished root process)))))))

(defun slender--provide-server (root)
  "See that there is a `slender' server for ROOT, now or in a while.
A downloaded one is found, or else offered where it would fit, or else
the server is built."
  (unless (executable-find slender-program)
    (when-let* ((file (slender-download-program)))
      (setq slender-program file)))
  (let ((build (lambda () (slender--pin-build root))))
    (if (and slender-download-server (not noninteractive) (not slender-server-command)
             (not (executable-find slender-program))
             (not (slender--pinned-command root))
             (slender-download-fits-p root))
        (slender-download-offer build)
      (funcall build))))

(defun slender--server-found ()
  "Let every open project that `slender-program' fits use it."
  (let (done)
    (dolist (b (buffer-list))
      (when (and (eq (buffer-local-value 'major-mode b) 'slender-mode) (buffer-file-name b))
        (with-current-buffer b
          (let ((root (slender--root)))
            (unless (member root done)
              (push root done)
              (when (and (not slender-server-command) (slender--binary-matches-p root))
                (slender-restart-server)))))))))

(defun slender--server-command (root)
  "Return the server command for ROOT."
  (cond (slender-server-command)
        ((and (executable-find slender-program) (slender--binary-matches-p root))
         (list slender-program "serve"))
        ((slender--pinned-command root))
        ((and (executable-find "lake")
              (cl-some (lambda (f) (file-exists-p (expand-file-name f root)))
                       '("lakefile.lean" "lakefile.toml")))
         (list "lake" "serve"))
        ((executable-find "lean") (list "lean" "--server"))
        ((and (executable-find "nix") (locate-dominating-file root "flake.nix"))
         (append (slender--project-prefix root)
                 (if (cl-some (lambda (f) (file-exists-p (expand-file-name f root)))
                              '("lakefile.lean" "lakefile.toml"))
                     '("lake" "serve")
                   '("lean" "--server"))))))

(defun slender--client-capabilities ()
  "Return the capabilities announced to the server."
  (list
   :textDocument
   (list
    :synchronization (list :didSave t)
    :semanticTokens
    (list :requests (list :full t :range t)
          :tokenTypes (vconcat (mapcar #'car slender-tok--type-faces))
          :tokenModifiers (vconcat (mapcar #'car slender-tok--mod-faces))
          :formats ["relative"]
          :multilineTokenSupport :false
          :overlappingTokenSupport :false))
   :workspace (list :semanticTokens (list :refreshSupport t)
                    :workspaceFolders t)
   :window (list :workDoneProgress t)
   :lean (list :silentDiagnosticSupport t :incrementalDiagnosticSupport t)))

(defun slender--buffers (conn)
  "Return live document buffers served by CONN."
  (cl-remove-if-not
   (lambda (b) (eq (buffer-local-value 'slender--conn b) conn))
   (plist-get (slender-conn-plist conn) :buffers)))

(defun slender--on-request (conn method _params)
  "Answer server request METHOD on CONN."
  (pcase method
    ("workspace/semanticTokens/refresh"
     (dolist (b (slender--buffers conn))
       (with-current-buffer b
         ;; While checking runs, progress decides; see `slender-tok-progress'.
         (unless (or slender-tok--request slender-tok--timer slender-progress)
           (slender-tok-schedule))))
     :null)
    (_ :null)))

(defvar slender-notification-functions nil
  "Abnormal hook called with CONN, METHOD and PARAMS for each notification.")

(defun slender--on-notification (conn method params)
  "Dispatch notification METHOD with PARAMS from CONN."
  (run-hook-with-args 'slender-notification-functions conn method params))

(defun slender-buffer-of-uri (conn uri)
  "Return the buffer of CONN showing URI."
  (cl-find uri (slender--buffers conn)
           :key (lambda (b) (buffer-local-value 'slender--uri b))
           :test #'equal))

(defun slender--forget-session ()
  "Drop the RPC session of this buffer: it belonged to a server that is gone.
Its keep-alive would reach the next server before the handshake is done,
and Lean's watchdog quits on anything but `initialized' there."
  (when (fboundp 'slender-rpc--stop-session)
    (slender-rpc--stop-session)))

(defcustom slender-restart-limit 3
  "How often within a minute a server that ended by itself is started again.
Then it is left alone, as one that cannot run would end at once each
time.  Zero never starts it again."
  :type 'natnum :group 'slender)

(defvar slender--ends (make-hash-table :test #'equal)
  "When the servers of each root last ended by themselves, newest first.")

(defun slender--restart-after-end (root)
  "Start the server of ROOT again, unless it ended too often.
Return non-nil when it will be."
  (let* ((now (float-time))
         (ends (cl-remove-if (lambda (end) (> (- now end) 60)) (gethash root slender--ends))))
    (when (puthash root (and (< (length ends) slender-restart-limit) (cons now ends))
                   slender--ends)
      ;; Not from the sentinel: what ended the server may still be going on.
      (run-with-timer
       0.5 nil
       (lambda ()
         (unless (gethash root slender--connections)
           (when-let* ((buffer (cl-find-if
                                (lambda (b)
                                  (with-current-buffer b
                                    (and (derived-mode-p 'slender-mode) buffer-file-name
                                         (equal (slender--root) root))))
                                (buffer-list))))
             (with-current-buffer buffer (slender-restart-server))))))
      t)))

(defun slender--on-exit (conn)
  "Clean up after the server of CONN exits."
  (remhash (slender-conn-root conn) slender--connections)
  (let ((buffers (slender--buffers conn)))
    (dolist (b buffers)
      (with-current-buffer b
        (slender--forget-session)
        (setq slender--conn nil slender--attached nil)))
    (when buffers
      (message (if (slender--restart-after-end (slender-conn-root conn))
                   "Lean server ended, starting it again"
                 "Lean server stopped: M-x slender-restart-server, M-x slender-doctor explains")))))

(defun slender-restart-server ()
  "Start the server of this project anew, and reopen its files."
  (interactive)
  (let* ((root (slender--root))
         (old (gethash root slender--connections))
         (buffers (cl-remove-if-not
                   (lambda (b) (and (buffer-file-name b)
                                    (eq (buffer-local-value 'major-mode b) 'slender-mode)
                                    (with-current-buffer b (equal (slender--root) root))))
                   (buffer-list))))
    (when old
      (setf (slender-conn-on-exit old) nil)
      (delete-process (slender-conn-process old))
      (remhash root slender--connections))
    (dolist (b buffers)
      (with-current-buffer b
        (slender--forget-session)
        (setq slender--conn nil slender--attached nil)
        (slender-start)))))

(defun slender--ready (conn result)
  "Finish the handshake of CONN from the initialize RESULT."
  (setf (slender-conn-capabilities conn) (plist-get result :capabilities))
  (slender-rpc-notify conn "initialized" (make-hash-table))
  (setf (slender-conn-plist conn) (plist-put (slender-conn-plist conn) :ready t))
  (dolist (b (slender--buffers conn))
    (with-current-buffer b (slender--attach)))
  ;; What buffers asked for too early goes out now, after their files are open.
  (slender-rpc-release conn))

(defun slender--connect (root)
  "Return the connection for ROOT, starting a server when needed."
  (or (gethash root slender--connections)
      (when-let* ((command (slender--server-command root)))
       (let ((conn (slender-rpc-connect
                   :name "slender" :root root
                   :command command
                   :on-notification #'slender--on-notification
                   :on-request #'slender--on-request
                   :on-exit #'slender--on-exit)))
        (puthash root conn slender--connections)
        (setf (slender-conn-plist conn) (list :handshake t))
        (slender-rpc-request
         conn "initialize"
         (list :processId (emacs-pid)
               :rootUri (concat "file://" (directory-file-name root))
               :capabilities (slender--client-capabilities)
               :clientInfo (list :name "slender")
               :initializationOptions (list :hasWidgets t))
         (lambda (r) (slender--ready conn r)))
        conn))))

(defvar slender-attach-hook nil "Run in a document buffer once it is open on the server.")

(defun slender--attach ()
  "Open this buffer on its ready connection."
  (unless slender--attached
    (setq slender--attached t)
    (slender-doc-open)
    (slender-tok-enable)
    (slender-diag-enable)
    (slender-nav-enable)
    (slender-panel-enable)
    (add-hook 'after-save-hook #'slender--restart-dependents nil t)
    (slender-live-enable)
    (run-hooks 'slender-attach-hook)))

(defun slender--module-name (buffer)
  "Return the module name of BUFFER, from its path below the project root."
  (with-current-buffer buffer
    (string-replace "/" "."
                    (file-name-sans-extension
                     (file-relative-name buffer-file-name
                                         (slender-conn-root slender--conn))))))

(defun slender--imports-p (buffer modules)
  "Return non-nil when BUFFER imports one of MODULES."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (re-search-forward
         (concat "^\\(?:public \\)?\\(?:meta \\)?import +\\(?:all +\\)?"
                 (regexp-opt modules 'symbols))
         nil t)))))

(defun slender--dependents (buffer)
  "Return open buffers depending on BUFFER, directly or through each other."
  (let* ((conn (buffer-local-value 'slender--conn buffer))
         (modules (list (slender--module-name buffer)))
         (found nil) (grew t))
    (while grew
      (setq grew nil)
      (dolist (b (slender--buffers conn))
        (when (and (not (eq b buffer)) (not (memq b found))
                   (slender--imports-p b modules))
          (push b found)
          (push (slender--module-name b) modules)
          (setq grew t))))
    found))

(defun slender--restart-dependents ()
  "Recheck open files that import this one, which was just saved.
The workers rerun `lake setup-file', which rebuilds what they import."
  (when slender--attached
    (dolist (b (slender--dependents (current-buffer)))
      (with-current-buffer b (slender-restart-file)))))

(defun slender--detach ()
  "Close this buffer on the server."
  (when slender--attached
    (setq slender--attached nil)
    (slender-tok-disable)
    (slender-doc-close)))

(defun slender-start ()
  "Connect this buffer to a language server."
  (interactive)
  (when (and slender-start-server
             (or buffer-file-name (not (string-prefix-p " " (buffer-name)))))
    (slender--provide-server (slender--root))
    (let ((conn (slender--connect (slender--root))))
      (setq slender--conn conn
            slender--uri (concat "file://"
                                 (expand-file-name
                                  (or buffer-file-name
                                      (format "untitled-%s.lean" (md5 (buffer-name)))))))
      (unless conn
        (user-error "No Lean found for this project: see M-x slender-doctor"))
      (setf (slender-conn-plist conn)
            (plist-put (slender-conn-plist conn) :buffers
                       (cons (current-buffer)
                             (plist-get (slender-conn-plist conn) :buffers))))
      (when (plist-get (slender-conn-plist conn) :ready)
        (slender--attach)))))

(defvar slender-mode-syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?/ ". 14nb" st)
    (modify-syntax-entry ?- ". 123" st)
    (modify-syntax-entry ?\n ">" st)
    (modify-syntax-entry ?« "(»" st)
    (modify-syntax-entry ?» ")«" st)
    (modify-syntax-entry ?_ "_" st)
    (modify-syntax-entry ?' "_" st)
    (modify-syntax-entry ?! "_" st)
    (modify-syntax-entry ?? "_" st)
    (modify-syntax-entry ?. "." st)
    st)
  "Syntax table of `slender-mode'.")

(require 'slender-keywords)

(defconst slender--font-lock
  `((,slender-keywords-regexp . 'slender-keyword)
    ("\\_<\\(?:sorry\\|admit\\)\\_>" . 'slender-sorry)
    ("\\_<[0-9][0-9_]*\\(?:\\.[0-9]+\\)?\\_>" . 'slender-number))
  "Lexer tier of highlighting: available with no server at all.")

(defconst slender--top-level
  (concat "\\(?:@\\[.*\\]\\s-*\\)?"
          (regexp-opt '("def" "theorem" "abbrev" "instance" "structure" "class" "inductive"
                        "namespace" "section" "end" "open" "example" "axiom" "opaque"
                        "universe" "variable" "import" "noncomputable" "private"
                        "protected" "partial" "unsafe" "macro" "syntax" "notation"
                        "mutual" "attribute" "set_option" "initialize")
                      'symbols))
  "Commands that start at the margin.")

(defconst slender--opens-block
  (concat (regexp-opt '(":=" "by" "where" "do" "=>" "then" "else" "with" "fun" "have") t)
          "[ \t]*\\(?:--.*\\)?$")
  "A line ending this way indents the next.")

(defun slender--indent-for-line ()
  "Return the column the current line should start at."
  (save-excursion
    (back-to-indentation)
    (let ((case-fold-search nil)
          (top (looking-at-p slender--top-level))
          (bar (looking-at-p "|"))
          (prev-indent 0) (opens nil) (prev-bar nil))
      (when (= 0 (forward-line -1))
        (while (and (not (bobp)) (looking-at-p "[ \t]*$")) (forward-line -1))
        (back-to-indentation)
        (setq prev-indent (current-column)
              prev-bar (looking-at-p "|"))
        (end-of-line)
        (setq opens (save-excursion (beginning-of-line)
                                    (re-search-forward slender--opens-block (pos-eol) t))))
      (cond (top 0)
            ((and bar prev-bar) prev-indent)
            (opens (+ prev-indent 2))
            (t prev-indent)))))

(defun slender-indent-line ()
  "Indent the current line.  Repeating cycles to two columns less."
  (interactive)
  (let* ((target (slender--indent-for-line))
         (current (current-indentation))
         (repeat (and (memq last-command '(indent-for-tab-command slender-indent-line))
                      (= current target)))
         (col (if (and repeat (>= target 2)) (- target 2) target))
         (offset (- (current-column) current)))
    (indent-line-to col)
    (when (> offset 0) (move-to-column (+ col offset)))))

;;;###autoload
(define-derived-mode slender-mode prog-mode "Slender"
  "Major mode for Lean 4."
  :syntax-table slender-mode-syntax-table
  (setq-local comment-start "-- "
              comment-end ""
              comment-start-skip "--+[ \t]*\\|/-+[ \t]*"
              font-lock-defaults '(slender--font-lock)
              indent-line-function #'slender-indent-line
              indent-tabs-mode nil
              beginning-of-defun-function #'slender-beginning-of-defun
              end-of-defun-function #'slender-end-of-defun
              add-log-current-defun-function #'slender-current-defun
              outline-regexp slender--outline-regexp
              outline-level #'slender--outline-level)
  (add-hook 'kill-buffer-hook #'slender--detach nil t)
  (add-hook 'change-major-mode-hook #'slender--detach nil t)
  (slender--symbol-fonts)
  (condition-case err
      (slender-start)
    ;; The mode must outlive its server: syntax and keywords need neither.
    (error (message "Lean server did not start: %s" (error-message-string err)))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.lean\\'" . slender-mode))

(require 'slender-diag)
(require 'slender-nav)
(require 'slender-panel)
(require 'slender-input)

(define-key slender-mode-map (kbd "C-c C-i") #'slender-panel-toggle)
(define-key slender-mode-map (kbd "C-c C-a") #'slender-code-action)
(define-key slender-mode-map (kbd "C-c C-x f") #'slender-fix)
(define-key slender-mode-map (kbd "C-c C-r") #'slender-rename)
(define-key slender-mode-map (kbd "C-c C-h") #'slender-call-hierarchy)
(define-key slender-mode-map (kbd "C-c C-f") #'slender-fold-toggle)
(define-key slender-mode-map (kbd "C-c C-t") #'slender-goto-type-definition)
(define-key slender-mode-map (kbd "C-c C-k") #'slender-input-show)
(require 'slender-proof)
(require 'slender-live)
(require 'slender-refute)
(require 'slender-craft)
(autoload 'slender-menu "slender-help" nil t)
(autoload 'slender-graph "slender-graph" nil t)
(autoload 'slender-trace "slender-trace" nil t)
(autoload 'slender-overview "slender-overview" nil t)
(autoload 'slender-map-mode "slender-map" nil t)
(autoload 'slender-spec-check "slender-spec" nil t)
(autoload 'slender-snippet "slender-snippet" nil t)
(autoload 'slender-koans "slender-koans" nil t)
(autoload 'slender-watch-add "slender-watch" nil t)
(autoload 'slender-watch-clear "slender-watch" nil t)
(define-key slender-mode-map (kbd "C-c C-x g") #'slender-graph)
(define-key slender-mode-map (kbd "C-c C-x O") #'slender-overview)
(define-key slender-mode-map (kbd "C-c C-x M") #'slender-map-mode)
(define-key slender-mode-map (kbd "C-c C-x a") #'slender-abort)
(define-key slender-mode-map (kbd "C-c C-x d") #'slender-trace)
(define-key slender-mode-map (kbd "C-c C-x s") #'slender-spec-check)
(define-key slender-mode-map (kbd "C-c C-x m") #'slender-info)
(define-key slender-mode-map (kbd "C-c C-x n") #'slender-snippet)
(define-key slender-mode-map (kbd "C-c C-x w") #'slender-watch-add)
(define-key slender-mode-map (kbd "C-c C-x W") #'slender-watch-clear)
(autoload 'slender-doctor "slender-help" nil t)
(autoload 'slender-explain "slender-help" nil t)
(define-key slender-mode-map (kbd "C-c RET") #'slender-menu)
(define-key slender-mode-map (kbd "C-c ?") #'slender-explain)
;; Org is heavy, so it comes in only with Org.
(with-eval-after-load 'ob (require 'ob-slender))
(define-key slender-mode-map (kbd "C-c C-n") #'slender-step-forward)
(define-key slender-mode-map (kbd "C-c C-u") #'slender-step-backward)
(define-key slender-mode-map (kbd "C-c C-z") #'slender-case-split)
(define-key slender-mode-map (kbd "C-c C-x u") #'slender-lemma-steps)
(define-key slender-mode-map (kbd "C-c C-x e") #'slender-macro-expand)
(define-key slender-mode-map (kbd "C-c C-x r") #'slender-tests)
(define-key slender-mode-map (kbd "C-c C-x ?") #'slender-describe)
(define-key slender-mode-map (kbd "C-c C-x .") #'slender-peek)
(define-key slender-mode-map (kbd "C-c C-x ]") #'slender-next-hole)
(define-key slender-mode-map (kbd "C-c C-x [") #'slender-previous-hole)
(define-key slender-mode-map (kbd "C-c C-x l") #'slender-holes)
(define-key slender-mode-map (kbd "C-c C-x i") #'slender-give)
(define-key slender-mode-map (kbd "C-c C-x b") #'slender-browse)
(define-key slender-mode-map (kbd "C-c C-x y") #'slender-why-in-scope)
(define-key slender-mode-map (kbd "C-c C-x o") #'slender-imports)
(define-key slender-mode-map (kbd "M-<up>") #'slender-move-up)
(define-key slender-mode-map (kbd "M-<down>") #'slender-move-down)
(define-key slender-mode-map (kbd "C-c C-x ^") #'slender-raise)
(define-key slender-mode-map (kbd "C-c C-x x") #'slender-run)
(define-key slender-mode-map (kbd "C-c C-x j") #'slender-inspect)
(define-key slender-mode-map (kbd "C-c C-x L") #'slender-lint)
(define-key slender-mode-map (kbd "C-c C-x c") #'slender-add-clause)
(define-key slender-mode-map (kbd "C-c C-x N") #'slender-normalize)
(define-key slender-mode-map (kbd "C-c C-x q") #'slender-replace-structurally)
(define-key slender-mode-map (kbd "C-c C-x Q") #'slender-search-structurally)
(define-key slender-mode-map (kbd "C-c C-x P") #'slender-search-project)
(define-key slender-mode-map (kbd "C-c C-x R") #'slender-replace-project)
(define-key slender-mode-map (kbd "C-c C-x X") #'slender-rerun)
(define-key slender-mode-map (kbd "C-c C-g") #'slender-next-step)
(define-key slender-mode-map (kbd "C-c C-v") #'slender-lens-mode)
(define-key slender-mode-map (kbd "C-c C-x v") #'slender-document-goals)
(define-key slender-mode-map (kbd "C-c C-@") #'slender-expand-selection)
(define-key slender-mode-map (kbd "C-c C-SPC") #'slender-expand-selection)
(define-key slender-mode-map (kbd "C-c C-d") #'slender-audit)
(define-key slender-mode-map (kbd "C-c C-x t") #'slender-trust-diff)
(define-key slender-mode-map (kbd "C-c C-x =") #'slender-semantic-diff)
(define-key slender-mode-map (kbd "C-c C-x p") #'slender-profile)
(define-key slender-mode-map (kbd "C-c C-j") #'slender-minimize)
(define-key slender-mode-map (kbd "C-c C-x h") #'slender-harden)
(define-key slender-mode-map (kbd "C-c C-y") #'slender-fix-all)
(define-key slender-mode-map (kbd "C-c C-c") #'slender-lake-build)
(define-key slender-mode-map (kbd "C-c C-e") #'slender-eval)
(define-key slender-mode-map (kbd "C-c C-b") #'slender-logpoint-toggle)
(define-key slender-mode-map (kbd "C-c C-o") #'slender-preview)
(define-key slender-mode-map (kbd "C-c C-p") #'slender-proof-tree)
(define-key slender-mode-map (kbd "C-c C-l") #'slender-extract-lemma)
(define-key slender-mode-map (kbd "C-c C-q") #'slender-query)
(define-key slender-mode-map (kbd "C-c C-w") #'slender-repl)
(define-key slender-mode-map (kbd "C-c C-s") #'slender-timing)
(autoload 'slender-query "slender-consult" nil t)

(add-hook 'slender-mode-hook
          (lambda ()
            (set-input-method "Lean")
            (setq-local mode-line-process '(:eval (slender-mode-line)))))

(provide 'slender)
;;; slender.el ends here
