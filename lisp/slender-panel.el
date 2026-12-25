;;; slender-panel.el --- interactive goal panel for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; A live view of the proof state at point, fed by Lean's RPC widgets API rather than
;; plain text, so each subterm stays connected to the server.  RET shows the type of the
;; subterm, M-. jumps to its definition, and `e' rewrites it in place with implicit
;; arguments spelled out.  A panel can be pinned, and any number of pinned panels coexist.

;;; Code:

(require 'cl-lib)
(require 'slender-rpc)
(require 'slender-doc)
(require 'font-lock)
(require 'slender-hover)
;; The faces the goal diffs inherit, `diff-refine-added' and `diff-refine-removed'. Without this
;; they exist only once something else has loaded diff-mode, and a fresh Emacs shows no diff.
(require 'diff-mode)

(declare-function slender--perform-action "slender-nav")
(declare-function slender--line-diagnostics "slender-nav")
(declare-function xref-push-marker-stack "xref")

(defface slender-goal-inserted '((t :inherit diff-refine-added)) "Changed by the tactic." :group 'slender-faces)
(defface slender-goal-removed '((t :inherit diff-refine-removed)) "About to change." :group 'slender-faces)
(defface slender-goal-heading '((t :inherit bold :height 1.05)) "Panel headings." :group 'slender-faces)
(defface slender-goal-case '((t :inherit font-lock-keyword-face)) "Case names." :group 'slender-faces)
(defface slender-goal-turnstile '((t :inherit font-lock-builtin-face)) "Turnstile." :group 'slender-faces)
(defface slender-goal-hyp '((t :inherit font-lock-variable-name-face)) "Hypothesis names." :group 'slender-faces)
(defface slender-goal-sub '((t :inherit highlight)) "Subterm under the cursor." :group 'slender-faces)

(defcustom slender-panel-delay 0.03
  "Seconds of stillness before the panel follows point."
  :type 'number :group 'slender)

(defcustom slender-panel-hide-instances nil
  "Hide instance hypotheses." :type 'boolean :group 'slender)
(defcustom slender-panel-hide-types nil
  "Hide hypotheses that are types." :type 'boolean :group 'slender)
(defcustom slender-panel-hide-values nil
  "Hide let values." :type 'boolean :group 'slender)

;;; RPC session

(defvar-local slender-rpc-last-id nil "Id of the newest RPC call.")

(defun slender-server-p ()
  "Return non-nil when this buffer talks to `slender serve'.
The stock Lean server answers everything standard; only `slender serve'
announces token deltas."
  (and slender--conn
       (plist-get (plist-get (plist-get (slender-conn-capabilities slender--conn)
                                        :semanticTokensProvider)
                             :full)
                  :delta)))

(defun slender-require-server ()
  "Signal a clear error unless this buffer talks to `slender serve'."
  (unless (slender-server-p)
    (user-error "This needs `slender serve'; this project runs the stock Lean server")))

(defvar-local slender-rpc--session nil "RPC session of this document.")
(defvar-local slender-rpc--keepalive nil "Keep-alive timer.")

(defun slender-rpc--stop-session ()
  "Forget the session of this buffer."
  (when slender-rpc--keepalive (cancel-timer slender-rpc--keepalive))
  (setq slender-rpc--session nil slender-rpc--keepalive nil))

(defun slender-rpc--with-session (cont)
  "Call CONT with the RPC session of this buffer, connecting when needed."
  (if slender-rpc--session
      (funcall cont slender-rpc--session)
    (let ((buffer (current-buffer)))
      (slender-rpc-request
       slender--conn "$/lean/rpc/connect" (list :uri slender--uri)
       (lambda (r)
         (with-current-buffer buffer
           (setq slender-rpc--session (plist-get r :sessionId)
                 slender-rpc--keepalive
                 ;; The variable is local to BUFFER, so the timer holds itself to
                 ;; stop once BUFFER is gone.
                 (let (timer)
                   (setq timer
                         (run-with-timer
                          10 10
                          (lambda ()
                            (if (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (when (and slender--conn slender-rpc--session
                                             ;; Before the handshake is done the server takes
                                             ;; nothing else and quits.
                                             (plist-get (slender-conn-plist slender--conn) :ready))
                                    (slender-rpc-notify
                                     slender--conn "$/lean/rpc/keepAlive"
                                     (list :uri slender--uri :sessionId slender-rpc--session))))
                              (cancel-timer timer)))))))
           (funcall cont slender-rpc--session)))))))

(defun slender-rpc-call (method params pos on-ok &optional on-err retried)
  "Call RPC METHOD with PARAMS at LSP position POS.
ON-OK receives the result and ON-ERR the error.  The request id is
stored in `slender-rpc-last-id'.  A session the server no longer knows,
as after a restart, is replaced and the call made once more; RETRIED
says that this already happened.  A server still in its handshake gets
nothing: it would quit."
  (let ((buffer (current-buffer)))
    (if (not (and slender--conn (plist-get (slender-conn-plist slender--conn) :ready)))
        (when on-err (funcall on-err (list :message "The Lean server is not ready")))
      (slender-rpc--with-session
       (lambda (session)
         (with-current-buffer buffer
           (setq slender-rpc-last-id
                 (slender-rpc-request
                  slender--conn "$/lean/rpc/call"
                  (list :textDocument (list :uri slender--uri) :position pos
                        :sessionId session :method method :params params)
                  on-ok
                  (lambda (e)
                    (let ((outdated (eql (plist-get e :code) -32900)))
                      (when (and outdated (buffer-live-p buffer))
                        (with-current-buffer buffer (slender-rpc--stop-session)))
                      (cond
                       ((and outdated (not retried) (buffer-live-p buffer))
                        (with-current-buffer buffer
                          (slender-rpc-call method params pos on-ok on-err t)))
                       (on-err (funcall on-err e)))))))))))))


;;; Tagged text

(defcustom slender-panel-max-pieces 2000
  "Most printed pieces of a panel that get semantic tokens."
  :type 'integer :group 'slender)

(defvar slender-panel--pieces 'off
  "Printed pieces of the render in progress, or `off' outside one.")
(defvar slender-panel--info nil "Reference of the innermost tag being inserted.")

(defun slender-panel--insert-tagged (tt)
  "Insert the TaggedText TT, attaching subterm references."
  (cond
   ((plist-member tt :text)
    (let ((beg (point)) (text (plist-get tt :text)))
      (insert text)
      (when (and slender-panel--info (listp slender-panel--pieces)
                 (not (string-blank-p text)))
        (push (list beg slender-panel--info text) slender-panel--pieces))))
   ((plist-member tt :append) (mapc #'slender-panel--insert-tagged (plist-get tt :append)))
   ((plist-member tt :tag)
    (let* ((pair (plist-get tt :tag))
           (info (aref pair 0))
           (body (aref pair 1))
           (beg (point)))
      (let ((slender-panel--info (or (plist-get info :info) slender-panel--info)))
        (slender-panel--insert-tagged body))
      (when (plist-get info :info)
        (add-text-properties
         beg (point)
         (list 'slender-sub (list :info (plist-get info :info) :beg beg :tt body)
               'mouse-face 'slender-goal-sub)))
      (pcase (plist-get info :diffStatus)
        ((or "wasChanged" "wasInserted" "willInsert")
         (add-face-text-property beg (point) 'slender-goal-inserted))
        ((or "willChange" "wasDeleted" "willDelete")
         (add-face-text-property beg (point) 'slender-goal-removed)))))))

(defun slender-panel--msg-to-text (tt)
  "Insert the message TaggedText TT, whose tags are MsgEmbed values."
  (cond
   ((plist-member tt :text) (insert (plist-get tt :text)))
   ((plist-member tt :append) (mapc #'slender-panel--msg-to-text (plist-get tt :append)))
   ((plist-member tt :tag)
    (let* ((pair (plist-get tt :tag)) (embed (aref pair 0)))
      (cond ((plist-get embed :expr) (slender-panel--insert-tagged (plist-get embed :expr)))
            ((plist-get embed :goal) (slender-panel--insert-goal (plist-get embed :goal)))
            ((plist-get embed :trace) (slender-panel--insert-trace (plist-get embed :trace)))
            ;; JavaScript cannot run here; every widget carries a plain rendering.
            ((plist-get embed :widget)
             (slender-panel--msg-to-text (plist-get (plist-get embed :widget) :alt)))
            (t (slender-panel--msg-to-text (aref pair 1))))))))

(defun slender-panel--insert-trace (trace)
  "Insert the head of a TRACE embed, leaving children folded."
  (insert (format "[%s] " (plist-get trace :cls)))
  (slender-panel--msg-to-text (plist-get trace :msg))
  (let ((children (plist-get trace :children)))
    (when (and children (vectorp (plist-get children :strict)))
      (let ((kids (plist-get children :strict)))
        (cl-loop for kid across kids
                 do (insert "\n  ") (slender-panel--msg-to-text kid))))
    (when (plist-get children :lazy)
      (insert (propertize " ▸" 'slender-lazy (plist-get children :lazy)
                          'mouse-face 'highlight)))))

(defun slender-panel-expand-trace ()
  "Fetch the children of the trace node at point and show them in place."
  (let* ((lazy (get-text-property (point) 'slender-lazy))
         (pos (point))
         (panel (current-buffer)))
    (slender-panel--doc-call
     "Lean.Widget.lazyTraceChildrenToInteractive" lazy
     (lambda (kids)
       (with-current-buffer panel
         (let ((inhibit-read-only t))
           (save-excursion
             (goto-char pos)
             (delete-char 2)
             (cl-loop for kid across kids
                      do (insert "\n  ") (slender-panel--msg-to-text kid)))))))))

(defun slender-panel--hyp-visible-p (h)
  "Return non-nil when filters keep hypothesis bundle H."
  (not (or (and slender-panel-hide-instances (plist-get h :isInstance))
           (and slender-panel-hide-types (plist-get h :isType)))))

(defun slender-panel--insert-goal (g)
  "Insert the interactive goal G."
  (let ((face (cond ((plist-get g :isInserted) 'slender-goal-inserted)
                    ((plist-get g :isRemoved) 'slender-goal-removed))))
    (when-let* ((name (plist-get g :userName)))
      (insert (propertize (concat "case " name) 'face 'slender-goal-case) "\n"))
    (cl-loop
     for h across (plist-get g :hyps)
     when (slender-panel--hyp-visible-p h) do
     (let ((beg (point)))
       (insert (propertize (mapconcat #'identity (plist-get h :names) " ")
                           'face 'slender-goal-hyp)
               " : ")
       (slender-panel--insert-tagged (plist-get h :type))
       (when-let* ((val (plist-get h :val)))
         (unless slender-panel-hide-values
           (insert " := ")
           (slender-panel--insert-tagged val)))
       (cond ((plist-get h :isInserted)
              (add-face-text-property beg (point) 'slender-goal-inserted))
             ((plist-get h :isRemoved)
              (add-face-text-property beg (point) 'slender-goal-removed)))
       (insert "\n")))
    (let ((beg (point)))
      (insert (propertize (or (plist-get g :goalPrefix) "⊢ ") 'face 'slender-goal-turnstile))
      (slender-panel--insert-tagged (plist-get g :type))
      (when face (add-face-text-property beg (point) face))
      (insert "\n"))))

;;; Panel

(defvar-local slender-panel--source nil "Document buffer of this panel.")
(defvar-local slender-panel--location nil "(POS . LSP-POS) shown, pinned when frozen.")
(defvar-local slender-panel--pinned nil "Non-nil when this panel ignores point.")
(defvar-local slender-panel--tick 0 "Generation counter dropping late replies.")
(defvar-local slender-panel--actions nil "Verified code actions shown in the panel.")
(defvar slender-panel-render-hook nil "Run in a panel after it was redrawn.")

(defun slender-panel--buffer ()
  "Return the live panel buffer."
  (let ((b (get-buffer-create "*slender-goal*")))
    (with-current-buffer b
      (unless (derived-mode-p 'slender-panel-mode) (slender-panel-mode)))
    b))

(defvar slender-panel--tokens (make-hash-table :test #'equal)
  "Tokens the server gave a piece of text, so that a redraw starts with them.
Moving through a proof prints the same terms again; waiting for the reply
each time would flash them plain.")

(defun slender-panel--unpaint (decoder spans base)
  "Remove the faces of SPANS, painted under DECODER from BASE."
  (seq-do
   (lambda (s)
     (let* ((beg (+ base (plist-get s :start))) (end (+ beg (plist-get s :length))))
       (dolist (face (slender-tok--face decoder (plist-get s :type) (plist-get s :mods)))
         (font-lock--remove-face-from-text-property beg (min end (point-max)) 'face face))))
   spans))

(defun slender-panel--paint-pieces (panel pieces)
  "Give PIECES of PANEL, as (BEG INFO TEXT), the tokens the server finds for them."
  (let* ((source (buffer-local-value 'slender-panel--source panel))
         (pieces (seq-take (reverse pieces) slender-panel-max-pieces)))
    (when (and pieces (buffer-live-p source)
               (with-current-buffer source (and slender--conn (slender-server-p))))
      (let ((decoder (slender-tok--decoder (buffer-local-value 'slender--conn source)))
            (drawn (with-current-buffer panel (buffer-chars-modified-tick))))
        (with-current-buffer panel
          (let ((inhibit-read-only t))
            (dolist (p pieces)
              (when-let* ((spans (gethash (nth 2 p) slender-panel--tokens)))
                (slender-hover-paint decoder spans (car p)))))
          (slender-panel--doc-call
           "Slender.pieceTokens"
           (list :pieces (vconcat (mapcar (lambda (p) (list :info (nth 1 p) :text (nth 2 p)))
                                          pieces)))
           (lambda (all)
             (when (buffer-live-p panel)
               (with-current-buffer panel
                 (when (= drawn (buffer-chars-modified-tick))
                   (let ((inhibit-read-only t))
                     (when (> (hash-table-count slender-panel--tokens) 20000)
                       (clrhash slender-panel--tokens))
                     (cl-loop
                      for p in pieces for spans across all do
                      (let ((old (gethash (nth 2 p) slender-panel--tokens)))
                        (unless (equal old spans)
                          (when old (slender-panel--unpaint decoder old (car p)))
                          (slender-hover-paint decoder spans (car p))
                          (puthash (nth 2 p) spans slender-panel--tokens)))))))))))))))

(defun slender-panel--render (panel doc-name line col goals term msgs)
  "Redraw PANEL for DOC-NAME at LINE:COL with GOALS, TERM goal and MSGS."
  (with-current-buffer panel
    (let ((inhibit-read-only t)
          (wstart (window-start (get-buffer-window panel)))
          (opoint (point))
          (slender-panel--pieces nil))
      (erase-buffer)
      (setq header-line-format
            (format " %s:%d:%d%s" doc-name (1+ line) col
                    (if slender-panel--pinned "  📌 pinned" "")))
      (let ((n (and goals (length (plist-get goals :goals)))))
        (cond
         ((and n (> n 0))
          (insert (propertize (format "Goals (%d)\n" n) 'face 'slender-goal-heading))
          (cl-loop for g across (plist-get goals :goals) for i from 0 do
                   (when (> i 0) (insert "\n"))
                   (slender-panel--insert-goal g)))
         (n (insert (propertize "No goals\n" 'face 'success)))))
      (when term
        (insert "\n" (propertize "Expected type\n" 'face 'slender-goal-heading))
        (slender-panel--insert-goal term))
      (when (and msgs (> (length msgs) 0))
        (insert "\n" (propertize (format "Messages (%d)\n" (length msgs))
                                 'face 'slender-goal-heading))
        (cl-loop for d across msgs do
                 (let ((beg (point)))
                   (slender-panel--msg-to-text (plist-get d :message))
                   (insert "\n")
                   (when (eql (plist-get d :severity) 1)
                     (add-face-text-property beg (point) 'error t)))))
      (slender-panel--insert-actions)
      (goto-char (min opoint (point-max)))
      (when-let* ((w (get-buffer-window panel)))
        (set-window-start w (min wstart (point-max)) t))
      (slender-panel--paint-pieces panel slender-panel--pieces)
      (run-hooks 'slender-panel-render-hook))))

(defcustom slender-panel-auto-tools t
  "Search for verified suggestions at `sorry' and at errors."
  :type 'boolean :group 'slender)

(defun slender-panel--auto (panel pos tick)
  "Fill PANEL with verified suggestions at POS, while generation TICK is current."
  (with-current-buffer panel (setq slender-panel--actions nil))
  (when (and slender-panel-auto-tools (slender-server-p)
             (or (save-excursion (goto-char pos)
                                 (looking-at-p "sorry\\_>"))
                 (> (length (slender--line-diagnostics (pos-bol) (pos-eol))) 0)))
    (slender-rpc-request
     slender--conn "textDocument/codeAction"
     (list :textDocument (slender-doc-identifier)
           :range (list :start (slender-doc-position pos) :end (slender-doc-position pos))
           :context (list :diagnostics (slender--line-diagnostics (pos-bol) (pos-eol))))
     (lambda (r)
       (when (and (buffer-live-p panel)
                  (= tick (buffer-local-value 'slender-panel--tick panel)))
         (with-current-buffer panel
           (setq slender-panel--actions (slender-panel--accept r))
           (let ((inhibit-read-only t))
             (save-excursion
               (goto-char (point-max))
               (slender-panel--insert-actions)))))))))

(defun slender-panel--insert-actions ()
  "Insert the verified suggestions, if any, at point."
  (when slender-panel--actions
    (insert "\n" (propertize (if (string-prefix-p "✗" (plist-get (car slender-panel--actions) :title))
                                 "This may be false\n"
                               "Verified suggestions (RET applies)\n")
                             'face 'slender-goal-heading))
    (dolist (a slender-panel--actions)
      (let ((title (plist-get a :title)))
        (if (string-prefix-p "✗" title)
            (insert (propertize title 'face 'error) "\n")
          (insert (propertize title 'slender-action a
                              'mouse-face 'highlight 'face 'success)
                  "\n"))))))

(defcustom slender-panel-auto-delay 0.5
  "Seconds of stillness before searching for a way to finish the proof."
  :type 'number :group 'slender)

(defvar-local slender-panel--auto-timer nil "Timer of the proof search.")

(defconst slender-panel--finish-kind "source.slender.finish"
  "Code action kind asking the server to finish the proof from this line.")

(defun slender-panel--accept (actions)
  "Keep the entries of ACTIONS the panel shows."
  (cl-remove-if-not
   (lambda (a) (string-match-p "\\`[✓✗]" (plist-get a :title)))
   (append actions nil)))

(defun slender-panel--search (panel pos tick)
  "Search for a proof at POS and show the result in PANEL for generation TICK."
  (let ((current (lambda ()
                   (and (buffer-live-p panel)
                        (= tick (buffer-local-value 'slender-panel--tick panel))))))
    (when (funcall current)
      (slender-rpc-request
       slender--conn "textDocument/codeAction"
       (list :textDocument (slender-doc-identifier)
             :range (list :start (slender-doc-position pos) :end (slender-doc-position pos))
             :context (list :diagnostics [] :only (vector slender-panel--finish-kind)))
       (lambda (r)
         (when (funcall current)
           (with-current-buffer panel
             (unless slender-panel--actions
               (setq slender-panel--actions (slender-panel--accept r))
               (let ((inhibit-read-only t))
                 (save-excursion
                   (goto-char (point-max))
                   (slender-panel--insert-actions)))))))))))

(defun slender-panel--schedule-search (panel pos tick)
  "Start the proof search for PANEL at POS once point has rested."
  (when slender-panel--auto-timer (cancel-timer slender-panel--auto-timer))
  (let ((buffer (current-buffer)))
    (setq slender-panel--auto-timer
          (run-with-timer slender-panel-auto-delay nil
                          (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (slender-panel--search panel pos tick))))))))

(defun slender-panel--fetch (panel pos)
  "Fill PANEL with the state at POS of the current document."
  (let* ((lsp-pos (slender-doc-position (save-excursion (goto-char pos)
                                                        (slender-doc-goal-point))))
         (params (list :textDocument (slender-doc-identifier) :position lsp-pos))
         (line (plist-get lsp-pos :line))
         (name (buffer-name))
         (doc (current-buffer))
         (tick (with-current-buffer panel (cl-incf slender-panel--tick)))
         (left 3) goals term msgs)
    (cl-flet ((done ()
                (when (and (= 0 (cl-decf left)) (buffer-live-p panel)
                           (= tick (buffer-local-value 'slender-panel--tick panel)))
                  (slender-panel--render panel name line
                                         (plist-get lsp-pos :character) goals term msgs))))
      (slender-panel--auto panel pos tick)
      (slender-rpc-call "Lean.Widget.getInteractiveGoals" params lsp-pos
                        (lambda (r)
                          (setq goals r)
                          (when (and slender-panel-auto-tools
                                     (buffer-local-value 'slender--attached doc)
                                     (with-current-buffer doc (slender-server-p))
                                     (> (length (plist-get r :goals)) 0))
                            ;; Replies run in the process filter, not in the document.
                            (with-current-buffer doc
                              (slender-panel--schedule-search panel pos tick)))
                          (done))
                        (lambda (_) (done)))
      (slender-rpc-call "Lean.Widget.getInteractiveTermGoal" params lsp-pos
                        (lambda (r) (setq term r) (done)) (lambda (_) (done)))
      (slender-rpc-call "Lean.Widget.getInteractiveDiagnostics"
                        (list :lineRange (list :start line :end (1+ line))) lsp-pos
                        (lambda (r) (setq msgs r) (done)) (lambda (_) (done))))))

(defvar-local slender-panel--timer nil "Timer following point.")
(defvar-local slender-panel--last nil "Last (POS . VERSION) fetched.")

(defun slender-panel--update ()
  "Refresh the panel for point now."
  (when-let* ((panel (get-buffer "*slender-goal*")))
    (when (and slender--conn slender--attached (get-buffer-window panel t))
      (unless (buffer-local-value 'slender-panel--pinned panel)
        (slender-doc-flush)
        (setq slender-panel--last (cons (point) slender--version))
        (with-current-buffer panel
          (setq slender-panel--source (window-buffer (selected-window))))
        (slender-panel--fetch panel (point))))))

(defun slender-panel--schedule ()
  "Refresh the panel after a short pause."
  (when (and (get-buffer "*slender-goal*")
             (not (equal slender-panel--last (cons (point) slender--version))))
    (when slender-panel--timer (cancel-timer slender-panel--timer))
    (setq slender-panel--timer
          (run-with-timer slender-panel-delay nil
                          (let ((buffer (current-buffer)))
                            (lambda ()
                              (when (and (buffer-live-p buffer) (eq buffer (current-buffer)))
                                (slender-panel--update))))))))

(defun slender-panel--invalidate ()
  "Refresh after the server state changed."
  (setq slender-panel--last nil)
  (slender-panel--schedule))

(defun slender-panel-enable ()
  "Follow point in this buffer."
  (add-hook 'post-command-hook #'slender-panel--schedule nil t)
  (add-hook 'slender-diag-update-hook #'slender-panel--invalidate nil t)
  (add-hook 'slender-progress-update-hook #'slender-panel--invalidate nil t)
  (add-hook 'kill-buffer-hook #'slender-rpc--stop-session nil t))

(defun slender-panel-toggle ()
  "Show or hide the goal panel."
  (interactive)
  (let* ((panel (slender-panel--buffer)) (w (get-buffer-window panel)))
    (if w (delete-window w)
      (display-buffer panel '((display-buffer-in-side-window)
                              (side . right) (window-width . 0.42)))
      (setq slender-panel--last nil)
      (slender-panel--update))))

(defun slender-panel-pin ()
  "Freeze this panel at its location, or thaw it."
  (interactive)
  (setq slender-panel--pinned (not slender-panel--pinned))
  (when slender-panel--pinned
    (rename-buffer (generate-new-buffer-name
                    (format "*slender-goal %s*" (string-trim header-line-format))) t)
    (let ((source slender-panel--source) (live (slender-panel--buffer)))
      (setq header-line-format (concat header-line-format "  📌 pinned"))
      (display-buffer live '((display-buffer-in-side-window)
                             (side . right) (slot . 1) (window-width . 0.42)))
      (when (buffer-live-p source)
        (with-current-buffer source
          (setq slender-panel--last nil)
          (slender-panel--update)))))
  (force-mode-line-update))

(defun slender-panel--sub ()
  "Return the subterm at point."
  (or (get-text-property (point) 'slender-sub)
      (user-error "No term here")))

(defun slender-panel--doc-call (method params cont)
  "Call RPC METHOD with PARAMS against the source document, continuing with CONT."
  (let ((source slender-panel--source))
    (with-current-buffer source
      (slender-rpc-call method params (slender-doc-position) cont))))

(defun slender-panel-describe ()
  "Act on point: send back a suggestion, expand a trace, or describe a subterm."
  (interactive)
  (cond
   ((get-text-property (point) 'slender-action)
    (slender-panel--send-back (get-text-property (point) 'slender-action)))
   ((get-text-property (point) 'slender-lazy) (slender-panel-expand-trace))
   (t (slender-panel--describe))))

(defun slender-panel--send-back (action)
  "Apply the verified code ACTION to the source document."
  (with-current-buffer slender-panel--source
    (slender--perform-action action)))

(defun slender-panel--describe ()
  "Show type and documentation of the subterm at point."
  (let ((sub (slender-panel--sub)))
    (slender-panel--doc-call
     "Lean.Widget.InteractiveDiagnostics.infoToInteractive" (plist-get sub :info)
     (lambda (r)
       (message "%s%s"
                (with-temp-buffer
                  (when (plist-get r :type) (slender-panel--insert-tagged (plist-get r :type)))
                  (buffer-string))
                (if (plist-get r :doc) (concat "\n" (plist-get r :doc)) ""))))))

(defun slender-panel-explicit ()
  "Rewrite the subterm at point in place with implicit arguments shown."
  (interactive)
  (let* ((sub (slender-panel--sub))
         (range (slender-panel--sub-bounds))
         (panel (current-buffer)))
    (slender-panel--doc-call
     "Lean.Widget.InteractiveDiagnostics.infoToInteractive" (plist-get sub :info)
     (lambda (r)
       (when-let* ((tt (plist-get r :exprExplicit)))
         (with-current-buffer panel
           (let ((inhibit-read-only t))
             (save-excursion
               (delete-region (car range) (cdr range))
               (goto-char (car range))
               (slender-panel--insert-tagged tt)))))))))

(defun slender-panel--sub-bounds ()
  "Return (BEG . END) of the innermost subterm at point."
  (let* ((val (get-text-property (point) 'slender-sub))
         (beg (or (previous-single-property-change (1+ (point)) 'slender-sub) (point-min)))
         (end (or (next-single-property-change (point) 'slender-sub) (point-max))))
    (ignore val)
    (cons beg end)))

(defun slender-panel-goto ()
  "Jump to the definition of the subterm at point."
  (interactive)
  (let ((sub (slender-panel--sub)))
    (slender-panel--doc-call
     "Lean.Widget.getGoToLocation"
     (list :kind "definition" :info (plist-get sub :info))
     (lambda (r)
       (when (and r (> (length r) 0))
         (let* ((loc (aref r 0))
                (uri (or (plist-get loc :targetUri) (plist-get loc :uri)))
                (range (or (plist-get loc :targetSelectionRange) (plist-get loc :range))))
           (xref-push-marker-stack)
           (find-file (url-unhex-string (string-remove-prefix "file://" uri)))
           (goto-char (slender-doc-pos* range))))))))

(defun slender-doc-pos* (range)
  "Return the position of the start of RANGE in the current buffer."
  (slender-doc-pos (plist-get range :start)))

(defun slender-panel-refresh ()
  "Redraw this panel."
  (interactive)
  (when (buffer-live-p slender-panel--source)
    (with-current-buffer slender-panel--source
      (setq slender-panel--last nil)
      (slender-panel--update))))

(defmacro slender-panel--deftoggle (name var)
  "Define command NAME toggling VAR."
  `(defun ,name ()
     ,(format "Toggle `%s'." var)
     (interactive)
     (setq ,var (not ,var))
     (slender-panel-refresh)))

(slender-panel--deftoggle slender-panel-toggle-instances slender-panel-hide-instances)
(slender-panel--deftoggle slender-panel-toggle-types slender-panel-hide-types)
(slender-panel--deftoggle slender-panel-toggle-values slender-panel-hide-values)

(defvar-keymap slender-panel-mode-map
  :doc "Keys of the goal panel."
  "RET" #'slender-panel-describe
  "<mouse-1>" #'slender-panel-describe
  "M-." #'slender-panel-goto
  "e" #'slender-panel-explicit
  "p" #'slender-panel-pin
  "g" #'slender-panel-refresh
  "i" #'slender-panel-toggle-instances
  "t" #'slender-panel-toggle-types
  "l" #'slender-panel-toggle-values)

(define-derived-mode slender-panel-mode special-mode "Slender-Goal"
  "Proof state at point."
  (setq-local truncate-lines nil word-wrap t))

(provide 'slender-panel)
;;; slender-panel.el ends here
