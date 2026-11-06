;;; slender-nav.el --- LSP language features for slender  -*- lexical-binding: t; -*-

;;; Commentary:

;; Features plug into the standard Emacs interfaces, never parallel ones: ElDoc, xref,
;; `completion-at-point-functions', imenu, Flymake.  Hence Vertico, Corfu, Consult,
;; Embark and Marginalia work with no glue beyond the completion categories.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'eldoc)
(require 'xref)
(require 'imenu)
(require 'slender-rpc)
(require 'slender-doc)

(defvar slender-diag--items)
(declare-function slender-require-server "slender-panel")

(defun slender--file-of-uri (uri)
  "Return the file name of URI."
  (url-unhex-string (string-remove-prefix "file://" uri)))

(defun slender--buffer-of-file (file)
  "Return a buffer visiting FILE without selecting it."
  (or (find-buffer-visiting file) (find-file-noselect file)))

(defun slender--position-in-file (file range)
  "Return (LINE . COLUMN) at the start of RANGE; FILE names the text."
  (ignore file)
  (let ((start (plist-get range :start)))
    (cons (1+ (plist-get start :line)) (plist-get start :character))))

;;; Hover and signature help

(defun slender--markup (content)
  "Return display text for the hover CONTENT."
  (let ((text (if (stringp content) content (plist-get content :value))))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "^```[a-z]*\n?" nil t) (replace-match ""))
      (goto-char (point-min))
      (while (re-search-forward "^\\*\\*\\*$" nil t) (replace-match ""))
      (buffer-string))))

(defun slender--eldoc-hover (callback &rest _)
  "ElDoc function showing hover information through CALLBACK."
  (when slender--attached
    (slender-doc-flush)
    (slender-rpc-request
     slender--conn "textDocument/hover" (slender-doc-position-params)
     (lambda (r)
       (funcall callback (and r (string-trim (slender--markup (plist-get r :contents)))))))
    t))

(defun slender--eldoc-signature (callback &rest _)
  "ElDoc function showing signature help through CALLBACK."
  (when (and slender--attached (eq (char-before) ?\s))
    (slender-rpc-request
     slender--conn "textDocument/signatureHelp" (slender-doc-position-params)
     (lambda (r)
       (when (and r (> (length (plist-get r :signatures)) 0))
         (funcall callback (plist-get (aref (plist-get r :signatures) 0) :label)))))
    t))

;;; xref

(defun slender--xref-backend () 'slender)

(defun slender--xref-of-location (loc)
  "Return an xref for the Location or LocationLink LOC."
  (let* ((uri (or (plist-get loc :targetUri) (plist-get loc :uri)))
         (range (or (plist-get loc :targetSelectionRange) (plist-get loc :range)))
         (file (slender--file-of-uri uri))
         (pos (slender--position-in-file file range))
         (summary (let ((b (find-buffer-visiting file)))
                    (if b
                        (with-current-buffer b
                          (save-excursion
                            (goto-char (point-min))
                            (forward-line (1- (car pos)))
                            (buffer-substring (pos-bol) (pos-eol))))
                      (file-name-nondirectory file)))))
    (xref-make summary (xref-make-file-location file (car pos) (cdr pos)))))

(defun slender--xrefs (method &optional extra)
  "Return xrefs from METHOD at point with EXTRA params."
  (slender-doc-flush)
  (let ((r (slender-rpc-request-sync slender--conn method
                                     (append (slender-doc-position-params) extra) 10)))
    (cond ((null r) nil)
          ((vectorp r) (mapcar #'slender--xref-of-location r))
          (t (list (slender--xref-of-location r))))))

(cl-defmethod xref-backend-identifier-at-point ((_ (eql slender)))
  (propertize (or (thing-at-point 'symbol t) "") 'slender-pos (point)))

(cl-defmethod xref-backend-definitions ((_ (eql slender)) _id)
  (slender--xrefs "textDocument/definition"))

(cl-defmethod xref-backend-references ((_ (eql slender)) _id)
  (slender--xrefs "textDocument/references"
                  (list :context (list :includeDeclaration t))))

(cl-defmethod xref-backend-identifier-completion-table ((_ (eql slender))) nil)

(cl-defmethod xref-backend-apropos ((_ (eql slender)) pattern)
  (let ((r (slender-rpc-request-sync slender--conn "workspace/symbol"
                                     (list :query pattern) 10)))
    (cl-map 'list
            (lambda (s)
              (let ((loc (plist-get s :location)))
                (xref-make (plist-get s :name)
                           (let ((pos (slender--position-in-file nil (plist-get loc :range))))
                             (xref-make-file-location
                              (slender--file-of-uri (plist-get loc :uri))
                              (car pos) (cdr pos))))))
            r)))

(defun slender-goto-type-definition ()
  "Jump to the definition of the type of the term at point."
  (interactive)
  (let ((xrefs (slender--xrefs "textDocument/typeDefinition")))
    (xref-show-xrefs (lambda () xrefs) nil)))

;;; Completion

(defconst slender--completion-kinds
  '((1 . text) (2 . method) (3 . function) (4 . constructor) (5 . field) (6 . variable)
    (7 . class) (8 . interface) (9 . module) (10 . property) (13 . enum) (14 . keyword)
    (21 . constant) (22 . struct) (23 . event) (24 . operator) (25 . type-parameter)))

(defun slender--completion-candidates ()
  "Return completion candidates at point, cancelling on user input."
  (slender-doc-flush)
  (let* ((items nil) (done nil)
         (id (slender-rpc-request slender--conn "textDocument/completion"
                                  (slender-doc-position-params)
                                  (lambda (r) (setq items r done t))
                                  (lambda (_) (setq done t)))))
    (while (and (not done) (not (input-pending-p)))
      (accept-process-output nil 0.005))
    (unless done (slender-rpc-cancel slender--conn id))
    (when items
      (let ((sorted (sort (append (plist-get items :items) nil)
                          (lambda (a b)
                            (string< (or (plist-get a :sortText) (plist-get a :label))
                                     (or (plist-get b :sortText) (plist-get b :label)))))))
        (mapcar (lambda (item)
                  (propertize (plist-get item :label) 'slender-item item))
                sorted)))))

(defun slender--capf ()
  "Completion at point."
  (when slender--attached
    (let* ((bounds (or (bounds-of-thing-at-point 'symbol) (cons (point) (point))))
           (table nil) (fetched nil) (buffer (current-buffer)))
      (list (car bounds) (cdr bounds)
            (lambda (string pred action)
              (if (eq action 'metadata)
                  '(metadata (category . lean-symbol)
                             (display-sort-function . identity))
                (unless fetched
                  (setq table (with-current-buffer buffer (slender--completion-candidates))
                        fetched t))
                (complete-with-action action table string pred)))
            :exclusive 'no
            :company-kind
            (lambda (c)
              (alist-get (plist-get (get-text-property 0 'slender-item c) :kind)
                         slender--completion-kinds))
            :annotation-function
            (lambda (c)
              (when-let* ((d (plist-get (get-text-property 0 'slender-item c) :detail)))
                (concat " : " d)))
            :company-doc-buffer
            (lambda (c)
              (with-current-buffer (get-buffer-create " *slender-doc*")
                (erase-buffer)
                (let ((r (with-current-buffer buffer
                           (slender-rpc-request-sync
                            slender--conn "completionItem/resolve"
                            (get-text-property 0 'slender-item c) 3))))
                  (when-let* ((doc (plist-get r :documentation)))
                    (insert (slender--markup doc))))
                (current-buffer)))))))

;;; Edits

(defun slender--apply-text-edits (edits)
  "Apply LSP text EDITS to the current buffer as one undo step."
  (let ((sorted (sort (cl-map 'list
                              (lambda (e)
                                (let ((r (slender-doc-range (plist-get e :range))))
                                  (list (car r) (cdr r) (plist-get e :newText))))
                              edits)
                      (lambda (a b) (> (car a) (car b))))))
    (atomic-change-group
      (save-excursion
        (dolist (e sorted)
          (goto-char (nth 0 e))
          (delete-region (nth 0 e) (nth 1 e))
          (insert (nth 2 e)))))))

(defun slender--apply-workspace-edit (edit)
  "Apply the WorkspaceEdit EDIT."
  (cl-flet ((apply-to (uri edits)
              (with-current-buffer (slender--buffer-of-file (slender--file-of-uri uri))
                (slender--apply-text-edits edits))))
    (if-let* ((changes (plist-get edit :documentChanges)))
        (cl-loop for c across changes
                 do (apply-to (plist-get (plist-get c :textDocument) :uri)
                              (plist-get c :edits)))
      (cl-loop for (key edits) on (plist-get edit :changes) by #'cddr
               do (apply-to (substring (symbol-name key) 1) edits)))))

(defun slender-rename (name)
  "Rename the symbol at point to NAME."
  (interactive
   (progn
     (slender-doc-flush)
     (slender-rpc-request-sync slender--conn "textDocument/prepareRename"
                               (slender-doc-position-params) 5)
     (list (read-string "Rename to: " (thing-at-point 'symbol t)))))
  ;; A rename reads the references of the whole project: never wait for it.
  (let ((buffer (current-buffer)))
    (message "Renaming…")
    (slender-rpc-request
     slender--conn "textDocument/rename"
     (append (slender-doc-position-params) (list :newName name))
     (lambda (edit)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (slender--apply-workspace-edit edit)
           (message "Renamed to %s" name))))
     (lambda (e) (message "Rename failed: %s" (plist-get e :message))))))

(defun slender--line-diagnostics (beg end)
  "Return raw diagnostics overlapping BEG..END."
  (vconcat
   (cl-remove-if-not
    (lambda (d) (let ((r (slender-doc-range (plist-get d :range))))
                  (and (<= (car r) end) (>= (cdr r) beg))))
    slender-diag--items)))

(defun slender--code-actions (beg end)
  "Return code actions for BEG..END."
  (slender-doc-flush)
  (let ((r (slender-rpc-request-sync
            slender--conn "textDocument/codeAction"
            (list :textDocument (slender-doc-identifier)
                  :range (list :start (slender-doc-position beg)
                               :end (slender-doc-position end))
                  :context (list :diagnostics (slender--line-diagnostics beg end)))
            10)))
    (append r nil)))

(defun slender--perform-action (action)
  "Resolve and apply the code ACTION."
  (let ((action (if (plist-get action :edit) action
                  (slender-rpc-request-sync slender--conn "codeAction/resolve" action 10))))
    (slender--apply-workspace-edit (plist-get action :edit))))

(defun slender-code-action (beg end)
  "Pick and apply a code action over BEG..END."
  (interactive (if (use-region-p) (list (region-beginning) (region-end))
                 (list (point) (point))))
  (let* ((actions (or (slender--code-actions beg end)
                      ;; The error is often elsewhere on the line than point.
                      (slender--code-actions (pos-bol) (pos-eol))
                      (cl-loop for pos in (mapcar (lambda (d)
                                                    (car (slender-doc-range (plist-get d :range))))
                                                  (slender--line-diagnostics (pos-bol) (pos-eol)))
                               append (slender--code-actions pos pos))))
         (titles (mapcar (lambda (a) (cons (plist-get a :title) a)) actions)))
    (unless titles (user-error "No code actions here"))
    (slender--perform-action
     (cdr (assoc (if (cdr titles)
                     (completing-read (format-prompt "Action" (caar titles))
                                      titles nil t nil nil (caar titles))
                   (caar titles))
                 titles)))))

(defun slender--verified-actions ()
  "Return the verified fixes for the current line."
  (cl-remove-if-not (lambda (a) (string-prefix-p "✓" (plist-get a :title)))
                    (slender--code-actions (pos-bol) (pos-eol))))

(defun slender-error-on-line-p ()
  "Return non-nil when this line has an error."
  (cl-some (lambda (d) (eql (plist-get d :severity) 1))
           (slender--line-diagnostics (pos-bol) (pos-eol))))

(defun slender-fix ()
  "Fix this line with a verified fix.
One fix applies at once, several are offered in the minibuffer.  Every
fix was elaborated first, so none leaves an error or `sorry' behind."
  (interactive)
  (slender-require-server)
  (let* ((actions (slender--verified-actions))
         (titles (mapcar (lambda (a) (cons (string-trim-left (plist-get a :title) "✓ ") a))
                         actions)))
    (pcase titles
      ('nil (message "No verified fix for this line"))
      (`(,only)
       (slender--perform-action (cdr only))
       (message "Fixed: %s" (car only)))
      (_ (slender--perform-action
          (cdr (assoc (completing-read (format-prompt "Fix" (caar titles))
                                       titles nil t nil nil (caar titles))
                      titles)))))))

;;; Highlights

;; No background: in many themes `highlight' has the colour of the cursor, which then
;; disappears among the occurrences, and it would cover the semantic colours as well.
(defface slender-highlight '((t :underline t)) "Other uses of the symbol at point."
  :group 'slender-faces)

(defvar-local slender--highlights nil "Overlays of the symbol at point.")
(defvar-local slender--highlight-timer nil "Idle timer of highlights.")

(defun slender--highlight-now (buffer)
  "Request symbol highlights in BUFFER."
  (when (and (eq buffer (current-buffer)) slender--attached)
    (slender-doc-flush)
    (slender-rpc-request
     slender--conn "textDocument/documentHighlight" (slender-doc-position-params)
     (lambda (r)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (mapc #'delete-overlay slender--highlights)
           (setq slender--highlights
                 (cl-map 'list
                         (lambda (h)
                           (let* ((range (slender-doc-range (plist-get h :range)))
                                  (o (make-overlay (car range) (cdr range))))
                             (overlay-put o 'face 'slender-highlight)
                             o))
                         r))))))))

;;; Inlay hints

(defface slender-inlay '((t :inherit shadow :height 0.85)) "Inlay hints." :group 'slender-faces)

(defvar-local slender--inlays nil "Overlays of inlay hints.")

(defun slender--inlay-label (label)
  "Return the string of LABEL."
  (if (stringp label) label
    (mapconcat (lambda (p) (plist-get p :value)) label "")))

(defvar-local slender--inlay-timer nil "Timer coalescing inlay requests.")

(defun slender--inlay-schedule ()
  "Fetch inlay hints once diagnostics stop arriving."
  (unless slender--inlay-timer
    (setq slender--inlay-timer
          (run-with-timer 0.3 nil
                          (let ((buffer (current-buffer)))
                            (lambda ()
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (setq slender--inlay-timer nil)
                                  (slender-inlay-refresh)))))))))

(defun slender-inlay-refresh ()
  "Fetch inlay hints of the visible window."
  (when (and slender--attached (get-buffer-window))
    (let ((buffer (current-buffer)) (w (get-buffer-window)))
      (slender-rpc-request
       slender--conn "textDocument/inlayHint"
       (list :textDocument (slender-doc-identifier)
             :range (list :start (slender-doc-position (window-start w))
                          :end (slender-doc-position (window-end w t))))
       (lambda (r)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (mapc #'delete-overlay slender--inlays)
             (setq slender--inlays
                   (cl-map 'list
                           (lambda (h)
                             (let* ((pos (slender-doc-pos (plist-get h :position)))
                                    (o (make-overlay pos pos)))
                               (overlay-put o 'after-string
                                            (propertize (slender--inlay-label (plist-get h :label))
                                                        'face 'slender-inlay))
                               o))
                           r)))))))))

;;; Folding

(defvar-local slender--folds nil "Overlays hiding folded regions.")

(defun slender-fold-toggle ()
  "Toggle the innermost foldable range at point."
  (interactive)
  (slender-doc-flush)
  (let* ((line (1- (line-number-at-pos)))
         (ranges (slender-rpc-request-sync
                  slender--conn "textDocument/foldingRange"
                  (list :textDocument (slender-doc-identifier)) 5))
         (best (cl-loop for r across ranges
                        when (<= (plist-get r :startLine) line (plist-get r :endLine))
                        minimize (- (plist-get r :endLine) (plist-get r :startLine)) into size
                        and collect r into hits
                        finally return
                        (cl-find size hits :key (lambda (r) (- (plist-get r :endLine)
                                                               (plist-get r :startLine)))))))
    (when best
      (let* ((beg (save-excursion (goto-char (point-min))
                                  (forward-line (plist-get best :startLine)) (pos-eol)))
             (end (save-excursion (goto-char (point-min))
                                  (forward-line (plist-get best :endLine)) (pos-eol)))
             (existing (cl-find-if (lambda (o) (overlay-get o 'slender-fold))
                                   (overlays-at (1+ beg)))))
        (if existing (delete-overlay existing)
          (let ((o (make-overlay beg end)))
            (overlay-put o 'slender-fold t)
            (overlay-put o 'invisible t)
            (overlay-put o 'display " …")
            (push o slender--folds)))))))

;;; Symbols

(defun slender--imenu-entries (symbols)
  "Turn DocumentSymbol vector SYMBOLS into an imenu index."
  (cl-map 'list
          (lambda (s)
            (let ((pos (slender-doc-pos (plist-get (plist-get s :selectionRange) :start)))
                  (kids (plist-get s :children)))
              (if (and kids (> (length kids) 0))
                  (cons (plist-get s :name)
                        (cons (cons "" pos) (slender--imenu-entries kids)))
                (cons (plist-get s :name) pos))))
          symbols))

(defun slender--imenu ()
  "Imenu index from the server."
  (slender-doc-flush)
  (slender--imenu-entries
   (slender-rpc-request-sync slender--conn "textDocument/documentSymbol"
                             (list :textDocument (slender-doc-identifier)) 10)))

;;; Call hierarchy

(defun slender--call-tree (item direction depth)
  "Insert callers or callees of ITEM per DIRECTION to DEPTH."
  (let* ((method (if (eq direction 'in) "callHierarchy/incomingCalls"
                   "callHierarchy/outgoingCalls"))
         (calls (slender-rpc-request-sync slender--conn method (list :item item) 15)))
    (cl-loop
     for c across calls do
     (let* ((other (or (plist-get c :from) (plist-get c :to)))
            (start (plist-get (plist-get other :selectionRange) :start)))
       (insert (make-string (* 2 depth) ?\s))
       (insert-text-button
        (plist-get other :name) 'action
        (lambda (_)
          (find-file-other-window (slender--file-of-uri (plist-get other :uri)))
          (goto-char (slender-doc-pos start))))
       (insert "\n")
       (when (< depth 2) (slender--call-tree other direction (1+ depth)))))))

(defun slender-call-hierarchy (&optional outgoing)
  "Show callers of the symbol at point, or callees with prefix OUTGOING."
  (interactive "P")
  (slender-doc-flush)
  (let* ((conn slender--conn)
         (items (slender-rpc-request-sync conn "textDocument/prepareCallHierarchy"
                                          (slender-doc-position-params) 10)))
    (unless (and items (> (length items) 0)) (user-error "Nothing to show here"))
    (let ((buffer (get-buffer-create "*slender-calls*")))
      (with-current-buffer buffer
        (let ((inhibit-read-only t) (slender--conn conn))
          (erase-buffer)
          (insert (plist-get (aref items 0) :name) "\n")
          (slender--call-tree (aref items 0) (if outgoing 'out 'in) 1)
          (special-mode)))
      (pop-to-buffer buffer))))

;;; Spelling

(defun slender--spell-word-p ()
  "Flyspell predicate: spell check prose, never code.
Comments and strings are found through the syntax table, so this also
holds before the server answers."
  (let ((state (syntax-ppss)))
    (or (nth 3 state) (nth 4 state))))

;;; Enable

(defun slender-nav-enable ()
  "Wire language features into this buffer."
  (setq-local flyspell-generic-check-word-predicate #'slender--spell-word-p)
  (add-hook 'xref-backend-functions #'slender--xref-backend nil t)
  ;; The server resolves the position of point; a typed name would mean nothing to it.
  (setq-local xref-prompt-for-identifier nil)
  (add-hook 'completion-at-point-functions #'slender--capf nil t)
  (add-hook 'eldoc-documentation-functions #'slender--eldoc-hover nil t)
  (add-hook 'eldoc-documentation-functions #'slender--eldoc-signature nil t)
  ;; `global-eldoc-mode' decided at mode start, before these functions existed.
  (eldoc-mode 1)
  ;; Lean docstrings run long: one line here, the rest in `eldoc-doc-buffer'.
  (setq-local eldoc-echo-area-use-multiline-p 1)
  (setq-local imenu-create-index-function #'slender--imenu)
  (add-hook 'slender-diag-update-hook #'slender--inlay-schedule nil t)
  (setq slender--highlight-timer
        (run-with-idle-timer 0.25 t
                             (let ((buffer (current-buffer)))
                               (lambda ()
                                 (if (buffer-live-p buffer)
                                     (slender--highlight-now buffer)
                                   (cancel-timer slender--highlight-timer)))))))

(provide 'slender-nav)
;;; slender-nav.el ends here
