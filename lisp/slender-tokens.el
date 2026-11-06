;;; slender-tokens.el --- semantic tokens for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tokens live in `slender-tok--lines', a vector indexed by line whose elements are
;; lists of (COL LEN . FACES) in UTF-16 columns.  That shape gives three properties
;; that a flat token array does not:
;;
;; - painting is per line, driven by jit-lock, so only displayed text costs anything
;; - an edit updates the structure at once, so highlighting tracks typing before any
;;   server reply arrives
;; - a response is diffed per line, so only lines that really changed repaint

;;; Code:

(require 'cl-lib)
(require 'jit-lock)
(require 'slender-rpc)
(require 'slender-doc)

(defvar slender-progress)

(defgroup slender-faces nil
  "Faces of semantic tokens."
  :group 'slender)

(defmacro slender-tok--deffaces (&rest specs)
  "Define one face per (NAME INHERIT DOC) in SPECS."
  `(progn
     ,@(mapcar (pcase-lambda (`(,name ,inherit ,doc))
                 `(defface ,name '((t :inherit ,inherit)) ,doc :group 'slender-faces))
               specs)))

(slender-tok--deffaces
 (slender-keyword font-lock-keyword-face "Keywords.")
 (slender-variable font-lock-variable-use-face "Local variables.")
 (slender-property font-lock-property-use-face "Fields and projections.")
 (slender-function font-lock-function-call-face "Functions.")
 (slender-method font-lock-function-call-face "Dot-notation calls.")
 (slender-namespace font-lock-constant-face "Namespaces.")
 (slender-type font-lock-type-face "Types.")
 (slender-class font-lock-type-face "Classes.")
 (slender-enum font-lock-type-face "Enumerations.")
 (slender-interface font-lock-type-face "Interfaces.")
 (slender-struct font-lock-type-face "Structures.")
 (slender-type-parameter font-lock-type-face "Universe and type parameters.")
 (slender-parameter font-lock-variable-name-face "Parameters.")
 (slender-enum-member font-lock-constant-face "Constructors.")
 (slender-event font-lock-builtin-face "Events.")
 (slender-macro font-lock-preprocessor-face "Macros and tactics.")
 (slender-modifier font-lock-builtin-face "Modifiers.")
 (slender-comment font-lock-comment-face "Comments.")
 (slender-string font-lock-string-face "Strings.")
 (slender-number font-lock-number-face "Numbers.")
 (slender-regexp font-lock-regexp-face "Regular expressions.")
 (slender-operator font-lock-operator-face "Operators.")
 (slender-decorator font-lock-preprocessor-face "Attributes.")
 (slender-sorry error "Sorry and friends.")
 (slender-theorem font-lock-function-name-face "Theorems.")
 (slender-instance font-lock-type-face "Instances.")
 (slender-axiom font-lock-warning-face "Axioms.")
 (slender-tactic font-lock-builtin-face "Tactics."))

(defface slender-mod-declaration '((t :weight bold)) "Declaration sites." :group 'slender-faces)
(defface slender-mod-deprecated '((t :strike-through t)) "Deprecated." :group 'slender-faces)
(defface slender-mod-implicit '((t :slant italic)) "Implicit binders." :group 'slender-faces)
(defface slender-mod-documentation '((t :underline t)) "Doc references." :group 'slender-faces)
(defface slender-mod-unsafe '((t :underline (:style wave))) "Unsafe or partial." :group 'slender-faces)

(defconst slender-tok--type-faces
  '(("keyword" . slender-keyword) ("variable" . slender-variable)
    ("property" . slender-property) ("function" . slender-function)
    ("namespace" . slender-namespace) ("type" . slender-type) ("class" . slender-class)
    ("enum" . slender-enum) ("interface" . slender-interface) ("struct" . slender-struct)
    ("typeParameter" . slender-type-parameter) ("parameter" . slender-parameter)
    ("enumMember" . slender-enum-member) ("event" . slender-event)
    ("method" . slender-method) ("macro" . slender-macro) ("modifier" . slender-modifier)
    ("comment" . slender-comment) ("string" . slender-string) ("number" . slender-number)
    ("regexp" . slender-regexp) ("operator" . slender-operator)
    ("decorator" . slender-decorator) ("leanSorryLike" . slender-sorry)
    ("theorem" . slender-theorem) ("instance" . slender-instance)
    ("axiom" . slender-axiom) ("tactic" . slender-tactic))
  "Face of each legend token type.")

(defconst slender-tok--mod-faces
  '(("declaration" . slender-mod-declaration) ("deprecated" . slender-mod-deprecated)
    ("implicit" . slender-mod-implicit) ("documentation" . slender-mod-documentation)
    ("unsafe" . slender-mod-unsafe))
  "Face of each legend token modifier.  Modifiers absent here do not paint.")

(defvar-local slender-tok--lines nil "Vector of token lists indexed by line.")
(defvar-local slender-tok--astral nil "Non-nil when the buffer holds characters above U+FFFF.")
(defvar-local slender-tok--pending nil "(BEG-LINE BEG-COL END-LINE END-COL) of a change.")
(defvar-local slender-tok--request nil "Id of the request in flight.")
(defvar-local slender-tok--timer nil "Debounce timer.")
(defvar-local slender-tok--result-id nil "Id of the last result.")
(defvar-local slender-tok--stale nil "Non-nil when tokens may lag the buffer.")
(defvar-local slender-tok-stats nil "Plist of timing data for the last response.")

(defvar slender-tok-debounce 0.05
  "Seconds between the last edit and the token request.
Edits are tracked on the client, so waiting costs nothing visible, while
fetching between keys costs a repaint right when the next key is due.")

(defun slender-tok--decoder (conn)
  "Return (TYPES . MODS) face vectors for the legend of CONN."
  (or (plist-get (slender-conn-plist conn) :tok-decoder)
      (let* ((legend (plist-get (plist-get (slender-conn-capabilities conn)
                                           :semanticTokensProvider)
                                :legend))
             (types (cl-map 'vector (lambda (n) (alist-get n slender-tok--type-faces
                                                           nil nil #'equal))
                            (plist-get legend :tokenTypes)))
             (mods (cl-map 'vector (lambda (n) (alist-get n slender-tok--mod-faces
                                                          nil nil #'equal))
                           (plist-get legend :tokenModifiers)))
             (decoder (list types mods (make-hash-table :test #'eql))))
        (setf (slender-conn-plist conn)
              (plist-put (slender-conn-plist conn) :tok-decoder decoder))
        decoder)))

(defun slender-tok--face (decoder type bits)
  "Return the face list of TYPE with modifier BITS under DECODER, memoized."
  (let* ((key (+ type (ash bits 8)))
         (cache (nth 2 decoder))
         (hit (gethash key cache 'none)))
    (if (not (eq hit 'none)) hit
      (let ((face (and (< type (length (nth 0 decoder))) (aref (nth 0 decoder) type)))
            (mods (nth 1 decoder))
            (extra nil) (i 0))
        (while (< i (length mods))
          (when (and (/= 0 (logand bits (ash 1 i))) (aref mods i))
            (push (aref mods i) extra))
          (cl-incf i))
        (puthash key (cond ((and face extra) (cons face extra))
                           (face (list face))
                           (t extra))
                 cache)))))

(defun slender-tok--decode (data decoder nlines)
  "Turn relative token DATA into a line vector of NLINES lines using DECODER."
  (let ((lines (make-vector nlines nil))
        (line 0) (col 0) (i 0) (n (length data)) (acc nil))
    (while (< i n)
      (let ((dl (aref data i)) (dc (aref data (+ i 1))))
        (when (> dl 0)
          (when (and acc (< line nlines)) (aset lines line (nreverse acc)))
          (setq acc nil line (+ line dl) col 0))
        (setq col (+ col dc))
        (let ((face (slender-tok--face decoder (aref data (+ i 3)) (aref data (+ i 4)))))
          (when face (push (cons col (cons (aref data (+ i 2)) face)) acc)))
        (setq i (+ i 5))))
    (when (and acc (< line nlines)) (aset lines line (nreverse acc)))
    (cons lines line)))

(defsubst slender-tok--goto-col (bol col astral)
  "Return the buffer position of UTF-16 column COL on the line at BOL.
ASTRAL non-nil selects the slow path through characters above U+FFFF."
  (if (not astral) (+ bol col)
    (save-excursion
      (goto-char bol)
      (let ((left col) (eol (pos-eol)))
        (while (and (> left 0) (< (point) eol))
          (setq left (- left (if (> (char-after) #xFFFF) 2 1)))
          (forward-char 1))
        (point)))))

(defun slender-tok--fontify (beg end)
  "Jit-lock function: paint tokens over BEG..END."
  (when slender-tok--lines
    (save-excursion
      (save-restriction
        (widen)
        (goto-char beg)
        (let ((inhibit-field-text-motion t)
              (line (1- (line-number-at-pos beg t)))
              (nlines (length slender-tok--lines))
              (astral slender-tok--astral)
              (bol (pos-bol)))
          (goto-char bol)
          (with-silent-modifications
            (while (and (< line nlines) (< bol end))
              (dolist (tok (aref slender-tok--lines line))
                (let* ((s (slender-tok--goto-col bol (car tok) astral))
                       (e (slender-tok--goto-col bol (+ (car tok) (cadr tok)) astral))
                       (eol (pos-eol)))
                  ;; A token knows better than font-lock, so it replaces the face.  A
                  ;; plain symbol is what redisplay merges fastest.
                  (put-text-property (min s (point-max)) (min (max e s) eol (point-max))
                                     'face (let ((faces (cddr tok)))
                                             (if (cdr faces) faces (car faces))))))
              (setq line (1+ line))
              (if (= 0 (forward-line 1))
                  (setq bol (point))
                (setq bol end)))))))
    `(jit-lock-bounds ,beg . ,end)))

(defun slender-tok--refontify-lines (first last)
  "Mark lines FIRST..LAST, zero based, for repainting."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line first)
      (let ((beg (point)))
        (forward-line (1+ (- last first)))
        (jit-lock-refontify beg (point))))))

(defun slender-tok--adopt (new last-line)
  "Replace tokens up to LAST-LINE with vector NEW, repainting differences.
Lines beyond LAST-LINE keep their tokens: a partial response from Lean
covers only the finished prefix, and blanking the rest would flash on
every edit."
  (let* ((old slender-tok--lines)
         (first nil) (final nil) (n (length new))
         (limit (min n (1+ last-line)))
         (i 0))
    (if (or (null old) (/= (length old) n))
        (progn (setq slender-tok--lines new first 0 final (1- n)))
      (while (< i limit)
        (let ((a (aref old i)) (b (aref new i)))
          (unless (equal a b)
            (aset old i b)
            (setq first (or first i) final i)))
        (setq i (1+ i))))
    (when first (slender-tok--refontify-lines first final))
    (and first (1+ (- final first)))))

(defun slender-tok--patch (patch decoder)
  "Install the changed lines PATCH using DECODER.  Return lines repainted."
  (let* ((start (plist-get patch :start))
         (data (plist-get patch :data))
         (v slender-tok--lines)
         (n (length v))
         (span (let ((lines 1) (i 0) (len (length data)))
                 (while (< i len) (setq lines (+ lines (aref data i)) i (+ i 5)))
                 (min lines (- n start))))
         (decoded (slender-tok--decode data decoder span))
         (fresh (car decoded))
         (stop (min n (cond ((plist-get patch :stop))
                            ((plist-get patch :toEnd) n)
                            (t (+ start (cdr decoded) 1)))))
         (first nil) (final nil) (i start))
    (while (< i stop)
      (let ((b (and (< (- i start) (length fresh)) (aref fresh (- i start)))))
        (unless (equal (aref v i) b)
          (aset v i b)
          (setq first (or first i) final i)))
      (setq i (1+ i)))
    (when first (slender-tok--refontify-lines first final))
    (and first (1+ (- final first)))))

(defun slender-tok--astral-p ()
  "Return non-nil when the buffer has a character above U+FFFF."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (skip-chars-forward "\u0000-￿")
      (not (eobp)))))

(defun slender-tok--handle (buffer version t0 result)
  "Install RESULT, requested at T0 for VERSION of BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq slender-tok--request nil)
      (let ((t1 (float-time)) (data (plist-get result :data))
            (patch (plist-get result :lines)))
        (if (not (= version slender--version))
            (slender-tok-schedule)
          ;; Only an applied result may become the base of the next patch.
          (setq slender-tok--result-id (plist-get result :resultId)
                slender-tok--stale nil
                slender-tok--astral (slender-tok--astral-p))
          (let* ((decoder (slender-tok--decoder slender--conn))
                 (changed
                  (if (and patch slender-tok--lines)
                      (slender-tok--patch patch decoder)
                    (pcase-let* ((nlines (1+ (count-lines (point-min) (point-max))))
                                 (`(,new . ,last) (slender-tok--decode data decoder nlines)))
                      (slender-tok--adopt new last)))))
            (setq slender-tok-stats
                  (list :tokens (if patch (/ (length (plist-get patch :data)) 5)
                                  (/ (length data) 5))
                        :changed changed
                        :wait-ms (* 1000 (- t1 t0))
                        :apply-ms (* 1000 (- (float-time) t1))))
            (run-hooks 'slender-tok-update-hook)))))))

(defvar slender-tok-update-hook nil
  "Run in the document buffer after new tokens were adopted.")

(defun slender-tok--lines-p ()
  "Return non-nil when a line patch can be requested."
  (and slender-tok--result-id slender-tok--lines
       (plist-get (plist-get (plist-get (slender-conn-capabilities slender--conn)
                                        :semanticTokensProvider)
                             :full)
                  :delta)))

(defun slender-tok-request ()
  "Ask the server for the tokens of the current buffer."
  (when slender--conn
    (slender-doc-flush)
    (when slender-tok--request
      (slender-rpc-cancel slender--conn slender-tok--request))
    (let ((buffer (current-buffer)) (version slender--version) (t0 (float-time)))
      (setq slender-tok--request
            (slender-rpc-request
             slender--conn
             (if (slender-tok--lines-p) "textDocument/semanticTokens/full/delta"
               "textDocument/semanticTokens/full")
             (if (slender-tok--lines-p)
                 (list :textDocument (list :uri slender--uri)
                       :previousResultId slender-tok--result-id :slenderLines t)
               (list :textDocument (list :uri slender--uri)))
             (lambda (r) (slender-tok--handle buffer version t0 r))
             (lambda (_e)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq slender-tok--request nil)
                   (when slender-tok--stale (slender-tok-schedule))))))))))

(defun slender-tok-schedule ()
  "Request tokens after a short pause."
  (when slender-tok--timer (cancel-timer slender-tok--timer))
  (setq slender-tok--timer
        (run-with-timer slender-tok-debounce nil
                        (let ((buffer (current-buffer)))
                          (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (setq slender-tok--timer nil)
                                (slender-tok-request))))))))

(defun slender-tok--shift (tokens col delta)
  "Move TOKENS at or after COL by DELTA columns; grow the token containing COL."
  (let (out)
    (dolist (tok tokens (nreverse out))
      (let ((s (car tok)) (len (cadr tok)))
        (cond ((>= s col) (push (cons (+ s delta) (cdr tok)) out))
              ((<= col (+ s len))
               (push (cons s (cons (max 0 (+ len delta)) (cddr tok))) out))
              (t (push tok out)))))))

(defvar-local slender-tok--last-progress 0 "Time of the last progress-driven fetch.")

(defvar slender-tok-progress-interval 0.25
  "Least seconds between token fetches caused by checking progress.")

(defvar-local slender-tok--seen-to 1
  "Checking boundary at the last fetch.")

(defun slender-tok--news-visible-p (boundary)
  "Return non-nil when tokens up to BOUNDARY could show in a window."
  (cl-some (lambda (w)
             (and (< slender-tok--seen-to (window-end w))
                  (> boundary (window-start w))))
           (get-buffer-window-list nil nil t)))

(defun slender-tok-progress (boundary)
  "Fetch tokens because checking reached BOUNDARY, at a limited rate.
Tokens that land off screen wait: the fetch at the end of checking
brings them, and scrolling fetches what it reveals."
  (let ((now (float-time)))
    (when (and (null slender-tok--timer)
               (> (- now slender-tok--last-progress) slender-tok-progress-interval)
               (slender-tok--news-visible-p boundary))
      (setq slender-tok--seen-to boundary)
      (setq slender-tok--last-progress now)
      (slender-tok-schedule))))

(defun slender-tok-edit (l0 c0 l1 c1 new-l1 new-c1)
  "Track an edit replacing L0:C0..L1:C1 with text ending at NEW-L1:NEW-C1."
  (when slender-tok--lines
    (setq slender-tok--stale t)
    (let* ((v slender-tok--lines)
           (n (length v)))
      (when (and (< l0 n) (< l1 n))
        (if (and (= l0 l1) (= l1 new-l1))
            (let ((kept (cl-remove-if
                         (lambda (tok)
                           (and (< c0 c1) (>= (car tok) c0)
                                (<= (+ (car tok) (cadr tok)) c1)))
                         (aref v l0))))
              (aset v l0 (slender-tok--shift kept c1 (- new-c1 c1))))
          (let* ((head (cl-remove-if (lambda (tok) (>= (car tok) c0)) (aref v l0)))
                 (tail (cl-loop for tok in (aref v l1)
                                when (>= (car tok) c1)
                                collect (cons (+ (car tok) (- new-c1 c1)) (cdr tok))))
                 (mid (make-vector (- new-l1 l0 -1) nil)))
            (aset mid 0 head)
            (aset mid (- new-l1 l0)
                  (nconc (and (= new-l1 l0) head) tail))
            (setq slender-tok--lines
                  (vconcat (substring v 0 l0) mid (substring v (1+ l1))))))))))

(defun slender-tok-resync ()
  "Forget the tracked tokens: the next response is the whole truth."
  (setq slender-tok--lines nil
        slender-tok--result-id nil))

(defun slender-tok-verify ()
  "Compare the client's tokens with a fresh full response.
Return (LINES-DIFFERING TOKENS-HERE TOKENS-THERE FIRST-DIFFERENCE)."
  (interactive)
  (slender-doc-flush)
  (let* ((result (slender-rpc-request-sync
                  slender--conn "textDocument/semanticTokens/full"
                  (list :textDocument (list :uri slender--uri)) 15))
         (v slender-tok--lines)
         (fresh (car (slender-tok--decode (plist-get result :data)
                                          (slender-tok--decoder slender--conn)
                                          (length v))))
         (bad 0) (first nil) (here 0) (there 0))
    (dotimes (i (length v))
      (setq here (+ here (length (aref v i)))
            there (+ there (length (aref fresh i))))
      (unless (equal (aref v i) (aref fresh i))
        (setq bad (1+ bad) first (or first (list i (aref v i) (aref fresh i))))))
    (setq slender-tok--result-id nil)
    (when (called-interactively-p 'interactive)
      (message "%d lines differ, %d here, %d there" bad here there))
    (list bad here there first)))

(defun slender-tok--on-scroll (_win _start)
  "Bring tokens into a region revealed while checking runs."
  (when slender-progress
    (setq slender-tok--seen-to 1)
    (slender-tok-progress (caar slender-progress))))

(defun slender-tok-enable ()
  "Enable semantic tokens in this buffer."
  (add-hook 'window-scroll-functions #'slender-tok--on-scroll nil t)
  ;; `jit-lock-register' prepends, and font-lock would then clear what was painted.
  (jit-lock-mode t)
  (add-hook 'jit-lock-functions #'slender-tok--fontify 90 t)
  (slender-tok-schedule))

(defun slender-tok-disable ()
  "Disable semantic tokens in this buffer."
  (remove-hook 'jit-lock-functions #'slender-tok--fontify t)
  (setq slender-tok--lines nil))

(defun slender-tok-describe ()
  "Show the tokens under point."
  (interactive)
  (let* ((line (1- (line-number-at-pos nil t)))
         (toks (and slender-tok--lines (< line (length slender-tok--lines))
                    (aref slender-tok--lines line)))
         (col (- (point) (pos-bol)))
         (hit (cl-find-if (lambda (tok) (and (<= (car tok) col)
                                             (< col (+ (car tok) (cadr tok)))))
                          toks)))
    (message "%s" (if hit (cddr hit) "no token"))))

(provide 'slender-tokens)
;;; slender-tokens.el ends here
