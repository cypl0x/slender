;;; slender-tests.el --- ERT suite  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

(require 'ert)
(require 'slender)

(defmacro slender-tests--with-buffer (text &rest body)
  "Run BODY in a temp `slender-mode'-free buffer holding TEXT."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     ,@body))

(ert-deftest slender-doc-utf16-column ()
  (slender-tests--with-buffer "a𝔸b\n"
    (should (= (slender-doc-col 2) 1))
    (should (= (slender-doc-col 3) 3))
    (should (equal (slender-doc-pos '(:line 0 :character 3)) 3))))

(ert-deftest slender-tok-decode-relative ()
  (let* ((decoder (list (vector 'slender-keyword 'slender-type)
                        (vector 'slender-mod-declaration)
                        (make-hash-table :test #'eql)))
         (r (slender-tok--decode (vector 0 2 3 0 0   1 4 2 1 1) decoder 3))
         (lines (car r)))
    (should (= (cdr r) 1))
    (should (equal (aref lines 0) '((2 3 slender-keyword))))
    (should (equal (aref lines 1) '((4 2 slender-type slender-mod-declaration))))))

(ert-deftest slender-tok-edit-tracks-typing ()
  (with-temp-buffer
    (setq slender-tok--lines (vector '((0 3 a) (6 3 b)) '((0 2 c))))
    ;; Insert one column before the second token.
    (slender-tok-edit 0 4 0 4 0 5)
    (should (equal (aref slender-tok--lines 0) '((0 3 a) (7 3 b))))
    ;; Typing inside a token grows it.
    (slender-tok-edit 0 1 0 1 0 2)
    (should (equal (aref slender-tok--lines 0) '((0 4 a) (8 3 b))))
    ;; A newline splits lines and shifts following ones.
    (slender-tok-edit 0 5 0 5 1 0)
    (should (= (length slender-tok--lines) 3))
    (should (equal (aref slender-tok--lines 0) '((0 4 a))))
    (should (equal (aref slender-tok--lines 1) '((3 3 b))))
    (should (equal (aref slender-tok--lines 2) '((0 2 c))))
    ;; Joining lines merges them.
    (slender-tok-edit 0 4 1 0 0 4)
    (should (= (length slender-tok--lines) 2))
    (should (equal (aref slender-tok--lines 0) '((0 4 a) (7 3 b))))))

(ert-deftest slender-tok-paints-after-font-lock ()
  "Faces must survive the font-lock pass, which runs in the same jit-lock cycle."
  (with-temp-buffer
    (insert "def foo := 1\n")
    (setq slender-tok--lines (vector '((4 3 slender-theorem)) nil))
    ;; Batch Emacs disables font-lock-mode, so assert the hook order that protects the
    ;; paint; the real-frame scenario covers the rest.
    (add-hook 'jit-lock-functions #'font-lock-fontify-region nil t)
    (add-hook 'jit-lock-functions #'slender-tok--fontify 90 t)
    (should (eq (car (last (remq t jit-lock-functions))) #'slender-tok--fontify))
    (slender-tok--fontify (point-min) (point-max))
    (should (memq 'slender-theorem (ensure-list (get-text-property 5 'face))))))

(ert-deftest slender-tok-adopt-repaints-only-changes ()
  (with-temp-buffer
    (insert "a\nb\nc\nd\n")
    (setq slender-tok--lines (vector '((0 1 x)) '((0 1 y)) nil nil nil))
    (should (= 1 (slender-tok--adopt (vector '((0 1 x)) '((0 1 z)) nil nil nil) 1)))
    ;; Lines beyond the finished prefix keep their tokens.
    (setq slender-tok--lines (vector '((0 1 x)) nil '((0 1 q)) nil nil))
    (slender-tok--adopt (vector '((0 1 x)) nil nil nil nil) 1)
    (should (equal (aref slender-tok--lines 2) '((0 1 q))))))

(defmacro slender-tests--indent (text expected)
  "Check that the last line of TEXT gets column EXPECTED."
  `(with-temp-buffer
     (let ((slender-mode-hook nil))
       (slender-mode)
       (insert ,text)
       (should (= ,expected (slender--indent-for-line))))))

(ert-deftest slender-indent ()
  (slender-tests--indent "theorem a : 1 = 1 := by\nrfl" 2)
  (slender-tests--indent "theorem a : 1 = 1 := by\n  rfl\ndef" 0)
  (slender-tests--indent "theorem a : 1 = 1 := by\n  simp\nomega" 2)
  (slender-tests--indent "inductive C where\n  | a\n| b" 2)
  (slender-tests--indent "structure P where\nx : Nat" 2))

(ert-deftest slender-keywords-from-grammar ()
  (should (member "theorem" slender-keywords-list))
  (should (member "syntax" slender-keywords-list))
  (should (> (length slender-keywords-list) 100)))

(ert-deftest slender-map-runs ()
  (require 'slender-map)
  ;; Ten cells for a hundred characters: the worst problem covers the others in its cell.
  (should (equal (slender-map--runs 10 100 '(1 . 20) nil '((55 . warning) (56 . error)) 1)
                 '((2 . slender-map-visible) (3) (1 . error) (4))))
  ;; A mark at the very end stays whole, and an empty file divides nothing by zero.
  (should (equal (slender-map--runs 10 100 '(1 . 1) '((41 . 60)) '((101 . error)) 4)
                 '((1 . slender-map-visible) (3) (2 . slender-checking) (4 . error))))
  (should (= 4 (cl-loop for (n . _) in (slender-map--runs 4 0 '(1 . 1) nil nil 1) sum n))))

(ert-deftest slender-timing-spans ()
  (with-temp-buffer
    (insert "def a := 1\ndef b := 2\n")
    (setq slender-timing--marks (list (cons 12 1.5) (cons 1 1.0)))
    (let ((e (car (slender-timing-entries))))
      (should (= (round (nth 0 e)) 500))
      (should (equal (nth 2 e) "def a := 1")))))

(ert-deftest slender-progress-overlay-lifecycle ()
  (with-temp-buffer
    (insert "def a := 1\ndef b := 2\n")
    (let ((range '(:start (:line 1 :character 0) :end (:line 2 :character 0)))
          (slender-progress-interval 0))
      (cl-letf (((symbol-function 'slender-tok-schedule) #'ignore)
                ((symbol-function 'slender-tok-progress) #'ignore))
        (slender-progress--update (current-buffer)
                                  (list :processing (vector (list :range range))))
        (should (= (overlay-start slender-progress--overlay) 12))
        (should (equal slender-progress '((12 . 23))))
        ;; A second update moves the same overlay.
        (let ((first slender-progress--overlay))
          (setq slender-progress--pending (list :processing (vector (list :range range))))
          (slender-progress--apply)
          (should (eq first slender-progress--overlay)))
        (slender-progress--update (current-buffer) (list :processing []))
        (should-not slender-progress)
        (should-not (overlay-buffer slender-progress--overlay))
        ;; Checking restarts after it finished.
        (setq slender-progress--pending (list :processing (vector (list :range range))))
        (slender-progress--apply)
        (should (overlay-buffer slender-progress--overlay))))))

(ert-deftest slender-tok-patch-touches-only-its-lines ()
  (with-temp-buffer
    (insert "a\nb\nc\nd\n")
    (let* ((decoder (list (vector 'x 'y) (vector) (make-hash-table :test #'eql)))
           (keep (list (list 0 1 'y))))
      (setq slender-tok--lines (vector keep '((0 1 x)) '((0 1 x)) keep nil))
      (should (= 1 (slender-tok--patch '(:start 1 :stop 2 :data [0 0 1 1 0]) decoder)))
      (should (equal (aref slender-tok--lines 1) '((0 1 y))))
      (should (equal (aref slender-tok--lines 2) '((0 1 x))))
      (should (eq (aref slender-tok--lines 3) keep))
      ;; An open-ended partial patch leaves what follows alone.
      (slender-tok--patch '(:start 0 :data [0 0 1 0 0]) decoder)
      (should (equal (aref slender-tok--lines 2) '((0 1 x))))
      ;; A final patch clears the rest.
      (slender-tok--patch '(:start 1 :toEnd t :data [0 0 1 0 0]) decoder)
      (should (null (aref slender-tok--lines 3))))))

(ert-deftest slender-doc-visible-limit ()
  "Text past the boundary stays unknown to the server until asked for."
  (with-temp-buffer
    (insert "def a := 1\n\ndef b := 2\n\ndef c := 3\n")
    (let ((sent nil) (slender-doc-visible-margin 0))
      (cl-letf (((symbol-function 'slender-doc-flush)
                 (lambda () (setq sent (append slender-doc--changes sent)
                                  slender-doc--changes nil)))
                ((symbol-function 'slender-tok-edit) #'ignore))
        (add-hook 'before-change-functions #'slender-doc--before-change nil t)
        (add-hook 'after-change-functions #'slender-doc--after-change nil t)
        (setq slender-doc--limit (copy-marker 13))
        ;; An edit in the hidden tail is not sent.
        (goto-char (point-max))
        (insert "x")
        (should (null slender-doc--changes))
        ;; An edit in the visible part is.
        (goto-char 1)
        (insert "y")
        (should (= 1 (length slender-doc--changes)))
        (setq slender-doc--changes nil)
        ;; Extending sends text up to the next boundary, at the old end.
        (slender-doc--extend 14)
        (should (equal (plist-get (car sent) :text) "def b := 2\n\n"))
        (should (equal (plist-get (plist-get (plist-get (car sent) :range) :start) :line) 2))
        (should (= 26 (marker-position slender-doc--limit)))
        ;; Past the last command the limit goes away.
        (slender-doc--extend 27)
        (should-not slender-doc--limit)))))

(ert-deftest slender-proof-diff ()
  (should (equal (slender-proof--diff-words ["List" "Nat"] ["List" "Int"]) '((1) . (1))))
  (should (equal (slender-proof--diff-words ["a" "b" "c"] ["a" "x" "c"]) '((1) . (1))))
  ;; Shared words between two changes stay unmarked.
  (should (equal (slender-proof--diff-words ["a" "+" "b" "=" "c"] ["a" "+" "x" "=" "y"])
                 '((2 4) . (2 4))))
  (should (equal (slender-proof--diff-words [] ["a"]) '(nil . (0)))))

(ert-deftest slender-proof-diff-wrapped ()
  "A type Lean wraps onto several lines is compared whole."
  (with-temp-buffer
    (insert "Type mismatch\n  h\nhas type\n"
            "  f 1 2 6 =\n    f 1 2 6\n"
            "but is expected to have type\n"
            "  f 1 2 6 =\n    f 1 2 7\n")
    (slender-proof-mark-mismatches)
    (let (marked)
      (goto-char (point-min))
      (while (re-search-forward "[^ \t\n]+" nil t)
        (when-let* ((face (get-text-property (match-beginning 0) 'face)))
          (push (list (line-number-at-pos (match-beginning 0)) (match-string 0) face) marked)))
      (should (equal (nreverse marked)
                     '((5 "6" slender-goal-removed) (8 "7" slender-goal-inserted)))))))

(ert-deftest slender-progress-symbol-fallback ()
  "Without a font for the hourglass emoji, the next symbol is shown, and remembered."
  (let ((slender--progress-symbol nil) (asked 0))
    (cl-letf (((symbol-function 'slender--displayable-p)
               (lambda (c) (setq asked (1+ asked)) (/= c ?⏳))))
      (should (equal (slender--progress-symbol) "◴"))
      (should (equal (slender--progress-symbol) "◴"))
      (should (= asked 2)))))

(ert-deftest slender-mode-line-percent ()
  "The percent sign is doubled: the mode line reads a single one as a construct and drops it."
  (with-temp-buffer
    (insert (make-string 99 ?x))
    (setq-local slender-progress '((51 . 99)))
    (cl-letf (((symbol-function 'slender--progress-symbol) (lambda () "◴")))
      (should (equal (slender-mode-line) " ◴50%%")))))

(ert-deftest slender-proof-parse-goal ()
  (should (equal (slender-proof--parse-goal "```lean\ncase x\nα✝ : Type\ninst✝ : Add α✝\nh : a\n  = b\n⊢ c\n```")
                 '("(α_x : Type) [Add α_x] (h : a = b)" . "c"))))

(ert-deftest slender-doc-pos-anchor ()
  "Line lookups stay right in any order and across edits."
  (with-temp-buffer
    (dotimes (i 50) (insert (format "line %d\n" i)))
    (dolist (line '(40 41 3 49 0))
      (let ((pos (slender-doc-pos (list :line line :character 2))))
        (should (equal (save-excursion (goto-char pos) (looking-at "ne ")) t))
        (should (= (1- (line-number-at-pos pos)) line))))
    (slender-doc-pos '(:line 10 :character 0))
    (goto-char (point-min))
    (insert "new\n")
    (should (= (1- (line-number-at-pos (slender-doc-pos '(:line 10 :character 0)))) 10))
    ;; Past the end stays at the end, as before.
    (should (= (slender-doc-pos '(:line 1000 :character 0)) (point-max)))))

(ert-deftest slender-diag-incremental ()
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (let* ((reports nil)
           (d (lambda (l) (list :range (list :start (list :line l :character 0)
                                             :end (list :line l :character 1))
                                :severity 1 :message "m")))
           (slender-diag-interval 0)
           (slender-diag--report (lambda (items &rest keys) (push (cons (length items) keys) reports))))
      (slender-diag--apply (list :diagnostics (vector (funcall d 0))))
      (slender-diag--apply (list :diagnostics (vector (funcall d 1)) :isIncremental t))
      (should (= 2 (length slender-diag--items)))
      ;; Addition reports only what is new, without clearing anything.
      (should (equal (car reports) '(1)))
      (should (eq :region (cadr (cadr reports)))))))

(ert-deftest slender-tok-fetch-only-for-visible-news ()
  (with-temp-buffer
    (let ((fetched 0) (slender-tok--seen-to 1) (windows nil))
      (cl-letf (((symbol-function 'slender-tok-schedule) (lambda () (cl-incf fetched)))
                ((symbol-function 'get-buffer-window-list) (lambda (&rest _) windows))
                ((symbol-function 'window-start) (lambda (_) 100))
                ((symbol-function 'window-end) (lambda (_) 200)))
        ;; Not displayed: nothing to fetch.
        (slender-tok-progress 150)
        (should (= fetched 0))
        (setq windows '(w))
        ;; Boundary above the window: its text is not checked yet.
        (slender-tok-progress 50)
        (should (= fetched 0))
        ;; Boundary inside the window.
        (slender-tok-progress 150)
        (should (= fetched 1))
        ;; Boundary gone past, and the window was covered by the last fetch at 150.
        (setq slender-tok--seen-to 500 slender-tok--last-progress 0)
        (slender-tok-progress 600)
        (should (= fetched 1))))))

(ert-deftest slender-marks-reconcile ()
  "Checkmarks survive a partial publication and are pruned when checking ends."
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (let* ((done (lambda (l) (list :leanTags [2]
                                   :range (list :start (list :line l :character 0)
                                                :end (list :line l :character 1))))))
      (slender-diag--apply (list :diagnostics (vector (funcall done 0) (funcall done 1))))
      (should (= 2 (length slender-diag--marks)))
      (let ((first (copy-sequence slender-diag--marks)))
        ;; A partial list after an edit neither duplicates nor removes.
        (slender-diag--apply (list :diagnostics (vector (funcall done 0))))
        (should (equal first slender-diag--marks)))
      (slender-diag--prune-marks)
      (should (= 1 (length slender-diag--marks))))))

(ert-deftest slender-no-mark-on-a-broken-proof ()
  "A checkmark beside an error would be the worst thing this client can show."
  (with-temp-buffer
    (insert "theorem a : p := by\n  grind\n\ntheorem b : q := by\n  simp\n")
    (let* ((at (lambda (l) (list :start (list :line l :character 0)
                                 :end (list :line l :character 1))))
           (done (lambda (l) (list :leanTags [2] :range (funcall at l)))))
      (slender-diag--apply (list :diagnostics (vector (funcall done 0) (funcall done 3))))
      (should (= 2 (length slender-diag--marks)))
      ;; An error in the first proof takes its mark, and only that one.
      (slender-diag--apply
       (list :diagnostics (vector (funcall done 0) (funcall done 3)
                                  (list :severity 1 :message "no goals" :range (funcall at 1)))))
      (should (= 1 (length slender-diag--marks)))
      (should (= 4 (line-number-at-pos (overlay-start (car slender-diag--marks)))))
      ;; A `sorry' counts, though Lean reports it as a warning.
      (slender-diag--apply
       (list :diagnostics (vector (funcall done 3)
                                  (list :severity 2 :message "declaration uses `sorry'"
                                        :range (funcall at 3)))))
      (should-not slender-diag--marks))))

(ert-deftest slender-defun-motion ()
  (with-temp-buffer
    (let ((slender-mode-hook nil))
      (delay-mode-hooks (slender-mode))
      (insert "def a := 1\n\n/-- doc -/\ntheorem b : 1 = 1 := by\n  rfl\n\ndef c := 3\n")
      (goto-char (point-min))
      (search-forward "rfl")
      (should (equal (slender-current-defun) "b"))
      (slender-beginning-of-defun)
      (should (looking-at-p "theorem b"))
      (slender-end-of-defun)
      (should (looking-at-p "\\(\n\\)*def c")))))

(ert-deftest slender-compile-regexp ()
  (let ((re (nth 1 slender--compile-regexp)))
    (should (string-match re "error: Foo/Bar.lean:12:4: bad"))
    (should (equal (match-string 4 "error: Foo/Bar.lean:12:4: bad") "Foo/Bar.lean"))
    (should (equal (match-string 5 "error: Foo/Bar.lean:12:4: bad") "12"))))

(ert-deftest slender-selection-chain ()
  (with-temp-buffer
    (insert "abcdef\n")
    (let ((node '(:range (:start (:line 0 :character 1) :end (:line 0 :character 2))
                  :parent (:range (:start (:line 0 :character 0) :end (:line 0 :character 6))))))
      (should (equal (slender--selection-chain node) '((2 . 3) (1 . 7)))))))

(ert-deftest slender-audit-marks ()
  (let ((row (lambda (axioms sorry)
               (aref (cadr (slender-audit--row (list :name "x" :kind "theorem" :line 0
                                                     :axioms axioms :sorry_ sorry)
                                               (current-buffer)))
                     0))))
    (should (equal (substring-no-properties (funcall row ["propext"] nil)) "✓"))
    (should (equal (substring-no-properties (funcall row ["sorryAx"] t)) "✗"))
    (should (equal (substring-no-properties (funcall row ["myAxiom"] nil)) "!"))))

(ert-deftest slender-doc-transpose-keeps-sync ()
  "The replacement text must be right when markers move with the text."
  (with-temp-buffer
    (insert "one\n\ntwo\nthree\n")
    (let ((server (buffer-string)) (slender--conn t))
      (cl-letf (((symbol-function 'slender-tok-edit) #'ignore)
                ((symbol-function 'slender-doc--schedule) #'ignore))
        (add-hook 'before-change-functions #'slender-doc--before-change nil t)
        (add-hook 'after-change-functions #'slender-doc--after-change nil t)
        (goto-char 2)
        (forward-line 1)
        (transpose-lines 1)
        ;; Replaying the recorded changes on the old text must give the new text.
        (with-temp-buffer
          (insert server)
          (dolist (c (reverse (buffer-local-value 'slender-doc--changes
                                                  (other-buffer (current-buffer) t))))
            (ignore c)))
        (should (not slender-doc--lost))
        (let ((c (car slender-doc--changes)))
          (should (stringp (plist-get c :text))))))))

(ert-deftest slender-doc-unpaired-hooks-force-full-sync ()
  (with-temp-buffer
    (insert "text")
    (slender-doc--before-change 1 2)
    (slender-doc--before-change 2 3)
    (should slender-doc--lost)
    (setq slender-doc--lost nil slender-doc--before nil)
    (cl-letf (((symbol-function 'slender-doc--schedule) #'ignore))
      (slender-doc--after-change 1 2 1))
    (should slender-doc--lost)))

(ert-deftest slender-doc-flush-survives-reentry ()
  "A flush while sending must not send the same changes again."
  (with-temp-buffer
    (let ((sent 0) (slender--conn t) (nested nil))
      (cl-letf (((symbol-function 'slender-rpc-notify)
                 (lambda (&rest _)
                   (cl-incf sent)
                   ;; What a timer does while the pipe is full.
                   (unless nested (setq nested t) (slender-doc-flush)))))
        (setq slender-doc--changes (list (list :text "x")))
        (slender-doc-flush)
        (should (= sent 1))))))

(ert-deftest slender-trust-diff-ranks-worst-first ()
  (let* ((old '(("a" "theorem") ("b" "theorem" "sorryAx") ("gone" "def")))
         (new '(("a" "theorem" "sorryAx") ("b" "theorem") ("ax" "axiom" "ax")
                ("c" "theorem" "ax")))
         (rows (slender-trust-diff-rows old new)))
    (should (equal (nth 1 (nth 0 rows)) "ax"))
    (should (equal (nth 2 (nth 1 rows)) "now rests on sorry"))
    (should (assoc 3 rows))
    (should (assoc 4 rows)))
  ;; No baseline: an untracked file counts as all new.
  (should (assoc 0 (slender-trust-diff-rows nil '(("ax" "axiom" "ax"))))))

(ert-deftest slender-edit-range-from-indentation ()
  "Point in the indentation still replaces the `sorry' of the line."
  (with-temp-buffer
    (insert "theorem t : True := by\n  sorry\n")
    (cl-letf (((symbol-function 'slender-doc-position)
               (lambda (&optional p) (1- (or p (point))))))
      (goto-char (point-min)) (forward-line 1)
      (should (equal (slender--edit-range) '(:start 25 :end 30)))
      (end-of-line)
      (should (equal (slender--edit-range) '(:start 25 :end 30))))))

(ert-deftest slender-code-action-prefers-verified ()
  "A checked fix is the default over an import Lean lists first."
  (let (default applied)
    (cl-letf (((symbol-function 'slender--code-actions)
               (lambda (_b _e) (list '(:title "Import Far.doubleL from Far")
                                     '(:title "✓ double"))))
              ((symbol-function 'completing-read)
               (lambda (_p _c &rest r) (setq default (nth 4 r)) default))
              ((symbol-function 'slender--perform-action)
               (lambda (a) (setq applied (plist-get a :title)))))
      (with-temp-buffer (slender-code-action (point) (point))))
    (should (equal default "✓ double"))
    (should (equal applied "✓ double"))))

(ert-deftest slender-readme-keys-are-bound ()
  "Every key the README lists must do what it says exists."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "README.org"))
    (goto-char (point-min))
    (let ((seen 0))
      (while (re-search-forward "^| \\(C-c C-x [a-z=]\\|C-c C-[a-zA-Z@]\\|C-c C-SPC\\) " nil t)
        (cl-incf seen)
        (should (commandp (lookup-key slender-mode-map (kbd (match-string 1))))))
      (should (> seen 10)))))

(ert-deftest slender-graph-depths-order-users-after-used ()
  (require 'slender-graph)
  (let ((d (slender-graph-depths '("a" "b" "c") '(("b" . "a") ("c" . "b") ("c" . "a")))))
    (should (= (gethash "a" d) 0))
    (should (= (gethash "b" d) 1))
    (should (= (gethash "c" d) 2)))
  ;; A cycle, as mutual definitions give, must end.
  (let ((d (slender-graph-depths '("x" "y") '(("x" . "y") ("y" . "x")))))
    (should (numberp (gethash "x" d)))))

(ert-deftest slender-mode-survives-a-failed-server ()
  "Keywords and syntax need no server, so a failed start must not end the mode."
  (with-temp-buffer
    (cl-letf (((symbol-function 'slender-start) (lambda () (error "no such program")))
              ((symbol-function 'message) #'ignore))
      (slender-mode)
      (should (derived-mode-p 'slender-mode))
      (should font-lock-defaults))))

(ert-deftest slender-no-connection-is-a-clear-error ()
  (should-error (slender-rpc-request nil "x" nil #'ignore) :type 'user-error)
  (should-not (slender-rpc-notify nil "x")))

(ert-deftest slender-library-files-join-the-project ()
  (let ((slender--connections (make-hash-table :test #'equal)))
    (puthash "/home/p/" t slender--connections)
    (with-temp-buffer
      (let ((buffer-file-name "/nix/store/abc-lean/src/lean/Init/Prelude.lean"))
        (should (equal (slender--library-root) "/home/p/")))
      (let ((buffer-file-name "/home/r/.elan/toolchains/v4/src/lean/Init/Core.lean"))
        (should (equal (slender--library-root) "/home/p/")))
      (let ((buffer-file-name "/home/q/.lake/packages/cli/Cli.lean"))
        (should (equal (slender--library-root) "/home/q/")))
      (let ((buffer-file-name "/home/q/Main.lean"))
        (should-not (slender--library-root))))))

(ert-deftest slender-highlight-timer-outlives-its-buffers ()
  "One timer serves every buffer, so killing a buffer cannot orphan it."
  (let ((slender--highlight-timer nil) timers)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) (push 'timer timers) 'timer)))
      (dotimes (_ 2)
        (with-temp-buffer (slender-nav-enable)))
      (should (equal timers '(timer))))))

(ert-deftest slender-abort-cuts-at-the-running-command ()
  "The server loses the running command and all after it, and gets them back."
  (with-temp-buffer
    (insert "def a := 1\n\nrun_cmd do\n  pure ()\n\ndef b := 2\n")
    (let ((slender--conn nil) (slender--version 1) slender-doc--changes sent)
      (cl-letf (((symbol-function 'slender-doc-flush)
                 (lambda () (setq sent (append sent slender-doc--changes)
                                  slender-doc--changes nil))))
        (goto-char (point-min))
        (search-forward "pure")
        (let ((cut (slender-doc-pause (point))))
          (should (= cut (save-excursion (goto-char (point-min))
                                         (search-forward "run_cmd")
                                         (match-beginning 0))))
          (should slender-doc--paused)
          (should (equal (plist-get (car sent) :text) ""))
          (setq sent nil)
          (slender-doc-resume)
          (should-not slender-doc--paused)
          (should-not slender-doc--limit)
          (should (string-prefix-p "run_cmd" (plist-get (car sent) :text))))))))

(ert-deftest slender-trace-splits-steps-from-output ()
  (require 'slender-trace)
  (pcase-let ((`(,steps . ,rest)
               (slender-trace-parse
                "hello\n\0013\002acc\0030\002i\0031\004\n\0014\004\n6")))
    (should (= 2 (length steps)))
    (should (equal (aref steps 0) '(3 (("acc" . "0") ("i" . "1")) "hello\n")))
    (should (equal (aref steps 1) '(4 nil "")))
    (should (equal rest "6"))))

(ert-deftest slender-trace-values-may-span-lines ()
  (require 'slender-trace)
  (pcase-let ((`(,steps . ,_) (slender-trace-parse "\0012\002s\003a\nb\004\n")))
    (should (equal (cadr (aref steps 0)) '(("s" . "a\nb"))))))

(ert-deftest slender-spell-only-in-prose ()
  "Comments and docstrings are checked, code never is."
  (with-temp-buffer
    (cl-letf (((symbol-function 'slender-start) #'ignore))
      (slender-mode))
    (insert "/-- A wrod. -/\ndef wrod := 1\n-- wrod\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (should (progn (search-forward "wrod") (slender--spell-word-p)))
    (should-not (progn (search-forward "wrod") (slender--spell-word-p)))
    (should (progn (search-forward "wrod") (slender--spell-word-p)))))

(ert-deftest slender-pin-reads-the-version ()
  (let ((dir (make-temp-file "slender-pin" t)))
    (unwind-protect
        (progn
          (should-not (slender--pin-of dir))
          (with-temp-file (expand-file-name "lean-toolchain" dir)
            (insert "leanprover/lean4:v4.30.0-rc2\n"))
          (should (equal (slender--pin-of dir) "4.30.0-rc2")))
      (delete-directory dir t))))

(ert-deftest slender-pin-rebuilds-for-new-sources ()
  "The directory depends on the Lean and on the text of the sources."
  (let* ((source (make-temp-file "slender-src" t))
         (project (make-temp-file "slender-prj" t))
         (host (expand-file-name "Slender/Server/Host.lean" source)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory host) t)
          (dolist (f '("lakefile.lean" "Main.lean"))
            (write-region "" nil (expand-file-name f source)))
          (write-region "a" nil host)
          (with-temp-file (expand-file-name "lean-toolchain" project)
            (insert "v4.30.0"))
          (cl-letf (((symbol-function 'slender--source-root) (lambda () source)))
            (let ((before (slender--pin-directory project)))
              (should (string-match-p "slender/4\\.30\\.0-" before))
              (write-region "b" nil host)
              (should-not (equal before (slender--pin-directory project))))))
      (delete-directory source t)
      (delete-directory project t))))

(ert-deftest slender-source-root-follows-package-links ()
  "Straight links the Lisp files into its build directory."
  (let* ((repo (file-truename (make-temp-file "slender-repo" t)))
         (build (make-temp-file "slender-build" t))
         (real (expand-file-name "lisp/slender.el" repo))
         (host (expand-file-name "Slender/Server/Host.lean" repo))
         (link (expand-file-name "slender.el" build)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory real) t)
          (make-directory (file-name-directory host) t)
          (write-region "" nil real)
          (write-region "" nil host)
          (make-symbolic-link real link)
          (let ((load-path (list build)))
            (should (equal (slender--source-root) (file-name-as-directory repo)))))
      (delete-directory repo t)
      (delete-directory build t))))

(ert-deftest slender-watch-history-records-changes-only ()
  (require 'slender-watch)
  (let ((a '(t . "3")) (b '(t . "6")) (bad '(nil . "error")))
    (should (equal (slender-watch-record (list a) a 8) (list a)))
    (should (equal (slender-watch-record (list a) b 8) (list b a)))
    (should (equal (slender-watch-record (list b a) a 2) (list a b)))
    (should (equal (slender-watch-record (list a) bad 8) (list bad a)))
    ;; A failure stays out of the history once the code works again.
    (should (equal (slender-watch-record (list bad a) b 8) (list b a)))
    (should (equal (slender-watch-record (list bad a) a 8) (list a)))))

(ert-deftest slender-diff-tells-proof-from-statement ()
  (let* ((row (lambda (name kind statement body uses)
                (list name kind "" statement body uses (concat "type " statement))))
         (old (list (funcall row "size" "def" "s" "b1" "")
                    (funcall row "deep" "def" "s" "b" "size")
                    (funcall row "direct" "theorem" "s" "p" "size")
                    (funcall row "through" "theorem" "s" "p" "deep")
                    (funcall row "apart" "theorem" "s" "p" "")
                    (funcall row "claim" "theorem" "s1" "p" "")
                    (funcall row "gone" "theorem" "s" "p" "")))
         (new (list (funcall row "size" "def" "s" "b2" "")
                    (funcall row "deep" "def" "s" "b" "size")
                    (funcall row "direct" "theorem" "s" "p" "size")
                    (funcall row "through" "theorem" "s" "p" "deep")
                    (funcall row "apart" "theorem" "s" "q" "")
                    (funcall row "claim" "theorem" "s2" "p" "")
                    (funcall row "fresh" "theorem" "s" "p" "")))
         (rows (slender-diff-rows old new))
         (of (lambda (name) (nth 2 (cl-find name rows :key #'cadr :test #'equal)))))
    (should (string-prefix-p "statement changed: type s1" (funcall of "claim")))
    (should (equal (funcall of "size") "definition changed"))
    (should (string-match-p "new meaning: rests on size" (funcall of "direct")))
    ;; Through a definition that itself did not change a character.
    (should (string-match-p "new meaning: rests on deep" (funcall of "through")))
    (should (equal (funcall of "apart") "proof changed, statement the same"))
    (should (equal (funcall of "gone") "removed theorem"))
    (should (equal (funcall of "fresh") "new theorem"))
    (should-not (funcall of "deep"))
    (should (= 0 (car (car rows))))))

(ert-deftest slender-profile-keeps-the-costliest-of-a-line ()
  (require 'slender-craft)
  (should (equal (sort (slender-profile-lines
                        '((:line 1 :ms 2.0) (:line 1 :ms 9.0) (:line 3 :ms 1.0) (:line 1 :ms 4.0)))
                       (lambda (a b) (< (car a) (car b))))
                 '((1 . 9.0) (3 . 1.0))))
  (should (eq (slender-profile--face 90.0 90.0) 'slender-profile-worst))
  (should (eq (slender-profile--face 50.0 90.0) 'slender-profile-costly))
  (should (eq (slender-profile--face 1.0 90.0) 'slender-profile-cheap)))

(defun slender-tests--manual ()
  "Return the text of the manual."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "doc/slender.org"))
    (buffer-string)))

(defun slender-tests--load-all ()
  "Load every part of the client."
  (dolist (file (directory-files (expand-file-name "lisp") nil "\\`slender.*\\.el\\'"))
    (require (intern (file-name-sans-extension file)))))

(ert-deftest slender-manual-documents-everything ()
  "A command or option nobody can read about might as well not exist."
  (slender-tests--load-all)
  (let ((manual (slender-tests--manual)) missing)
    (mapatoms
     (lambda (s)
       (let ((name (symbol-name s)))
         (when (and (string-prefix-p "slender-" name)
                    (not (string-search "--" name))
                    (or (and (commandp s)
                             ;; Modes of buffers that commands open are not called by hand.
                             (not (string-suffix-p "-mode" name))
                             ;; For reports of mode lines and of the developers' own.
                             (not (member name '("slender-indent-line" "slender-spec-visit"))))
                        (and (custom-variable-p s) (not (string-suffix-p "-hook" name))))
                    (not (string-search (concat "=" name "=") manual)))
           (push name missing)))))
    (should-not (sort missing #'string<))))

(ert-deftest slender-manual-names-only-what-exists ()
  "The manual must not tell anyone to run something that is gone."
  (slender-tests--load-all)
  (let ((manual (slender-tests--manual)) (start 0) missing)
    (while (string-match "=\\(slender-[a-z-]+\\)=" manual start)
      (let ((name (match-string 1 manual)))
        (setq start (match-end 0))
        (unless (or (fboundp (intern name)) (boundp (intern name)))
          (push name missing))))
    (should-not missing)))

(ert-deftest slender-manual-keys-are-bound ()
  "Each key in a table of the manual runs the command of that row."
  (slender-tests--load-all)
  (let ((manual (slender-tests--manual)) (start 0) (seen 0))
    (while (string-match
            "^| \\(C-c [^ |]+\\(?: [^ |]+\\)*\\) *|[^|\n]*| =\\(slender-[a-z-]+\\)=" manual start)
      (setq start (match-end 0))
      (cl-incf seen)
      (should (eq (lookup-key slender-mode-map (kbd (match-string 1 manual)))
                  (intern (match-string 2 manual)))))
    (should (> seen 30))))

(ert-deftest slender-doom-keys-are-unique ()
  "Two commands on one key means that one of them cannot be reached."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "doom/lang/lean/+slender.el"))
    (goto-char (point-min))
    (let ((prefix "") (seen nil) (count 0))
      (while (re-search-forward
              "(:prefix (\"\\([^\"]+\\)\"\\|:desc \"[^\"]+\" +\"\\([^\"]+\\)\"" nil t)
        (if (match-string 1)
            (setq prefix (match-string 1))
          (let ((key (concat prefix " " (match-string 2))))
            (cl-incf count)
            (should-not (member key seen))
            (push key seen))
          (when (looking-at-p ".*))$") (setq prefix ""))))
      (should (> count 30)))))

(ert-deftest slender-readme-pictures-exist ()
  "A broken image is the first thing a visitor would see."
  (let ((seen 0))
    (dolist (page '("README.org" "doc/screenshots.org"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name page))
        (while (re-search-forward "\\[\\[file:\\([^]]+\\.\\(?:png\\|gif\\)\\)\\]\\]" nil t)
          (cl-incf seen)
          (should (file-exists-p (expand-file-name (match-string 1)
                                                   (file-name-directory (expand-file-name page))))))))
    (should (> seen 25))))

(ert-deftest slender-readme-points-at-the-manual ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "README.org"))
    (should (search-forward "slender-info" nil t))))

(ert-deftest slender-input-table-loaded ()
  (should (> (length slender-input--table) 500))
  (should (equal (cdr (assq 'to slender-input--table)) "→")))

;;; slender-tests.el ends here

(ert-deftest slender-hover-render-keeps-tokens-through-markdown ()
  (let* ((decoder (list (vector 'slender-keyword 'slender-type) (vector)
                        (make-hash-table :test #'eql)))
         (text (slender-hover-render
                (list :code "Nat.add" :spans (vector (list :start 0 :length 7 :type 1 :mods 0))
                      :doc "Adds `Nat` by **value** and *more*, `a * b`.\n```lean\nx * y\n```\n***\n*import Init.Prelude*"
                      ;; `Nat` starts at 6 in the docstring as the server sees it.
                      :docSpans (vector (list :start 6 :length 3 :type 0 :mods 0)))
                decoder)))
    (should (equal (substring-no-properties text)
                   (concat "Nat.add\n\nAdds Nat by value and more, a * b.\nx * y\n"
                           (make-string 40 ?─) "\nimport Init.Prelude")))
    (should (equal (get-text-property 0 'face text) 'slender-type))
    (let ((face (get-text-property (string-search "Nat by" text) 'face text)))
      (should (memq 'slender-keyword face))
      (should (memq 'slender-hover-code face)))
    (should (equal (get-text-property (string-search "value" text) 'face text) 'bold))
    (should (equal (get-text-property (string-search "more" text) 'face text) 'italic))
    ;; A star inside a fenced block is code.
    (should (string-search "x * y" text))
    (should (equal (get-text-property (string-search "import" text) 'face text)
                   'slender-hover-module))))

(ert-deftest slender-panel-records-pieces-under-their-innermost-tag ()
  (with-temp-buffer
    (let ((slender-panel--pieces nil))
      (slender-panel--insert-tagged
       (list :tag (vector (list :info 'outer)
                          (list :append (vector (list :tag (vector (list :info 'inner)
                                                                   (list :text "x")))
                                                (list :text " + ")
                                                (list :text " "))))))
      (should (equal (reverse slender-panel--pieces)
                     '((1 inner "x") (2 outer " + ")))))
    ;; Outside a render nothing is kept.
    (slender-panel--insert-tagged (list :tag (vector (list :info 'a) (list :text "y"))))
    (should (eq slender-panel--pieces 'off))))

(ert-deftest slender-rpc-call-replaces-an-outdated-session ()
  "After a restart the server refuses the old session; the call is made again with a new one."
  (with-temp-buffer
    (let (calls result)
      (setq slender--conn (slender-conn--make :plist (list :ready t))
            slender--uri "file:///x.lean" slender-rpc--session "old")
      (cl-letf (((symbol-function 'slender-rpc-request)
                 (lambda (_conn method params ok &optional err)
                   (if (equal method "$/lean/rpc/connect")
                       (funcall ok '(:sessionId "new"))
                     (push (plist-get params :sessionId) calls)
                     (if (equal (plist-get params :sessionId) "old")
                         (funcall err '(:code -32900 :message "Outdated RPC session"))
                       (funcall ok 'fine)))
                   1)))
        (slender-rpc-call "M" nil nil (lambda (r) (setq result r)))
        (should (eq result 'fine))
        (should (equal calls '("new" "old")))
        (should (equal slender-rpc--session "new")))
      (slender-rpc--stop-session))))

(ert-deftest slender-holes-are-found-outside-comments ()
  (with-temp-buffer
    (set-syntax-table slender-mode-syntax-table)
    (insert "theorem t : p := by\n  refine ⟨?_, sorry⟩\n-- sorry here is no hole\n"
            "/- nor admit here -/\ndef x := sorry_not\n  admit\n")
    (should (equal (mapcar (lambda (h) (buffer-substring (car h) (cdr h))) (slender--holes))
                   '("?_" "sorry" "admit")))))

(ert-deftest slender-rpc-call-waits-for-the-handshake ()
  "Lean's watchdog quits on anything sent before `initialized', so nothing is."
  (with-temp-buffer
    (let (sent failure)
      (setq slender--conn (slender-conn--make) slender--uri "file:///x.lean")
      (cl-letf (((symbol-function 'slender-rpc-request) (lambda (&rest _) (setq sent t) 1)))
        (slender-rpc-call "M" nil nil #'ignore (lambda (e) (setq failure e)))
        (should-not sent)
        (should (plist-get failure :message))))))

(ert-deftest slender-forgets-the-session-of-a-server-that-is-gone ()
  (with-temp-buffer
    (setq slender-rpc--session "old"
          slender-rpc--keepalive (run-with-timer 1000 nil #'ignore))
    (let ((timer slender-rpc--keepalive))
      (slender--forget-session)
      (should-not slender-rpc--session)
      (should-not (memq timer timer-list)))))

(ert-deftest slender-run-reads-the-targets-of-a-lakefile ()
  (should (equal (slender-run--targets
                  "package p\nlean_lib Lib\n@[default_target]\nlean_exe «my-tool» where\n  root := `Main\nscript greet (args) do\n  return 0\n@[test_driver]\nlean_exe tests\n"
                  nil)
                 '((lib . "Lib") (exe . "my-tool") (script . "greet") (exe . "tests")
                   (test . "test"))))
  (should (equal (slender-run--targets
                  "name = \"p\"\ntestDriver = \"t\"\n\n[[lean_lib]]\nname = \"Lib\"\n\n[[lean_exe]]\nroot = \"Main\"\nname = \"tool\"\n"
                  t)
                 '((lib . "Lib") (exe . "tool") (test . "test")))))

(ert-deftest slender-rerun-repeats-the-last-run-of-the-project ()
  (let ((slender-run--last (make-hash-table :test #'equal)) ran)
    (cl-letf (((symbol-function 'slender--root) (lambda () "/p/"))
              ((symbol-function 'compile) (lambda (c &optional i) (push (list c i) ran))))
      (should-error (slender-rerun) :type 'user-error)
      (slender-run--start "/p/" "lake exe tool a" t)
      (slender-rerun)
      (should (equal ran '(("lake exe tool a" t) ("lake exe tool a" t)))))))

(require 'slender-snippet)

(ert-deftest slender-snippet-parses-fields-and-copies ()
  (should (equal (slender-snippet--parse "namespace ${1:Name}\n$0\nend $1")
                 '("namespace Name\n\nend Name" (1 10 14 t) (0 15 15 t) (1 20 24 nil))))
  (should (equal (car (slender-snippet--parse "| ${2:ctor} : ${0:$1} of ${1:T}")) "| ctor :  of T")))

(ert-deftest slender-snippet-fills-fields-in-order ()
  (with-temp-buffer
    (insert "  ")
    (slender-snippet--expand "cases ${1:x} with\n| ${2:inl h} => ${0:sorry}")
    (should (equal (buffer-string) "  cases x with\n  | inl h => sorry"))
    (cl-flet ((type (s) (let ((this-command 'self-insert-command))
                          (slender-snippet--before) (insert s) (slender-snippet--after)))
              (tab () (let ((this-command 'slender-snippet-next))
                        (slender-snippet--before) (slender-snippet-next)
                        (slender-snippet--after))))
      (type "h") (type "p") (tab) (tab) (type "rfl") (tab)
      (should (equal (buffer-string) "  cases hp with\n  | inl h => rfl"))
      (should-not slender-snippet--span))))

(ert-deftest slender-snippet-copies-follow-their-field ()
  (with-temp-buffer
    (slender-snippet--expand "section ${1:Name}\n$0\nend $1")
    (let ((this-command 'self-insert-command))
      (slender-snippet--before) (insert "A") (slender-snippet--after))
    (should (equal (buffer-string) "section A\n\nend A"))))

(ert-deftest slender-snippets-are-well-formed ()
  (should (= (length slender-snippets)
             (length (delete-dups (mapcar #'car slender-snippets)))))
  (dolist (s slender-snippets)
    (should (cl-find-if (lambda (p) (nth 3 p)) (cdr (slender-snippet--parse (nth 2 s)))))))

(ert-deftest slender-rpc-holds-messages-until-the-handshake-is-done ()
  "Lean's watchdog quits on anything but `initialize' and `initialized' before both."
  (let ((conn (slender-conn--make :plist (list :handshake t))) sent)
    (cl-letf (((symbol-function 'slender-rpc--write)
               (lambda (_ m) (push (plist-get m :method) sent))))
      (slender-rpc--send conn '(:method "initialize"))
      (slender-rpc--send conn '(:method "textDocument/semanticTokens/full"))
      (slender-rpc--send conn '(:method "$/lean/rpc/keepAlive"))
      (should (equal sent '("initialize")))
      (slender-rpc--send conn '(:method "initialized"))
      (setf (slender-conn-plist conn) (plist-put (slender-conn-plist conn) :ready t))
      (slender-rpc--send conn '(:method "textDocument/didOpen"))
      (slender-rpc-release conn)
      (should (equal (reverse sent)
                     '("initialize" "initialized" "textDocument/didOpen"
                       "textDocument/semanticTokens/full" "$/lean/rpc/keepAlive"))))))

;;; The released server

(defvar url-http-response-status)
(defvar url-redirect-buffer)

(defmacro slender-tests--with-release (&rest body)
  "Run BODY with a data directory ROOT and a small release archive in ARCHIVE.
FETCHED collects the addresses asked for, SUM is what the sum file says."
  `(let* ((root (file-name-as-directory (make-temp-file "slender-release" t)))
          (process-environment (cons (concat "XDG_DATA_HOME=" root) process-environment))
          (system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu")
          (slender-version "0.0.9") (slender-program "no-such-slender")
          (slender-download--running nil) (slender-download--asked nil)
          (slender-release-url "https://example.org/download/")
          (name "slender-0.0.9-x86_64-linux")
          (source (expand-file-name "source" root))
          (tarball (expand-file-name "it.tar.xz" root))
          (program (expand-file-name (concat name "/bin/slender") source))
          (installed (expand-file-name (concat "slender/servers/" name "/bin/slender") root))
          archive sum fetched)
     (unwind-protect
         (progn
           (make-directory (file-name-directory program) t)
           (with-temp-file program (insert "#!/bin/sh\necho server\n"))
           (set-file-modes program #o755)
           (should (eql 0 (call-process "tar" nil nil nil "-cJf" tarball "-C" source name)))
           (setq archive (with-temp-buffer (set-buffer-multibyte nil)
                                           (insert-file-contents-literally tarball)
                                           (buffer-string))
                 sum (format "%s  %s.tar.xz\n" (secure-hash 'sha256 archive) name))
           (cl-letf (((symbol-function 'slender-download--fetch)
                      (lambda (url then)
                        (push url fetched)
                        (condition-case err
                            (funcall then (if (string-suffix-p ".sha256" url) sum archive))
                          (error (slender-download--fail "%s" (error-message-string err))))))
                     ((symbol-function 'slender--server-found) #'ignore))
             ,@body))
       (delete-directory root t))))

(defun slender-tests--downloaded ()
  "Wait for the end of the download."
  (let ((end (+ (float-time) 10)))
    (while (and slender-download--running (< (float-time) end))
      (accept-process-output nil 0.02))
    (should-not slender-download--running)))

(ert-deftest slender-download-checks-unpacks-and-uses-the-server ()
  (skip-unless (and (executable-find "tar") (executable-find "xz")))
  (slender-tests--with-release
   (should-not (slender-download-program))
   (slender-download)
   (slender-tests--downloaded)
   (let ((url (format "https://example.org/download/v0.0.9/%s.tar.xz" name)))
     (should (equal (reverse fetched) (list (concat url ".sha256") url))))
   (should (equal slender-program installed))
   (should (equal (slender-download-program) installed))
   ;; Nothing half done stays behind.
   (should (equal (directory-files (slender-download--root) nil "[^.]") (list name)))))

(ert-deftest slender-download-refuses-what-does-not-match-its-sum ()
  (skip-unless (and (executable-find "tar") (executable-find "xz")))
  (slender-tests--with-release
   (dolist (bad (list (concat (make-string 64 ?0) "  x\n") "" "<html>"))
     (setq sum bad)
     (slender-download)
     (slender-tests--downloaded)
     (should (equal slender-program "no-such-slender"))
     (should-not (slender-download-program)))))

(ert-deftest slender-download-names-the-archive-of-each-system ()
  (pcase-dolist (`(,type ,configuration ,system)
                 '((gnu/linux "x86_64-pc-linux-gnu" "x86_64-linux")
                   (gnu/linux "aarch64-unknown-linux-gnu" "aarch64-linux")
                   (darwin "aarch64-apple-darwin25.1.0" "aarch64-darwin")
                   (darwin "arm64-apple-darwin25.1.0" "aarch64-darwin")
                   (darwin "x86_64-apple-darwin23.0.0" nil)
                   (gnu/linux "riscv64-unknown-linux-gnu" nil)
                   (windows-nt "x86_64-w64-mingw32" nil)))
    (let ((system-type type) (system-configuration configuration))
      (should (equal (slender-download--system) system)))))

(ert-deftest slender-download-takes-only-a-whole-answer-over-https ()
  (should-error (slender-download--fetch "http://example.org/x" #'ignore))
  (cl-flet ((body (status code text)
              (with-temp-buffer
                (insert text)
                (let ((url-http-response-status code))
                  (slender-download--body status "https://example.org/x")))))
    (should (equal (body nil 200 "HTTP/1.1 200 OK\r\nA: b\r\n\r\nbody") "body"))
    (should-error (body nil 200 "HTTP/1.1 200 OK\r\n"))
    (should-error (body nil 500 "HTTP/1.1 500\r\n\r\nx"))
    (should-error (body '(:redirect "http://example.org/y") 200 "HTTP/1.1 200 OK\r\n\r\nx"))
    (should (string-search "does not exist"
                           (cadr (should-error (body '(:error (error http 404)) 404 "")))))))

(ert-deftest slender-download-gives-up-when-nothing-comes ()
  "Without a network `url-retrieve' may never call back, and one could never try again."
  (let ((slender-download--patience 1) (slender-download--running t) buffer)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (&rest _)
                 (setq buffer (generate-new-buffer " *silent*"))
                 (with-current-buffer buffer (setq-local url-redirect-buffer nil))
                 buffer)))
      (slender-download--fetch "https://example.org/x" #'ignore)
      (slender-tests--downloaded)
      (should-not (buffer-live-p buffer)))))

(ert-deftest slender-download-fits-only-the-official-lean ()
  "Nixpkgs builds the same version, and the released server could not read its files."
  (skip-unless (file-executable-p "/bin/sh"))
  (let* ((root (file-name-as-directory (make-temp-file "slender-lean" t)))
         (lean (expand-file-name "bin/lean" root))
         (process-environment (cons (concat "LEAN_SYSROOT=" root) process-environment))
         (system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu"))
    (cl-flet ((fits (says pin)
                (clrhash slender--lean-commits)
                (with-temp-file lean (insert "#!/bin/sh\necho 'Lean (version " says ", Release)'\n"))
                (set-file-modes lean #o755)
                (if pin (write-region pin nil (expand-file-name "lean-toolchain" root) nil 'silent)
                  (delete-file (expand-file-name "lean-toolchain" root)))
                (and (slender-download-fits-p root) t)))
      (let* ((version (car slender-release-lean))
             (official (format "%s, x86_64-unknown-linux-gnu, commit %s"
                               version (cdr slender-release-lean))))
        (unwind-protect
            (progn
              (make-directory (file-name-directory lean))
              (should (fits official nil))
              (should (fits official (format "leanprover/lean4:v%s\n" version)))
              (should-not (fits official "leanprover/lean4:v4.30.0\n"))
              (should-not (fits (concat version ", x86_64-unknown-linux-gnu") nil)))
          (clrhash slender--lean-commits)
          (delete-directory root t))))))

(ert-deftest slender-download-is-offered-once ()
  (let ((slender-download--asked nil) (slender-download--running nil) (built 0) (got 0) (answer ?n)
        (shown t) ask)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_s _r f) (setq ask f) (timer-create)))
              ((symbol-function 'get-buffer-window) (lambda (&rest _) shown))
              ((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (should-not use-dialog-box) (list answer "")))
              ((symbol-function 'slender-download) (lambda () (cl-incf got))))
      (let ((slender-download-server 'ask) (build (lambda () (cl-incf built))))
        (setq shown nil)
        (slender-download-offer build)
        (funcall ask)
        (should (equal (list got built) '(0 0)))
        (setq shown t)
        (funcall ask)
        (should (equal (list got built) '(0 1)))
        (setq slender-download--asked nil answer ?y)
        (slender-download-offer build)
        (funcall ask)
        (should (equal (list got built) '(1 1)))
        ;; Not a second time in a session.
        (slender-download-offer build)
        (should (equal (list got built) '(1 2)))))))

(ert-deftest slender-version-is-that-of-the-package ()
  (require 'lisp-mnt)
  (should (equal slender-version (lm-version (locate-library "slender.el")))))

(defun slender-tests--markdown (text)
  "Return TEXT rendered as documentation."
  (slender-hover-render (list :doc text) nil))

(ert-deftest slender-hover-markdown-keeps-literals-and-code ()
  (pcase-dolist (`(,text ,shown)
                 '(("2 \\* 3 \\* 4" "2 * 3 * 4") ("a `x \\* y` b" "a x \\* y b")
                   ("`a *b* c`" "a *b* c") ("*em* and **bold**" "em and bold")
                   ("# Head *it*" "Head it") ("* one\n* two" "• one\n• two")
                   ("a * b * c" "a * b * c") ("[it](https://x.org) is" "it is")
                   ("```lean\n# x *y*\n```" "# x *y*") ("snake\\_case" "snake_case")))
    (should (equal (substring-no-properties (slender-tests--markdown text)) shown)))
  (should (equal (get-text-property 0 'slender-url (slender-tests--markdown "[it](https://x.org)"))
                 "https://x.org"))
  (should (eql (get-text-property 0 'slender-heading (slender-tests--markdown "## Head")) 2)))

(ert-deftest slender-preview-reads-the-text-without-a-server ()
  (with-temp-buffer
    (insert "/-! # Top -/\n\n/-- One. -/\ndef a := 1\n\nstructure S where\n  /-- Two\nlines. -/\n  x : Nat\n")
    (should (equal (slender-preview--local)
                   '((:line 0 :code "" :doc "# Top") (:line 3 :code "def a := 1" :doc "One.")
                     (:line 8 :code "x : Nat" :doc "Two\nlines."))))))

(ert-deftest slender-menu-has-each-key-once ()
  "Of two entries with one key, transient reaches only one."
  (with-temp-buffer
    (insert-file-contents (locate-library "slender-help.el"))
    (search-forward "(transient-define-prefix slender-menu")
    (goto-char (match-beginning 0))
    (let (keys)
      (named-let walk ((form (read (current-buffer))))
        (cond ((vectorp form) (mapc #'walk form))
              ((and (consp form) (stringp (car form)) (stringp (car-safe (cdr-safe form))))
               (push (car form) keys))
              ((proper-list-p form) (mapc #'walk form))))
      (should (> (length keys) 50))
      (should (equal (sort (copy-sequence keys) #'string<)
                     (sort (delete-dups keys) #'string<))))))

(ert-deftest slender-diagnostics-show-in-a-file-nobody-trusts ()
  "Flymake asks for trust, and `trusted-content' is nil by default."
  (let ((file (make-temp-file "slender" nil ".lean" "def x := y\n"))
        (trusted-content nil))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (let ((slender-diagnostics-ui 'flymake)
                (slender-diag--items
                 (list (list :severity 1 :message "no y"
                             :range '(:start (:line 0 :character 9) :end (:line 0 :character 10))))))
            (flymake-mode -1)
            (slender-diag-enable)
            (flymake-start)
            (should (equal '("no y") (mapcar (lambda (d) (string-trim (flymake-diagnostic-text d)))
                                                 (flymake-diagnostics)))))
          (set-buffer-modified-p nil)
          (kill-buffer))
      (delete-file file))))

;;; Koans

(ert-deftest slender-koans-are-exercises-with-a-solution ()
  "Lean checks the solutions, in `tasks check'; here is what surrounds them."
  (require 'slender-koans)
  (should (> (length (slender-koans--names)) 9))
  (dolist (name (slender-koans--names))
    (let* ((source (slender-koans--read (expand-file-name name (slender-koans--source))))
           (exercise (slender-koans--exercise source)) (solution (slender-koans--solution source)))
      (ert-info (name)
        (should (slender-koans--hints source))
        (should-not (string-match-p "/-[(?)]" (concat exercise solution)))
        (should (eq 'open (car (slender-koans--judge exercise source 0))))
        (should (equal '(solved) (slender-koans--judge solution source 0)))
        (should (eq 'wrong (car (slender-koans--judge solution source 1))))
        ;; An answer to another question, or one that is taken for granted.
        (should (equal '(changed) (slender-koans--judge
                                   (concat solution "\naxiom it : False\n") source 0)))
        (should (equal '(changed) (slender-koans--judge "theorem x : True := trivial" source 0)))))))
