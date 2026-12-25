;;; slender-hover.el --- Semantic tokens outside the buffer  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; The echo area, the ElDoc buffer and the goal panel show the faces of the buffer's semantic
;; tokens.  The server knows what each printed piece of a term stands for, so nothing here
;; guesses from the look of a word.  See Slender/Server/Hover.lean.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'slender-rpc)
(require 'slender-doc)
(require 'slender-tokens)

(declare-function slender-rpc-call "slender-panel")
(declare-function slender-server-p "slender-panel")
(declare-function slender--markup "slender-nav")

(defface slender-hover-code '((t :inherit font-lock-constant-face))
  "Quoted code of a docstring, for words without a token."
  :group 'slender-faces)

(defface slender-hover-module '((t :inherit shadow :slant italic))
  "The module a hovered constant comes from."
  :group 'slender-faces)

(defface slender-hover-rule '((t :inherit shadow))
  "The line between parts of a hover."
  :group 'slender-faces)

(defun slender-hover-paint (decoder spans base &optional offset)
  "Paint SPANS with faces from DECODER; characters count from BASE.
The current buffer holds the text.  OFFSET is added to each span.  Faces
go in front of those already there: a token is foreground, so the
background of a diff mark stays, while the colour of an error gives way."
  (let ((max (point-max)))
    (seq-do
     (lambda (s)
       (let* ((beg (+ base (or offset 0) (plist-get s :start)))
              (end (min max (+ beg (plist-get s :length)))))
         (when (< beg end)
           (dolist (face (reverse (slender-tok--face decoder (plist-get s :type)
                                                     (plist-get s :mods))))
             (add-face-text-property beg end face)))))
     spans)))

(defface slender-hover-heading '((t :inherit bold))
  "Headings in documentation."
  :group 'slender-faces)

(defun slender-hover--literal-p (pos)
  "Return non-nil when the character at POS is text, whatever Markdown makes of it."
  (or (get-text-property pos 'slender-literal)
      (let ((face (get-text-property pos 'face)))
        (memq 'slender-hover-code (if (listp face) face (list face))))))

(defun slender-hover--mark (regexp eol face)
  "Give the text that REGEXP marks up to EOL its FACE, and delete the marks.
Group 1 is the text with its marks and group 2 the text.  A group 3 is
the address of a link."
  (save-excursion
    (while (re-search-forward regexp eol t)
      (if (slender-hover--literal-p (match-beginning 1))
          (goto-char (1+ (match-beginning 1)))
        (let ((beg (match-beginning 1)) (from (match-beginning 2))
              (to (copy-marker (match-end 2))) (end (match-end 1))
              (url (match-string-no-properties 3)))
          (add-face-text-property from to face t)
          (when url (put-text-property from to 'slender-url url))
          (delete-region to end)
          (delete-region beg from)
          (goto-char to))))))

(defun slender-hover--line (eol)
  "Render the Markdown between point and the marker EOL."
  (cond
   ((looking-at "\\(#+\\) +")
    (let ((level (- (match-end 1) (match-beginning 1))))
      (replace-match "")
      (add-face-text-property (point) eol 'slender-hover-heading t)
      (put-text-property (point) eol 'slender-heading level)))
   ((looking-at " *\\([*-]\\) +[^ \n]")
    (replace-match "•" t t nil 1)))
  (goto-char (pos-bol))
  ;; Code first, then what is escaped: nothing in either is a mark.
  (slender-hover--mark "\\(`\\([^`\n]+\\)`\\)" eol 'slender-hover-code)
  (save-excursion
    (while (re-search-forward "\\\\[][!-/:-@\\^_`{-~]" eol t)
      (unless (slender-hover--literal-p (match-beginning 0))
        (delete-region (match-beginning 0) (1+ (match-beginning 0)))
        (put-text-property (1- (point)) (point) 'slender-literal t))))
  (slender-hover--mark "\\(\\[\\([^]\n]+\\)\\](\\([^) \n]+\\))\\)" eol 'link)
  (slender-hover--mark "\\(\\*\\*\\([^\n]+?\\)\\*\\*\\)" eol 'bold)
  (slender-hover--mark "\\(?:^\\|[^[:alnum:]*]\\)\\(\\*\\([^* \n][^*\n]*\\)\\*\\)" eol 'italic))

(defun slender-hover--markdown (beg)
  "Render the Markdown of the docstring from BEG to the end of the buffer.
Faces are on characters, so tokens painted earlier survive deleting markers."
  (goto-char beg)
  (let ((fence nil))
    (while (not (eobp))
      (cond
       ((and (looking-at " *\\(```+\\)[^`\n]*$")
             (or (not fence) (equal fence (match-string 1))))
        (setq fence (unless fence (match-string 1)))
        (delete-region (pos-bol) (min (point-max) (1+ (pos-eol)))))
       (fence
        (add-face-text-property (pos-bol) (pos-eol) 'slender-hover-code t)
        (forward-line 1))
       ((looking-at "^\\*\\*\\*$")
        (replace-match (propertize (make-string 40 ?─) 'face 'slender-hover-rule))
        (forward-line 1))
       ((looking-at "^\\*\\(import .+\\)\\*$")
        (replace-match (propertize (match-string 1) 'face 'slender-hover-module) t t)
        (forward-line 1))
       (t
        (let ((eol (copy-marker (pos-eol))))
          (slender-hover--line eol)
          (goto-char eol)
          (forward-line 1)))))))

(defun slender-hover-render (result decoder)
  "Return the display text of the `Slender.hover' RESULT, with faces from DECODER."
  (with-temp-buffer
    (let ((code (plist-get result :code))
          (doc (plist-get result :doc)))
      (when (and code (not (string-empty-p code)))
        (insert code)
        (slender-hover-paint decoder (plist-get result :spans) 1)
        (when (and doc (not (string-empty-p doc))) (insert "\n\n")))
      (when doc
        (let ((beg (point)))
          (insert doc)
          (slender-hover-paint decoder (plist-get result :docSpans) beg)
          (slender-hover--markdown beg))))
    (string-trim (buffer-string))))

(defun slender-hover--stock (callback)
  "Hover through the stock request, which a stock server answers, into CALLBACK."
  (slender-rpc-request
   slender--conn "textDocument/hover" (slender-doc-position-params)
   (lambda (r)
     (funcall callback (and r (string-trim (slender--markup (plist-get r :contents))))))))

(defun slender--eldoc-hover (callback &rest _)
  "ElDoc function showing hover information through CALLBACK."
  (when slender--attached
    (slender-doc-flush)
    (if (slender-server-p)
        (let ((buffer (current-buffer))
              (decoder (slender-tok--decoder slender--conn))
              (pos (slender-doc-position)))
          (slender-rpc-call
           "Slender.hover" (list :position pos) pos
           (lambda (r) (funcall callback (and r (slender-hover-render r decoder))))
           (lambda (_)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer (slender-hover--stock callback))))))
      (slender-hover--stock callback))
    t))

(defun slender-hover-text (text callback)
  "Call CALLBACK with TEXT, code in the scope at point, painted with tokens."
  (if (not (slender-server-p))
      (funcall callback text)
    (let ((decoder (slender-tok--decoder slender--conn))
          (pos (slender-doc-position)))
      (slender-rpc-call
       "Slender.textTokens" (list :position pos :text text) pos
       (lambda (spans)
         (funcall callback (with-temp-buffer
                             (insert text)
                             (slender-hover-paint decoder spans 1)
                             (buffer-string))))
       (lambda (_) (funcall callback text))))))

(defun slender--eldoc-signature (callback &rest _)
  "ElDoc function showing signature help through CALLBACK."
  (when (and slender--attached (eq (char-before) ?\s))
    (let ((buffer (current-buffer)))
      (slender-rpc-request
       slender--conn "textDocument/signatureHelp" (slender-doc-position-params)
       (lambda (r)
         (when (and r (> (length (plist-get r :signatures)) 0) (buffer-live-p buffer))
           (with-current-buffer buffer
             (slender-hover-text (plist-get (aref (plist-get r :signatures) 0) :label)
                                 callback))))))
    t))

(provide 'slender-hover)
;;; slender-hover.el ends here
