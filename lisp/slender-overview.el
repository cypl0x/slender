;;; slender-overview.el --- the state of every file of a project  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; `slender-overview' lists every Lean file of the project with what is known about it, as the
;; Theories panel of Isabelle/jEdit does for a session.
;;
;; A file open in Emacs is live: its row follows the checking and the unsaved text.  Of any other
;; file Lake's last build is told, from the trace Lake keeps beside the compiled file, which has
;; the messages of that build.  Nothing is run for that.  A file whose build failed leaves no
;; trace, so it is `not built'; `c' has the server check it in the background, and it is live.
;;
;; Files are read a few at a time while Emacs is idle, so a project of thousands does not hold
;; anything up.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'slender-rpc)
(require 'slender-diag)

(declare-function slender--root "slender")
(declare-function slender-lake-build "slender-craft")

(defvar-local slender-overview--root nil "The project of this list.")
(defvar-local slender-overview--files nil "What is known, by relative name.")
(defvar-local slender-overview--queue nil "Relative names still to be read.")
(defvar-local slender-overview--timer nil "Timer of the next slice of reading.")
(defvar-local slender-overview--built 0 "When a build of everything last succeeded here.")
(defvar-local slender-overview--live nil "The rows of open files as last drawn.")
(defvar-local slender-overview--open-only nil "Non-nil to list only what needs attention.")

(cl-defstruct (slender-overview--file (:constructor slender-overview--file-make) (:copier nil))
  module imports source built errors warnings sorries)

;;; Reading

(defun slender-overview--list (root)
  "Return the Lean files below ROOT, relative, without those of packages."
  (sort (mapcar (lambda (file) (file-relative-name file root))
                (directory-files-recursively
                 root "\\`[^.].*\\.lean\\'" nil
                 (lambda (dir) (not (string-match-p "/\\(?:\\..*\\|build\\|node_modules\\)\\'" dir)))))
        #'string<))

(defun slender-overview--module (name)
  "Return the module a file of relative NAME would be."
  (string-replace "/" "." (file-name-sans-extension name)))

(defun slender-overview--imports (file)
  "Return the modules FILE imports."
  (with-temp-buffer
    (insert-file-contents-literally file nil 0 16384)
    (let (found)
      (while (re-search-forward
              "^\\(?:public \\)?\\(?:meta \\)?import +\\(?:all +\\)?\\([^ \n]+\\)" nil t)
        (push (decode-coding-string (match-string 1) 'utf-8) found))
      found)))

(defun slender-overview--trace (root name)
  "Return (MODULE . TRACE) for the file of relative NAME in ROOT, or nil.
TRACE is the file Lake left when it built MODULE.  A library may have its
sources in a directory of its own, which is no part of the module's name."
  (let ((parts (split-string (file-name-sans-extension name) "/")) found)
    (while (and parts (not found))
      (let ((file (expand-file-name (concat ".lake/build/lib/lean/" (string-join parts "/") ".trace")
                                    root)))
        (if (file-exists-p file) (setq found (cons (string-join parts ".") file)) (pop parts))))
    found))

(defun slender-overview--count (messages)
  "Return (ERRORS WARNINGS SORRIES) of MESSAGES, each (LEVEL . TEXT)."
  (let ((errors 0) (warnings 0) (sorries 0))
    (pcase-dolist (`(,level . ,text) messages)
      (cond ((equal level "error") (cl-incf errors))
            ((and (equal level "warning") (string-search "declaration uses `sorry`" text))
             (cl-incf sorries))
            ((equal level "warning") (cl-incf warnings))))
    (list errors warnings sorries)))

(defun slender-overview--read (root name)
  "Return what is known about the file of relative NAME in ROOT, from the disk."
  (let* ((file (expand-file-name name root))
         (built (slender-overview--trace root name))
         (trace (cdr built))
         (time (lambda (f) (float-time (file-attribute-modification-time (file-attributes f)))))
         (counts (when trace
                   (condition-case nil
                       (slender-overview--count
                        (mapcar (lambda (m) (cons (plist-get m :level) (plist-get m :message)))
                                (plist-get (with-temp-buffer
                                             (insert-file-contents trace)
                                             (json-parse-buffer :object-type 'plist))
                                           :log)))
                     (json-error '(0 0 0))))))
    (slender-overview--file-make
     :module (or (car built) (slender-overview--module name))
     :imports (slender-overview--imports file) :source (funcall time file)
     :built (and trace (funcall time trace))
     :errors (or (nth 0 counts) 0) :warnings (or (nth 1 counts) 0) :sorries (or (nth 2 counts) 0))))

(defun slender-overview--slice (list)
  "Read some more files of LIST, a buffer, and go on later unless all are read."
  (when (buffer-live-p list)
    (with-current-buffer list
      (let ((until (+ (float-time) 0.02)))
        (while (and slender-overview--queue (< (float-time) until) (not (input-pending-p)))
          (let ((name (pop slender-overview--queue)))
            (when (file-readable-p (expand-file-name name slender-overview--root))
              (puthash name (slender-overview--read slender-overview--root name)
                       slender-overview--files)))))
      (if slender-overview--queue
          (setq slender-overview--timer
                (run-with-timer 0.02 nil #'slender-overview--slice list))
        (setq slender-overview--timer nil)
        (slender-overview--draw)))))

;;; States

(defun slender-overview--buffers (root)
  "Return the live buffers of files in ROOT, by relative name."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (b (buffer-list) table)
      (when (and (buffer-local-value 'slender--attached b) (buffer-file-name b)
                 (file-in-directory-p (buffer-file-name b) root))
        (puthash (file-relative-name (buffer-file-name b) root) b table)))))

(defun slender-overview--stale (files built)
  "Return a table of the names in FILES that a build would build again.
The value is `changed' or `import'.  What is older than BUILT is not."
  (let ((modules (make-hash-table :test #'equal)) (state (make-hash-table :test #'equal)))
    (maphash (lambda (name file) (puthash (slender-overview--file-module file) name modules)) files)
    (cl-labels
        ((visit (name)
           (let ((known (gethash name state 'new)))
             (if (not (eq known 'new)) known
               (puthash name nil state)  ; a cycle ends here
               (let ((f (gethash name files)))
                 (puthash name
                          (cond ((null (slender-overview--file-built f)) 'missing)
                                ((> (slender-overview--file-source f)
                                    (max built (slender-overview--file-built f)))
                                 'changed)
                                ((cl-some (lambda (m)
                                            (when-let* ((n (gethash m modules))) (visit n)))
                                          (slender-overview--file-imports f))
                                 'import))
                          state))))))
      (maphash (lambda (name _) (visit name)) files))
    state))

(defun slender-overview--row (file buffer stale)
  "Return (STATE FACE ERRORS WARNINGS SORRIES) of a file.
FILE is what the disk says, BUFFER where it is open, STALE why its build
is out of date."
  (if buffer
      (with-current-buffer buffer
        (let ((counts (slender-overview--count
                       (mapcar (lambda (d) (cons (pcase (plist-get d :severity)
                                                   (1 "error") (2 "warning"))
                                                 (or (plist-get d :message) "")))
                               slender-diag--items))))
          (append (cond (slender-progress '("checking" slender-checking))
                        ((> (car counts) 0) '("errors" error))
                        (t '("checked" success)))
                  counts)))
    (append (pcase stale
              ('missing '("not built" shadow))
              ('changed '("changed" warning))
              ('import '("import changed" warning))
              (_ '("built" success)))
            (list (slender-overview--file-errors file) (slender-overview--file-warnings file)
                  (slender-overview--file-sorries file)))))

(defun slender-overview--live-rows ()
  "Return (NAME TIME . ROW) for every open file, TIME being when it was saved."
  (let (rows)
    (maphash (lambda (name buffer)
               (push (cons name (cons (float-time (with-current-buffer buffer (visited-file-modtime)))
                                      (slender-overview--row nil buffer nil)))
                     rows))
             (slender-overview--buffers slender-overview--root))
    (sort rows (lambda (a b) (string< (car a) (car b))))))

(defun slender-overview--draw ()
  "Draw the list from what is known."
  (setq slender-overview--live (slender-overview--live-rows))
  ;; What is saved here makes the files that import it out of date.
  (pcase-dolist (`(,name ,time . ,_) slender-overview--live)
    (when-let* ((file (gethash name slender-overview--files)))
      (setf (slender-overview--file-source file) time)))
  (let* ((live (slender-overview--buffers slender-overview--root))
         (stale (slender-overview--stale slender-overview--files slender-overview--built))
         (total 0) (fine 0) (sorries 0) rows)
    (maphash
     (lambda (name file)
       (pcase-let* ((`(,state ,face ,errors ,warnings ,holes)
                     (slender-overview--row file (gethash name live) (gethash name stale)))
                    (good (and (member state '("built" "checked")) (= 0 errors holes)))
                    (number (lambda (n face) (if (= n 0) "" (propertize (number-to-string n)
                                                                        'face face)))))
         (cl-incf total) (cl-incf sorries holes) (when good (cl-incf fine))
         (unless (and good slender-overview--open-only)
           (push (list name (vector (propertize state 'face face)
                                    (funcall number errors 'error)
                                    (funcall number warnings 'warning)
                                    (funcall number holes 'warning)
                                    (cons name '(face default action slender-overview--button))))
                 rows))))
     slender-overview--files)
    (setq tabulated-list-entries (nreverse rows)
          mode-line-process (format " %d of %d fine, %d sorry" fine total sorries))
    (let ((window (get-buffer-window (current-buffer) t)))
      (tabulated-list-print t)
      (when window (set-window-point window (point))))
    (force-mode-line-update)))

(defun slender-overview--number-sorter (column)
  "Return a predicate that sorts by the number in COLUMN, largest first."
  (lambda (a b) (> (string-to-number (aref (cadr a) column))
                   (string-to-number (aref (cadr b) column)))))

(defvar slender-overview--follow-timer nil "Timer that brings shown lists up to date.")

(defun slender-overview--follow (&rest _)
  "Bring the lists that are shown up to date, once Emacs rests."
  (unless slender-overview--follow-timer
    (setq slender-overview--follow-timer
          (run-with-idle-timer
           0.3 nil
           (lambda ()
             (setq slender-overview--follow-timer nil)
             (dolist (w (window-list-1 nil nil t))
               (with-current-buffer (window-buffer w)
                 (when (and (derived-mode-p 'slender-overview-mode) (not slender-overview--timer)
                            (not (equal slender-overview--live (slender-overview--live-rows))))
                   (slender-overview--draw)))))))))

;;; Commands

(defun slender-overview--button (button)
  "Visit the file of BUTTON."
  (slender-overview-visit (button-label button)))

(defun slender-overview-visit (&optional name)
  "Visit the file of this row, or the one of relative NAME."
  (interactive)
  (find-file-other-window
   (expand-file-name (or name (tabulated-list-get-id) (user-error "No file here"))
                     slender-overview--root)))

(defun slender-overview--check (names)
  "Open the files NAMES in the background, so that the server checks them."
  (let ((root slender-overview--root))
    (dolist (name names) (find-file-noselect (expand-file-name name root) t))
    (slender-overview--follow)))

(defun slender-overview-check ()
  "Have the server check the file of this row, without showing it."
  (interactive)
  (slender-overview--check (list (or (tabulated-list-get-id) (user-error "No file here"))))
  (forward-line))

(defun slender-overview-check-all ()
  "Have the server check every file listed whose build is missing or out of date.
Each open file takes a process of Lean, so more than a few are asked about."
  (interactive)
  (let ((names (cl-loop for (name row) in tabulated-list-entries
                        when (member (substring-no-properties (aref row 0))
                                     '("not built" "changed" "import changed"))
                        collect name)))
    (cond ((null names) (message "Every file listed is open or built"))
          ((or (< (length names) 6)
               (y-or-n-p (format "Open %d files, each with a Lean process of its own? "
                                 (length names))))
           (slender-overview--check names)))))

(defun slender-overview-build ()
  "Build the project with Lake, then read what it left."
  (interactive)
  (let ((list (current-buffer)))
    (with-current-buffer (slender-lake-build)
      (add-hook 'compilation-finish-functions
                (lambda (_ status)
                  (when (buffer-live-p list)
                    (with-current-buffer list
                      (when (string-prefix-p "finished" status)
                        (setq slender-overview--built (float-time)))
                      (slender-overview--reread))))
                nil t))))

(defun slender-overview-filter ()
  "List only the files that need attention, or all again."
  (interactive)
  (setq slender-overview--open-only (not slender-overview--open-only))
  (slender-overview--draw)
  (message (if slender-overview--open-only "Only files with something left to do" "Every file")))

(defun slender-overview--reread (&rest _)
  "Read the project of this list again."
  (when slender-overview--timer (cancel-timer slender-overview--timer))
  (setq slender-overview--files (make-hash-table :test #'equal)
        slender-overview--queue (slender-overview--list slender-overview--root)
        mode-line-process " reading")
  (slender-overview--slice (current-buffer)))

(defvar-keymap slender-overview-mode-map
  :parent tabulated-list-mode-map
  "RET" #'slender-overview-visit
  "c" #'slender-overview-check
  "C" #'slender-overview-check-all
  "b" #'slender-overview-build
  "f" #'slender-overview-filter)

(define-derived-mode slender-overview-mode tabulated-list-mode "Overview"
  "The state of every Lean file of a project.
\\{slender-overview-mode-map}"
  (setq tabulated-list-format
        (vector '("State" 15 t)
                (list "Errors" 7 (slender-overview--number-sorter 1) :right-align t)
                (list "Warnings" 9 (slender-overview--number-sorter 2) :right-align t)
                (list "sorry" 6 (slender-overview--number-sorter 3) :right-align t)
                '("File" 0 t))
        tabulated-list-padding 1)
  (setq-local revert-buffer-function #'slender-overview--reread)
  (tabulated-list-init-header)
  (add-hook 'slender-diag-update-hook #'slender-overview--follow)
  (add-hook 'slender-progress-update-hook #'slender-overview--follow))

(defun slender-overview ()
  "List every Lean file of this project with its state.
Open files are live, of the others Lake's last build is told."
  (interactive)
  (let* ((root (slender--root))
         (list (get-buffer-create
                (format "*slender-overview: %s*"
                        (file-name-nondirectory (directory-file-name root))))))
    (with-current-buffer list
      (unless (derived-mode-p 'slender-overview-mode) (slender-overview-mode))
      (setq slender-overview--root root default-directory root)
      (slender-overview--reread))
    (pop-to-buffer list)
    (message (substitute-command-keys
              (concat "\\<slender-overview-mode-map>\\[slender-overview-check] checks a file, "
                      "\\[slender-overview-check-all] all that need it, "
                      "\\[slender-overview-build] builds, \\[slender-overview-filter] filters")))))

(provide 'slender-overview)
;;; slender-overview.el ends here
