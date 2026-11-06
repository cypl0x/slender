;;; slender-graph.el --- dependency graph of a file  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Declarations of this file as an SVG drawn by Emacs itself, each to the right of what it
;; uses, coloured by what it rests on.  A `sorry' deep in a file shows as a red path to
;; everything that inherits it.  Click a node to go to its source.

;;; Code:

(require 'cl-lib)
(require 'svg)
(require 'slender-panel)

(defcustom slender-graph-limit 150
  "Most declarations drawn.  Beyond that a graph stops being readable."
  :type 'natnum :group 'slender)

(defconst slender-graph--node-width 170)
(defconst slender-graph--node-height 24)
(defconst slender-graph--gap-x 60)
(defconst slender-graph--gap-y 12)

(defun slender-graph-depths (nodes edges)
  "Return a hash from each of NODES to its depth under EDGES.
EDGES are (USER . USED) pairs.  A node stands right of everything it uses."
  (let ((depth (make-hash-table :test #'equal))
        (uses (make-hash-table :test #'equal)))
    (pcase-dolist (`(,user . ,used) edges)
      (push used (gethash user uses)))
    (cl-labels ((walk (n trail)
                  (or (gethash n depth)
                      (puthash n
                               (if (member n trail) 0
                                 (cl-loop for u in (gethash n uses)
                                          maximize (1+ (walk u (cons n trail)))
                                          into d
                                          finally return (or d 0)))
                               depth))))
      (dolist (n nodes) (walk n nil)))
    depth))

(defun slender-graph--colour (node)
  "Return the fill of NODE."
  (cond ((plist-get node :sorry_) "#e06c75")
        ((plist-get node :custom) "#e5a050")
        ((equal (plist-get node :kind) "theorem") "#7fb685")
        (t "#6c9bd2")))

(defun slender-graph--short (name)
  "Return NAME cut to fit a node."
  (let ((n (car (last (split-string name "\\.")))))
    (if (> (length n) 20) (concat (substring n 0 19) "…") n)))

(defun slender-graph--layout (nodes depth)
  "Return an alist from node name to (X . Y) for NODES under DEPTH."
  (let ((rows (make-hash-table)) (out nil))
    (dolist (node nodes)
      (let* ((name (plist-get node :name))
             (d (gethash name depth 0))
             (row (gethash d rows 0)))
        (puthash d (1+ row) rows)
        (push (cons name (cons (+ 10 (* d (+ slender-graph--node-width slender-graph--gap-x)))
                               (+ 10 (* row (+ slender-graph--node-height slender-graph--gap-y)))))
              out)))
    out))

(defun slender-graph--svg (nodes edges places)
  "Return the SVG of NODES and EDGES at PLACES."
  (let* ((w (+ 20 slender-graph--node-width
               (apply #'max 0 (mapcar #'cadr places))))
         (h (+ 20 slender-graph--node-height
               (apply #'max 0 (mapcar #'cddr places))))
         (svg (svg-create w h)))
    (pcase-dolist (`(,user . ,used) edges)
      (let ((a (cdr (assoc user places))) (b (cdr (assoc used places))))
        (when (and a b)
          (svg-line svg
                    (+ (car b) slender-graph--node-width)
                    (+ (cdr b) (/ slender-graph--node-height 2))
                    (car a) (+ (cdr a) (/ slender-graph--node-height 2))
                    :stroke-color "#888888" :stroke-width 1))))
    (dolist (node nodes)
      (pcase-let ((`(,x . ,y) (cdr (assoc (plist-get node :name) places))))
        (svg-rectangle svg x y slender-graph--node-width slender-graph--node-height
                       :fill-color (slender-graph--colour node) :rx 4)
        (svg-text svg (slender-graph--short (plist-get node :name))
                  :x (+ x 6) :y (+ y 16) :font-size 12 :fill "#101010")))
    svg))

(defun slender-graph--jump (source line)
  "Show LINE of buffer SOURCE, counted from 0."
  (pop-to-buffer source)
  (goto-char (point-min))
  (forward-line line))

(defun slender-graph--map (nodes places source)
  "Return an image map for NODES at PLACES and a keymap that jumps into SOURCE.
A click arrives as `mouse-1' with the area in its position, with or without
the area as a prefix key, so the area is read from the event.  The keyboard
gets the same jumps by name."
  (let ((keymap (make-sparse-keymap)) (areas nil) (lines nil) (names nil) (i 0))
    (dolist (node nodes)
      (pcase-let* ((name (plist-get node :name))
                   (`(,x . ,y) (cdr (assoc name places)))
                   (id (intern (format "slender-node-%d" (cl-incf i)))))
        (push (cons id (plist-get node :line)) lines)
        (push (cons name (plist-get node :line)) names)
        (push (list (cons 'rect (cons (cons x y)
                                      (cons (+ x slender-graph--node-width)
                                            (+ y slender-graph--node-height))))
                    id (list 'pointer 'hand 'help-echo name))
              areas)))
    (let ((click (lambda (event)
                   (interactive "e")
                   (when-let* ((line (alist-get (posn-area (event-start event)) lines)))
                     (slender-graph--jump source line)))))
      (define-key keymap [mouse-1] click)
      (pcase-dolist (`(,id . ,_) lines)
        (define-key keymap (vector id 'mouse-1) click)))
    (define-key keymap (kbd "RET")
                (lambda ()
                  (interactive)
                  (let ((name (completing-read "Declaration: " names nil t)))
                    (slender-graph--jump source (cdr (assoc name names))))))
    (cons areas keymap)))

(defun slender-graph--show (result source)
  "Draw RESULT of the graph request for buffer SOURCE."
  (let* ((nodes (seq-take (append (plist-get result :nodes) nil) slender-graph-limit))
         (names (mapcar (lambda (n) (plist-get n :name)) nodes))
         (edges (cl-loop for e across (plist-get result :edges)
                         for user = (plist-get e :user)
                         for used = (plist-get e :used)
                         when (and (member user names) (member used names))
                         collect (cons user used)))
         (places (slender-graph--layout nodes (slender-graph-depths names edges)))
         (svg (slender-graph--svg nodes edges places))
         (map (slender-graph--map nodes places source)))
    (with-current-buffer (get-buffer-create "*slender-graph*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize " " 'display (svg-image svg :map (car map))
                            'keymap (cdr map)))
        (insert "\n\nRET or a click on a node goes to its source.\n\nred: rests on sorry   orange: on an axiom of its own   "
                "green: theorem   blue: definition\n")
        (goto-char (point-min)))
      (special-mode)
      (display-buffer (current-buffer)))))

(defun slender-graph ()
  "Show how the declarations of this file depend on each other."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((source (current-buffer))
        (pos (save-excursion
               (goto-char (point-max))
               (skip-chars-backward " \t\n")
               (slender-doc-position))))
    (slender-rpc-call "Slender.graph" (list :position pos) pos
                      (lambda (r) (slender-graph--show r source))
                      (lambda (e) (message "Graph failed: %s" (plist-get e :message))))))

(provide 'slender-graph)
;;; slender-graph.el ends here
