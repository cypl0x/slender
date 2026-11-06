;;; latency.el --- the cost of tokens outside the buffer  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;; `slender-latency' answers, in milliseconds, how long a hover takes with and without
;; tokens, and a redraw's request for the tokens of a goal.  Each call waits for its reply,
;; so nothing else of the client runs in between.

(defun slender-latency--time (start n)
  "Median and maximum of N runs of START, which calls its argument when done."
  (let (times)
    (dotimes (_ n)
      (let ((t0 (float-time)) done)
        (funcall start (lambda (&rest _) (setq done t)))
        (while (not done) (accept-process-output nil 0.0005))
        (push (* 1000 (- (float-time) t0)) times)))
    (let ((sorted (sort times #'<)))
      (list (nth (/ n 2) sorted) (car (last sorted))))))

(defun slender-latency (n)
  "Measure N hovers at point, stock and with tokens, and painting goal pieces."
  (let ((pos (slender-doc-position))
        (decoder (slender-tok--decoder slender--conn)))
    (list
     :stock-hover (slender-latency--time #'slender-hover--stock n)
     :token-hover
     (slender-latency--time
      (lambda (done)
        (slender-rpc-call "Slender.hover" (list :position pos) pos
                          (lambda (r) (funcall done (slender-hover-render r decoder)))))
      n))))

(defun slender-latency-pieces (n)
  "Measure N requests for the tokens of the goal the panel shows now."
  (let (pieces)
    (cl-letf* ((old (symbol-function 'slender-panel--paint-pieces))
               ((symbol-function 'slender-panel--paint-pieces)
                (lambda (panel ps) (setq pieces ps) (funcall old panel ps))))
      (setq slender-panel--last nil)
      (slender-panel--update)
      (while (not pieces) (accept-process-output nil 0.005)))
    (let ((wire (vconcat (mapcar (lambda (p) (list :info (nth 1 p) :text (nth 2 p))) pieces)))
          (pos (slender-doc-position)))
      (list :pieces (length pieces)
            :tokens (slender-latency--time
                     (lambda (done)
                       (slender-rpc-call "Slender.pieceTokens" (list :pieces wire) pos done))
                     n)))))

(provide 'latency)
