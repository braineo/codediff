;;; move-bench.el --- Moved block lookup costs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Two pairs in three panes.  Reverse the order in the modified document.
;; Each measured lookup paints and clips one eight-line interval.
(require 'codediff-view)
(defun codediff-move-bench--pair (count)
  (let ((moves (make-vector count nil)))
    (dotimes (i count)
      (let* ((a (* i 8)) (b (* (- count i 1) 8)))
        (aset moves i (list :lines (vector a (+ a 4) b (+ b 6))))))
    (list :moves moves)))
(defun codediff-move-bench--run (count times)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (make-string (* 8 count) ?\n))
      (let* ((index (list :lines (vconcat (number-sequence 0 (* 8 count)))))
             (s (make-codediff--session
                 :versions (make-list 3 (list (current-buffer) 1 1 (point-max)))
                 :indices (make-vector 3 index)
                 :results (list (codediff-move-bench--pair count) (codediff-move-bench--pair count))))
             (millis nil) (created 0) (cold nil))
        (garbage-collect)
        (dotimes (i (1+ times))
          (let ((lo (* 8 (mod (* i 311) count)))
                (t0 (float-time)))
            (dotimes (k 3) (codediff--moves s (selected-window) k lo (+ lo 8)))
            (if (zerop i) (setq cold (* 1000 (- (float-time) t0)))
              (push (* 1000 (- (float-time) t0)) millis))
            (cl-incf created (length (codediff--session-overlays s)))
            (mapc #'delete-overlay (codediff--session-overlays s))
            (setf (codediff--session-overlays s) nil)))
        (setq millis (sort millis #'<))
        (princ (format "%s moves=%d panes=3 trajectory=%d overlays=%d cold=%.3f p50=%.4f p95=%.4f total=%.3f ms\n"
                       (locate-library "codediff-view") count times created cold
                       (nth (/ times 2) millis) (nth (1- (ceiling (* 0.95 times))) millis)
                       (apply #'+ millis)))))))
(codediff-move-bench--run 1000 300)
(codediff-move-bench--run 10000 300)
;;; move-bench.el ends here
