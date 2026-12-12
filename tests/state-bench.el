;;; state-bench.el --- Time idle validation and redisplay checks -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'codediff)
(require 'benchmark)

(defun codediff-state-bench--sample (n label thunk)
  (garbage-collect)
  (let* ((before (memory-use-counts))
         (start (float-time))
         (gc gcs-done))
    (dotimes (_ 10000) (funcall thunk))
    (let ((elapsed (- (float-time) start)))
      (princ (format "%d panes %s 10000 calls %.2f ms %d GC %d conses\n"
                     n label (* 1000 elapsed) (- gcs-done gc)
                     (- (car (memory-use-counts)) (car before)))))))

(dolist (n '(2 3))
  (let* ((docs (cl-loop repeat n collect (generate-new-buffer " *state*")))
         (deadline (+ (float-time) 10))
         (s (codediff--open docs)))
    (unwind-protect
        (progn
          (while (and (not (codediff--session-viewports s)) (< (float-time) deadline))
            (codediff--tick)
            (sleep-for .002))
          (unless (codediff--session-viewports s) (error "No view"))
          (cancel-timer codediff--timer)
          (codediff-state-bench--sample n "fresh" (lambda () (codediff--fresh s)))
          (codediff-state-bench--sample n "step" (lambda () (codediff--step s)))
          (unless (codediff--fresh s) (error "Comparison unexpectedly invalidated")))
      (codediff--detach s)
      (mapc #'kill-buffer docs))))
;;; state-bench.el ends here
