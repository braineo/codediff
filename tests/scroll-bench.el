;;; scroll-bench.el --- GUI scrolling latency and churn -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This script exits Emacs.  Run in a dedicated GUI process after make:
;; CODEDIFF_LOG="$PWD/scroll.tsv" emacs -Q -L "$PWD" -l "$PWD/tests/scroll-bench.el"
;; CODEDIFF_STEPS sets the sample count for each trajectory (default 60).
;; To compare checkouts use -L to choose Lisp and --eval to set
;; codediff-module to the same absolute module path in both processes.
;;
;; Each row follows nine warmup frames.  Timing starts after changing B's
;; window-start (1 or 3 document lines) or its pixel remainder.  It includes
;; view synchronization, rendering and redisplay, excluding input dispatch,
;; timer scheduling, diff computation and initial fontification.  Invocation
;; counts are totals for a separate untimed replay.  Misses count frames
;; where redisplay changed the requested source start or a pane did not
;; retain the requested pixel remainder.  See display.el for geometry tests.

(require 'codediff)
(require 'pixel-scroll)

(defconst codediff-scroll--steps
  (string-to-number (or (getenv "CODEDIFF_STEPS") "60")))
(defconst codediff-scroll--file
  (or (getenv "CODEDIFF_LOG") (error "Run in a separate GUI Emacs with CODEDIFF_LOG set")))

(defun codediff-scroll--log (format-string &rest args)
  (write-region (concat (apply #'format format-string args) "\n") nil
                codediff-scroll--file t 'silent))

(defun codediff-scroll--fixture (buffer variant kind)
  ;; Distinct base rows keep line alignment stable.  B is always the driver.
  (with-current-buffer buffer
    (dotimes (i (max 900 (+ 300 (* 3 codediff-scroll--steps))))
      (when (and (eq kind 'gaps) (= (% i 12) (* 4 variant)))
        (dotimes (j (aref [3 2 4] variant))
          (insert (format ";; unique block %d-%d-%d\n" variant i j))))
      (let ((change (pcase kind
                      ('dense (= (% i 2) 0))
                      ('sparse (= (% i 97) 12))
                      ('wrap (= (% i 5) 0)))))
        (insert (format "(setq item-%04d %s)" i
                        (if change (aref ["old" "new" "alt"] variant) "same")))
        (when (and (eq kind 'wrap) (memq (% i 5) '(0 2)))
          (insert " ;; " (make-string (if change (aref [175 88 238] variant) 130) ?w)))
        (insert "\n")))
    (goto-char (point-min))
    (emacs-lisp-mode)
    (setq-local truncate-partial-width-windows nil)
    (setq-local truncate-lines (not (eq kind 'wrap)))
    (font-lock-mode 1)
    (font-lock-ensure)
    (set-buffer-modified-p nil)))

(defun codediff-scroll--seek (session window trajectory frame)
  ;; Position the driver outside the timed section.  Keep point on screen
  ;; so redisplay cannot silently undo the change to window-start.
  (let* ((pixel (eq trajectory 'pixel))
         (line (+ 83 (if pixel 0 (* trajectory frame))))
         (start (codediff--pos session 1 line))
         (pixels (if pixel (% frame (max 2 (1- (window-default-line-height window)))) 0)))
    (unless (and pixel (> frame 0))
      (set-window-point window (codediff--pos session 1 (+ line 2)))
      (set-window-start window start))
    (set-window-vscroll window pixels t)
    (cons start pixels)))

(defvar codediff-scroll--counters nil)

(defun codediff-scroll--measure (&rest _)
  (when codediff-scroll--counters (cl-incf (aref codediff-scroll--counters 0))))
(defun codediff-scroll--create (&rest _)
  (when codediff-scroll--counters (cl-incf (aref codediff-scroll--counters 1))))
(defun codediff-scroll--delete (&rest _)
  (when codediff-scroll--counters (cl-incf (aref codediff-scroll--counters 2))))

(defun codediff-scroll--percentiles (times)
  (let* ((sorted (sort times #'<))
         (n (length sorted)))
    (list (/ (+ (nth (/ (1- n) 2) sorted) (nth (/ n 2) sorted)) 2.0)
          (nth (1- (ceiling (* n 95) 100)) sorted))))

(defun codediff-scroll--trace (s trajectory counters)
  (let* ((windows (codediff--session-windows s))
         (driver (cadr windows))
         (misses 0)
         updates displays totals)
    (dotimes (i 9)
      (codediff-scroll--seek s driver trajectory i)
      (codediff--update-view s)
      (redisplay t))
    (garbage-collect)
    (let ((gc-start gcs-done))
      (dotimes (i codediff-scroll--steps)
        (let* ((requested (codediff-scroll--seek s driver trajectory (+ 9 i)))
               (codediff-scroll--counters counters)
               (before (float-time)))
          (codediff--update-view s)
          (let ((middle (float-time)))
            (redisplay t)
            (let ((after (float-time)))
              (push (* 1000 (- middle before)) updates)
              (push (* 1000 (- after middle)) displays)
              (push (* 1000 (- after before)) totals)))
          (unless (and (= (window-start driver) (car requested))
                       (cl-every (lambda (w) (= (window-vscroll w t) (cdr requested))) windows))
            (cl-incf misses))))
      (append (codediff-scroll--percentiles updates)
              (codediff-scroll--percentiles displays)
              (codediff-scroll--percentiles totals)
              (list (- gcs-done gc-start) misses)))))

(defun codediff-scroll--pass (buffers counts)
  ;; Prevent independent timer updates during sampling.  Compute the real
  ;; session asynchronously and leave default display options in place.
  (let ((codediff--busy t) s rows)
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (dolist (b buffers) (with-current-buffer b (goto-char (point-min))))
            (setq s (codediff--open buffers))
            (redisplay t)
            (let ((until (+ (float-time) 30)))
              (while (not (codediff--session-hunks s))
                (when (> (float-time) until) (error "No diff result in 30 s"))
                (codediff--step s)
                (sleep-for 0.005)))
            (when (codediff--session-timeout s) (error "Diff timed out"))
            (dolist (trajectory '(1 3 pixel))
              (let* ((calls (and counts (vector 0 0 0)))
                     (stats (codediff-scroll--trace s trajectory calls)))
                (push (if counts (append calls nil)
                        (append (list (length (codediff--session-hunks s)) trajectory) stats))
                      rows))))
        (when s (codediff--detach s))))
    (nreverse rows)))

(defun codediff-scroll--case (kind panes)
  (let ((buffers (cl-loop for k below panes collect (generate-new-buffer " *scroll fixture*")))
        timings counts)
    (unwind-protect
        (progn
          (cl-loop for b in buffers for k from 0 do (codediff-scroll--fixture b k kind))
          ;; Run the same route twice.  Calls to advised builtins and
          ;; counter increments never contaminate the timing pass.
          (setq timings (codediff-scroll--pass buffers nil))
          (unwind-protect
              (progn
                (advice-add 'window-text-pixel-size :before #'codediff-scroll--measure)
                (advice-add 'make-overlay :before #'codediff-scroll--create)
                (advice-add 'delete-overlay :before #'codediff-scroll--delete)
                (setq counts (codediff-scroll--pass buffers t)))
            (advice-remove 'window-text-pixel-size #'codediff-scroll--measure)
            (advice-remove 'make-overlay #'codediff-scroll--create)
            (advice-remove 'delete-overlay #'codediff-scroll--delete))
          (cl-mapc
           (lambda (timing count)
             (apply #'codediff-scroll--log
                    "%s\t%d\t%d\t%s\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%.3f\t%d\t%d\t%d\t%d\t%d"
                    kind panes (append timing count)))
           timings counts))
      (mapc #'kill-buffer buffers))))

(condition-case err
    (progn
      (unless (display-graphic-p) (error "An interactive GUI process is required"))
      (unless (> codediff-scroll--steps 0) (error "CODEDIFF_STEPS must be positive"))
      (setq inhibit-startup-screen t)
      (pixel-scroll-precision-mode 1)
      (set-frame-size nil 150 42)
      (redisplay t)
      (sleep-for 0.1)
      (write-region "" nil codediff-scroll--file nil 'silent)
      (codediff-scroll--log
       "# Emacs %s %s %dx%d font=%s steps=%d gc=%d source=%s"
       emacs-version window-system (frame-width) (frame-height) (frame-parameter nil 'font)
       codediff-scroll--steps gc-cons-threshold (locate-library "codediff-view"))
      (codediff-scroll--log
       "case\tpanes\thunks\tstep\tupdate_p50_ms\tupdate_p95_ms\tredisplay_p50_ms\tredisplay_p95_ms\ttotal_p50_ms\ttotal_p95_ms\tgc\tmisses\tmeasure_calls\tmake_overlay\tdelete_overlay")
      (dolist (panes '(2 3))
        (dolist (kind '(dense sparse gaps wrap))
          (codediff-scroll--case kind panes)))
      (kill-emacs 0))
  (error
   (codediff-scroll--log "# ERROR %s" (error-message-string err))
   (kill-emacs 1)))

;;; scroll-bench.el ends here
