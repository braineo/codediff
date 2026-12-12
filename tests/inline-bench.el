;;; inline-bench.el --- Inline scroll rendering costs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run emacs -Q --batch -L . -l tests/inline-bench.el after make.
;; Time only --update-view.  Batch mode does not measure GUI redisplay.
(require 'codediff)

(defun codediff-inline-bench--fill (buffer value)
  (with-current-buffer buffer
    (dotimes (i 900)
      (insert (format "(defvar item-%04d \"%s\") ;; row %d\n"
                      i (if (zerop (% i 2)) value "same") i)))
    (goto-char (point-min))
    (emacs-lisp-mode)
    ;; Enable normal font-lock machinery even during a batch run.
    (let ((noninteractive nil)) (font-lock-mode 1))
    (font-lock-ensure)
    (unless (and font-lock-mode (get-text-property 3 'face))
      (error "Fixture lacks syntax highlighting"))))

(defun codediff-inline-bench--pass (counting)
  (let ((a (generate-new-buffer "inline-original"))
        (b (generate-new-buffer "inline-modified"))
        (codediff--busy t)
        (overlays 0) (ghosts 0) s samples)
    (save-window-excursion
      (unwind-protect
          (progn
            (codediff-inline-bench--fill a "previous")
            (codediff-inline-bench--fill b "updated")
            (setq s (codediff-buffers a b t))
            (let ((deadline (+ (float-time) 10)))
              (while (not (codediff--session-hunks s))
                (when (> (float-time) deadline) (error "Comparison not ready"))
                (codediff--step s)
                (sleep-for 0.002)))
            (unless (= 450 (length (codediff--session-hunks s)))
              (error "Expected 450 separate replacements"))
            (cl-labels ((seek (line)
                          (set-window-start nil (codediff--pos s 1 line)))
                        (created (&rest _) (cl-incf overlays))
                        (generated (&rest _) (cl-incf ghosts)))
              (dotimes (i 10)
                (seek (+ 70 i))
                (codediff--update-view s))
              (garbage-collect)
              (if counting
                  (unwind-protect
                      (progn
                        (advice-add 'make-overlay :before #'created)
                        (advice-add 'codediff--ghost :before #'generated)
                        (dotimes (i 120)
                          (seek (+ 80 i))
                          (codediff--update-view s))
                        (princ (format "make_overlay=%d ghost_calls=%d\n" overlays ghosts)))
                    (advice-remove 'make-overlay #'created)
                    (advice-remove 'codediff--ghost #'generated))
                (let ((gc gcs-done))
                  (dotimes (i 120)
                    (seek (+ 80 i))
                    (let ((start (float-time)))
                      (codediff--update-view s)
                      (push (* 1000 (- (float-time) start)) samples)))
                  (setq samples (sort samples #'<))
                  (princ (format "inline steps=120 height=%d p50_ms=%.4f p95_ms=%.4f gc=%d "
                                 (window-body-height)
                                 (/ (+ (nth 59 samples) (nth 60 samples)) 2.0)
                                 (nth 113 samples) (- gcs-done gc)))))))
        (when s (codediff--detach s))
        (kill-buffer a)
        (kill-buffer b)))))

;; Repeat in a fresh session so instrumentation and warm caches cannot
;; affect the timing or leak between trajectories.
(codediff-inline-bench--pass nil)
(codediff-inline-bench--pass t)
;;; inline-bench.el ends here
