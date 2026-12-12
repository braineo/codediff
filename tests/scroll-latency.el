;;; scroll-latency.el --- Check scroll alignment on the first GUI frame -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Run only in a disposable graphical Emacs, once per checkout to compare.
;; CODEDIFF_LOG=/tmp/scroll.log emacs -Q -L . -l tests/scroll-latency.el
;; Set CODEDIFF_BURST=1 for multi-page, continuous precision scrolling.
;; The timer may prepare the initial diff.  Cancel it for the input series
;; so this cannot pass through periodic polling or delayed settling.

(require 'codediff)
(require 'mwheel)
(require 'pixel-scroll)
(setq inhibit-startup-screen t)

(let ((log (or (getenv "CODEDIFF_LOG") (error "Set CODEDIFF_LOG")))
      (burst (equal (getenv "CODEDIFF_BURST") "1"))
      (mouse-wheel-follow-mouse t)
      (mouse-wheel-scroll-amount '(2))
      (mouse-wheel-progressive-speed nil)
      (pixel-scroll-precision-interpolate-mice nil)
      (pixel-scroll-precision-large-scroll-height nil)
      (pixel-scroll-precision-use-momentum nil)
      failures)
  (cl-labels
      ((report (line) (write-region (concat line "\n") nil log t 'silent))
       (fixture (offset &optional repeat)
         (let ((b (generate-new-buffer "scroll fixture")))
           (with-current-buffer b
             (dotimes (i 300)
               (when (= (if repeat (% i 12) i) 5)
                 (dotimes (j offset) (insert (format "extra %d-%d\n" i j))))
               (insert (format "line %04d\n" i)))
             (goto-char 1))
           b))
       ;; Locate the actual source label, independently of the plugin's
       ;; own line index.  Each pane has a different number of insertions.
       (position (w n)
         (with-current-buffer (window-buffer w)
           (save-excursion
             (goto-char 1)
             (search-forward (format "line %04d" n))
             (line-beginning-position))))
       (anchor (w)
         (with-current-buffer (window-buffer w)
           (save-excursion
             (goto-char (window-start w))
             (unless (looking-at "line \\([0-9]+\\)") (error "Unexpected window start"))
             (list (string-to-number (match-string 1)) (window-vscroll w t)))))
       (check-gaps (windows)
         ;; The middle pane contains four extra lines before line 5.
         ;; A has none and optional C has one.  The start of a shorter
         ;; pane stays put as its virtual padding shrinks and expands.
         (let ((source (selected-window))
               (offsets '(0 4 1))
               (steps '(0 1 2 3 4 3 2 1 0))
               (previous -5)
               errors)
           (dolist (i steps)
             (if (> i previous) (scroll-up-command (- i previous))
               (scroll-down-command (- previous i)))
             (setq previous i)
             (redisplay t)
             (let ((starts (mapcar #'window-start windows))
                   (expected
                    (cl-loop for w in windows for count in offsets
                             collect (with-current-buffer (window-buffer w)
                                       (save-excursion
                                         (goto-char 1)
                                         (forward-line (+ 5 (min count i)))
                                         (point)))))
                   (ys (mapcar (lambda (w)
                                 (cadr (pos-visible-in-window-p (position w 6) w t)))
                               windows)))
               (unless (and (eq source (selected-window)) (equal starts expected)
                            (cl-every #'numberp ys) (apply #'= ys))
                 (push (format "gap row=%d expected=%S frame=%S y=%S" i expected starts ys)
                       errors))))
           (report (format "%d panes, %d/%d first-frame insertion mismatches"
                           (length windows) (length errors) (length steps)))
           (when errors
             (setq failures t)
             (mapc #'report (seq-take (nreverse errors) 4)))))
       (start (n &optional repeat)
         (let* ((s (codediff--open (cl-loop for offset in '(0 4 1) repeat n
                                               collect (fixture offset repeat))))
                (deadline (+ (float-time) 5)))
           (while (and (not (codediff--session-viewports s))
                       (< (float-time) deadline))
             (redisplay t)
             (sleep-for .025))
           (unless (codediff--session-viewports s) (error "Diff never became ready"))
           (redisplay t)
           (when (timerp codediff--timer) (cancel-timer codediff--timer))
           s))
       (series (n amount)
         ;; Several gaps can leave/enter the screen in a single wheel
         ;; event.  Check an actual common line before any settling wait.
         (let* ((s (start n t))
                (windows (codediff--session-windows s))
                (source (cadr windows))
                (mouse-wheel-scroll-amount (list amount))
                (count 0) errors)
           (dolist (dir '(wheel-down wheel-up))
             (dotimes (_ (- (if (= amount 2) 88 12)
                            (if (eq dir 'wheel-down) 0 (if (= amount 2) 8 2))))
               (let ((before (window-start source)))
                 (mwheel-scroll (list dir (posn-at-x-y 24 48 source)))
                 (redisplay t)
                 (cl-incf count)
                 (let* ((label (save-excursion
                                 (goto-char (window-start source))
                                 (re-search-forward "^line \\([0-9]+\\)" nil nil 4)
                                 (string-to-number (match-string 1))))
                        (ys (mapcar (lambda (w)
                                      (cadr (pos-visible-in-window-p (position w label) w t)))
                                    windows)))
                   (unless (and (/= before (window-start source))
                                (cl-every #'numberp ys) (apply #'= ys))
                     (push (format "%s step %d, line %d, y=%S" dir count label ys) errors))))))
           (report (format "%d panes, wheel %d lines, %d/%d repeated insertion mismatches"
                           n amount (length errors) count))
           (when errors
             (setq failures t)
             (mapc #'report (seq-take (nreverse errors) 4)))
           (codediff-quit)))
       (exercise (n)
         (let* ((s (start n))
                (windows (codediff--session-windows s))
                (selected (selected-window))
                times errors)
           (check-gaps windows)
           (dolist (w windows)
             (set-window-point w (position w 48))
             (set-window-start w (position w 40)))
           (dotimes (_ 4) (redisplay t) (sleep-for .045))
           (redisplay t)
           (cl-labels
               ((step (kind source action)
                  (let* ((old (anchor source))
                         (begin (float-time))
                         (_ (funcall action))
                         (requested (anchor source)))
                    ;; No timer waits, rendering calls or manual hook dispatch.
                    (redisplay t)
                    (push (* 1000 (- (float-time) begin)) times)
                    (let* ((states (mapcar #'anchor windows))
                           (label (+ (car requested) 3))
                           (ys (mapcar (lambda (w)
                                         (cadr (pos-visible-in-window-p (position w label) w t)))
                                       windows)))
                      (unless (and (eq selected (selected-window))
                                   (not (equal requested old))
                                   (cl-every (lambda (a) (equal a requested)) states)
                                   (cl-every #'numberp ys) (apply #'= ys))
                        (push (format "%s pane=%s old=%S requested=%S frame=%S y=%S"
                                      kind (cl-position source windows) old requested states ys)
                              errors))))))
             (step "keyboard" selected (lambda () (scroll-up-command 2)))
             (dolist (w windows)
               (step "wheel" w (lambda () (mwheel-scroll (list 'wheel-down (posn-at-x-y 24 48 w)))))
               (dolist (dy (if burst '(-8 8) '(-5 5)))
                 (dotimes (_ (if burst 112 8))
                   (step "precision" w
                         (lambda ()
                           (pixel-scroll-precision
                            (list (if (< dy 0) 'wheel-down 'wheel-up)
                                  (posn-at-x-y 24 48 w) 1 1 (cons 0 dy)))))))))
           (let ((samples (length times)))
             (setq times (sort times #'<))
             (report (format "%d panes, %d/%d first-frame mismatches, command + redisplay median %.3f ms, p95 %.3f ms"
                             n (length errors) samples (nth (/ samples 2) times)
                             (nth (floor (* .95 samples)) times))))
           (when errors
             (setq failures t)
             (mapc #'report (seq-take (nreverse errors) 4)))
           (codediff-quit))))
    (condition-case err
        (progn
          (unless (display-graphic-p) (error "This test requires a GUI"))
          (set-frame-size nil 138 32)
          (pixel-scroll-precision-mode 1)
          (exercise 2)
          (exercise 3)
          (when burst
            (dolist (n '(2 3)) (series n 2) (series n 19))))
      (error (setq failures t) (report (error-message-string err))))
    (report (if failures "FAIL" "PASS"))
    (kill-emacs (if failures 1 0))))
