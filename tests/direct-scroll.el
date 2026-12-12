;;; direct-scroll.el --- Direct navigation in live Ediff windows -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Disposable GUI only.  Run make test-direct-scroll.
;; Add Magit and its dependencies to load-path to test Magit's caller too.

(require 'codediff-ediff)
(require 'mwheel)
(require 'pixel-scroll)

(setq inhibit-startup-screen t
      ediff-window-setup-function #'ediff-setup-windows-plain
      ediff-split-window-function #'split-window-horizontally
      ediff-grab-mouse nil ediff-keep-variants t
      ediff-highlight-all-diffs t ediff-diff-options "-w"
      fast-but-imprecise-scrolling t auto-window-vscroll t
      scroll-margin 6 scroll-step 6 scroll-conservatively 0
      scroll-up-aggressively 0.25 scroll-down-aggressively 0.25
      mouse-wheel-follow-mouse t mouse-wheel-progressive-speed nil
      mouse-wheel-scroll-amount '(2)
      pixel-scroll-precision-interpolate-mice nil
      pixel-scroll-precision-large-scroll-height nil
      pixel-scroll-precision-use-momentum nil)

(let* ((log (expand-file-name (or (getenv "CODEDIFF_LOG")
                                  (error "Missing CODEDIFF_LOG"))))
       (root (make-temp-file "direct-scroll-" t))
       (default-directory (file-name-as-directory root))
       (total 0) (wrong 0) (rechecks 0) failed)
  (cl-labels
      ((report (fmt &rest args)
         (write-region (concat (apply #'format fmt args) "\n") nil log t 'silent))
       (fixture (pane)
         (let ((b (generate-new-buffer (format "scroll-%d" pane))))
           (with-current-buffer b
             (setq-local truncate-lines t)
             (dotimes (i 240)
               (insert (format "%s %04d\n"
                               (if (= (% i 13) 7) (nth pane '("line" "edit" "side")) "line")
                               i)))
             (goto-char 1)
             (set-buffer-modified-p nil))
           b))
       ;; No padding or wrapping.  Read Emacs positions independently of
       ;; the plugin's row index, accounting for sub-line pixel scrolling.
       (row (w pos)
         (with-current-buffer (window-buffer w) (1- (line-number-at-pos pos))))
       (top (w)
         (+ (* (row w (window-start w)) (window-default-line-height w))
            (window-vscroll w t)))
       (settle ()
         (sleep-for .045)
         (redisplay t))
       (ready (s)
         (let ((deadline (+ (float-time) 8)))
           (while (and (not (codediff--session-viewports s))
                       (< (float-time) deadline))
             (redisplay t)
             (sleep-for .02))
           (unless (codediff--session-viewports s) (error "Diff not ready"))))
       (mixed (gap)
         ;; Switch from a fractional offset to actual line commands.
         ;; The short pane must cross the insertion in one *text* step,
         ;; then scroll by one displayed row as padding exits the top.
         (let ((a (fixture 0)) (b (fixture 1)) (bad wrong))
           (unwind-protect
               (save-window-excursion
                 (with-current-buffer b
                   (save-excursion
                     (forward-line 44)
                     (dotimes (i gap) (insert (format "extra %04d\n" i))))
                   (set-buffer-modified-p nil))
                 (let* ((s (codediff-buffers a b))
                        (ws (codediff--session-windows s))
                        (short (car ws)) (long (cadr ws))
                        (height (window-default-line-height long)))
                   (select-window short)
                   (ready s)
                   (settle)
                   (dotimes (_ 37)
                     (pixel-scroll-precision
                      (list 'wheel-down (posn-at-x-y 24 48 short) 1 1 '(0 . -5)))
                     (redisplay t))
                   (dolist (sign '(1 -1))
                     (dotimes (i 90)
                       (let* ((before (top long)) (from (row short (point)))
                              (to (+ from sign))
                              (this-command (if (> sign 0) 'next-line 'previous-line)))
                         ;; Exercise the non-macro path in line-move too.
                         (call-interactively this-command)
                         (run-hooks 'post-command-hook)
                         (redisplay t)
                         (let* ((dy (* sign (- (top long) before)))
                                (y (cadr (pos-visible-in-window-p (point) short t)))
                                (other (with-current-buffer b
                                         (save-excursion
                                           (goto-char 1)
                                           (forward-line (+ to (if (>= to 44) gap 0)))
                                           (cadr (pos-visible-in-window-p (point) long t))))))
                           (cl-incf total)
                           (unless (and (= (row short (point)) to) y (equal y other)
                                        (>= dy 0) (or (< dy (* 2 height)) (= (min from to) 43)))
                             (when (= wrong bad)
                               (report "gap=%d step=%d row=%d->%d dy=%d y=%S/%S"
                                       gap i from (row short (point)) dy y other))
                             (cl-incf wrong))))))
                   (codediff-quit)))
             (mapc #'kill-buffer (list a b)))
           (report "mixed gap=%d wrong=%d/180" gap (- wrong bad))))
       (exercise (windows control kind selected)
         (let* ((source (cadr windows))
                (focus (if selected source (get-buffer-window control)))
                (height (window-default-line-height source))
                (steps (pcase kind ('key 72) ('wheel 30) ('pixel (ceiling (* 36 height) 5))))
                (initial total) (bad wrong))
           (select-window focus)
           (dolist (w windows)
             (set-window-point w 1)
             (set-window-vscroll w 0 t)
             (set-window-start w 1))
           (redisplay t)
           (settle)
           (unless (and (eq focus (selected-window)) (cl-every #'zerop (mapcar #'top windows)))
             (error "Failed to reset %s at buffer start" kind))
           (dolist (sign '(1 -1))
             (dotimes (i steps)
               (let* ((before (top source))
                      (point-row (row source (window-point source)))
                      (dir (if (> sign 0) 'wheel-down 'wheel-up)))
                 (pcase kind
                   ('key (execute-kbd-macro (kbd (if (> sign 0) "C-n" "C-p"))))
                   ('wheel (mwheel-scroll (list dir (posn-at-x-y 24 48 source))))
                   ('pixel (pixel-scroll-precision
                            (list dir (posn-at-x-y 24 48 source) 1 1 (cons 0 (* -5 sign))))))
                 ;; Observe the first actual frame before allowing any
                 ;; timers to catch up.  Leave all plugin timers running.
                 (redisplay t)
                 (let* ((frame (mapcar #'top windows))
                        (at (row source (window-point source)))
                        (delta (* sign (- (cadr frame) before)))
                        (ok (and (eq focus (selected-window)) (apply #'= frame)
                                 (pcase kind
                                   ('key (and (= at (+ point-row sign))
                                              (or (= delta 0) (= delta height))))
                                   ('wheel (= delta (* 2 height)))
                                   ('pixel (= delta 5)))))
                        after)
                   (cl-incf total)
                   (when (or (= (% i 13) 6) (= i (1- steps)))
                     (settle)
                     (cl-incf rechecks)
                     (setq after (mapcar #'top windows)
                           ok (and ok (equal frame after) (eq focus (selected-window))
                                   (or (not (eq kind 'key))
                                       (= at (row source (window-point source)))))))
                   (unless ok
                     (when (< (- wrong bad) 3)
                       (report "%s %s #%d before=%d frame=%S recheck=%S point=%d->%d"
                               kind dir i before frame after point-row at))
                     (cl-incf wrong))))))
           (report "%s focus=%s wrong=%d/%d" kind (if selected "source" "control")
                   (- wrong bad) (- total initial))))
       (run (caller n)
         (let ((buffers (cl-loop for pane below n collect (fixture pane))) control)
           (report "%s panes=%d" caller n)
           (unwind-protect
               (save-window-excursion
                 (setq control (apply caller buffers))
                 (let* ((s (buffer-local-value 'codediff-ediff--view control))
                        (windows (and s (codediff--session-windows s))))
                   (unless (= n (length windows)) (error "Missing Ediff panes"))
                   (ready s)
                   (dolist (case '((key t) (wheel t) (wheel nil) (pixel t) (pixel nil)))
                     (condition-case err
                         (exercise windows control (car case) (cadr case))
                       (error (setq failed t) (report "%S error %S" case err)))))
                 (with-current-buffer control (ediff-really-quit nil)))
             (dolist (b buffers) (when (buffer-live-p b) (kill-buffer b)))))))
    (unwind-protect
        (condition-case err
            (progn
              (unless (display-graphic-p) (error "GUI required"))
              (set-frame-size nil 154 40)
              (pixel-scroll-precision-mode 1)
              (codediff-ediff-mode 1)
              (run #'ediff-buffers 2)
              (run #'ediff-buffers3 3)
              (if (not (locate-library "magit"))
                  (report "SKIP Magit absent from load-path")
                (require 'magit)
                (require 'magit-ediff)
                (unless (zerop (process-file "git" nil nil nil "init" "-q" root))
                  (error "Temporary repository setup failed"))
                (dolist (n '(2 3)) (run #'magit-ediff-buffers n)))
              (dolist (gap '(0 4 72)) (mixed gap)))
          (error (setq failed t) (report "Error %S" err)))
      (delete-directory root t))
    (report "Events=%d wrong=%d timer rechecks=%d" total wrong rechecks)
    (report (if (or failed (> wrong 0)) "FAIL" "PASS"))
    (kill-emacs (if (or failed (> wrong 0)) 1 0))))
