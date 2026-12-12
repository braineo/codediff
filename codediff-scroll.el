;;; codediff-scroll.el --- Direct scrolling in comparison panes -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'codediff-view)
(require 'mwheel)

(declare-function codediff--queue-scroll "codediff" (s))

(defcustom codediff-scroll-through-gaps t
  "Use the aligned row index to scroll through virtual lines.
When nil, let Emacs skip the extra rows at a single buffer position."
  :type 'boolean :group 'codediff)

(defun codediff--line-across-gap (s w k distance)
  "Show point at DISTANCE from the top even inside virtual padding."
  (when-let* ((codediff-scroll-through-gaps)
              (view (codediff--session-viewports s))
              ((codediff--session-gaps s))
              ((not (or (nth 2 view) (codediff--session-folded s))))
              (top (or (codediff--session-pending-top s) (car view)))
              (row (codediff--row s k (codediff--line s k (point))))
              (goal (max 0 (- row distance)))
              ((codediff--gap-between s w (min top goal) (max top row))))
    ;; A window-start alone is ambiguous when multiple screen lines
    ;; belong to a single insertion boundary.  Publish the exact row.
    (let ((codediff--busy t))
      (codediff--sync s w goal 0)
      (codediff--commit-top s goal w)
      (codediff--queue-scroll s))
    t))

(defun codediff--line-motion ()
  "Expose the new cursor line before redisplay chooses a new window start.
Keep the native motion and goal column.  Only scroll comparison panes
when point reaches the margin, so peers can follow in the same frame."
  (when-let* (((memq this-command '(next-line previous-line
                                    next-logical-line previous-logical-line)))
              ((not codediff--busy))
              (s (codediff--current))
              ((cdr (codediff--session-windows s)))
              ((codediff--session-viewports s))
              ((codediff--fresh s))
              (w (selected-window))
              ((eq (current-buffer) (window-buffer w)))
              (height (max 1 (window-default-line-height w)))
              (rows (max 1 (/ (window-body-height w t) height)))
              (margin (codediff--margin rows)))
    (let* ((k (codediff--slot s w))
           (old (nth k (codediff--session-last s))))
      ;; line-move normally discards a precision scroll's remainder.
      ;; Preserve it when switching input devices within the same row.
      (when (and old (= (car old) (window-start w)) (< 0 (cadr old) height)
                 (zerop (window-vscroll w t)))
        (set-window-vscroll w (cadr old) t))
      (when-let* ((edge (codediff--edge w margin height))
                  (distance (if (eq edge 'top) margin (- rows margin 1))))
        (unless (codediff--line-across-gap s w k distance)
          (let ((start (save-excursion (vertical-motion (- distance) w) (point))))
            ;; A forced start drops the native fraction at redisplay.
            ;; Expose that zero to the peer before the frame is drawn.
            (unless (zerop (window-vscroll w t)) (set-window-vscroll w 0 t))
            (set-window-start w start)))))))

(defun codediff--pixel-destination (tiles top offset delta)
  "Consume DELTA from TOP and OFFSET using measured whole row heights.
If the cache does not cover the path, leave the event to Emacs."
  (let ((row top) (rest (+ offset delta)) height)
    (while (and (< rest 0)
                (setq height (codediff--cached-height tiles (1- row))))
      (cl-decf row)
      (cl-incf rest height))
    (while (and (>= rest 0)
                (setq height (codediff--cached-height tiles row))
                (>= rest height))
      (cl-incf row)
      (cl-decf rest height))
    (when (and height (>= rest 0) (< rest height)) (cons row rest))))

(defun codediff--virtual-scroll (delta pixels)
  "Consume a signed DELTA only if this window crosses its own padding."
  (when-let* ((codediff-scroll-through-gaps)
              ((not codediff--busy))
              ((integerp delta)) ((/= delta 0))
              (s (codediff--current))
              (tiles (codediff--session-tiles s))
              ((codediff--session-gaps s))
              (view (codediff--session-viewports s))
              ((not (nth 2 view)))
              (w (selected-window))
              (top (or (codediff--session-pending-top s) (car view)))
              (target (if pixels
                          (codediff--pixel-destination tiles top (window-vscroll w t) delta)
                        (when (and (<= (abs delta) (window-body-height w))
                                   (>= (+ top delta) 0))
                          (cons (+ top delta) 0))))
              (row (car target))
              ;; The native scroller also needs a legal cursor position
              ;; when the first real line below the margin is virtual.
              (margin (codediff--margin (window-body-height w)))
              ((codediff--gap-between s w (min top row) (+ (max top row) margin)))
              ((codediff--fresh s))
              ((not (codediff--moved s)))
              ;; Avoid clamping an out-of-range wheel request to a phantom
              ;; row past every document.  Let Emacs handle that boundary.
              ((or pixels
                   (cl-loop for k below (length (codediff--session-indices s))
                            thereis (< (codediff--at-row s k row)
                                       (codediff--line-count s k))))))
    (let ((codediff--busy t))
      (codediff--sync s w row (cdr target))
      (if (= top row)
          (progn
            (dolist (win (codediff--session-windows s))
              (codediff--keep-visible win s row))
            (dolist (state (codediff--session-last s)) (setcar (cdr state) (cdr target))))
        (codediff--commit-top s row)
        (codediff--queue-scroll s)))
    t))

;; mwheel has already applied the user's modifiers and acceleration.  Keep
;; custom scrollers and page requests intact.  A shared buffer in a normal
;; window has no comparison parameter, so its original function still runs.
(defun codediff--wheel-forward (orig &optional amount)
  (unless (and (integerp amount) (eq (default-value 'mwheel-scroll-up-function) #'scroll-up)
               (codediff--virtual-scroll amount nil))
    (funcall orig amount)))

(defun codediff--wheel-backward (orig &optional amount)
  (unless (and (integerp amount) (eq (default-value 'mwheel-scroll-down-function) #'scroll-down)
               (codediff--virtual-scroll (- amount) nil))
    (funcall orig amount)))

(defun codediff--wheel-hooks (enable)
  (if enable
      (progn
        (unless (local-variable-p 'mwheel-scroll-up-function)
          (add-function :around (local 'mwheel-scroll-up-function) #'codediff--wheel-forward))
        (unless (local-variable-p 'mwheel-scroll-down-function)
          (add-function :around (local 'mwheel-scroll-down-function) #'codediff--wheel-backward)))
    (remove-function (local 'mwheel-scroll-up-function) #'codediff--wheel-forward)
    (remove-function (local 'mwheel-scroll-down-function) #'codediff--wheel-backward)))

;; Precision scrolling bypasses mwheel's line functions.  Intercept only
;; the delta after Emacs has selected the actual target of the event.
(defun codediff--native-pixel-scroll (orig delta)
  (prog1 (funcall orig delta)
    ;; Native precision motion keeps point on screen, but can leave it
    ;; inside scroll-margin when the fractional remainder reaches zero.
    (when-let* (((not codediff--busy))
                (s (codediff--current))
                ((cdr (codediff--session-windows s))))
      (codediff--keep-visible (selected-window)))))

(defun codediff--pixel-forward (orig delta)
  (unless (codediff--virtual-scroll delta t)
    (codediff--native-pixel-scroll orig delta)))

(defun codediff--pixel-backward (orig delta)
  (unless (and (integerp delta) (codediff--virtual-scroll (- delta) t))
    (codediff--native-pixel-scroll orig delta)))

(defun codediff--precision-hooks (enable)
  (when (featurep 'pixel-scroll)
    (if enable
        (progn
          (advice-add 'pixel-scroll-precision-scroll-down :around #'codediff--pixel-forward)
          (advice-add 'pixel-scroll-precision-scroll-up :around #'codediff--pixel-backward))
      (advice-remove 'pixel-scroll-precision-scroll-down #'codediff--pixel-forward)
      (advice-remove 'pixel-scroll-precision-scroll-up #'codediff--pixel-backward))))

(with-eval-after-load 'pixel-scroll
  (when codediff--sessions (codediff--precision-hooks t)))

(provide 'codediff-scroll)
;;; codediff-scroll.el ends here
