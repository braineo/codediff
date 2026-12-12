;;; codediff-view.el --- Row geometry and window-scoped decoration -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'codediff-core)

(defface codediff-added
  '((((class color) (min-colors 256) (background light)) :background "#dcf5e3" :extend t)
    (((class color) (min-colors 256)) :background "#193830" :extend t)
    (t :inherit diff-added :extend t))
  "Inserted lines." :group 'codediff)
(defface codediff-removed
  '((((class color) (min-colors 256) (background light)) :background "#ffe3e3" :extend t)
    (((class color) (min-colors 256)) :background "#41262d" :extend t)
    (t :inherit diff-removed :extend t))
  "Deleted lines." :group 'codediff)
(defface codediff-added-text
  '((((class color) (min-colors 256) (background light)) :background "#a5e8b7")
    (((class color) (min-colors 256)) :background "#215e44")
    (t :inherit diff-refine-added :weight bold))
  "Inserted characters." :group 'codediff)
(defface codediff-removed-text
  '((((class color) (min-colors 256) (background light)) :background "#ffb8ba")
    (((class color) (min-colors 256)) :background "#7d3342")
    (t :inherit diff-refine-removed :weight bold))
  "Deleted characters." :group 'codediff)
(defface codediff-gap
  '((((background light)) :background "#eff1f4" :foreground "#858f99" :extend t)
    (t :background "#24292f" :foreground "#667584" :extend t))
  "Virtual alignment rows." :group 'codediff)
(defface codediff-moved '((t :underline (:color "#569cd6" :style line)))
  "Lines within a detected move." :group 'codediff)

(defun codediff--upper (vec value &optional key)
  "Index of the first element whose KEY exceeds VALUE."
  (let ((lo 0) (hi (length vec)))
    (while (< lo hi)
      (let* ((mid (ash (+ lo hi) -1)) (x (aref vec mid)))
        (if (> (if key (funcall key x) x) value)
            (setq hi mid) (setq lo (1+ mid)))))
    lo))

(defun codediff--lines (s k)
  (plist-get (aref (codediff--session-indices s) k) :lines))

(defsubst codediff--line-count (s k)
  (1- (length (codediff--lines s k))))

(defun codediff--origin (s k)
  (nth 2 (nth k (codediff--session-versions s))))

(defun codediff--pos (s k line)
  "Convert a document line to a buffer position.  The sentinel maps to EOF."
  (+ (codediff--origin s k) (aref (codediff--lines s k) line)))

(defun codediff--line (s k pos)
  (let ((lines (codediff--lines s k)))
    (max 0 (min (- (length lines) 2)
                (1- (codediff--upper lines (- pos (codediff--origin s k))))))))

(defun codediff--utf (s k unit &optional end)
  (let ((high (plist-get (aref (codediff--session-indices s) k) :high)))
    (+ (codediff--origin s k) unit
       (- (codediff--upper high (- unit (if end 2 1)))))))

(declare-function codediff-merge--pending "codediff-merge" (state))
(declare-function codediff-comment--open-count "codediff-comment" (session buffer))

(defun codediff--prior (s k line)
  (1- (codediff--upper
       (codediff--session-hunks s) line
       (lambda (h) (aref (codediff--hunk-starts h) k)))))

(defun codediff--contains (s h k pos)
  (let ((a (codediff--pos s k (aref (codediff--hunk-starts h) k)))
        (b (codediff--pos s k (aref (codediff--hunk-ends h) k))))
    (or (= pos a) (and (< a pos) (< pos b))
        (and (= pos b) (= pos (nth 3 (nth k (codediff--session-versions s))))))))

(defun codediff--hunk-index (s k pos)
  "Return the zero-based hunk index at POS in active slot K, or nil."
  (let ((hs (codediff--session-hunks s)))
    (when (and hs (> (length hs) 0)
               (codediff--session-indices s)
               (codediff--session-versions s))
      (let ((focus (codediff--session-focus s))
            (i (codediff--prior s k (codediff--line s k pos))))
        (cond
         ((and (>= focus 0) (< focus (length hs))
               (codediff--contains s (aref hs focus) k pos))
          focus)
         ((and (>= i 0) (codediff--contains s (aref hs i) k pos))
          i)
         ((and (< (1+ i) (length hs))
               (codediff--contains s (aref hs (1+ i)) k pos))
          (1+ i)))))))

(defun codediff--row (s k line)
  "Map a real LINE into common aligned rows, skipping preceding padding."
  (let ((i (codediff--prior s k line)))
    (if (< i 0) line
      (let* ((h (aref (codediff--session-hunks s) i))
             (end (aref (codediff--hunk-ends h) k)))
        (+ (codediff--hunk-row h)
           (if (< line end) (- line (aref (codediff--hunk-starts h) k))
             (+ (codediff--hunk-height h) (- line end))))))))

(defun codediff--at-row (s k row)
  "Return the real line at ROW, clamping virtual rows to the next anchor."
  (let* ((hs (codediff--session-hunks s))
         (i (1- (codediff--upper hs row #'codediff--hunk-row))))
    (min (codediff--line-count s k)
         (if (< i 0) row
           (let* ((h (aref hs i)) (d (- row (codediff--hunk-row h)))
                  (end (aref (codediff--hunk-ends h) k)))
             (if (< d (codediff--hunk-height h))
                 (min end (+ d (aref (codediff--hunk-starts h) k)))
               (+ end (- d (codediff--hunk-height h)))))))))

(defun codediff--slot (s w)
  (cl-position (window-buffer w) (codediff--active s)))

;; Horizontal slices of the common row space.  A tile owns only its
;; highlighters and row spacers.  A gap can span several tiles, so its
;; string belongs to the viewport and is clipped independently at the top.
(defconst codediff--tile-size 8)
(cl-defstruct codediff--tile overlays heights)
(cl-defstruct codediff--gap window begin end overlay clipped)
(defvar codediff--painting nil)

(defun codediff--decor (s w from to face &optional priority)
  (let ((o (make-overlay from to (window-buffer w))))
    (overlay-put o 'window w)
    (overlay-put o 'codediff t)
    (overlay-put o 'priority (or priority 1))
    (when face (overlay-put o 'face face))
    (when codediff--painting (push o (codediff--tile-overlays codediff--painting)))
    (push o (codediff--session-overlays s))
    o))

(defun codediff--before (s w p str)
  (when (> (length str) 0)
    (let ((o (codediff--decor s w p p nil)))
      (overlay-put o 'before-string str)
      (overlay-put o 'codediff-virtual t))))

(defun codediff--inner (s k item callback lo hi)
  "Visit only visible ranges of ITEM, even for one enormous change."
  (let ((offset (* 2 (- k (car item))))
        (rs (plist-get (cdr item) :inner)))
    (when (<= 0 offset 2)
      (let ((first (codediff--upper
                    rs lo (lambda (r) (codediff--utf s k (aref r (1+ offset)) t)))))
        (cl-loop for i from first below (length rs)
                 for r = (aref rs i)
                 for a = (codediff--utf s k (aref r offset))
                 while (< a hi)
                 when (< (aref r offset) (aref r (1+ offset)))
                 do (funcall callback a (codediff--utf s k (aref r (1+ offset)) t)))))))

(defun codediff--ghost (s h)
  "Produce deletion text without copying keymaps or display properties."
  (let* ((start (aref (codediff--hunk-starts h) 0))
         (end (aref (codediff--hunk-ends h) 0))
         (from (codediff--pos s 0 start))
         (to (codediff--pos s 0 (min end (+ start codediff-inline-limit))))
         (stop (min to (+ from 32768))))
    (when (< start end)
      (with-current-buffer (car (codediff--active s))
        (let ((str (buffer-substring-no-properties from stop)) (p from))
          (when (and font-lock-mode (< from stop)) (font-lock-ensure from stop))
          (while (< p stop)
            (let ((next (next-single-property-change p 'face nil stop))
                  (face (get-text-property p 'face)))
              (put-text-property (- p from) (- next from) 'face
                                 (if face (list 'codediff-removed face)
                                   'codediff-removed) str)
              (setq p next)))
          (dolist (item (codediff--hunk-items h))
            (codediff--inner
             s 0 item
             (lambda (a b)
               (let ((lo (max from a)) (hi (min stop b)))
                 (when (< lo hi)
                   (add-face-text-property (- lo from) (- hi from)
                                           'codediff-removed-text nil str)))) from stop))
          (concat str (unless (string-suffix-p "\n" str)
                        (propertize "\n" 'face 'codediff-removed))
                  (when (< stop (codediff--pos s 0 end))
                    (propertize (format "…  %s y  Copy full original block\n"
                                        (codediff--prefix-label))
                                'face 'shadow))))))))

(defcustom codediff-pixel-alignment t
  "Measure nearby rows in graphical frames to accommodate wraps and fonts.
Plain line alignment is always used on text terminals and when folded."
  :type 'boolean :group 'codediff)

(defun codediff--text-height (w start end)
  ;; The display iterator starts at -vscroll, even for ranges many
  ;; rows below the viewport.  Cache whole heights, never the fraction
  ;; visible at the instant the tile was created.
  (+ (window-vscroll w t)
     (cdr (window-text-pixel-size w start end nil (window-body-height w t) nil t))))

(defun codediff--measure (s w k row)
  ;; Only a newly exposed tile is measured, before adding its own spacers.
  (let* ((line (codediff--at-row s k row))
         (start (codediff--pos s k line)))
    (if (or (>= line (codediff--line-count s k))
            (/= row (codediff--row s k line)))
        (list w line nil (with-current-buffer (window-buffer w) (window-default-line-height w)))
      (let ((end (codediff--pos s k (1+ line))))
        (when (and (> end start) (< (- end start) 8192)
                   (eq (with-current-buffer (window-buffer w) (char-before end)) ?\n))
          (let* ((height (codediff--text-height w start end))
                 (skip (if (< start (window-start w) end)
                           (codediff--prefix-height w start (window-start w)) 0)))
            (when (and (> height skip) (< height (window-body-height w t)))
              (list w line (1- end) (- height skip)))))))))

(defun codediff--balance-tile (s first tile)
  "Measure each new aligned row just once for the current window geometry."
  (let ((windows (codediff--session-windows s)))
    (when (and codediff-pixel-alignment (display-graphic-p (window-frame (car windows))))
      (let ((heights (make-vector codediff--tile-size nil)))
        (setf (codediff--tile-heights tile) heights)
        (dotimes (i codediff--tile-size)
          (let* ((metrics (cl-loop for w in windows for k from 0
                                   collect (codediff--measure s w k (+ first i))))
                 (height (apply #'max 0 (delq nil (mapcar #'cadddr metrics)))))
            (when (and (> height 0) (cl-every #'identity metrics))
              (aset heights i height)
              (pcase-dolist (`(,w ,_ ,nl ,pixels) metrics)
                (when (and nl (< pixels height))
                  (let* ((old (buffer-local-value 'line-spacing (window-buffer w)))
                         (o (codediff--decor s w nl (1+ nl) nil)))
                    (overlay-put o 'line-spacing (+ (- height pixels)
                                                    (if (integerp old) old 0)))))))))))))

(defun codediff--tile-start (row)
  (- row (% row codediff--tile-size)))

(defun codediff--cached-height (tiles row)
  (when (>= row 0)
    (let* ((base (codediff--tile-start row))
           (tile (gethash base tiles))
           (heights (and tile (codediff--tile-heights tile))))
      (when heights (aref heights (- row base))))))

(defun codediff--prune-overlays (s)
  (setf (codediff--session-overlays s)
        (cl-delete-if-not #'overlay-buffer (codediff--session-overlays s))))

(defun codediff--margin (rows)
  "Return the effective scroll margin for ROWS of text in this window."
  ;; Match window_scroll_margin in Emacs window.c, including short splits.
  (max 0 (min scroll-margin (/ (1- rows) 2)
              (floor (* rows (if (floatp maximum-scroll-margin)
                                 (min 0.5 maximum-scroll-margin) 0.25))))))

(defun codediff--gap-between (s w first last)
  "Does W have any padding between aligned rows FIRST and LAST, inclusive?"
  (cl-loop for gap in (codediff--session-gaps s)
           thereis (and (eq w (codediff--gap-window gap))
                        (< first (codediff--gap-end gap))
                        (>= last (codediff--gap-begin gap)))))

(defun codediff--edge (w margin height)
  "Return the edge of W crossed by point, allowing MARGIN lines of HEIGHT.
Use the text area's origin, excluding any header and tab line."
  (let* ((p (window-point w)) (start (window-start w))
         (pos (and (>= p start) (pos-visible-in-window-p p w t)))
         (y (and pos (- (cadr pos) (window-header-line-height w)
                        (window-tab-line-height w)))))
    (cond ((or (< p start) (and y (> start (point-min)) (< y (* margin height)))) 'top)
          ((or (not y) (> (or (nth 3 pos) 0) 0)
               (> (+ y height) (- (window-body-height w t) (* margin height)))) 'bottom))))

(defun codediff--keep-visible (w &optional s top)
  "Keep a scrolled window's cursor out of its redisplay margins.
Otherwise Emacs may scroll this window back and the next frame will
mistake that correction for input, reversing the real scroll driver."
  (with-current-buffer (window-buffer w)
    (when (or s (> scroll-margin 0))
      (let* ((height (max 1 (window-default-line-height w)))
             (rows (/ (window-body-height w t) height))
             (margin (codediff--margin rows))
             (edge (codediff--edge w margin height)))
        (when edge
          (let* ((distance (if (eq edge 'top)
                               (min (1+ margin) (max 0 (1- (- rows margin))))
                             (max margin (- rows margin 2))))
                 ;; At a before-string anchor, vertical-motion can skip
                 ;; the entire virtual block.  Count those rows explicitly.
                 (target
                  (if (and top
                           (not (nth 2 (codediff--session-viewports s)))
                           (codediff--gap-between s w top (+ top distance)))
                      (let ((k (codediff--slot s w)))
                        (codediff--pos s k (codediff--at-row s k (+ top distance))))
                    (save-excursion
                      (goto-char (window-start w))
                      (vertical-motion distance w)
                      (point)))))
            (set-window-point w target)))))))

(defun codediff--clip-gap (s gap top &optional force)
  "Keep the correct number of virtual lines even on the first wheel frame."
  (let* ((gap-begin (codediff--gap-begin gap))
         (end (codediff--gap-end gap))
         (begin (min end (max top gap-begin)))
         (o (codediff--gap-overlay gap))
         (w (codediff--gap-window gap))
         (anchor (overlay-start o))
         (remaining (- end begin))
         (rows (window-body-height w))
         (margin (with-current-buffer (window-buffer w) (codediff--margin rows)))
         (tall (>= remaining (max 2 (- rows margin)))))
    ;; A whole screen of before-string leaves no place for the cursor.
    ;; Keep point at the real insertion boundary while it is hidden.
    (when (and tall (>= top (1- gap-begin))
               (or (>= top gap-begin) (> (window-point w) anchor))
               (/= (window-point w) anchor))
      (set-window-point w anchor))
    (when (or force (not (eq begin (codediff--gap-clipped gap))))
      (setf (codediff--gap-clipped gap) begin)
      (if (= begin end)
          (overlay-put o 'before-string nil)
        (let* ((limit (max 2 (* 3 rows)))
               (count (min limit remaining))
               (prefix (if (and tall (> (window-body-width w) 22))
                           (format " ⋯ %d lines" remaining) " "))
               (prefix-len (length prefix))
               (cursor-row (when tall (min (1- count) (1+ margin))))
               (str (propertize (concat prefix (when tall (make-string cursor-row ?\n))
                                        (when tall " ")
                                        (make-string (- count (or cursor-row 0)) ?\n))
                                'face 'codediff-gap))
               (tiles (codediff--session-tiles s)))
          ;; Emacs ignores a cursor property on a newline.  Keep the
          ;; cursor below both the scroll margin and fractional clipping.
          (when tall
            (let ((cursor (+ cursor-row prefix-len)))
              (put-text-property cursor (1+ cursor) 'cursor t str)))
          (when tiles
            (dotimes (i count)
              (when-let* ((height (codediff--cached-height tiles (+ begin i))))
                (let ((pos (+ i prefix-len (if (and tall (>= i cursor-row)) 1 0))))
                  (put-text-property pos (1+ pos) 'line-height height str)))))
          (unless (equal-including-properties str (overlay-get o 'before-string))
            (overlay-put o 'before-string str))
          ;; Growing padding can push point off the bottom even though
          ;; the buffer position at the top of this window hasn't moved.
          (when (and (>= top gap-begin)
                     (> (window-point w) anchor)
                     (not (pos-visible-in-window-p (window-point w) w)))
            (set-window-point w anchor)))))))

(defun codediff--refresh-gaps (s low high top)
  "Reconcile padding with the retained interval [LOW, HIGH)."
  (let* ((hs (codediff--session-hunks s))
         (old (codediff--session-gaps s))
         (first (max 0 (1- (codediff--upper hs low #'codediff--hunk-row))))
         active)
    (cl-loop for i from first below (length hs)
             for h = (aref hs i) for row = (codediff--hunk-row h)
             while (< row high)
             for end = (+ row (codediff--hunk-height h))
             when (>= end low) do
             (cl-loop for w in (codediff--session-windows s) for k from 0
                      for line = (aref (codediff--hunk-ends h) k)
                      for begin = (+ row (- line (aref (codediff--hunk-starts h) k)))
                      when (and (< begin end) (< begin high)) do
                      (let ((gap (cl-find-if
                                  (lambda (g) (and (eq w (codediff--gap-window g))
                                                   (= end (codediff--gap-end g)))) old)))
                        (if gap
                            (setq old (delq gap old))
                          (let* ((p (codediff--pos s k line))
                                 (o (codediff--decor s w p p nil)))
                            (overlay-put o 'codediff-virtual t)
                            (setq gap (make-codediff--gap :window w :begin begin
                                                             :end end :overlay o))))
                        (codediff--clip-gap s gap top t)
                        (push gap active))))
    (dolist (gap old) (delete-overlay (codediff--gap-overlay gap)))
    (setf (codediff--session-gaps s) active
          (codediff--session-gap-span s) (cons low high))
    (codediff--prune-overlays s)))

(defun codediff--row-span (top rows)
  "Return tile-aligned bounds including one spare tile at either end."
  (let ((size codediff--tile-size))
    (cons (codediff--tile-start (max 0 (- top size)))
          (+ size (codediff--tile-start (+ top rows size))))))

(defun codediff--follow-gaps (s top)
  ;; Large wheel deltas can outrun the spare tiles.  Only create the
  ;; missing padding here.  Measuring real lines and fontifying the new
  ;; rows still belongs to the deferred pass.
  (let* ((span (codediff--session-gap-span s))
         (rows (and span (codediff--session-tiles s)
                    (apply #'max (mapcar #'window-body-height
                                        (codediff--session-windows s))))))
    (if (and rows (or (< top (car span)) (> (+ top rows) (cdr span))))
        (let ((next (codediff--row-span top rows)))
          (codediff--refresh-gaps s (car next) (cdr next) top))
      (dolist (gap (codediff--session-gaps s)) (codediff--clip-gap s gap top)))))

(defun codediff--paint (s w k h lo hi)
  "Paint only the part of H within the document interval [LO, HI)."
  (let ((from (codediff--pos s k lo)) (to (codediff--pos s k hi)))
    (dolist (item (codediff--hunk-items h))
      (let ((off (* 2 (- k (car item)))) (r (plist-get (cdr item) :lines)))
        (when (<= 0 off 2)
          (let ((a (max from (codediff--pos s k (aref r off))))
                (b (min to (codediff--pos s k (aref r (1+ off))))))
            (when (< a b)
              (codediff--decor s w a b (if (zerop off) 'codediff-removed 'codediff-added))))
          (codediff--inner
           s k item
           (lambda (a b)
             (when (< a b)
               (codediff--decor s w (max from a) (min to b)
                                   (if (zerop off) 'codediff-removed-text 'codediff-added-text)
                                   3)))
           from to))))
    (when (eq (codediff--session-layout s) 'inline)
      ;; The insertion point belongs to exactly one tile, even at EOF
      ;; or when the replacement spans many tiles.
      (let ((anchor (aref (codediff--hunk-starts h) k)))
        (when (or (not codediff--painting)
                  (and (<= lo anchor) (< anchor (+ lo codediff--tile-size))))
          (when-let* ((str (codediff--ghost s h)))
            (codediff--before s w (codediff--pos s k anchor) str)))))))

(defun codediff--move-index (slot off)
  "Index the snapshot in (car SLOT) by original or modified start at OFF.
Store prefix maxima of ends so a move starting before a tile is still
found even if a shorter move lies inside it.  Keep the wire order intact."
  (let ((key (if (zerop off) :moves-original :moves-modified)))
    (or (plist-get (car slot) key)
        (let* ((moves (plist-get (car slot) :moves))
               (ranges (vconcat (mapcar (lambda (m) (plist-get m :lines)) moves)))
               (ends (make-vector (length ranges) 0))
               (end 0))
          (sort ranges (lambda (x y) (< (aref x off) (aref y off))))
          (dotimes (i (length ranges))
            (setq end (max end (aref (aref ranges i) (1+ off))))
            (aset ends i end))
          ;; Only this result owns the cache.  A fresh publication replaces
          ;; the results list, so neither buffer edits nor layout changes can
          ;; accidentally reuse a previous snapshot's intervals.
          (let ((index (cons ranges ends)))
            (setcar slot (cons key (cons index (car slot))))
            index)))))

(defun codediff--moves (s w k lo hi)
  (cl-loop for slot on (codediff--session-results s) for side from 0
           for off = (* 2 (- k side))
           when (and (<= 0 off 2) (< lo hi) (> (length (plist-get (car slot) :moves)) 0))
           do (let* ((index (codediff--move-index slot off))
                     (ranges (car index)))
                (cl-loop for i from (codediff--upper (cdr index) lo) below (length ranges)
                         for r = (aref ranges i)
                         for a = (aref r off) while (< a hi)
                         for b = (aref r (1+ off))
                         for start = (max a lo) for end = (min b hi)
                         when (< start end) do
                         (let ((o (codediff--decor s w (codediff--pos s k start)
                                                      (codediff--pos s k end)
                                                      'codediff-moved 4)))
                           (overlay-put o 'help-echo
                                        (format "Move  %d → %d" (1+ (aref r 0))
                                                (1+ (aref r 2)))))))))

(defun codediff--unfold (o)
  (when-let* ((s (window-parameter (overlay-get o 'window) 'codediff-session)))
    (setf (codediff--session-folded s) nil)
    (codediff--clear s)))

(defun codediff--fold (s w k)
  (let* ((lines (codediff--line-count s k))
         (last 0) (ctx codediff-context))
    (cl-labels ((hide (a b)
                  (when (> (- b a) 1)
                    (let ((o (make-overlay (codediff--pos s k a)
                                           (codediff--pos s k b) (window-buffer w))))
                      (overlay-put o 'window w)
                      (overlay-put o 'invisible t)
                      (overlay-put o 'before-string
                                   (propertize (format "  ⋯  %d unchanged lines  ·  %s f\n"
                                                       (- b a) (codediff--prefix-label))
                                               'face 'shadow))
                      (overlay-put o 'isearch-open-invisible #'codediff--unfold)
                      (push o (codediff--session-folds s))))))
      (seq-doseq (h (codediff--session-hunks s))
        (hide (+ last ctx) (- (aref (codediff--hunk-starts h) k) ctx))
        (setq last (aref (codediff--hunk-ends h) k)))
      (hide (+ last ctx) (- lines ctx)))))

(defun codediff-toggle-fold ()
  "Collapse or reveal unchanged runs in all panes."
  (interactive)
  (let ((s (codediff--ready)))
    (setf (codediff--session-folded s) (not (codediff--session-folded s)))
    (codediff--clear s)
    (codediff--update-view s)
    (force-mode-line-update t)))

(defconst codediff--mode-line-item '(:eval (codediff--mode-line)))

(defun codediff--mode-line-install ()
  "Attach `codediff--mode-line-item' to buffer-local `mode-line-process'."
  (unless (and (consp mode-line-process)
               (memq codediff--mode-line-item mode-line-process))
    (setq mode-line-process
          (cond
           ((null mode-line-process) (list codediff--mode-line-item))
           ((and (consp mode-line-process)
                 (or (stringp (car mode-line-process))
                     (consp (car mode-line-process))))
            (append mode-line-process (list codediff--mode-line-item)))
           (t (list "" mode-line-process codediff--mode-line-item))))))

(defun codediff--mode-line-remove ()
  "Remove `codediff--mode-line-item' from buffer-local `mode-line-process'."
  (when (and (consp mode-line-process)
             (memq codediff--mode-line-item mode-line-process))
    (let ((rest (remq codediff--mode-line-item mode-line-process)))
      (setq mode-line-process
            (cond
             ((null rest) nil)
             ((and (= (length rest) 2) (equal (car rest) "")) (cadr rest))
             (t rest))))))

(defun codediff--mode-line ()
  "Format window-scoped diff status for `mode-line-process'."
  (when-let* ((s (codediff--current))
              ((codediff--session-active s))
              (w (selected-window))
              (k (codediff--slot s w)))
    (let* ((all (codediff--session-buffers s))
           (buf (window-buffer w))
           (slot (or (cl-position buf all) k))
           (role (cond
                  ((eq 'inline (codediff--session-layout s)) "Inline")
                  ((codediff--session-merge s) (aref ["Ours" "Result" "Theirs"] slot))
                  ((cddr all) (aref ["A" "B" "C"] slot))
                  (t (aref ["Orig" "Mod"] slot))))
           (hunks (codediff--session-hunks s))
           (status
            (cond
             ((codediff--session-timeout s)
              (propertize "Timed out" 'face 'warning))
             ((codediff--session-error s)
              (propertize "Error" 'face 'error))
             ((null hunks) "…")
             ((zerop (length hunks)) "0/0")
             (t
              (let ((idx (codediff--hunk-index s k (window-point w))))
                (format "%s/%d" (if idx (number-to-string (1+ idx)) "-")
                        (length hunks))))))
           (merge-info
            (when (and (codediff--session-merge s)
                       (fboundp 'codediff-merge--pending))
              (let ((pending (length (codediff-merge--pending
                                      (codediff--session-merge s)))))
                (if (> pending 0)
                    (propertize (format " !%d" pending) 'face 'warning)
                  (propertize " ✓" 'face 'success)))))
           (comment-info
            (when (fboundp 'codediff-comment--open-count)
              (let ((open (codediff-comment--open-count s buf)))
                (when (> open 0)
                  (propertize (format " %s%d"
                                      (if (char-displayable-p ?◆) "◆" "#") open)
                              'face 'font-lock-warning-face)))))
           (fold-info (when (codediff--session-folded s) " Fold"))
           (text (concat " ["
                         (propertize role 'face (if (zerop k) 'font-lock-constant-face
                                                  'font-lock-function-name-face))
                         " " status
                         (or merge-info "")
                         (or comment-info "")
                         (or fold-info "")
                         "]")))
      (propertize text 'help-echo
                  (format "codediff (%s h for shortcuts)"
                          (codediff--prefix-label))))))

(defun codediff--paint-band (s w k lo hi)
  (let ((hs (codediff--session-hunks s)))
    (cl-loop for i from (max 0 (codediff--prior s k lo)) below (length hs)
             for h = (aref hs i) while (<= (aref (codediff--hunk-starts h) k) hi)
             when (>= (aref (codediff--hunk-ends h) k) lo)
             do (codediff--paint s w k h lo hi))
    (codediff--moves s w k lo hi)))

(defun codediff--paint-tile (s first)
  (let* ((tile (make-codediff--tile))
         (codediff--painting tile)
         (stop (+ first codediff--tile-size)))
    ;; A gap's before-string can affect measurements on either side of
    ;; its anchor.  Hide it only at a boundary we are actually measuring.
    (dolist (gap (codediff--session-gaps s))
      (when (and (<= first (codediff--gap-end gap))
                 (<= (codediff--gap-begin gap) stop))
        (overlay-put (codediff--gap-overlay gap) 'before-string nil)))
    (codediff--balance-tile s first tile)
    (cl-loop for w in (codediff--session-windows s) for k from 0
             for lo = (codediff--at-row s k first)
             for hi = (codediff--at-row s k stop)
             when (< lo hi) do (codediff--paint-band s w k lo hi))
    (puthash first tile (codediff--session-tiles s))))

(defun codediff--paint-inline-tile (s w first)
  "Cache deleted strings and highlighting in modified-document coordinates."
  (let* ((tile (make-codediff--tile))
         (codediff--painting tile)
         (end (codediff--line-count s 1)))
    ;; A final deletion can have its entire interval at the sentinel.
    (when (<= first end)
      (codediff--paint-band s w 1 first (min end (+ first codediff--tile-size))))
    (puthash first tile (codediff--session-tiles s))))

(defun codediff--render-tiles (s top states old)
  "Recycle overlapping blocks of rows across adjacent frames."
  (let* ((windows (codediff--session-windows s))
         (inline (eq (codediff--session-layout s) 'inline))
         (size codediff--tile-size)
         (rows (apply #'max (mapcar #'window-body-height windows)))
         (origin (if inline (codediff--line s 1 (caar states)) top))
         (span (codediff--row-span origin rows))
         (low (car span))
         (high (cdr span))
         (tiles (or (codediff--session-tiles s)
                    (setf (codediff--session-tiles s) (make-hash-table :test #'eql))))
         (continuation
          (unless inline
            (cl-loop for state in states for k from 0 for pos = (car state)
                     when (/= pos (codediff--pos s k (codediff--line s k pos)))
                     return (codediff--tile-start top))))
         (previous (nth 2 old))
         retired changed)
    (maphash (lambda (key tile)
               (when (or (< key low) (>= key high) (eq key previous) (eq key continuation))
                 (mapc #'delete-overlay (codediff--tile-overlays tile))
                 (push key retired)))
             tiles)
    (dolist (key retired) (remhash key tiles))
    (cl-loop for key from low below high by size
             unless (gethash key tiles) do
             (if inline (codediff--paint-inline-tile s (car windows) key)
               (codediff--paint-tile s key))
             (setq changed t))
    (cond
     (inline
      (when retired (codediff--prune-overlays s)))
     ((or changed retired (not (equal span (codediff--session-gap-span s))))
      (codediff--refresh-gaps s low high top))
     (t (dolist (gap (codediff--session-gaps s)) (codediff--clip-gap s gap top))))
    continuation))

(defun codediff--render-folded (s top)
  ;; Folded text can cover arbitrarily many document lines per screen.
  (let ((bottom top))
    (mapc #'delete-overlay (codediff--session-overlays s))
    (setf (codediff--session-overlays s) nil (codediff--session-gaps s) nil)
    (dolist (w (codediff--session-windows s))
      (let* ((k (codediff--slot s w))
             (line (codediff--line s k (window-start w)))
             (height (max 1 (window-body-height w)))
             (lo (max 0 (- line height)))
             (end (codediff--line s k (or (window-end w t) (window-start w))))
             (hi (min (codediff--line-count s k)
                      (+ 1 height (max end (+ line height))))))
        (codediff--paint-band s w k lo hi)
        (setq bottom (max bottom (codediff--row s k hi)))))
    (when (cdr (codediff--session-windows s))
      (codediff--refresh-gaps s top (1+ bottom) top))))

(defun codediff--display-option (s)
  (if (eq 'inline (codediff--session-layout s))
      codediff-inline-limit
    codediff-pixel-alignment))

(defun codediff--render (s top states)
  (let* ((old (codediff--session-viewports s))
         (shape (cons (codediff--display-option s) (mapcar #'cddr states)))
         (starts (mapcar #'car states)))
    (unless (equal shape (nth 1 old))
      (codediff--clear s)
      (setq old nil))
    (unless (and (eq top (car old)) (equal starts (nth 3 old)))
      (unless old
        (dolist (w (codediff--session-windows s))
          (let ((k (codediff--slot s w)))
            (when (codediff--session-folded s) (codediff--fold s w k))))
        (force-mode-line-update t))
      (let ((partial (if (codediff--session-folded s)
                         (progn (codediff--render-folded s top) nil)
                       (codediff--render-tiles s top states old))))
        (setf (codediff--session-viewports s) (list top shape partial starts))))))

(defun codediff--state (w &optional previous)
  "Return PREVIOUS itself if W's geometry and scroll position are unchanged."
  (let* ((buffer (window-buffer w)) (start (window-start w)) (pixels (window-vscroll w t))
         (width (window-body-width w t)) (height (window-body-height w t))
         (font (window-font-height w))
         (truncate (buffer-local-value 'truncate-lines buffer))
         (spacing (buffer-local-value 'line-spacing buffer))
         (scale (when (boundp 'text-scale-mode-amount)
                  (buffer-local-value 'text-scale-mode-amount buffer))))
    (if (and previous (eq start (nth 0 previous)) (eq pixels (nth 1 previous))
             (eq width (nth 2 previous)) (eq height (nth 3 previous))
             (eq font (nth 4 previous)) (eq truncate (nth 5 previous))
             (equal spacing (nth 6 previous)) (eq scale (nth 7 previous)))
        previous
      (list start pixels width height font truncate spacing scale))))

(defun codediff--prefix-height (w a b)
  ;; Ignore the screen line that starts at B.  Limit work if a user
  ;; scrolls a wrapped multi-megabyte line into view.
  (if (or (<= b a) (> (- b a) 8192)) 0
    (codediff--text-height w a b)))

(defun codediff--screen-start (w pos pixels)
  "Represent PIXELS from logical POS as a screen-line start and remainder."
  (with-current-buffer (window-buffer w)
    (save-excursion
      (goto-char pos)
      (let ((end (min (+ pos 8192) (line-end-position))))
        (while (and (> pixels 0) (< pos end)
                    (= 1 (vertical-motion 1 w)) (< pos (point) end)
                    (let ((height (codediff--prefix-height w pos (point))))
                      (when (<= 1 height pixels)
                        (setq pixels (- pixels height) pos (point))
                        t))))
        ;; A whole continuation may exceed the height of the shorter
        ;; peer.  Its remaining height is handled by the visible-row pass.
        ;; Letting redisplay clear a whole-line vscroll would feed the
        ;; peer's corrected start back to the actual scroll source.
        (cons pos (mod pixels (max 1 (window-default-line-height w))))))))

(defun codediff--sync (s source row &optional offset)
  "Mirror SOURCE at ROW.  Explicit pixel OFFSET moves SOURCE as well."
  (let* ((graphic (display-graphic-p (window-frame source)))
         (slot (codediff--slot s source))
         (start (window-start source))
         (bol (codediff--pos s slot (codediff--line s slot start)))
         (prefix (if (and graphic (null offset)) (codediff--prefix-height source bol start) 0))
         (pixels (or offset (+ prefix (window-vscroll source t)))))
    (dolist (w (codediff--session-windows s))
      (when (or offset (not (eq source w)))
        (let* ((k (codediff--slot s w))
               (line (codediff--at-row s k row))
               (pos (codediff--pos s k line))
               (target (if (and (> prefix 0) (= row (codediff--row s k line)))
                           (codediff--screen-start w pos pixels)
                         (cons pos pixels))))
          (unless (= (car target) (window-start w))
            ;; Like pixel-scroll-precision, avoid a forced start clearing
            ;; the fractional offset at the next redisplay.
            (when (and (> (cdr target) 0)
                       (not (and (> (window-point w) (car target))
                                 (pos-visible-in-window-p (window-point w) w))))
              (set-window-point w (codediff--pos
                                   s k (min (1+ line) (codediff--line-count s k)))))
            (set-window-start w (car target) (> (cdr target) 0)))
          (when (and graphic (/= (cdr target) (window-vscroll w t)))
            (set-window-vscroll w (cdr target) t)))))))

(defun codediff--moved (s)
  "Return the actual scroll driver, including a nonselected wheel target."
  (let ((last (codediff--session-last s)) changed)
    (dolist (w (codediff--session-windows s))
      (let ((old (pop last)))
        (when (and (window-live-p w)
                   (or (null old) (/= (car old) (window-start w))
                       (/= (cadr old) (window-vscroll w t))))
          (when (or (not changed) (eq w (selected-window))) (setq changed w)))))
    changed))

(defun codediff--follow-pixels (s source)
  "Mirror a fractional scroll without looking up rows or scheduling paint.
Keep the common top even if SOURCE is the short side of a virtual gap.
A partially visible wrapped line needs the regular screen-line mapping."
  (let ((windows (codediff--session-windows s))
        (last (codediff--session-last s)))
    (when (and last (not (codediff--session-pending-top s))
               (not (nth 2 (codediff--session-viewports s)))
               (cl-loop for w in windows for state in last
                        always (= (window-start w) (car state))))
      (let ((pixels (window-vscroll source t)))
        (cl-loop for w in windows for state in last do
                 (unless (= pixels (window-vscroll w t))
                   (set-window-vscroll w pixels t))
                 (setcar (cdr state) pixels)))
      t)))

(defun codediff--commit-top (s row &optional source)
  "Publish the aligned top after all panes have moved.
Respect SOURCE's cursor.  Virtual scrolling moves all panes explicitly."
  (codediff--follow-gaps s row)
  (dolist (w (codediff--session-windows s))
    (unless (eq w source) (codediff--keep-visible w s row)))
  (setf (codediff--session-pending-top s) row
        (codediff--session-last s) (mapcar #'codediff--state
                                              (codediff--session-windows s))))

(defun codediff--follow (s source)
  "Move peers now.  Keep expensive decoration out of redisplay hooks."
  (let* ((k (codediff--slot s source))
         (line (codediff--line s k (window-start source)))
         (row (if (= line 0) 0 (codediff--row s k line))))
    (when (cdr (codediff--session-windows s))
      (codediff--sync s source row))
    (codediff--commit-top s row source)))

(defun codediff--update-view (s)
  "Commit any deferred decoration and handle non-command viewport changes."
  (let* ((windows (codediff--session-windows s))
         (last (codediff--session-last s))
         (view (codediff--session-viewports s))
         (same (and view last
                    (cl-loop for w in windows for state in last
                             always (eq state (codediff--state w state)))))
         (pending (codediff--session-pending-top s)))
    (unless (and (not pending) same (equal (codediff--display-option s) (car (nth 1 view))))
      (unless (and pending same)
        (let ((source (codediff--moved s)))
          (if (and view (null source))
              ;; A resize need not move the viewport.  The short side's
              ;; buffer start alone cannot recover an offset inside a gap.
              (setf (codediff--session-last s) (mapcar #'codediff--state windows))
            (codediff--follow s (or source (and (memq (selected-window) windows)
                                                  (selected-window))
                                       (car windows))))))
      (codediff--render s (or (codediff--session-pending-top s) (car view))
                           (codediff--session-last s))
      (setf (codediff--session-pending-top s) nil))))

(provide 'codediff-view)
;;; codediff-view.el ends here
