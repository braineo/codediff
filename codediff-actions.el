;;; codediff-actions.el --- Navigate and edit the displayed revision -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'codediff-core)
(require 'codediff-view)

(declare-function codediff-quit "codediff")
(declare-function codediff-cycle-layout "codediff")
(declare-function codediff-other-pair "codediff")
(declare-function codediff-refresh "codediff")

(defun codediff--at-point (s)
  (let* ((k (codediff--slot s (selected-window)))
         (i (codediff--hunk-index s k (point))))
    (unless i
      (let ((p (codediff--prefix-label)))
        (user-error "Move to a change with %s n or %s p" p p)))
    (aref (codediff--session-hunks s) i)))

(defun codediff--goto (s index)
  (let* ((hs (codediff--session-hunks s))
         (n (length hs)))
    (when (zerop n) (user-error "No differences"))
    (let* ((i (mod index n)) (h (aref hs i))
           (top (max 0 (- (codediff--hunk-row h) 3))))
      (setf (codediff--session-focus s) i)
      (dolist (w (codediff--session-windows s))
        (let ((k (codediff--slot s w)))
          (set-window-point w (codediff--pos s k (aref (codediff--hunk-starts h) k)))
          (set-window-start w (codediff--pos s k (codediff--at-row s k top)))))
      (let ((states (mapcar #'codediff--state (codediff--session-windows s))))
        (codediff--render s top states)
        (setf (codediff--session-last s) states (codediff--session-pending-top s) nil))
      (force-mode-line-update t)
      (message "Change %d of %d" (1+ i) n))))

(defun codediff--navigate (back)
  (let* ((s (codediff--ready)) (hs (codediff--session-hunks s))
         (k (codediff--slot s (selected-window)))
         (i (codediff--prior s k (codediff--line s k (point))))
         (focus (codediff--session-focus s)))
    (codediff--goto
     s (cond ((and (>= focus 0) (codediff--contains s (aref hs focus) k (point)))
              (+ focus (if back -1 1)))
             ((and (>= i 0) (codediff--contains s (aref hs i) k (point))) i)
             (back i)
             (t (1+ i))))))

(defun codediff-next ()
  "Select the next difference in all visible buffers."
  (interactive) (codediff--navigate nil))

(defun codediff-previous ()
  "Select the previous difference in all visible buffers."
  (interactive) (codediff--navigate t))

(defun codediff--range (s h k)
  "Return exact buffer bounds for copying a logical line interval.
For a final run with no following line take its preceding separator.
A zero-length run at the EOF sentinel takes no separator."
  (let* ((i (aref (codediff--hunk-starts h) k))
         (j (aref (codediff--hunk-ends h) k))
         (tail (and (> i 0) (< i j) (= j (codediff--line-count s k)))))
    (cons (- (codediff--pos s k i) (if tail 1 0)) (codediff--pos s k j))))

(defun codediff--text (s h k)
  (let ((r (codediff--range s h k)))
    (with-current-buffer (nth k (codediff--active s))
      (buffer-substring-no-properties (car r) (cdr r)))))

(defun codediff-copy-original ()
  "Copy the original block to the kill ring, including hidden deletion text."
  (interactive)
  (let ((s (codediff--ready)))
    (kill-new (codediff--text s (codediff--at-point s) 0))))

(defun codediff--apply (a b text)
  (barf-if-buffer-read-only)
  (undo-boundary)
  (atomic-change-group
    (save-excursion
      (goto-char a)
      (delete-region a b)
      (insert text)))
  (undo-boundary))

(defun codediff--copy (s from to)
  (when (codediff--session-merge s)
    (user-error "Resolve the merge with %s m, or edit the result directly"
                (codediff--prefix-label)))
  (when (codediff--session-timeout s) (user-error "Timed out. Increase the budget and refresh"))
  (let* ((h (codediff--at-point s))
         (data (codediff--text s h from))
         (r (codediff--range s h to))
         (dest (nth to (codediff--active s))))
    (with-current-buffer dest
      (let ((old (buffer-substring-no-properties (car r) (cdr r)))
            (prev (buffer-chars-modified-tick)))
        (when (equal old data) (user-error "These sides already agree in this group"))
        (codediff--apply (car r) (cdr r) data)
        (push (list dest (buffer-chars-modified-tick) (car r) data old prev)
              (codediff--session-undo-log s))
        (when-let* ((tail (nthcdr 31 (codediff--session-undo-log s)))) (setcdr tail nil))
        (message "Copied change to %s" (buffer-name))))))

(defun codediff--transfer (forward)
  (let* ((s (codediff--ready)) (k (codediff--slot s (selected-window)))
         (n (length (codediff--active s)))
         (left (if forward (min k (- n 2)) (max 0 (1- k)))))
    (if forward (codediff--copy s left (1+ left))
      (codediff--copy s (1+ left) left))))

(defun codediff-copy-right ()
  "Copy toward the right.  In inline mode restore the original into B."
  (interactive) (codediff--transfer t))

(defun codediff-copy-left ()
  "Copy toward the left.  In inline mode write B's change into A."
  (interactive) (codediff--transfer nil))

(defun codediff-restore ()
  "Undo the last transfer if its destination has not changed since."
  (interactive)
  (let* ((s (codediff--get)) (log (codediff--session-undo-log s))
         (entry (car log)))
    (unless entry (user-error "No transfer to restore"))
    (pcase-let ((`(,buf ,tick ,at ,data ,old ,prev) entry))
      (with-current-buffer buf
        (let ((end (+ at (length data))))
          (unless (and (= tick (buffer-chars-modified-tick))
                       (<= (point-min) at end (point-max))
                       (equal data (buffer-substring-no-properties at end)))
            (user-error "Destination changed. Use its ordinary undo history"))
          (codediff--apply at end old)
          (pop (codediff--session-undo-log s))
          (when-let* ((earlier (assq buf (codediff--session-undo-log s))))
            (when (= (nth 1 earlier) prev)
              (setf (nth 1 earlier) (buffer-chars-modified-tick)))))))))

(defun codediff-jump-move ()
  "Follow the move at point to its matching pane."
  (interactive)
  (let* ((s (codediff--ready)) (k (codediff--slot s (selected-window)))
         (windows (codediff--session-windows s))
         (line (codediff--line s k (point))))
    (when (eq (codediff--session-layout s) 'inline) (user-error "Switch to columns first"))
    (or (catch 'found
          (cl-loop for result in (codediff--session-results s) for side from 0
                   for off = (* 2 (- k side)) when (<= 0 off 2) do
                   (seq-doseq (move (plist-get result :moves))
                     (let ((r (plist-get move :lines)))
                       (when (and (<= (aref r off) line) (< line (aref r (1+ off))))
                         (let ((dest (if (zerop off) (1+ k) (1- k))))
                           (select-window (nth dest windows))
                           (goto-char (codediff--pos s dest (aref r (- 2 off))))
                           (recenter)
                           (throw 'found t)))))))
        (user-error "No move at point. Enable codediff-compute-moves to detect moves"))))

(defun codediff-help ()
  "Show comparison shortcuts."
  (interactive)
  (message "%s   n/p next/prev   </> copy   y orig   u restore   l layout   x pair   f fold   j move   c/r/X/D/o/N/P/J comment   g refresh   m merge   q quit"
           (codediff--prefix-label)))

(defvar codediff-repeat-map (make-sparse-keymap)
  "Repeat keymap for `repeat-mode' in comparison windows.")

(pcase-dolist (`(,key ,cmd ,repeat)
               '(("n" codediff-next t) ("p" codediff-previous t)
                 (">" codediff-copy-right t) ("<" codediff-copy-left t)
                 ("y" codediff-copy-original t) ("u" codediff-restore t)
                 ("l" codediff-cycle-layout t) ("x" codediff-other-pair t)
                 ("f" codediff-toggle-fold t) ("j" codediff-jump-move t)
                 ("g" codediff-refresh t)
                 ("h" codediff-help nil) ("q" codediff-quit nil)))
  (define-key codediff-command-map (kbd key) cmd)
  (when repeat
    (define-key codediff-repeat-map (kbd key) cmd)
    (put cmd 'repeat-map 'codediff-repeat-map)))

(provide 'codediff-actions)
;;; codediff-actions.el ends here
