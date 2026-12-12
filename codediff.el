;;; codediff.el --- Editable VS Code comparisons and merge for Emacs -*- lexical-binding: t; -*-

;; Version: 0.1.3
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, vc, diff
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Build with make.  M-x codediff-files or codediff-buffers.
;; In a comparison use C-c v h for commands.  Ediff integration is opt-in.
;; The module never sees a live buffer.  Only a fully validated batch of
;; pair comparisons becomes a view, including in the three-pane layout.

;;; Code:

(require 'codediff-core)
(require 'codediff-view)
(require 'codediff-scroll)
(require 'codediff-actions)
(require 'codediff-comment)

(declare-function ediff-quit "ediff-util" (arg))
(declare-function codediff-merge--detach "codediff-merge" (session))

(defvar codediff--scroll-timer nil)
(defvar codediff--scroll-queue nil)

(defun codediff--flush-scroll ()
  (let ((pending codediff--scroll-queue))
    (setq codediff--scroll-timer nil codediff--scroll-queue nil)
    (when pending (codediff--tick pending))))

(defun codediff--queue-scroll (s)
  (cl-pushnew s codediff--scroll-queue :test #'eq)
  (unless codediff--scroll-timer
    (setq codediff--scroll-timer (run-at-time 0 nil #'codediff--flush-scroll))))

(defun codediff--before-display (window)
  "Mirror the viewport before Emacs draws WINDOW, including inertial frames."
  (unless codediff--busy
    (when-let* ((s (window-parameter window 'codediff-session))
                ((codediff--session-viewports s))
                ((cdr (codediff--session-windows s)))
                (source (codediff--moved s)))
      (let ((codediff--busy t))
        (when (and (codediff--fresh s)
                   (not (codediff--follow-pixels s source)))
          (codediff--follow s source)
          (codediff--queue-scroll s))))))

(defun codediff--scroll-notice (w _start)
  ;; Some keyboard motion changes the start *during* redisplay.  Never
  ;; reposition windows from window-scroll-functions itself.
  (when-let* (((not codediff--busy))
              (s (window-parameter w 'codediff-session))
              ((codediff--session-viewports s))
              ((codediff--moved s)))
    (codediff--queue-scroll s)))

(defun codediff--step (s)
  (cond
   ((not (codediff--valid s)) (codediff--detach s))
   ((codediff--session-error s) nil)
   ((codediff--session-deadline s)
    (when (>= (float-time) (codediff--session-deadline s)) (codediff--start s)))
   ((not (codediff--snapshot-current-p s)) (codediff--invalidate s))
   ((codediff--session-tickets s)
    (codediff--poll s)
    ;; Use the completed snapshot on this turn, without another timer tick.
    (when (codediff--session-hunks s)
      (codediff-comment--render s)
      (codediff--update-view s)))
   ((codediff--session-hunks s)
    (codediff-comment--poll s)
    (codediff--update-view s))))

(defun codediff--tick (&optional sessions)
  (unless codediff--busy
    (let ((codediff--busy t))
      (save-match-data
        (dolist (s (or sessions codediff--sessions))
          (condition-case err
              (codediff--step s)
            (error
             (codediff--cancel s)
             (codediff--clear s)
             (setf (codediff--session-error s) (error-message-string err)
                   (codediff--session-hunks s) nil
                   (codediff--session-deadline s) nil)
             (when (codediff--valid s) (force-mode-line-update t))
             (message "codediff: %s" (error-message-string err)))))))))

(defun codediff-refresh ()
  "Recompute the current comparison from fresh snapshots and reload comments."
  (interactive)
  (let ((s (codediff--get)))
    (ignore-errors (codediff-comment--load s t))
    (codediff--invalidate s t)))

(defun codediff--killed ()
  (dolist (s codediff--sessions)
    (when (memq (current-buffer) (codediff--session-buffers s))
      (codediff--detach s))))

(defun codediff--unbind-windows (s)
  (codediff-comment--clear s)
  (dolist (w (codediff--session-windows s))
    (when (and (windowp w) (eq s (window-parameter w 'codediff-session)))
      (set-window-parameter w 'codediff-session nil)))
  (force-mode-line-update t))

(defconst codediff--buffer-hooks
  '((post-command-hook . codediff--line-motion)
    (pre-redisplay-functions . codediff--before-display)
    (window-scroll-functions . codediff--scroll-notice)
    (after-change-functions . codediff--changed)
    (kill-buffer-hook . codediff--killed)
    (change-major-mode-hook . codediff--killed)))

(defun codediff--buffer-used-p (buffer)
  (cl-some (lambda (other) (memq buffer (codediff--session-buffers other)))
           codediff--sessions))

(defun codediff--set-buffer-hooks (buffer enable)
  (with-current-buffer buffer
    (codediff--wheel-hooks enable)
    (unless enable (kill-local-variable 'codediff--option-cache))
    (dolist (entry codediff--buffer-hooks)
      (if enable
          (add-hook (car entry) (cdr entry) nil t)
        (remove-hook (car entry) (cdr entry) t)))
    (if enable
        (codediff--mode-line-install)
      (codediff--mode-line-remove))
    (codediff--keys (if enable 1 -1))))

(defun codediff--detach (s)
  "Drop the view S.  Do not kill documents or rearrange windows."
  (when (codediff--session-active s)
    (setf (codediff--session-active s) nil)
    (setq codediff--sessions (delq s codediff--sessions))
    (codediff--cancel s)
    (codediff--clear s)
    (codediff-comment--clear s)
    (codediff--unbind-windows s)
    (when (and (codediff--session-merge s) (fboundp 'codediff-merge--detach))
      (codediff-merge--detach s))
    (dolist (b (codediff--session-buffers s))
      (when (and (buffer-live-p b) (not (codediff--buffer-used-p b)))
        (codediff--set-buffer-hooks b nil)))
    (setq codediff--scroll-queue (delq s codediff--scroll-queue))
    (when (and codediff--scroll-timer (null codediff--scroll-queue))
      (cancel-timer codediff--scroll-timer)
      (setq codediff--scroll-timer nil))
    (unless codediff--sessions
      (codediff--precision-hooks nil)
      (when codediff--timer
        (cancel-timer codediff--timer)
        (setq codediff--timer nil)))))

(defun codediff--bind-windows (s windows)
  (setf (codediff--session-windows s) windows)
  (codediff--invalidate s t)
  (dolist (w windows)
    (set-window-parameter w 'codediff-session s))
  (when (codediff--session-comments s)
    (codediff-comment--render s))
  (force-mode-line-update t))

(defun codediff--attach (windows &optional owner inline-original)
  "Attach an editable view to WINDOWS.  OWNER is a live Ediff control buffer."
  (codediff--load)
  (codediff--sync-prefix)
  (dolist (w windows)
    (when-let* ((old (window-parameter w 'codediff-session)))
      (unless (codediff--valid old)
        (codediff--detach old)
        (codediff--unbind-windows old))))
  (when (seq-some (lambda (w) (window-parameter w 'codediff-session)) windows)
    (user-error "A window already belongs to a comparison"))
  (let ((s (make-codediff--session
            :owner owner :buffers (append (when inline-original (list inline-original))
                                          (mapcar #'window-buffer windows))
            :generation 0 :active t
            :layout (cond (inline-original 'inline) ((cddr windows) 'three) (t 'side)))))
    (push s codediff--sessions)
    (codediff--bind-windows s windows)
    (dolist (b (codediff--session-buffers s))
      (codediff--set-buffer-hooks b t))
    (codediff-comment--attach s)
    (unless codediff--timer
      (codediff--precision-hooks t)
      (setq codediff--timer (run-at-time 0 0.035 #'codediff--tick)))
    s))

(defun codediff--split (buffers)
  (let* ((root (selected-window)) (count (length buffers)) (w root)
         (width (/ (window-total-width root) count)) (windows (list root)))
    (when (window-dedicated-p w) (user-error "Select a non-dedicated window"))
    (when (and (> count 1) (< width (max window-min-width 4)))
      (user-error "Window too narrow for %d columns" count))
    (set-window-buffer w (car buffers))
    (dolist (b (cdr buffers))
      (setq w (split-window w width 'right))
      (set-window-buffer w b)
      (push w windows))
    (nreverse windows)))

(defun codediff--open (buffers &optional inline)
  (codediff--load)
  (when (codediff--current) (user-error "Use a free window or quit the current comparison"))
  (setq buffers (mapcar (lambda (b) (or (get-buffer b) (user-error "No such buffer %s" b))) buffers))
  (unless (equal buffers (delete-dups (copy-sequence buffers)))
    (user-error "Select distinct buffers"))
  (let ((config (current-window-configuration))
        (previous (window-buffer)))
    (condition-case err
        (let* ((windows (codediff--split (if inline (cdr buffers) buffers)))
               (s (codediff--attach windows nil (and inline (car buffers)))))
          (setf (codediff--session-config s) config
                (codediff--session-previous s) previous)
          (select-window (or (cadr windows) (car windows)))
          s)
      (error (set-window-configuration config) (signal (car err) (cdr err))))))

;;;###autoload
(defun codediff-buffers (original modified &optional inline)
  "Compare ORIGINAL and MODIFIED, including edits.  Prefix INLINE opens one column."
  (interactive "bOriginal buffer: \nbModified buffer: \nP")
  (codediff--open (list original modified) inline))

;;;###autoload
(defun codediff-files (original modified &optional inline)
  "Compare ORIGINAL and MODIFIED files.  Prefix INLINE opens one column."
  (interactive "fOriginal file: \nfModified file: \nP")
  (codediff-buffers (find-file-noselect original) (find-file-noselect modified) inline))

;;;###autoload
(defun codediff-buffers3 (a b c)
  "Compare A, B and C.  B is the alignment pivot, not an implicit ancestor."
  (interactive "bLeft: \nbMiddle: \nbRight: ")
  (codediff--open (list a b c)))

;;;###autoload
(defun codediff-files3 (a b c)
  "Compare three visiting buffers for files A, B and C."
  (interactive "fLeft: \nfMiddle: \nfRight: ")
  (apply #'codediff-buffers3 (mapcar #'find-file-noselect (list a b c))))

;;;###autoload
(defun codediff-current-file ()
  "Compare the saved file with this visiting buffer."
  (interactive)
  (unless buffer-file-name (user-error "This buffer isn't visiting a file"))
  (let ((b (current-buffer)) (name buffer-file-name)
        (a (generate-new-buffer (format "*Saved %s*" (buffer-name)))))
    (condition-case err
        (progn
          (with-current-buffer a
            (insert-file-contents name)
            (let ((buffer-file-name name) (enable-local-variables nil)) (set-auto-mode))
            (set-buffer-modified-p nil)
            (setq buffer-read-only t))
          (let ((s (codediff-buffers a b)))
            (setf (codediff--session-snapshot s) a)
            s))
      (error (kill-buffer a) (signal (car err) (cdr err))))))

(defun codediff--layout (layout pair)
  (let* ((s (codediff--get))
         (old (codediff--session-windows s))
         (config (current-window-configuration))
         (before (codediff--session-layout s))
         (index (codediff--session-pair s)))
    (when (codediff--session-owner s) (user-error "Use | in the Ediff control panel"))
    (unless (codediff--valid s) (user-error "The window layout has changed"))
    (codediff--unbind-windows s)
    (condition-case err
        (progn
          (select-window (car old))
          (mapc #'delete-window (cdr old))
          (setf (codediff--session-layout s) layout (codediff--session-pair s) pair)
          (let ((windows (codediff--split (codediff--visible s))))
            (codediff--bind-windows s windows)
            (select-window (or (cadr windows) (car windows)))))
      (error
       (set-window-configuration config)
       (setf (codediff--session-layout s) before (codediff--session-pair s) index)
       (codediff--bind-windows s old)
       (signal (car err) (cdr err))))))

(defun codediff-cycle-layout ()
  "Cycle between columns and inline.  Include three columns for three inputs."
  (interactive)
  (let ((s (codediff--get)))
    (codediff--layout
     (pcase (codediff--session-layout s)
       ('three 'side) ('side 'inline) (_ (if (cddr (codediff--session-buffers s)) 'three 'side)))
     (codediff--session-pair s))))

(defun codediff-other-pair ()
  "Toggle between A/B and B/C in a three-document comparison."
  (interactive)
  (let ((s (codediff--get)))
    (unless (cddr (codediff--session-buffers s)) (user-error "Two inputs only"))
    (codediff--layout (if (eq 'inline (codediff--session-layout s)) 'inline 'side)
                         (- 1 (codediff--session-pair s)))))

(defun codediff-quit ()
  "Close this comparison, leaving its buffers and edits alive."
  (interactive)
  (let* ((s (codediff--get)) (owner (codediff--session-owner s)))
    (if owner (with-current-buffer owner (ediff-quit nil))
      (let ((windows (codediff--session-windows s))
            (config (codediff--session-config s)))
        (codediff--detach s)
        (when-let* ((snapshot (codediff--session-snapshot s)))
          (when (and (buffer-live-p snapshot) (not (buffer-modified-p snapshot))
                     (not (codediff--buffer-used-p snapshot)))
            (kill-buffer snapshot)))
        (when config
          (if (and (= (length (window-list)) (length windows))
                   (not (seq-some (lambda (other)
                                    (eq (selected-frame)
                                        (window-frame (car (codediff--session-windows other)))))
                                  codediff--sessions)))
              (set-window-configuration config)
            (dolist (w (cdr windows)) (when (window-live-p w) (delete-window w)))
            (when (window-live-p (car windows))
              (select-window (car windows))
              (let ((b (codediff--session-previous s)))
                (if (buffer-live-p b) (set-window-buffer (car windows) b)
                  (switch-to-prev-buffer (car windows)))))))))))

(provide 'codediff)
;;; codediff.el ends here
