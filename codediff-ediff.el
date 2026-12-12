;;; codediff-ediff.el --- Native views for live Ediff sessions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Keep the original Ediff controller.  In particular Magit bypasses the
;; interactive entry points and replaces quit hooks, and Smerge installs
;; its write-back hook *after* the control buffer has been returned.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'ediff)
(require 'codediff)

(defcustom codediff-ediff-side-by-side t
  "Prefer columns for new Ediff comparisons using the default split.
Leave custom split functions, merges and constrained frames alone."
  :type 'boolean :group 'codediff)

(defvar-local codediff-ediff--view nil
  "Attached diff session in this Ediff control buffer.")
(defvar-local codediff-ediff--split nil)
(defvar codediff-ediff-mode)

(defun codediff-ediff--buffers ()
  "Return the visible document roles of the current Ediff controller."
  (if ediff-3way-job (list ediff-buffer-A ediff-buffer-B ediff-buffer-C)
    (list ediff-buffer-A ediff-buffer-B)))

(defun codediff-ediff--eligible-p ()
  "Check that Ediff is operating on complete, distinct documents."
  (and (eq major-mode 'ediff-mode)
       (eq (current-buffer) ediff-control-buffer)
       (not (or ediff-word-mode ediff-narrow-job))
       (let ((buffers (codediff-ediff--buffers)))
         (and (equal buffers (delete-dups (copy-sequence buffers)))
              (cl-every (lambda (b)
                          (and (buffer-live-p b)
                               (not (with-current-buffer b (buffer-narrowed-p)))))
                        buffers)))))

(defvar-local codediff-ediff-line-backend 'ediff
  "Line backend used by the control panel, either `ediff' or `vscode'.")

(defun codediff-ediff--range (start end)
  "Translate zero-based [START, END) to a normal diff address."
  (cond ((= start end) (number-to-string start))
        ((= (1+ start) end) (number-to-string end))
        (t (format "%d,%d" (1+ start) end))))

(defun codediff-ediff--lines (text)
  "Split TEXT into a vector of physical lines, preserving each trailing LF."
  (if (string-empty-p text)
      []
    (let ((pos 0) (len (length text)) lines)
      (while (< pos len)
        (let ((nl (string-search "\n" text pos)))
          (if nl
              (progn
                (push (substring text pos (1+ nl)) lines)
                (setq pos (1+ nl)))
            (push (substring text pos len) lines)
            (setq pos len))))
      (vconcat (nreverse lines)))))

(defun codediff-ediff--normal (a b changes)
  "Write A to B line CHANGES to a string for Ediff's normal diff parser.
Reject ranges that cannot account for every non-identical line."
  (let* ((left (codediff-ediff--lines a))
         (right (codediff-ediff--lines b))
         (na (length left))
         (nb (length right))
         ;; VS Code counts a trailing empty line when the text is empty or LF-terminated.
         (va (+ na (if (or (zerop na) (string-suffix-p "\n" a)) 1 0)))
         (vb (+ nb (if (or (zerop nb) (string-suffix-p "\n" b)) 1 0)))
         (hunks nil)
         (i 0) (j 0))
    (seq-doseq (change (codediff--balanced changes va vb))
      (pcase-let ((`[,x ,u ,y ,v] (plist-get change :lines)))
        (unless (and (<= 0 x u va) (<= 0 y v vb))
          (error "Incompatible diff range"))
        (setq x (min x na) u (min u na) y (min y nb) v (min v nb))
        ;; Include an adjacent last line whose trailing LF presence differs.
        (while (and (> x 0) (> y 0)
                    (not (equal (aref left (1- x)) (aref right (1- y)))))
          (cl-decf x)
          (cl-decf y))
        (when (or (< x u) (< y v))
          (if (and hunks (or (<= x (aref (car hunks) 1))
                             (<= y (aref (car hunks) 3))))
              (let ((prev (car hunks)))
                (aset prev 1 (max (aref prev 1) u))
                (aset prev 3 (max (aref prev 3) v)))
            (push (vector x u y v) hunks)))))
    (cl-labels
        ((unchanged (x y)
           (unless (and (<= i x na) (<= j y nb) (= (- x i) (- y j)))
             (error "Incompatible diff range"))
           (while (< i x)
             (unless (equal (aref left i) (aref right j))
               (error "Missing diff range"))
             (cl-incf i)
             (cl-incf j)))
         (emit (prefix line)
           (insert prefix line)
           (unless (string-suffix-p "\n" line)
             (insert "\n\\ No newline at end of file\n"))))
      (with-temp-buffer
        (dolist (hunk (nreverse hunks))
          (pcase-let ((`[,x ,u ,y ,v] hunk))
            (unchanged x y)
            (insert (codediff-ediff--range x u)
                    (cond ((= x u) "a") ((= y v) "d") (t "c"))
                    (codediff-ediff--range y v) "\n")
            (while (< i u)
              (emit "< " (aref left i))
              (cl-incf i))
            (when (and (< x u) (< y v)) (insert "---\n"))
            (while (< j v)
              (emit "> " (aref right j))
              (cl-incf j))))
        (unchanged na nb)
        (buffer-string)))))

(defun codediff-ediff--native-output ()
  "Return a complete normal diff or nil if stock Ediff should take over."
  (when (and codediff-ediff-mode
             (not ediff-3way-job)
             (codediff-ediff--eligible-p)
             (equal ediff-diff-program "diff")
             (equal ediff-actual-diff-options "")
             (equal ediff-diff-options "")
             (not (or ediff-ignore-case codediff-ignore-trim-whitespace)))
    (let* ((a (codediff--snapshot ediff-buffer-A))
           (b (codediff--snapshot ediff-buffer-B))
           (result (codediff-compute a b '(:ignore_trim nil :moves nil))))
      (when (and (vectorp (plist-get result :changes))
                 (not (plist-get result :hit_timeout)))
        (codediff-ediff--normal a b (plist-get result :changes))))))

(defun codediff-ediff--regions (a b c)
  "Configure Ediff regions for files A, B and C using the real parser."
  (setq codediff-ediff-line-backend 'ediff)
  (let ((output (condition-case err
                    (codediff-ediff--native-output)
                  (error
                   (message "Using Ediff line backend: %s" (error-message-string err))
                   nil))))
    (if (not output)
        (ediff-setup-diff-regions a b c)
      (unless (buffer-live-p ediff-diff-buffer)
        (setq ediff-diff-buffer
              (get-buffer-create (ediff-unique-buffer-name "*ediff-diff" "*"))))
      (with-current-buffer ediff-diff-buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert output)))
      (ediff-convert-diffs-to-overlays
       (ediff-extract-diffs ediff-diff-buffer nil ediff-narrow-bounds))
      (setq codediff-ediff-line-backend 'vscode))))

(defun codediff-ediff--configure ()
  "Set local preferences after Ediff identifies the job."
  (when (codediff-ediff--eligible-p)
    (when (and (not ediff-3way-job)
               (boundp 'ediff-setup-diff-regions-function)
               (eq ediff-setup-diff-regions-function #'ediff-setup-diff-regions)
               ;; Stay on the original backend when internals change.
               (cl-every (lambda (spec)
                           (and (fboundp (car spec))
                                (equal (func-arity (car spec)) (cdr spec))))
                         '((ediff-setup-diff-regions 3 . 3)
                           (ediff-extract-diffs 2 . 3)
                           (ediff-convert-diffs-to-overlays 1 . 1)
                           (ediff-unique-buffer-name 2 . 2))))
      (setq-local ediff-setup-diff-regions-function #'codediff-ediff--regions))
    (when (and codediff-ediff-side-by-side
               (not ediff-merge-job)
               (null ediff-window-A)
               (eq ediff-split-window-function #'split-window-vertically)
               (>= (window-total-width (window-main-window))
                   (* (if ediff-3way-job 4 2) (max window-min-width 18))))
      (setq codediff-ediff--split ediff-split-window-function)
      (setq-local ediff-split-window-function #'split-window-horizontally))))

(defun codediff-ediff--detach ()
  "Release the extra view without interfering with Ediff shutdown."
  (when-let* ((view codediff-ediff--view))
    (setq codediff-ediff--view nil)
    (condition-case err
        (codediff--detach view)
      (error (message "codediff release failed: %s" (error-message-string err))))))

(defun codediff-ediff--refresh ()
  "Attach to initialized windows, or reattach after a layout change.
Repeated invocations by Ediff recentering must preserve the current job."
  (condition-case err
      (let ((windows (if ediff-3way-job
                         (list ediff-window-A ediff-window-B ediff-window-C)
                       (list ediff-window-A ediff-window-B)))
            (buffers (codediff-ediff--buffers)))
        (cond
         ((not (and codediff-ediff-mode
                    (codediff-ediff--eligible-p)
                    (cl-every #'window-live-p windows)
                    (equal buffers (mapcar #'window-buffer windows))))
          (codediff-ediff--detach))
         ((and codediff-ediff--view
               (equal windows (codediff--session-windows codediff-ediff--view))
               (codediff--valid codediff-ediff--view)))
         (t
          (codediff-ediff--detach)
          (setq codediff-ediff--view
                (codediff--attach windows (current-buffer))))))
    (error
     ;; A missing module or an unsupported layout must not turn a
     ;; successful Ediff startup into a failed Magit/Smerge operation.
     (message "Using plain Ediff: %s" (error-message-string err)))))

(defconst codediff-ediff--control-hooks
  '((ediff-cleanup-hook codediff-ediff--stop -90)
    (ediff-suspend-hook codediff-ediff--detach -90)
    (kill-buffer-hook codediff-ediff--detach -90)
    (ediff-after-setup-windows-hook codediff-ediff--refresh 90)))

(defun codediff-ediff--stop ()
  "Remove this controller's view and local hooks."
  (pcase-dolist (`(,hook ,fn ,_) codediff-ediff--control-hooks)
    (remove-hook hook fn t))
  (when (and (boundp 'ediff-setup-diff-regions-function)
             (eq ediff-setup-diff-regions-function #'codediff-ediff--regions))
    (setq ediff-setup-diff-regions-function #'ediff-setup-diff-regions))
  (when (and codediff-ediff--split
             (eq ediff-split-window-function #'split-window-horizontally))
    (setq ediff-split-window-function codediff-ediff--split))
  (setq codediff-ediff--split nil)
  (codediff-ediff--detach))

(defun codediff-ediff--start ()
  "Install window integration after caller-provided startup actions."
  (when (codediff-ediff--eligible-p)
    (pcase-dolist (`(,hook ,fn ,depth) codediff-ediff--control-hooks)
      (add-hook hook fn depth t))
    (codediff-ediff--refresh)))

;;;###autoload
(define-minor-mode codediff-ediff-mode
  "Add native diff views to new full-document Ediff sessions.
Keep Ediff control buffers, commands, startup and quit semantics.  Ediff
still owns saving, merges, restoration and cleanup.  Disable the mode
to detach existing views without ending Ediff."
  :global t :group 'codediff
  (if codediff-ediff-mode
      (progn
        (add-hook 'ediff-keymap-setup-hook #'codediff-ediff--configure 90)
        (add-hook 'ediff-startup-hook #'codediff-ediff--start 90))
    (remove-hook 'ediff-keymap-setup-hook #'codediff-ediff--configure)
    (remove-hook 'ediff-startup-hook #'codediff-ediff--start)
    (dolist (control ediff-session-registry)
      (when (and (buffer-live-p control)
                 (eq control (buffer-local-value 'ediff-control-buffer control)))
        (with-current-buffer control (codediff-ediff--stop))))))

(provide 'codediff-ediff)
;;; codediff-ediff.el ends here
