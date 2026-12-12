;;; codediff-merge.el --- Editable three-way merge results -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Compare the ancestor with each input, then merge changes in ancestor
;; coordinates.  The three visible documents are ours, result and theirs.
;; Resolution acts on guarded markers in the result, independently of the
;; transient pairwise comparisons used for display.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'codediff)

(cl-defstruct (codediff-merge--block (:constructor codediff-merge--block-create))
  start end choices expected decision)

(cl-defstruct (codediff-merge--state (:constructor codediff-merge--state-create))
  sources result blocks)

(defconst codediff-merge--options '(:ignore_trim nil :moves nil :subwords nil :timeout 0))

(declare-function codediff-native-submit "codediff-native" (a b options))

(defun codediff-merge--script (original variant origin side ready)
  "Return sorted edits [START END SIDE LINES] in ORIGIN line coordinates.
Validate all gaps against the exact ORIGINAL and VARIANT snapshots."
  (let* ((diff (or ready (codediff-compute original variant codediff-merge--options)))
         (lines (vconcat (split-string variant "\n")))
         (i 0) (j 0) edits)
    (when (plist-get diff :hit_timeout)
      (user-error "Timed out computing merge inputs"))
    (cl-labels ((skip-equal (x y)
                  (unless (and (<= i x (length origin)) (<= j y (length lines))
                               (= (- x i) (- y j)))
                    (error "Invalid merge alignment"))
                  (while (< i x)
                    (unless (equal (aref origin i) (aref lines j))
                      (error "Diff omitted a changed line, refusing to merge"))
                    (cl-incf i)
                    (cl-incf j))))
      ;; VS Code's last line mapping can leave unequal tail counts for
      ;; a removed whitespace-only line immediately before EOF.
      (seq-doseq (change (codediff--balanced (plist-get diff :changes)
                                                (length origin) (length lines)))
        (pcase-let ((`[,a ,b ,c ,d] (plist-get change :lines)))
          (skip-equal a c)
          (unless (and (<= a b (length origin)) (<= c d (length lines)))
            (error "Invalid merge change"))
          (push (vector a b side (codediff-merge--slice lines c d)) edits)
          (setq i b j d)))
      (skip-equal (length origin) (length lines)))
    (nreverse edits)))

(defun codediff-merge--slice (origin lo hi)
  (append (seq-subseq origin lo hi) nil))

(defun codediff-merge--apply-side (origin lo hi group side)
  "Replay one SIDE of GROUP over the ancestor interval [LO, HI)."
  (let ((i lo) out)
    (dolist (edit group)
      (when (eq side (aref edit 2))
        (push (codediff-merge--slice origin i (aref edit 0)) out)
        (push (aref edit 3) out)
        (setq i (aref edit 1))))
    (push (codediff-merge--slice origin i hi) out)
    (apply #'append (nreverse out))))

(defun codediff-merge--resolve (origin lo hi group ancestor)
  "Return lines or an unresolved conflict for an overlapping GROUP."
  (let ((base (codediff-merge--slice origin lo hi))
        (ours (codediff-merge--apply-side origin lo hi group 'ours))
        (theirs (codediff-merge--apply-side origin lo hi group 'theirs)))
    (cond ((equal ours theirs) ours)
          ((and ancestor (equal base ours)) theirs)
          ((and ancestor (equal base theirs)) ours)
          (t (codediff-merge--block-create
              :choices (append (list (cons 'ours ours) (cons 'theirs theirs))
                               (and ancestor (list (cons 'base base)))))))))

(defun codediff-merge--chunks (ours base theirs results)
  "Compute ordered line lists and conflict blocks.
An absent BASE treats every difference as a choice.  Adjacent line
replacements are independent.  Group insertions touching either boundary
of another edit, since an empty line can also be a zero-width insertion."
  (let* ((original (or base ours))
         (origin (vconcat (split-string original "\n")))
         (edits (sort (append (and base (codediff-merge--script
                                         original ours origin 'ours (pop results)))
                              (codediff-merge--script original theirs origin 'theirs
                                                         (car results)))
                      (lambda (x y)
                        (if (= (aref x 0) (aref y 0))
                            (< (aref x 1) (aref y 1))
                          (< (aref x 0) (aref y 0))))))
         (cursor 0) chunks)
    (while edits
      (let* ((first (pop edits))
             (lo (aref first 0)) (hi (aref first 1)) (group (list first)))
        (when (< cursor lo)
          (push (codediff-merge--slice origin cursor lo) chunks))
        (while (and edits
                    (or (< (aref (car edits) 0) hi)
                        (and (= (aref (car edits) 0) hi)
                             (or (= hi (aref (car edits) 1))
                                 (= hi (aref (car group) 0) (aref (car group) 1))))))
          (setq hi (max hi (aref (car edits) 1)))
          (push (pop edits) group))
        (let ((chunk (codediff-merge--resolve origin lo hi (nreverse group) base)))
          ;; If a clean deletion erased the last intervening line, give
          ;; the adjacent conflicts one shared choice and one separator.
          (cond ((and (codediff-merge--block-p chunk)
                      (codediff-merge--block-p (car chunks)))
                 (dolist (pair (codediff-merge--block-choices (car chunks)))
                   (setcdr pair (append (cdr pair)
                                        (alist-get (car pair)
                                                   (codediff-merge--block-choices chunk))))))
                (chunk (push chunk chunks))))
        (setq cursor hi)))
    (when (< cursor (length origin))
      (push (codediff-merge--slice origin cursor (length origin)) chunks))
    (nreverse chunks)))

(defun codediff-merge--plan (ours base theirs &optional results)
  "Return (TEXT . BLOCKS) preserving the exact final newline state."
  (with-temp-buffer
    (let ((chunks (codediff-merge--chunks ours base theirs results))
          previous blocks)
      (while chunks
        (let ((chunk (pop chunks)))
          (when previous (insert "\n"))
          (if (not (codediff-merge--block-p chunk))
              (insert (mapconcat #'identity chunk "\n"))
            (let* ((choices (codediff-merge--block-choices chunk))
                   (left (alist-get 'ours choices))
                   (right (alist-get 'theirs choices))
                   (both (append (unless (string-empty-p ours) left)
                                 (unless (string-empty-p theirs) right)))
                   (ancestor (assq 'base choices))
                   (lines (append '("<<<<<<< ours") left
                                  (and ancestor (cons "||||||| base" (cdr ancestor)))
                                  '("=======") right '(">>>>>>> theirs")))
                   ;; Include one separator in the guarded replacement.
                   ;; At EOF a deletion consumes the preceding newline.
                   (prefix (if (and previous (null chunks)) "\n" ""))
                   (suffix (if chunks "\n" ""))
                   (text (mapconcat #'identity lines "\n")))
              (setf (codediff-merge--block-start chunk) (- (point) (length prefix))
                    (codediff-merge--block-expected chunk) (concat prefix text suffix)
                    (codediff-merge--block-choices chunk)
                    (mapcar (lambda (pair)
                              (cons (car pair)
                                    (if (cdr pair)
                                        (concat prefix (mapconcat #'identity (cdr pair) "\n") suffix)
                                      "")))
                            (cons (cons 'both both) choices)))
              (insert text)
              (setf (codediff-merge--block-end chunk) (+ (point) (length suffix)))
              (push chunk blocks)))
          (setq previous t)))
      (cons (buffer-string) (nreverse blocks)))))

(defun codediff-merge--check-sources (sources)
  (dolist (source sources)
    (unless (and (buffer-live-p (car source))
                 (equal source (codediff--version (car source))))
      (user-error "Merge input changed or closed.  Keep this result and start a new merge"))))

(defun codediff-merge--source-file-p (file sources)
  (and file
       (cl-some (lambda (source)
                  (let ((path (buffer-file-name (car source))))
                    (and path (or (equal (expand-file-name file) path)
                                  (file-equal-p file path)))))
                sources)))

(defun codediff-merge--check-output (output sources)
  (with-current-buffer output
    (when (or buffer-read-only (buffer-narrowed-p) (buffer-base-buffer)
              (/= (buffer-size) 0) (buffer-modified-p)
              (cl-some (lambda (source)
                         (eq output (or (buffer-base-buffer (car source)) (car source))))
                       sources)
              (codediff-merge--source-file-p buffer-file-name sources))
      (user-error "Use an empty, unmodified, distinct, writable result buffer"))))

(defun codediff-merge--read (files)
  (let ((reader (if files
                    (lambda (prompt) (read-file-name prompt nil nil t))
                  (lambda (prompt) (read-buffer prompt nil t)))))
    (list (funcall reader "Ours: ")
          (unless current-prefix-arg (funcall reader "Common ancestor: "))
          (funcall reader "Theirs: "))))

(defun codediff-merge--anchor (block)
  "Return the displayed conflict heading, skipping an owned newline at EOF."
  (let ((start (codediff-merge--block-start block)))
    (if (and (< start (codediff-merge--block-end block))
             (eq (char-after start) ?\n)
             (string-prefix-p "\n" (codediff-merge--block-expected block)))
        (1+ start)
      start)))

(defun codediff-merge--install (left right sources result plan)
  "Create a result only after validating the complete merge PLAN."
  (codediff-merge--check-sources sources)
  (let* ((output (if result (get-buffer-create result)
                   (generate-new-buffer (format "*Merge %s*" (buffer-name left)))))
         (state (codediff-merge--state-create :sources sources :result output
                                                 :blocks (cdr plan)))
         session done)
    (unwind-protect
        (progn
          (unless result
            (let ((mode (with-current-buffer left
                          (and (derived-mode-p 'prog-mode 'text-mode) major-mode))))
              (with-current-buffer output
                (setq default-directory (buffer-local-value 'default-directory left))
                (when mode (funcall mode)))))
          (codediff-merge--check-output output sources)
          (setq session (codediff-buffers3 left output right))
          (codediff-merge--check-sources sources)
          (codediff-merge--check-output output sources)
          (with-current-buffer output
            (buffer-enable-undo)
            (let ((buffer-undo-list t))
              (insert (car plan)))
            (set-buffer-modified-p t)
            (dolist (block (cdr plan))
              (setf (codediff-merge--block-start block)
                    (copy-marker (codediff-merge--block-start block))
                    (codediff-merge--block-end block)
                    (copy-marker (codediff-merge--block-end block) t))))
          (setf (codediff--session-merge session) state)
          (select-window (nth 1 (codediff--session-windows session)))
          (goto-char (point-min))
          (if (cdr plan)
              (progn
                (goto-char (codediff-merge--anchor (cadr plan)))
                (message "%d unresolved conflict(s).  %s m o/t/b/a chooses a side"
                         (length (cdr plan)) (codediff--prefix-label)))
            (message "Clean merge.  Review the result before saving"))
          (setq done t)
          session)
      (unless done
        (when session
          (codediff--detach session)
          (set-window-configuration (codediff--session-config session)))
        (when (and (not result) (buffer-live-p output)
                   (not (buffer-modified-p output)))
          (kill-buffer output))))))

(defun codediff-merge-cancel ()
  "Cancel an interactive merge that is still being computed here."
  (interactive)
  (if-let* ((cancel (window-parameter nil 'codediff-merge-job)))
      (progn (funcall cancel) (message "Cancelled pending merge"))
    (user-error "No pending merge in this window")))

(defun codediff-merge--async (ours base theirs sources finish)
  "Compute one or two complete comparisons, then call FINISH with the results."
  (codediff--load)
  (when-let* ((old (window-parameter nil 'codediff-merge-job))) (funcall old))
  (let* ((options (codediff--options codediff-merge--options))
         (window (selected-window)) (buffer (window-buffer window))
         jobs timer
         (cancel (lambda ()
                   (when timer (cancel-timer timer))
                   (codediff--cancel-jobs jobs)
                   (when (window-live-p window)
                     (set-window-parameter window 'codediff-merge-job nil)))))
    (unwind-protect
        (progn
          (push (codediff-native-submit (or base ours) theirs options) jobs)
          (when base (push (codediff-native-submit base ours options) jobs))
          (set-window-parameter window 'codediff-merge-job cancel)
          (message "Computing merge.  Use M-x codediff-merge-cancel to stop")
          (setq timer
                (run-at-time
                 0.03 0.05
                 (lambda ()
                   (condition-case err
                       (progn
                         (codediff-merge--check-sources sources)
                         (unless (equal options (codediff--options codediff-merge--options))
                           (user-error "Diff options changed, cancelling merge"))
                         (unless (and (window-live-p window) (eq buffer (window-buffer window))
                                      (or (active-minibuffer-window) (eq window (selected-window))))
                           (user-error "Merge window changed, cancelling merge"))
                         (when (and (codediff--poll-jobs jobs)
                                    (not (active-minibuffer-window)))
                           (funcall cancel)
                           (funcall finish jobs)))
                     ((error quit)
                      (funcall cancel)
                      (message "Merge stopped.  %s" (error-message-string err))))))))
      (unless timer (funcall cancel)))))

(defun codediff-merge--start (ours base theirs result async)
  (let* ((left (get-buffer ours)) (right (get-buffer theirs))
         (ancestor (and base (get-buffer base)))
         (inputs (delq nil (list left ancestor right))))
    (unless (and left right (or (not base) ancestor))
      (user-error "A merge input does not exist"))
    (when (eq left right) (user-error "Choose distinct input buffers"))
    (when (codediff--current) (user-error "Use a free window for the merge"))
    (when (cl-some (lambda (b) (with-current-buffer b (buffer-narrowed-p))) inputs)
      (user-error "Widen the merge inputs first"))
    (let* ((sources (mapcar #'codediff--version inputs))
           (a (codediff--snapshot left))
           (b (and ancestor (codediff--snapshot ancestor)))
           (c (codediff--snapshot right))
           (finish (lambda (ready)
                     (codediff-merge--install left right sources result
                                                 (codediff-merge--plan a b c ready)))))
      (if async
          (codediff-merge--async a b c sources finish)
        (funcall finish nil)))))

;;;###autoload
(defun codediff-merge-buffers (ours base theirs &optional result)
  "Merge OURS and THEIRS from BASE into an empty RESULT buffer.
Supply nil for BASE, or use a prefix argument, for an ancestorless merge.
With nil RESULT create a new buffer.  Lisp callers get the session
synchronously.  Interactive calls schedule comparisons on workers."
  (interactive (codediff-merge--read nil))
  (codediff-merge--start ours base theirs result (called-interactively-p 'interactive)))

;;;###autoload
(defun codediff-merge-files (ours base theirs &optional result)
  "Merge files OURS and THEIRS using BASE or nil, optionally visiting RESULT.
Use a prefix argument for an ancestorless merge.  No file is written.
As with `codediff-merge-buffers', interactive comparison is asynchronous."
  (interactive (codediff-merge--read t))
  (codediff-merge--start (find-file-noselect ours)
                            (and base (find-file-noselect base))
                            (find-file-noselect theirs)
                            (and result (find-file-noselect result))
                            (called-interactively-p 'interactive)))

(defun codediff-merge--detach (session)
  (when-let* ((state (codediff--session-merge session)))
    (dolist (block (codediff-merge--state-blocks state))
      (set-marker (codediff-merge--block-start block) nil)
      (set-marker (codediff-merge--block-end block) nil)
      ;; Undo entries outlive the session.  Drop their extra strings.
      (setf (codediff-merge--block-choices block) nil
            (codediff-merge--block-expected block) nil))
    (setf (codediff--session-merge session) nil)))

(defun codediff-merge--current ()
  "Select the result window and return the associated merge state."
  (let* ((session (codediff--current))
         (state (and session (codediff--session-merge session)))
         (result (and state (codediff-merge--state-result state)))
         (window (and result
                      (cl-find-if (lambda (w) (and (window-live-p w)
                                                   (eq (window-buffer w) result)))
                                  (codediff--session-windows session)))))
    (unless (and window (codediff--valid session))
      (user-error "No visible merge result in this session"))
    (select-window window)
    (when (buffer-narrowed-p) (user-error "Widen the merge result first"))
    state))

(defun codediff-merge--pending (state)
  (seq-remove #'codediff-merge--block-decision (codediff-merge--state-blocks state)))

(defun codediff-merge--goto (backwards)
  (let* ((blocks (codediff-merge--pending (codediff-merge--current)))
         (ordered (if backwards (reverse blocks) blocks))
         (target (or (cl-find-if (lambda (block)
                                   (funcall (if backwards #'< #'>)
                                            (codediff-merge--anchor block) (point)))
                                 ordered)
                     (car ordered))))
    (unless target (user-error "No unresolved conflicts"))
    (goto-char (codediff-merge--anchor target))
    (message "%d unresolved conflict(s)" (length blocks))))

(defun codediff-merge-next-conflict ()
  "Visit the next unresolved conflict, wrapping at the end."
  (interactive)
  (codediff-merge--goto nil))

(defun codediff-merge-previous-conflict ()
  "Visit the previous unresolved conflict, wrapping at the start."
  (interactive)
  (codediff-merge--goto t))

(defun codediff-merge--record (block decision)
  "Set DECISION, recording a matching undo or redo entry for BLOCK."
  (when (marker-buffer (codediff-merge--block-start block))
    (unless (eq buffer-undo-list t)
      (push (list 'apply #'codediff-merge--record block
                  (codediff-merge--block-decision block))
            buffer-undo-list))
    (setf (codediff-merge--block-decision block) decision)
    (force-mode-line-update t)))

(defconst codediff-merge--markers
  (concat "^" (regexp-opt '("<<<<<<< ours" "||||||| base" "=======" ">>>>>>> theirs")) "$"))

(defun codediff-merge--choose (decision)
  (let* ((state (codediff-merge--current))
         (pending (codediff-merge--pending state))
         (block (or (cl-find (point) pending :key #'codediff-merge--block-start :test #'=)
                    (cl-find-if (lambda (b)
                                  (<= (codediff-merge--block-start b) (point)
                                      (codediff-merge--block-end b)))
                                pending))))
    (unless block (user-error "Move to an unresolved conflict first"))
    (codediff-merge--check-sources (codediff-merge--state-sources state))
    (let* ((start (codediff-merge--block-start block))
           (end (codediff-merge--block-end block))
           (actual (buffer-substring-no-properties start end))
           (choice (assq decision (codediff-merge--block-choices block))))
      (if (eq decision 'manual)
          (when (string-match-p codediff-merge--markers actual)
            (user-error "Remove all conflict markers first"))
        (unless choice (user-error "No ancestor was supplied"))
        (unless (equal actual (codediff-merge--block-expected block))
          (user-error "Conflict edited manually.  Finish it and mark resolved, or undo")))
      (undo-boundary)
      (atomic-change-group
        (unless (eq decision 'manual)
          ;; Insert strictly inside the marker pair.  Neighboring
          ;; conflicts sharing a boundary must not absorb this text.
          (goto-char (1+ start))
          (insert (cdr choice))
          (delete-region (point) end)
          (delete-region start (1+ start)))
        (codediff-merge--record block decision))
      (undo-boundary)
      (message "Accepted %s.  %d unresolved conflict(s)" decision (1- (length pending))))))

(defun codediff-merge-accept-ours ()
  "Use our version at the current unresolved conflict."
  (interactive) (codediff-merge--choose 'ours))

(defun codediff-merge-accept-theirs ()
  "Use their version at the current unresolved conflict."
  (interactive) (codediff-merge--choose 'theirs))

(defun codediff-merge-accept-both ()
  "Use our lines followed by their lines."
  (interactive) (codediff-merge--choose 'both))

(defun codediff-merge-accept-base ()
  "Restore the common ancestor at the current conflict."
  (interactive) (codediff-merge--choose 'base))

(defun codediff-merge-mark-resolved ()
  "Record the manually edited conflict as resolved."
  (interactive) (codediff-merge--choose 'manual))

(defun codediff-merge-save (&optional file)
  "Save the resolved merge result, optionally to FILE."
  (interactive)
  (let* ((state (codediff-merge--current))
         (sources (codediff-merge--state-sources state)))
    (when (codediff-merge--pending state)
      (user-error "Resolve all conflicts before saving the merge result"))
    (codediff-merge--check-sources sources)
    (setq file (expand-file-name (or file buffer-file-name (read-file-name "Save result: "))))
    (when (codediff-merge--source-file-p file sources)
      (user-error "Choose a file distinct from the merge inputs"))
    (if (equal file buffer-file-name)
        (save-buffer)
      (write-file file t))))

(defvar codediff-merge-map (make-sparse-keymap)
  "Commands for a three-way merge result.")

(defvar codediff-merge-repeat-map (make-sparse-keymap)
  "Repeat keymap for `repeat-mode' in merge results.")

(pcase-dolist (`(,key ,cmd ,repeat)
               '(("n" codediff-merge-next-conflict t)
                 ("p" codediff-merge-previous-conflict t)
                 ("o" codediff-merge-accept-ours t)
                 ("t" codediff-merge-accept-theirs t)
                 ("b" codediff-merge-accept-both t)
                 ("a" codediff-merge-accept-base t)
                 ("r" codediff-merge-mark-resolved t)
                 ("s" codediff-merge-save nil)))
  (define-key codediff-merge-map (kbd key) cmd)
  (when repeat
    (define-key codediff-merge-repeat-map (kbd key) cmd)
    (put cmd 'repeat-map 'codediff-merge-repeat-map)))

(define-key codediff-command-map (kbd "m") codediff-merge-map)

(provide 'codediff-merge)
;;; codediff-merge.el ends here
