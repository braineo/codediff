;;; comment-tests.el --- Tests for mode-line, prefix, repeat-mode and comments -*- lexical-binding: t; -*-

(require 'ert)
(require 'json)
(require 'codediff)

(defun codediff-ctest--doc (text)
  (let ((buf (generate-new-buffer "vsd ctest")))
    (with-current-buffer buf
      (insert text)
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (buffer-enable-undo))
    buf))

(defun codediff-ctest--wait (s)
  (let ((until (+ (float-time) 8)))
    (while (and (< (float-time) until)
                (not (codediff--session-viewports s))
                (not (codediff--session-error s)))
      (codediff--tick)
      (sleep-for .002))
    (should-not (codediff--session-error s))
    (should (codediff--session-viewports s))
    s))

(defun codediff-ctest--run-git (dir &rest args)
  (let ((default-directory dir))
    (with-temp-buffer
      (let ((rc (apply #'process-file "git" nil t nil args)))
        (unless (zerop rc)
          (error "git %S failed: %s" args (buffer-string)))
        (string-trim-right (buffer-string) "\r?\n")))))

(ert-deftest codediff-mode-line-process-and-no-header-line ()
  "Status lives in `mode-line-process' with hunk progress; header-line is untouched."
  (save-window-excursion
    (let* ((a (codediff-ctest--doc "1\na\n3\n4\nb\n6\n7\nc\n9\n"))
           (b (codediff-ctest--doc "1\nA\n3\n4\nB\n6\n7\nC\n9\n"))
           (codediff-idle-delay 0)
           (codediff-timeout 0)
           (codediff-comment-file (expand-file-name "nonexistent-review.json"
                                                    temporary-file-directory)))
      (unwind-protect
          (progn
            (with-current-buffer b
              (setq-local mode-line-process ":existing"))
            (let* ((w0 (selected-window))
                   (_ (set-window-parameter w0 'header-line-format "custom-header"))
                   (s (codediff-ctest--wait (codediff-buffers a b)))
                   (ws (codediff--session-windows s)))
              ;; Header-line is not overwritten by codediff.
              (should (equal (window-parameter (car ws) 'header-line-format) "custom-header"))
              (should-not (window-parameter (cadr ws) 'header-line-format))
              ;; Pre-existing mode-line-process is preserved alongside our item.
              (with-current-buffer b
                (should (consp mode-line-process))
                (should (member ":existing" mode-line-process))
                (should (memq codediff--mode-line-item mode-line-process)))
              ;; Point starts at line 1 (unchanged), so hunk status shows -/3.
              (select-window (cadr ws))
              (should (string-match-p "Mod -/3" (codediff--mode-line)))
              ;; Navigate through hunks: 1/3 -> 2/3 -> 3/3.
              (codediff-next)
              (should (string-match-p "Mod 1/3" (codediff--mode-line)))
              (with-selected-window (car ws)
                (should (string-match-p "Orig 1/3" (codediff--mode-line))))
              (codediff-next)
              (should (string-match-p "Mod 2/3" (codediff--mode-line)))
              (codediff-next)
              (should (string-match-p "Mod 3/3" (codediff--mode-line)))
              ;; Manual cursor movement into hunk 1 updates indicator to 1/3.
              (goto-char (point-min))
              (forward-line 1)
              (should (string-match-p "Mod 1/3" (codediff--mode-line)))
              ;; Fold indicator appears when folded.
              (codediff-toggle-fold)
              (should (string-match-p "Fold" (codediff--mode-line)))
              (codediff-toggle-fold)
              ;; Ordinary window showing the same buffer produces nil.
              (let ((ordinary (split-window-below)))
                (set-window-buffer ordinary b)
                (with-selected-window ordinary
                  (should-not (codediff--mode-line)))
                (delete-window ordinary))
              ;; Detaching restores original mode-line-process cleanly.
              (codediff-quit)
              (with-current-buffer b
                (should (equal mode-line-process ":existing")))
              (with-current-buffer a
                (should-not mode-line-process))))
        (dolist (s codediff--sessions) (codediff--detach s))
        (dolist (buf (list a b)) (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest codediff-custom-prefix-and-repeat-mode ()
  "Prefix can be changed dynamically and repeat-maps are registered."
  (save-window-excursion
    (let* ((a (codediff-ctest--doc "a\n"))
           (b (codediff-ctest--doc "b\n"))
           (orig-prefix codediff-command-prefix)
           (codediff-idle-delay 0)
           (codediff-timeout 0)
           (codediff-comment-file (expand-file-name "nonexistent-review.json"
                                                    temporary-file-directory)))
      (unwind-protect
          (let ((s (codediff-ctest--wait (codediff-buffers a b))))
            (should (eq (key-binding (kbd "C-c v n")) #'codediff-next))
            (should (eq (key-binding (kbd "C-c v |")) #'codediff-other-pair))
            (should (eq (key-binding (kbd "C-c v c")) #'codediff-comment-add))
            (should (eq (key-binding (kbd "C-c v x")) #'codediff-comment-toggle-resolve))
            (should (eq (key-binding (kbd "C-c v d")) #'codediff-comment-delete))
            (should-not (key-binding (kbd "C-c v J")))
            ;; Dynamically change prefix via customize setter.
            (customize-set-variable 'codediff-command-prefix "C-c r")
            (should-not (key-binding (kbd "C-c v n")))
            (should (eq (key-binding (kbd "C-c r n")) #'codediff-next))
            (should (equal (codediff--prefix-label) "C-c r"))
            ;; Disabling prefix removes binding cleanly.
            (customize-set-variable 'codediff-command-prefix nil)
            (should-not (key-binding (kbd "C-c r n")))
            ;; Plain setq is picked up on next attach.
            (codediff-quit)
            (setq codediff-command-prefix "C-c d")
            (setq s (codediff-ctest--wait (codediff-buffers a b)))
            (should (eq (key-binding (kbd "C-c d n")) #'codediff-next))
            ;; Check repeat-mode map wiring.
            (dolist (cmd '(codediff-next codediff-previous
                           codediff-copy-right codediff-copy-left
                           codediff-toggle-fold codediff-cycle-layout
                           codediff-comment-next codediff-comment-previous
                           codediff-comment-toggle-expand
                           codediff-comment-toggle-resolve))
              (should (eq (get cmd 'repeat-map) 'codediff-repeat-map)))
            (should-not (get 'codediff-quit 'repeat-map))
            (ignore s)
            (codediff-quit))
        (customize-set-variable 'codediff-command-prefix orig-prefix)
        (dolist (s codediff--sessions) (codediff--detach s))
        (dolist (buf (list a b)) (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest codediff-comment-crud-json-and-agent-merge ()
  "Comments persist in diff-review/1 JSON, preserve unknown keys, and reload external writes."
  (let* ((dir (make-temp-file "vsd-comment-" t))
         (file-a (expand-file-name "a.txt" dir))
         (file-b (expand-file-name "b.txt" dir))
         (json-file (expand-file-name "review.json" dir))
         (codediff-idle-delay 0)
         (codediff-timeout 0)
         (codediff-comment-file json-file)
         (codediff-comment-author "alice")
         buf-a buf-b)
    (unwind-protect
        (save-window-excursion
          (with-temp-file file-a (insert "line1\nline2\nline3\nline4\n"))
          (with-temp-file file-b (insert "line1\nLINE2\nline3\nLINE4\n"))
          (setq buf-a (find-file-noselect file-a)
                buf-b (find-file-noselect file-b))
          (let* ((s (codediff-ctest--wait (codediff-buffers buf-a buf-b)))
                 (win-b (cadr (codediff--session-windows s))))
            (select-window win-b)
            ;; Add a comment on lines 2..3 using active region.
            (goto-char (point-min))
            (forward-line 1)
            (let ((mark-active t)
                  (transient-mark-mode t))
              (set-mark (point))
              (forward-line 2)
              (let ((c (codediff-comment-add "Check edge case")))
                (should (equal (gethash "path" c) "b.txt"))
                (should (equal (gethash "lines" c) [2 3]))
                (should (equal (gethash "author" c) "alice"))
                (should (equal (gethash "body" c) "Check edge case"))))
            (should (file-exists-p json-file))
            ;; Minimal top-level array JSON: no wrapper metadata, empty replies, or timestamps.
            (let* ((raw-str (with-temp-buffer (insert-file-contents json-file) (buffer-string)))
                   (parsed (codediff-comment--read-file json-file))
                   (c0 (aref parsed 0)))
              (should (vectorp parsed))
              (should (string-prefix-p "[" (string-trim-left raw-str)))
              (should-not (gethash "at" c0))
              (should-not (gethash "replies" c0))
              (should-not (gethash "blob" c0))
              (should (string-match-p "\"lines\": \\[2, 3\\]" raw-str)))
            ;; Mode-line reflects 1 open comment.
            (should (string-match-p "[◆#]1" (codediff--mode-line)))
            ;; Overlays are window-scoped to win-b only, and card wraps comment directly.
            (let* ((os (codediff-comment--state-overlays (codediff--session-comments s)))
                   (card-ov (cl-find-if (lambda (o) (overlay-get o 'codediff-comment-card)) os))
                   (card (or (overlay-get card-ov 'before-string)
                             (overlay-get card-ov 'after-string))))
              (should (= 2 (length os)))
              (dolist (o os)
                (should (eq (overlay-get o 'window) win-b)))
              (should-not (string-match-p "reply" card))
              (should (string-match-p "  \\(╰─\\|\\+-\\) Check edge case\n\\'" card)))
            ;; Reply on line 2.
            (goto-char (point-min))
            (forward-line 1)
            (codediff-comment-reply "Will fix")
            (let* ((parsed (codediff-comment--read-file json-file))
                   (c0 (aref parsed 0))
                   (reps (gethash "replies" c0)))
              (should (= 1 (length reps)))
              (should (equal (gethash "body" (aref reps 0)) "Will fix")))
            ;; Simulate an external AI agent editing the JSON file (adding custom keys + a thread).
            (let ((raw (codediff-comment--read-file json-file))
                  (agent-comment (make-hash-table :test #'equal)))
              (puthash "severity" "high" (aref raw 0))
              (puthash "id" "ag0001" agent-comment)
              (puthash "path" "b.txt" agent-comment)
              (puthash "lines" [4 4] agent-comment)
              (puthash "author" "claude" agent-comment)
              (puthash "body" "Agent finding on line 4" agent-comment)
              (puthash "confidence" 0.92 agent-comment)
              (setq raw (vconcat raw (vector agent-comment)))
              (sleep-for 0.05)
              (codediff-comment--write-file json-file raw)
              ;; Ensure mtime is distinct even on coarse filesystems.
              (set-file-times json-file (time-add (current-time) 2)))
            ;; Refresh picks up the agent's comment and preserves unknown fields on next write.
            (codediff-refresh)
            (codediff-ctest--wait s)
            (should (= 2 (codediff-comment--open-count s buf-b)))
            ;; Navigate to second comment (line 4) and resolve it.
            (goto-char (point-min))
            (codediff-comment-next)
            (should (= 2 (line-number-at-pos)))
            (codediff-comment-next)
            (should (= 4 (line-number-at-pos)))
            (codediff-comment-toggle-resolve)
            (should (= 1 (codediff-comment--open-count s buf-b)))
            ;; Verify unknown per-comment keys ("severity", "confidence") survived Emacs's write!
            (let ((cs (codediff-comment--read-file json-file)))
              (should (equal (gethash "severity" (aref cs 0)) "high"))
              (should (eql (gethash "confidence" (aref cs 1)) 0.92))
              (should (eq t (gethash "resolved" (aref cs 1)))))
            ;; Reopen, fold/expand, and delete second comment.
            (codediff-comment-toggle-resolve)
            (should (= 2 (codediff-comment--open-count s buf-b)))
            (let* ((st (codediff--session-comments s))
                   (cs (codediff-comment--comments s))
                   (c0 (aref cs 0)) (c1 (aref cs 1)))
              (should (and (codediff-comment--expanded-p st c0)
                           (codediff-comment--expanded-p st c1)))
              (codediff-comment-toggle-expand t)
              (should-not (or (codediff-comment--expanded-p st c0)
                              (codediff-comment--expanded-p st c1)))
              (codediff-comment-toggle-expand)
              (should (and (not (codediff-comment--expanded-p st c0))
                           (codediff-comment--expanded-p st c1)))
              (codediff-comment-toggle-expand t)
              (should-not (or (codediff-comment--expanded-p st c0)
                              (codediff-comment--expanded-p st c1)))
              (codediff-comment-toggle-expand t)
              (should (and (codediff-comment--expanded-p st c0)
                           (codediff-comment--expanded-p st c1))))
            (codediff-comment-delete t)
            (should (= 1 (codediff-comment--open-count s buf-b)))
            ;; Layout cycling keeps comment overlays alive on the new window.
            (codediff-cycle-layout)
            (codediff-ctest--wait s)
            (should (= 2 (length (codediff-comment--state-overlays
                                  (codediff--session-comments s)))))
            ;; Quit deletes all comment overlays.
            (let ((os (copy-sequence (codediff-comment--state-overlays
                                      (codediff--session-comments s)))))
              (codediff-quit)
              (should-not (seq-some #'overlay-buffer os)))))
      (dolist (s codediff--sessions) (codediff--detach s))
      (dolist (buf (list buf-a buf-b)) (when (buffer-live-p buf) (kill-buffer buf)))
      (delete-directory dir t))))

(ert-deftest codediff-comment-git-discovery-and-drift-tracking ()
  "Git repos store review JSON under .git/review/<branch>.json and track line drift."
  (skip-unless (executable-find "git"))
  (let* ((repo (make-temp-file "vsd-git-" t))
         (file (expand-file-name "demo.txt" repo))
         (codediff-idle-delay 0)
         (codediff-timeout 0)
         (codediff-comment-file nil)
         (codediff-comment-author "reviewer")
         buf)
    (unwind-protect
        (save-window-excursion
          (codediff-ctest--run-git repo "init" "-b" "feat-review")
          (codediff-ctest--run-git repo "config" "user.name" "Test")
          (codediff-ctest--run-git repo "config" "user.email" "test@example.com")
          (with-temp-file file
            (insert "l1\nl2\nl3\nl4\ntarget1\ntarget2\nl7\n"))
          (codediff-ctest--run-git repo "add" "demo.txt")
          (codediff-ctest--run-git repo "commit" "-m" "init")
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (let ((s (codediff-ctest--wait (codediff-current-file))))
              (let ((expected (expand-file-name ".git/review/feat-review.json" repo)))
                (should (equal (file-truename (codediff-comment--state-file
                                               (codediff--session-comments s)))
                               (file-truename expected))))
              ;; Comment on lines 5..6 (target1..target2); no Git blob field is written.
              (goto-char (point-min))
              (forward-line 4)
              (let ((mark-active t)
                    (transient-mark-mode t))
                (set-mark (point))
                (forward-line 2)
                (codediff-comment-add "Watch target lines"))
              (should-not (gethash "blob" (aref (codediff-comment--comments s) 0)))
              ;; Insert 2 lines at the top: overlay tracks lines 5..6 -> 7..8 in memory.
              (goto-char (point-min))
              (insert "new0\nnew1\n")
              (codediff-ctest--wait s)
              (let* ((c (aref (codediff-comment--comments s) 0))
                     (loc (codediff-comment--locate s buf c))
                     (disk (codediff-comment--read-file
                            (codediff-comment--state-file (codediff--session-comments s)))))
                (should (equal loc '(7 8)))
                ;; Disk JSON is untouched until buffer is saved.
                (should (equal (gethash "lines" (aref disk 0)) [5 6])))
              ;; In-line edit without changing line count keeps existing comment overlays.
              (let ((before (copy-sequence
                             (codediff-comment--state-overlays (codediff--session-comments s)))))
                (goto-char (point-min))
                (forward-line 6)
                (delete-region (point) (line-end-position))
                (insert "target1-changed")
                (codediff-ctest--wait s)
                (should (equal before
                               (codediff-comment--state-overlays (codediff--session-comments s)))))
              ;; Before reverting with unsaved drifted lines, warn the user.
              (let (warned)
                (cl-letf (((symbol-function 'message)
                           (lambda (fmt &rest args)
                             (setq warned (apply #'format fmt args)))))
                  (codediff-comment--before-revert))
                (should (and warned (string-match-p "unsaved drifted" warned))))
              ;; Saving the buffer persists [7, 8] to JSON and clears drifted warning.
              (save-buffer)
              (let ((disk (codediff-comment--read-file
                           (codediff-comment--state-file (codediff--session-comments s)))))
                (should (equal (gethash "lines" (aref disk 0)) [7 8]))
                (should-not (codediff-comment--drifted s buf)))
              (codediff-quit))))
      (dolist (s codediff--sessions) (codediff--detach s))
      (when (buffer-live-p buf)
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-directory repo t))))

(provide 'comment-tests)
;;; comment-tests.el ends here
