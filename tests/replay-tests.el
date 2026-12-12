;;; replay-tests.el --- Replay comparison commands from one snapshot -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'codediff)

(defvar codediff-replay-trials 80
  "Random triples.  Set to 10000 for 20000 pair and triple runs.")

(defun codediff-replay--fill (text)
  ;; Deliberately give every snapshot a nontrivial origin.  The guards
  ;; must survive copying even if a group borrows the newline at EOF.
  (widen)
  (erase-buffer)
  (insert "prefix:" text ":suffix")
  (narrow-to-region 8 (- (point-max) 7)))

(defun codediff-replay--check (texts)
  "Copy every group in each direction, using the original TEXTS throughout."
  (codediff--load)
  (let* ((n (length texts))
         (opts (codediff--options nil t))
         (results (cl-loop for (a b) on texts while b collect
                           (codediff--decode (codediff-native-compute a b opts))))
         (hs (codediff--group results))
         (bufs (mapcar (lambda (_) (generate-new-buffer " *codediff-replay*")) texts))
         (s (make-codediff--session
             :buffers bufs :layout (if (= n 3) 'three 'side)
             :hunks hs :results results
             :indices (vconcat (plist-get (car results) :index)
                               (and (= n 3) (list (aref (plist-get (cadr results) :index) 1)))))))
    (unwind-protect
        (ert-info ((format "input %S" texts))
          (should-not (seq-some (lambda (r) (plist-get r :hit_timeout)) results))
          (cl-mapc (lambda (buf text)
                     (with-current-buffer buf (codediff-replay--fill text))) bufs texts)
          (setf (codediff--session-versions s) (codediff--versions s))
          ;; Every navigation anchor must resolve to its own group, even
          ;; for pure insertions past the final unterminated line.
          (save-window-excursion
            (dotimes (k n)
              (switch-to-buffer (nth k bufs))
              (cl-loop for h across hs for index from 0 do
                (setf (codediff--session-focus s) index)
                (goto-char (codediff--pos s k (aref (codediff--hunk-starts h) k)))
                (should (eq h (codediff--at-point s))))))
          ;; Do not mutate a source snapshot.  Apply to fresh destinations
          ;; in reverse document order, so earlier positions remain valid.
          (dotimes (to n)
            (dotimes (from n)
              (unless (= from to)
                (ert-info ((format "copy pane %d to %d" from to))
                  (with-temp-buffer
                    (codediff-replay--fill (nth to texts))
                    (let ((limit (point-max)))
                      (seq-doseq (h (reverse hs))
                        (let ((range (codediff--range s h to)))
                          (should (<= (point-min) (car range) (cdr range) limit))
                          (should (equal (codediff--text s h to)
                                         (buffer-substring-no-properties (car range) (cdr range))))
                          (codediff--apply (car range) (cdr range) (codediff--text s h from))
                          (setq limit (car range)))))
                    (widen)
                    (should (equal (buffer-string) (concat "prefix:" (nth from texts) ":suffix")))))))))
      (mapc #'kill-buffer bufs))
    hs))

(ert-deftest codediff-replay-boundaries ()
  (let ((codediff-ignore-trim-whitespace nil)
        (texts '("" "\n" "\n\n" "x" "x\n" "x\n\n" "\nx" "x\ny" "x\ny\n"
                 " x\n" "x \n" "\t" "😺\né\n漢字" "x\n\ny\n\n")))
    (dolist (a texts)
      (dolist (b texts)
        (codediff-replay--check (list a b))))))

(ert-deftest codediff-replay-eof-regressions ()
  (let ((codediff-ignore-trim-whitespace nil))
    ;; Two deletions share one physical EOF position.  Focus selects
    ;; which one to copy even though the cursor cannot move between them.
    (should (= 2 (length (codediff-replay--check '("a\nx\n\ny" "a\n")))))
    ;; Upstream can report two inner deletions with an unequal trailing
    ;; line count.  The display group must still be safe to splice.
    (codediff-replay--check '("a\n \n" "a\n"))
    (codediff-replay--check '("" "a\n \n" "a\n"))
    (codediff-replay--check '("b" "a\n \n" "a\n"))))

(ert-deftest codediff-replay-pivot ()
  (let ((codediff-ignore-trim-whitespace nil))
    (dolist (texts '(("" "" "\n") ("\n" "" "x") ("\n" "x" "\n\n")
                     ("x\n" "x" "x\ny\n") ("x\ny\n" "x\n" "x")
                     ("a\nX\nb" "a\nb" "a\nY\nb")
                     ("a\nb" "a\nX\nb" "a\nX\nY\nb")))
      (codediff-replay--check texts))
    ;; A's first replacement overlaps C's deletion in B.  A second
    ;; insertion on C starts after an unchanged anchor on every pane.
    (let ((hs (codediff-replay--check
               '("top\nA\nmiddle\nz\nend" "top\n1\n2\nmiddle\nz\nend"
                 "top\n1\nz\nnew\nend"))))
      (should (= 2 (length hs)))
      (should (equal [1 1 1] (codediff--hunk-starts (aref hs 0))))
      (should (equal [3 4 2] (codediff--hunk-ends (aref hs 0))))
      (should (equal [4 5 3] (codediff--hunk-starts (aref hs 1))))
      (should (equal [4 5 4] (codediff--hunk-ends (aref hs 1)))))))

(ert-deftest codediff-replay-seeded ()
  ;; Reproducible on any Emacs build without disturbing global random state.
  (let ((seed 42)
        (lines ["" " " "\t" "a" "a " "a" "b" "⛄" "😸" "中文" "abCd" "é"])
        (codediff-ignore-trim-whitespace nil))
    (cl-labels ((draw (n)
                  (setq seed (logand #xffffffff (+ (* 1664525 seed) 1013904223)))
                  (% (ash seed -8) n))
                (doc () (mapconcat #'identity
                                   (cl-loop repeat (1+ (draw 9)) collect
                                            (aref lines (draw (length lines)))) "\n")))
      (dotimes (_ codediff-replay-trials)
        (let ((a (doc)) (b (doc)) (c (doc)))
          (codediff-replay--check (list a b))
          (codediff-replay--check (list a b c)))))))

;;; replay-tests.el ends here
