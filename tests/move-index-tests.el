;;; move-index-tests.el --- Range lookup for moved text -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'codediff-view)

(defun codediff-move-test--pair (&rest ranges)
  (list :moves (vconcat (mapcar (lambda (r) (list :lines r)) ranges))))

(defun codediff-move-test--paint (results k lo hi)
  "Render one band and report its clipped line intervals and labels."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (make-string 80 ?\n))
      (let* ((index (list :lines (vconcat (number-sequence 0 80))))
             (s (make-codediff--session
                 :versions (make-list 3 (list (current-buffer) 1 1 81))
                 :indices (make-vector 3 index) :results results)))
        (codediff--moves s (selected-window) k lo hi)
        (mapcar
         (lambda (o)
           (should (eq (selected-window) (overlay-get o 'window)))
           (should (eq 'codediff-moved (overlay-get o 'face)))
           (list (1- (overlay-start o)) (1- (overlay-end o)) (overlay-get o 'help-echo)))
         (reverse (codediff--session-overlays s)))))))

(ert-deftest codediff-move-index-reordered-unequal-lengths ()
  (let* ((pair (codediff-move-test--pair [16 20 2 11] [0 4 55 61] [7 15 17 20]))
         (results (list pair)))
    (should (equal (codediff-move-test--paint results 0 10 19)
                   '((10 15 "Move  8 → 18") (16 19 "Move  17 → 3"))))
    (should (equal (codediff-move-test--paint results 1 9 18)
                   '((9 11 "Move  17 → 3") (17 18 "Move  8 → 18"))))
    (should-not (codediff-move-test--paint results 1 20 55))
    (should-not (codediff-move-test--paint results 1 10 10))
    (should (equal [16 20 2 11] (plist-get (aref (plist-get pair :moves) 0) :lines)))))

(ert-deftest codediff-move-index-middle-pane-both-pairs ()
  (let ((results (list (codediff-move-test--pair [1 4 26 30])
                       (codediff-move-test--pair [30 34 45 48]))))
    (should (equal (codediff-move-test--paint results 1 28 32)
                   '((28 30 "Move  2 → 27") (30 32 "Move  31 → 46"))))
    (should-not (codediff-move-test--paint results 0 28 32))
    (should-not (codediff-move-test--paint results 2 28 32))
    (should (equal (codediff-move-test--paint results 2 42 47)
                   '((45 47 "Move  31 → 46"))))))

(ert-deftest codediff-move-index-nested-ranges-and-replacement ()
  (let ((results (list (codediff-move-test--pair [4 50 2 7] [8 11 32 35]))))
    (should (equal (codediff-move-test--paint results 0 38 46)
                   '((38 46 "Move  5 → 3"))))
    (let ((first (codediff--move-index results 0)))
      (should (eq first (codediff--move-index results 0)))
      (should-not (eq first (codediff--move-index results 2)))
      (setcar results (codediff-move-test--pair [7 13 25 35]))
      (should-not (eq first (codediff--move-index results 0)))
      (should-not (codediff-move-test--paint results 0 38 46)))
    (setcar results (codediff-move-test--pair))
    (should-not (codediff-move-test--paint results 0 0 80))))

;;; move-index-tests.el ends here
