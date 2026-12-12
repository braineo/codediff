;;; demo.el --- Comparison with editable sample buffers -*- lexical-binding: t; -*-

(require 'codediff)
(let ((original (generate-new-buffer "Invoice · original"))
      (modified (generate-new-buffer "Invoice · modified")))
  (dolist (doc (list original modified))
    (with-current-buffer doc
      (emacs-lisp-mode)
      (insert ";;; Invoice totals\n\n"
              "(defun invoice-total (items)\n"
              "  \"Return the total in cents.\"\n"
              "  (let ((total 0))\n"
              "    (dolist (item items)\n"
              (if (eq doc original)
                  "      (setq total (+ total (car item))))\n"
                "      (let ((price (car item))\n            (units (cdr item)))\n        (setq total (+ total (* price units)))))\n")
              "    total))\n\n"
              "(defun invoice-label (items)\n"
              "  (let ((cents (invoice-total items)))\n"
              (if (eq doc original)
                  "    (format \"Total  $%d\" (/ cents 100))))\n"
                "    (format \"Total  $%.2f\" (/ cents 100.0))))\n")
              "\n(provide 'invoice)\n")
      (goto-char 1)
      (set-buffer-modified-p nil)
      (setq buffer-undo-list nil)))
  (codediff-buffers original modified))
