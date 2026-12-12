;;; module.el --- Exercise the real asynchronous module protocol -*- lexical-binding: t; -*-

;; Run only via compare.mjs --module in an isolated batch Emacs.
(require 'json)
(module-load
 (expand-file-name
  (concat "../../native/target/release/"
          (unless (eq system-type 'windows-nt) "lib")
          "codediff_native" module-file-suffix)
  (file-name-directory load-file-name)))

(let ((coding-system-for-read 'utf-8-unix)
      (coding-system-for-write 'utf-8-unix)
      (gc-cons-threshold (* 16 1024 1024))
      input)
  (while (setq input (condition-case nil (read-string "") (end-of-file nil)))
    (let* ((request (json-parse-string input))
           (a (gethash "a" request))
           (b (gethash "b" request)))
      (remhash "a" request)
      (remhash "b" request)
      (let ((id (codediff-native-submit a b (json-serialize request)))
            result)
        (while (not (setq result (codediff-native-poll id)))
          (sleep-for 0.0001))
        (princ result)
        (terpri)))))

;;; module.el ends here
