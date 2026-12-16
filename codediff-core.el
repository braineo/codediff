;;; codediff-core.el --- Editable VS Code comparisons for Emacs -*- lexical-binding: t; -*-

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

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)

(defgroup codediff nil "Editable, aligned comparisons." :group 'tools)
(defcustom codediff-ignore-trim-whitespace nil
  "Hide changes annotated as trim whitespace."
  :type 'boolean)
(defcustom codediff-compute-moves nil "Detect and mark moved blocks." :type 'boolean)
(defcustom codediff-timeout 5000
  "Diff time budget in milliseconds.  Zero requests an unlimited run."
  :type 'natnum)
(defcustom codediff-idle-delay 0.25
  "Quiet period in seconds after the most recent text change before recomputing."
  :type 'number)
(defcustom codediff-context 3 "Lines retained when folding equal runs." :type 'natnum)
(defcustom codediff-module nil
  "Absolute path to the module, or nil to use the local Cargo release build."
  :type '(choice (const nil) file))
(defconst codediff--inline-limit 200
  "Maximum number of ghost lines per deleted block.")
(defvar codediff-command-map (make-sparse-keymap))
(defvar codediff--keys-map (make-sparse-keymap))
(defvar codediff--bound-prefix 'unset)

(defun codediff--prefix-key (value)
  "Normalize prefix VALUE to a key sequence vector, or nil."
  (cond ((null value) nil)
        ((stringp value) (if (string-empty-p value) nil (kbd value)))
        (t value)))

(defun codediff--apply-prefix (value)
  "Bind `codediff--keys-map' in place to prefix VALUE."
  (setcdr codediff--keys-map nil)
  (when-let* ((key (codediff--prefix-key value)))
    (define-key codediff--keys-map key
                '(menu-item "" nil :filter
                            (lambda (_) (and (codediff--current) codediff-command-map)))))
  (setq codediff--bound-prefix value))

(defun codediff--set-prefix (symbol value)
  "Setter for `codediff-command-prefix'."
  (set-default symbol value)
  (codediff--apply-prefix value))

(defcustom codediff-command-prefix "C-c v"
  "Key prefix for comparison commands in attached windows, or nil for none.
Accepts a `kbd' string such as \"C-c r\" or a key sequence vector."
  :type '(choice (string :tag "Key prefix (kbd)")
                 (key-sequence :tag "Key sequence")
                 (const :tag "None" nil))
  :set #'codediff--set-prefix)

(defun codediff--sync-prefix ()
  "Ensure `codediff--keys-map' matches `codediff-command-prefix'."
  (unless (equal codediff--bound-prefix codediff-command-prefix)
    (codediff--apply-prefix codediff-command-prefix)))

(defun codediff--prefix-label ()
  "Return a human-readable label for the configured command prefix."
  (if-let* ((key (codediff--prefix-key codediff-command-prefix)))
      (key-description key)
    "M-x codediff-"))

(defconst codediff--directory
  (file-name-directory (or load-file-name buffer-file-name (locate-library "codediff-core"))))
(declare-function codediff-native-submit "codediff-native" (a b options))
(declare-function codediff-native-poll "codediff-native" (id))
(declare-function codediff-native-cancel "codediff-native" (id))
(declare-function codediff-native-compute "codediff-native" (a b options))
(autoload 'codediff-ediff-mode "codediff-ediff" nil t)

(defconst codediff-module-version "0.1.4"
  "Release whose prebuilt module this Lisp talks to.")

(defcustom codediff-module-url
  "https://github.com/braineo/codediff/releases/download"
  "Where the releases of prebuilt modules are."
  :type 'string)

(defun codediff--module-asset ()
  "Return the name of the prebuilt module for this system, as released."
  (let ((arch (pcase (car (split-string system-configuration "-"))
                ("amd64" "x86_64") ("arm64" "aarch64") (arch arch)))
        (os (pcase system-type
              ('darwin "macos")
              ('windows-nt "windows")
              ;; musl cannot load glibc modules.
              ('gnu/linux (if (string-match-p "-musl" system-configuration)
                              "linux-musl"
                            "linux")))))
    (unless (and os (member arch '("x86_64" "aarch64")))
      (user-error "No prebuilt codediff module for %s; build with make in %s"
                  system-configuration codediff--directory))
    (format "codediff-module-%s-%s%s" arch os module-file-suffix)))

(defun codediff--module-name ()
  "Return the file name of the module, as built."
  (concat (unless (eq system-type 'windows-nt) "lib")
          "codediff_native" module-file-suffix))

;;;###autoload
(defun codediff-download-module ()
  "Download the prebuilt module of `codediff-module-version' into the package.
It is checked against the checksum published with it.  Return its file."
  (interactive)
  (require 'url)
  (let* ((asset (codediff--module-asset))
         (url (format "%s/v%s/%s" codediff-module-url codediff-module-version asset))
         (file (expand-file-name (codediff--module-name) codediff--directory))
         (temp (make-temp-file "codediff-module")))
    (unwind-protect
        (progn
          (message "Downloading %s..." url)
          (url-copy-file (concat url ".sha256") temp t)
          (let ((sum (car (split-string (with-temp-buffer
                                          (insert-file-contents temp)
                                          (buffer-string))))))
            (url-copy-file url temp t)
            (unless (equal sum (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally temp)
                                 (secure-hash 'sha256 (current-buffer))))
              (error "The module downloaded does not match its checksum"))
            (rename-file temp file t)
            (message "Installed %s%s" file
                     (if (featurep 'codediff-native) "; restart Emacs to use it" ""))))
      (when (file-exists-p temp) (delete-file temp)))
    file))

(defun codediff--load ()
  (unless (featurep 'codediff-native)
    (unless (and (fboundp 'module-load) module-file-suffix)
      (user-error "This build of Emacs lacks dynamic module support"))
    (let* ((lib (codediff--module-name))
           (file (or codediff-module
                     (seq-find #'file-readable-p
                               (list (expand-file-name lib codediff--directory)
                                     (expand-file-name (concat "native/target/release/" lib)
                                                       codediff--directory))))))
      (unless (and file (file-readable-p file))
        (setq file
              (if (and (not noninteractive)
                       (yes-or-no-p "Download codediff's prebuilt native module? "))
                  (codediff-download-module)
                (user-error "Run M-x codediff-download-module, or make in %s"
                            codediff--directory))))
      (module-load file))))

(defun codediff--options (&optional options ui)
  (cl-flet ((opt (name default)
              (if (plist-member options name) (plist-get options name) default)))
    (json-serialize
     (list :ignore_trim (or (opt :ignore_trim codediff-ignore-trim-whitespace) :false)
           :moves (or (opt :moves codediff-compute-moves) :false)
           :timeout (opt :timeout codediff-timeout)
           :ui (or ui :false)))))

(defun codediff--decode (json)
  (let ((result (json-parse-string json :object-type 'plist :false-object nil)))
    (when-let* ((error (plist-get result :error))) (error "%s" error))
    result))

(defun codediff--native (fn a b options)
  "Call FN with texts A and B and OPTIONS, the way a module takes them.
Emacs gives a module only Unicode text, so a character outside it (a raw
byte of a file not valid in its encoding) is one U+FFFD, which keeps the
offsets, when there is one."
  (condition-case nil
      (funcall fn a b options)
    (rust-module-non-unicode-string
     (cl-flet ((unicode (s) (replace-regexp-in-string
                             "[\x110000-\x3fff7f\x3fff80-\x3fffff]" "\ufffd" s t t)))
       (funcall fn (unicode a) (unicode b) options)))))

(defun codediff-compute (original modified &optional options)
  "Synchronously compare LF strings ORIGINAL and MODIFIED.
OPTIONS is a plist with :ignore_trim, :moves and :timeout (milliseconds).
Return :changes, :moves and :hit_timeout.  Each change has a :lines vector
[A0 A1 B0 B1] and an :inner vector of such vectors.  Line numbers and UTF-16
offsets are zero based and end exclusive.  Interactive views use workers
instead."
  (codediff--load)
  (codediff--decode
   (codediff--native #'codediff-native-compute original modified
                     (codediff--options options))))

(cl-defstruct codediff--session
  windows buffers owner layout comments config previous snapshot
  (pair 0) active versions options deadline tickets results
  indices hunks overlays folds folded viewports last error timeout
  pending-top tiles gaps gap-span
  (focus -1) (undo-log nil))

(cl-defstruct codediff--hunk starts ends row height items)

(defvar codediff--sessions nil)
(defvar codediff--timer nil)
(defvar codediff--busy nil)

(defun codediff--current ()
  "Return the view belonging to this window, if any."
  (window-parameter nil 'codediff-session))

(defun codediff--get ()
  (or (codediff--current) (user-error "Select a comparison window")))

(define-minor-mode codediff--keys
  "Enable comparison keys in attached windows only."
  :init-value nil :lighter nil :keymap codediff--keys-map)

(defun codediff--active (s)
  (let ((buffers (codediff--session-buffers s)))
    (cond ((or (eq 'three (codediff--session-layout s)) (null (cddr buffers))) buffers)
          ((= 1 (codediff--session-pair s)) (cdr buffers))
          (t (list (car buffers) (cadr buffers))))))

(defun codediff--visible (s)
  (let ((active (codediff--active s)))
    (if (eq 'inline (codediff--session-layout s)) (cdr active) active)))

(defun codediff--versions (s)
  (mapcar (lambda (b)
            (with-current-buffer b
              (list b (buffer-chars-modified-tick) (point-min) (point-max))))
          (codediff--active s)))

(defun codediff--valid (s)
  (and (codediff--session-active s)
       (cl-every #'buffer-live-p (codediff--session-buffers s))
       (or (not (codediff--session-owner s)) (buffer-live-p (codediff--session-owner s)))
       (let ((windows (codediff--session-windows s))
             (buffers (codediff--visible s)))
         (and (= (length windows) (length buffers))
              (cl-loop for w in windows for b in buffers
                       always (and (window-live-p w) (eq b (window-buffer w))
                                   (eq s (window-parameter w 'codediff-session))))))))

(defvar-local codediff--option-cache nil)

(defun codediff--view-options (s)
  ;; Use the modified or pivot document's directory-local options even
  ;; when a timer fires in an unrelated buffer or a minibuffer.
  (with-current-buffer (cadr (codediff--active s))
    ;; Check the actual dynamic and buffer-local values on every visit.
    ;; Serialize only when one of the three native options has changed.
    (let ((cache codediff--option-cache))
      (unless (and cache
                   (eq (aref cache 0) codediff-ignore-trim-whitespace)
                   (eq (aref cache 1) codediff-compute-moves)
                   (eql (aref cache 2) codediff-timeout))
        (setq codediff--option-cache
              (vector codediff-ignore-trim-whitespace
                      codediff-compute-moves codediff-timeout
                      (codediff--options nil t))))
      (aref codediff--option-cache 3))))

(defun codediff--snapshot-current-p (s)
  "Check a live session without allocating another list of snapshots."
  (let ((active (codediff--active s)) (versions (codediff--session-versions s)))
    (and (= (length versions) (length active))
         (cl-loop for b in active for version in versions
                  always (and (eq (car version) b)
                              (with-current-buffer b
                                (and (= (nth 1 version) (buffer-chars-modified-tick))
                                     (= (nth 2 version) (point-min))
                                     (= (nth 3 version) (point-max))))))
         (equal (codediff--view-options s) (codediff--session-options s)))))

(defun codediff--fresh (s)
  (and (codediff--valid s) (codediff--snapshot-current-p s)))

(defun codediff--ready ()
  (let ((s (codediff--get)))
    (when-let* ((err (codediff--session-error s))) (user-error "%s" err))
    (unless (and (codediff--session-hunks s) (codediff--fresh s))
      (user-error "Diff is updating"))
    s))

(defun codediff--clear (s)
  (mapc #'delete-overlay (codediff--session-overlays s))
  (mapc #'delete-overlay (codediff--session-folds s))
  (setf (codediff--session-overlays s) nil (codediff--session-folds s) nil
        (codediff--session-viewports s) nil (codediff--session-pending-top s) nil
        (codediff--session-tiles s) nil (codediff--session-gaps s) nil
        (codediff--session-gap-span s) nil))

(defun codediff--cancel (s)
  (dolist (job (codediff--session-tickets s))
    (when (integerp job) (codediff-native-cancel job)))
  (setf (codediff--session-tickets s) nil))

(defun codediff--invalidate (s &optional immediate)
  (let ((had-hunks (codediff--session-hunks s)))
    (codediff--cancel s)
    (codediff--clear s)
    (setf (codediff--session-deadline s) (+ (float-time) (if immediate 0 codediff-idle-delay))
          (codediff--session-versions s) nil (codediff--session-hunks s) nil
          (codediff--session-results s) nil (codediff--session-indices s) nil
          (codediff--session-timeout s) nil (codediff--session-error s) nil
          (codediff--session-focus s) -1 (codediff--session-last s) nil)
    (when had-hunks (force-mode-line-update t))))

(defun codediff--changed (&rest _)
  (dolist (s codediff--sessions)
    (when (memq (current-buffer) (codediff--active s)) (codediff--invalidate s))))

(defun codediff--snapshot (b)
  (with-current-buffer b
    (when (and (not enable-multibyte-characters)
               (save-excursion (goto-char (point-min)) (re-search-forward "[^[:ascii:]]" nil t)))
      (user-error "Decode binary buffer %s before comparing" (buffer-name)))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun codediff--start (s)
  (setf (codediff--session-versions s) (codediff--versions s)
        (codediff--session-deadline s) nil
        (codediff--session-options s) (codediff--view-options s))
  (let ((texts (mapcar #'codediff--snapshot (codediff--active s))))
    (cl-loop for (a b) on texts while b do
             (push (codediff--native #'codediff-native-submit a b
                                     (codediff--session-options s))
                   (codediff--session-tickets s)))
    (setf (codediff--session-tickets s) (nreverse (codediff--session-tickets s)))))

(defun codediff--balanced (changes len-a len-b)
  "Derive replayable line intervals, preserving the original CHANGES.
VS Code may group a final empty line into only one side of an edit.
In that case include the unmatched rows before the next anchor.  The
protocol and inner coordinates stay unchanged."
  (let ((n (length changes))
        (out (copy-sequence changes)))
    (dotimes (i n)
      (let* ((item (aref changes i)) (r (plist-get item :lines))
             (next (and (< (1+ i) n) (plist-get (aref changes (1+ i)) :lines)))
             (a (if next (aref next 0) len-a))
             (b (if next (aref next 2) len-b))
             (gap (min (- a (aref r 1)) (- b (aref r 3))))
             (a0 (if (zerop i) (min (aref r 0) (aref r 2)) (aref r 0)))
             (b0 (if (zerop i) a0 (aref r 2)))
             (a1 (- a gap))
             (b1 (- b gap)))
        (when (< gap 0) (error "Overlapping diff blocks"))
        (unless (and (= (aref r 0) a0) (= (aref r 1) a1)
                     (= (aref r 2) b0) (= (aref r 3) b1))
          (aset out i (plist-put (copy-sequence item) :lines (vector a0 a1 b0 b1))))))
    out))

;; A change is an event on the middle document B.  Grow a group while
;; intervals touch in B.  Propagate each satellite's signed length delta.
;; Unchanged runs take no space in this table.
(defun codediff--group (results)
  (let ((events nil) (n (1+ (length results)))
        (row 0) (base 0) groups)
    (cl-loop for result in results for pair from 0 do
             (seq-doseq (c (apply #'codediff--balanced (plist-get result :changes)
                                  (mapcar (lambda (doc) (1- (length (plist-get doc :lines))))
                                          (plist-get result :index))))
               (let ((r (plist-get c :lines)))
                 (push (list (aref r (if (zerop pair) 2 0))
                             (aref r (if (zerop pair) 3 1)) pair c) events))))
    (setq events (sort events (lambda (x y) (< (car x) (car y)))))
    (let ((cursor (make-vector n 0)))
      (while events
        (let* ((start (caar events)) (end start) (skip (- start base))
               (delta (make-vector n 0)) (starts (make-vector n 0))
               (ends (make-vector n 0)) (height 0) items)
          (while (and events (<= (caar events) end))
            (pcase-let* ((`(,lo ,hi ,side ,c) (pop events))
                         (r (plist-get c :lines))
                         (k (* side 2)))
              (setq end (max hi end))
              (cl-incf (aref delta k) (- (aref r (1+ k)) (aref r k) (- hi lo)))
              (push (cons side c) items)))
          (dotimes (k n)
            (let ((size (+ (- end start) (aref delta k))))
              (aset starts k (+ skip (aref cursor k)))
              (aset ends k (+ size (aref starts k)))
              (setq height (max height size))))
          (push (make-codediff--hunk :starts starts :ends ends :row (+ row skip)
                                        :height height :items (nreverse items)) groups)
          (setq base end cursor ends row (+ row skip height)))))
    (vconcat (nreverse groups))))

(defun codediff--poll (s)
  (let ((jobs (codediff--session-tickets s)))
    (cl-loop for tail on jobs for id = (car tail)
             when (integerp id) do
             (when-let* ((json (codediff-native-poll id)))
               (setcar tail (codediff--decode json))))
    (when (and (not (seq-some #'integerp jobs)) (codediff--fresh s))
      (let ((indices (append (plist-get (car jobs) :index)
                             (when (cdr jobs) (list (aref (plist-get (cadr jobs) :index) 1))))))
        (setf (codediff--session-tickets s) nil
              (codediff--session-indices s) (vconcat indices)
              (codediff--session-timeout s) (seq-some (lambda (r) (plist-get r :hit_timeout)) jobs)
              (codediff--session-results s) jobs
              (codediff--session-hunks s) (codediff--group jobs))))))

(provide 'codediff-core)
;;; codediff-core.el ends here
