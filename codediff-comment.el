;;; codediff-comment.el --- Line comments and JSON persistence -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Window-scoped comment threads persisted to a minimal JSON file.
;; Unknown keys are preserved on write, and external edits (e.g. from an AI
;; agent via jq) are picked up automatically.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'codediff-core)
(require 'codediff-view)
(require 'codediff-actions)

(defcustom codediff-comment-file nil
  "Review JSON file path for comments, or nil for automatic discovery.
When nil, sessions inside a Git repository default to
`<git-common-dir>/review/<branch>.json', matching diff-review.  Outside Git,
comments default to `.codediff-review.json' beside the compared file.
May also be a string path or a function taking the session struct."
  :type '(choice (const :tag "Automatic" nil)
                 (file :tag "JSON file")
                 (function :tag "Resolver function"))
  :group 'codediff)

(defcustom codediff-comment-author nil
  "Author name stored on new comments and replies.
When nil, fall back to `git config user.name' and then `user-login-name'."
  :type '(choice (const :tag "From Git / system" nil) string)
  :group 'codediff)

(defcustom codediff-comment-show-resolved t
  "When non-nil, show resolved threads as a compact summary line."
  :type 'boolean
  :group 'codediff)

(defcustom codediff-comment-auto-load t
  "When non-nil, load existing comment JSON files when a session attaches."
  :type 'boolean
  :group 'codediff)

(defface codediff-comment
  '((((class color) (min-colors 256) (background light))
     :background "#f6f8fa" :foreground "#24292f" :extend t)
    (((class color) (min-colors 256))
     :background "#1f242c" :foreground "#d0d7de" :extend t)
    (t :inherit secondary-selection :extend t))
  "Face for expanded comment thread cards."
  :group 'codediff)

(defface codediff-comment-range
  '((((class color) (min-colors 256) (background light))
     :background "#fff5cc" :extend t)
    (((class color) (min-colors 256))
     :background "#3a3319" :extend t)
    (t :inherit highlight :extend t))
  "Face highlighting lines covered by an open comment thread."
  :group 'codediff)

(defface codediff-comment-author
  '((((background light)) :foreground "#9a6700" :weight bold)
    (t :foreground "#e3b341" :weight bold))
  "Face for comment authors and open-thread indicators."
  :group 'codediff)

(defface codediff-comment-meta
  '((t :inherit shadow))
  "Face for comment timestamps, IDs, and footer hints."
  :group 'codediff)

(defface codediff-comment-resolved
  '((t :inherit shadow :slant italic))
  "Face for collapsed resolved thread summaries."
  :group 'codediff)

(defface codediff-comment-outdated
  '((t :inherit warning :weight bold))
  "Face for the outdated badge on drifted comments."
  :group 'codediff)

(cl-defstruct codediff-comment--state
  file root data mtime overlays expanded all-expanded check-time)

(defvar codediff-comment--blob-cache (make-hash-table :test #'equal)
  "Cache mapping Git blob hashes to decoded text strings.")

(defvar codediff-comment--map-cache (make-hash-table :test #'equal)
  "Cache mapping (OLD-BLOB . NEW-BLOB) to diff change vectors.")

(defvar-local codediff-comment--tick-hash nil
  "Cons of (MODIFIED-TICK . BLOB-HASH) cached per buffer.")

;;;; Git & blob helpers

(defun codediff-comment--git (dir &rest args)
  "Run git with ARGS in DIR; return trimmed stdout on success or nil."
  (when (and dir (file-directory-p dir) (executable-find "git"))
    (let ((default-directory (file-name-as-directory (expand-file-name dir))))
      (with-temp-buffer
        (when (zerop (apply #'process-file "git" nil t nil args))
          (string-trim-right (buffer-string) "\r?\n"))))))

(defun codediff-comment--blob-hash (text)
  "Compute the Git-compatible blob SHA-1 hash of TEXT."
  (let* ((bytes (encode-coding-string text 'utf-8-unix))
         (header (encode-coding-string (format "blob %d\0" (length bytes)) 'binary)))
    (secure-hash 'sha1 (concat header bytes))))

(defun codediff-comment--buffer-blob (buf)
  "Return the cached Git blob hash for BUF's current contents."
  (with-current-buffer buf
    (let ((tick (buffer-chars-modified-tick)))
      (if (and codediff-comment--tick-hash
               (eql (car codediff-comment--tick-hash) tick))
          (cdr codediff-comment--tick-hash)
        (let ((hash (codediff-comment--blob-hash
                     (buffer-substring-no-properties (point-min) (point-max)))))
          (setq codediff-comment--tick-hash (cons tick hash))
          hash)))))

(defun codediff-comment--write-git-blob (root text)
  "Store TEXT in Git's object database under ROOT; return non-nil on success."
  (when (and root (file-directory-p root) (executable-find "git"))
    (let ((default-directory (file-name-as-directory (expand-file-name root)))
          (coding-system-for-write 'utf-8-unix))
      (with-temp-buffer
        (insert text)
        (ignore-errors
          (zerop (call-process-region (point-min) (point-max) "git" nil nil nil
                                      "hash-object" "-w" "--stdin")))))))

(defun codediff-comment--read-git-blob (root hash)
  "Read Git blob HASH under ROOT, caching the result."
  (when (and root (stringp hash) (> (length hash) 0))
    (let ((cached (gethash hash codediff-comment--blob-cache 'missing)))
      (if (not (eq cached 'missing))
          cached
        (let ((text (when (and (file-directory-p root) (executable-find "git"))
                      (let ((default-directory (file-name-as-directory (expand-file-name root)))
                            (coding-system-for-read 'utf-8-unix))
                        (with-temp-buffer
                          (when (zerop (process-file "git" nil t nil "cat-file" "blob" hash))
                            (buffer-string)))))))
          (puthash hash text codediff-comment--blob-cache)
          text)))))

;;;; Session state & JSON persistence

(defun codediff-comment--file-buffers (s)
  (seq-filter #'buffer-file-name (codediff--active s)))

(defun codediff-comment--resolve (s)
  "Create and attach a resolved `codediff-comment--state' for session S."
  (let* ((active (codediff--active s))
         (files (seq-filter #'buffer-file-name active))
         (buf (or (car (last files)) (cadr active) (car active)))
         (dir (if (and buf (buffer-file-name buf))
                  (file-name-directory (buffer-file-name buf))
                (with-current-buffer (or buf (current-buffer))
                  default-directory)))
         (git-root (codediff-comment--git dir "rev-parse" "--show-toplevel"))
         (root (file-name-as-directory (expand-file-name (or git-root dir))))
         (file
          (cond
           ((functionp codediff-comment-file)
            (funcall codediff-comment-file s))
           ((stringp codediff-comment-file)
            (expand-file-name codediff-comment-file root))
           (git-root
            (let* ((common (or (codediff-comment--git git-root "rev-parse" "--git-common-dir")
                               ".git"))
                   (common-dir (expand-file-name common git-root))
                   (branch (or (codediff-comment--git git-root "symbolic-ref" "--short" "HEAD")
                               (when-let* ((sha (codediff-comment--git
                                                 git-root "rev-parse" "--short" "HEAD")))
                                 (concat "HEAD-" sha))
                               "HEAD")))
              (expand-file-name (concat "review/" branch ".json") common-dir)))
           (t
            (expand-file-name ".codediff-review.json" root))))
         (st (make-codediff-comment--state
              :file (and file (expand-file-name file))
              :root root)))
    (setf (codediff--session-comments s) st)
    st))

(defun codediff-comment--state (s)
  "Return session S's comment state, resolving its path on first use."
  (or (codediff--session-comments s) (codediff-comment--resolve s)))

(defun codediff-comment--doc-path (s buf)
  "Return the review path key for BUF in session S, or nil if not commentable."
  (let ((root (codediff-comment--state-root (codediff-comment--state s)))
        (fname (buffer-file-name buf)))
    (cond
     (fname
      (let ((true-file (file-truename fname))
            (true-root (and root (file-exists-p root) (file-truename root))))
        (if (and true-root (string-prefix-p (file-name-as-directory true-root) true-file))
            (file-relative-name true-file true-root)
          true-file)))
     ((null (codediff-comment--file-buffers s))
      (buffer-name buf))
     (t nil))))

(defun codediff-comment--author (root)
  (or codediff-comment-author
      (codediff-comment--git root "config" "user.name")
      user-login-name
      "unknown"))

(defun codediff-comment--resolved-p (comment)
  (eq t (gethash "resolved" comment)))

(defun codediff-comment--replies (comment)
  (let ((rs (gethash "replies" comment)))
    (if (vectorp rs) rs [])))

(defun codediff-comment--range-label (l1 l2)
  (if (= l1 l2) (format "L%d" l1) (format "L%d-%d" l1 l2)))

(defun codediff-comment--first-line (text)
  (or (car (split-string (or text "") "\n")) ""))

(defun codediff-comment--find (comments id)
  (seq-find (lambda (c) (equal (gethash "id" c) id)) comments))

(defun codediff-comment--comments (s)
  (let ((st (codediff--session-comments s)))
    (or (and st (codediff-comment--state-data st)) [])))

(defun codediff-comment--open-count (s buf)
  "Return the count of unresolved comments on BUF in session S."
  (let* ((st (codediff--session-comments s))
         (path (and st (codediff-comment--state-data st)
                    (codediff-comment--doc-path s buf))))
    (if (not path)
        0
      (seq-count (lambda (c)
                   (and (equal (gethash "path" c) path)
                        (not (codediff-comment--resolved-p c))))
                 (codediff-comment--comments s)))))

(defun codediff-comment--mtime (file)
  (when-let* ((attrs (and file (file-attributes file))))
    (file-attribute-modification-time attrs)))

(defun codediff-comment--message (author body &optional table)
  "Populate AUTHOR and BODY in TABLE (or a new hash-table)."
  (let ((m (or table (make-hash-table :test #'equal))))
    (puthash "author" author m)
    (puthash "body" body m)
    m))

(defun codediff-comment--read-file (file)
  "Parse review JSON FILE into a vector of comment hash-tables."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((data (condition-case err
                    (json-parse-string (buffer-string)
                                       :object-type 'hash-table
                                       :null-object :null
                                       :false-object :false)
                  (error (user-error "Invalid comment JSON %s: %s"
                                     file (error-message-string err))))))
      (cond
       ((vectorp data) data)
       ((and (hash-table-p data) (vectorp (gethash "comments" data)))
        (gethash "comments" data))
       (t (user-error "Comment JSON %s must contain an array of comments" file))))))

(defun codediff-comment--write-file (file data)
  "Atomically write DATA as pretty-printed JSON to FILE."
  (let* ((dir (file-name-directory file))
         (json (json-serialize data :null-object :null :false-object :false)))
    (make-directory dir t)
    (let ((tmp (make-temp-file (expand-file-name ".codediff-review-" dir))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (insert json)
              (json-pretty-print-buffer)
              (goto-char (point-min))
              (while (re-search-forward
                      "\"lines\": \\[\n[ \t]*\\([0-9]+\\),\n[ \t]*\\([0-9]+\\)\n[ \t]*\\]"
                      nil t)
                (replace-match "\"lines\": [\\1, \\2]" t))
              (goto-char (point-max))
              (insert "\n")
              (let ((coding-system-for-write 'utf-8-unix))
                (write-region (point-min) (point-max) tmp nil 'quiet)))
            (rename-file tmp file t)
            (setq tmp nil))
        (when (and tmp (file-exists-p tmp))
          (ignore-errors (delete-file tmp))))))
  (codediff-comment--mtime file))

(defun codediff-comment--load (s &optional force)
  "Load or reload session S's JSON file if it changed on disk."
  (let* ((st (codediff-comment--state s))
         (file (codediff-comment--state-file st))
         (mtime (codediff-comment--mtime file)))
    (setf (codediff-comment--state-check-time st) (float-time))
    (cond
     ((null mtime)
      (when (codediff-comment--state-mtime st)
        (setf (codediff-comment--state-data st) nil
              (codediff-comment--state-mtime st) nil)
        t))
     ((or force (not (equal mtime (codediff-comment--state-mtime st))))
      (setf (codediff-comment--state-data st) (codediff-comment--read-file file)
            (codediff-comment--state-mtime st) mtime)
      t)
     (t nil))))

(defun codediff-comment--poll (s)
  "Check for external modifications to S's comment JSON at most once per second."
  (when-let* ((codediff-comment-auto-load)
              (st (codediff--session-comments s))
              ((codediff-comment--state-file st))
              ((>= (- (float-time) (or (codediff-comment--state-check-time st) 0)) 1.0)))
    (when (ignore-errors (codediff-comment--load s))
      (codediff-comment--render s)
      (force-mode-line-update t))))

(defun codediff-comment--new-id (comments)
  (cl-loop for id = (format "%06x" (random #x1000000))
           unless (codediff-comment--find comments id)
           return id))

(defun codediff-comment--modify (s fn)
  "Re-read S's JSON if changed, transform comments via FN, write back, and redraw."
  (let ((st (codediff-comment--state s)))
    (codediff-comment--load s)
    (let* ((file (or (codediff-comment--state-file st)
                     (user-error "No comment JSON file configured")))
           (comments (funcall fn (or (codediff-comment--state-data st) []))))
      (setf (codediff-comment--state-data st) comments
            (codediff-comment--state-mtime st)
            (codediff-comment--write-file file comments))
      (codediff-comment--render s t)
      (force-mode-line-update t))))

;;;; Line-drift tracking

(defun codediff-comment--changes-between (old-blob new-blob old-text new-text)
  (let* ((key (cons old-blob new-blob))
         (cached (gethash key codediff-comment--map-cache 'missing)))
    (if (not (eq cached 'missing))
        cached
      (let* ((res (ignore-errors (codediff-compute old-text new-text '(:timeout 500))))
             (changes (and res (plist-get res :changes))))
        (puthash key changes codediff-comment--map-cache)
        changes))))

(defun codediff-comment--map-range (changes l1 l2 max-line)
  "Map 1-based inclusive [L1, L2] through CHANGES.
Return (NEW-L1 NEW-L2 OUTDATED-P)."
  (let* ((s0 (max 0 (1- l1)))
         (e0 (max (1+ s0) l2))
         (new-s s0)
         (new-e e0)
         (outdated nil))
    (seq-doseq (c changes)
      (pcase-let* ((`[,a0 ,a1 ,b0 ,b1] (plist-get c :lines))
                   (diff (- (- b1 b0) (- a1 a0))))
        (cond
         ;; Strictly before [s0, e0), or pure insertion right at s0.
         ((or (<= a1 s0) (and (= a0 a1) (= a0 s0)))
          (cl-incf new-s diff)
          (cl-incf new-e diff))
         ;; Strictly after [s0, e0), including pure insertion right at e0.
         ((>= a0 e0) nil)
         ;; Pure insertion strictly inside [s0, e0).
         ((= a0 a1)
          (setq outdated t)
          (cl-incf new-e diff))
         ;; Modification or deletion overlaps [s0, e0).
         (t
          (setq outdated t)
          (when (<= a0 s0) (setq new-s b0))
          (if (<= a1 e0) (cl-incf new-e diff) (setq new-e b1))))))
    (let* ((ns (max 1 (min max-line (1+ new-s))))
           (ne (max ns (min max-line new-e))))
      (list ns ne outdated))))

(defun codediff-comment--locate (s buf comment)
  "Locate COMMENT in BUF.  Return (L1 L2 OUTDATED-P) or nil."
  (let ((lines (gethash "lines" comment)))
    (when (and (vectorp lines) (= (length lines) 2)
               (integerp (aref lines 0)) (integerp (aref lines 1)))
      (let* ((l1 (max 1 (aref lines 0)))
             (l2 (max l1 (aref lines 1)))
             (max-line (with-current-buffer buf
                         (max 1 (line-number-at-pos (point-max)))))
             (old-blob (gethash "blob" comment))
             (cur-blob (codediff-comment--buffer-blob buf)))
        (if (or (null old-blob) (eq old-blob :null) (equal old-blob cur-blob))
            (list (min l1 max-line) (min l2 max-line) nil)
          (let* ((root (codediff-comment--state-root (codediff-comment--state s)))
                 (old-text (codediff-comment--read-git-blob root old-blob))
                 (changes (and old-text
                               (codediff-comment--changes-between
                                old-blob cur-blob old-text
                                (with-current-buffer buf
                                  (buffer-substring-no-properties (point-min) (point-max)))))))
            (if changes
                (codediff-comment--map-range changes l1 l2 max-line)
              (list (min l1 max-line) (min l2 max-line) t))))))))

;;;; Overlay rendering

(defun codediff-comment--glyph (unicode ascii)
  (if (char-displayable-p (string-to-char unicode)) unicode ascii))

(defun codediff-comment--expanded-p (st comment)
  (let* ((all (codediff-comment--state-all-expanded st))
         (override (assoc (gethash "id" comment) (codediff-comment--state-expanded st))))
    (cond
     ((eq all 'all) t)
     ((eq all 'none) nil)
     (override (cdr override))
     (t (not (codediff-comment--resolved-p comment))))))

(defun codediff-comment--format-card (comment l1 l2 outdated expanded &optional trailing-nl)
  "Format COMMENT as a propertized card string.
When TRAILING-NL is non-nil, end with a newline (for `before-string');
otherwise start with a newline (for `after-string' at EOF)."
  (let* ((id (or (gethash "id" comment) ""))
         (author (or (gethash "author" comment) "unknown"))
         (body (or (gethash "body" comment) ""))
         (replies (codediff-comment--replies comment))
         (resolved (codediff-comment--resolved-p comment))
         (range-str (codediff-comment--range-label l1 l2))
         (mark (if resolved (codediff-comment--glyph "✓" "v")
                 (codediff-comment--glyph "◆" "#")))
         (badge (if outdated
                    (concat " " (propertize "[outdated]" 'face 'codediff-comment-outdated))
                  ""))
         (content
          (if (not expanded)
              (let* ((first (codediff-comment--first-line body))
                     (summary (if (> (length first) 60) (concat (substring first 0 57) "…") first))
                     (rcount (if (> (length replies) 0) (format " (+%d)" (length replies)) ""))
                     (line (format "  %s %s %s%s: %s" mark author range-str rcount summary)))
                (concat (propertize line 'face (if resolved 'codediff-comment-resolved
                                                 'codediff-comment))
                        badge))
            (let* ((top (codediff-comment--glyph "╭─" "+-"))
                   (bar (codediff-comment--glyph "│ " "| "))
                   (mid (codediff-comment--glyph "├─" "+-"))
                   (bot (codediff-comment--glyph "╰─" "+-"))
                   (entries
                    (list (cons top
                                (concat
                                 (propertize (format "%s %s" mark author)
                                             'face (if resolved 'codediff-comment-resolved
                                                     'codediff-comment-author))
                                 (propertize (format " · %s · [%s]%s"
                                                     range-str id
                                                     (if resolved " · resolved" ""))
                                             'face 'codediff-comment-meta)
                                 badge)))))
              (dolist (bl (split-string body "\n"))
                (push (cons bar bl) entries))
              (seq-doseq (rep replies)
                (let ((ra (or (gethash "author" rep) "unknown")))
                  (push (cons mid (propertize ra 'face 'codediff-comment-author))
                        entries)
                  (dolist (rl (split-string (or (gethash "body" rep) "") "\n"))
                    (push (cons bar rl) entries))))
              (setcar (car entries) bot)
              (mapconcat (lambda (e)
                           (concat (propertize (format "  %s " (car e)) 'face 'codediff-comment-meta)
                                   (cdr e)))
                         (nreverse entries) "\n")))))
    (let ((card (concat content (when trailing-nl "\n"))))
      (add-face-text-property 0 (length card) 'codediff-comment t card)
      (if trailing-nl card (concat "\n" card)))))

(defun codediff-comment--clear (s)
  "Delete all comment overlays belonging to session S."
  (when-let* ((st (codediff--session-comments s)))
    (mapc #'delete-overlay (codediff-comment--state-overlays st))
    (setf (codediff-comment--state-overlays st) nil)))

(defun codediff-comment--line-bounds (buf l1 l2)
  "Return (START-BOL END-EOL END-NEXT-BOL) for 1-based inclusive L1..L2 in BUF."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (forward-line (1- l1))
        (let ((start (point)))
          (forward-line (- l2 l1))
          (list start (line-end-position)
                (min (point-max) (1+ (line-end-position)))))))))

(defun codediff-comment--render-one (s st w buf c)
  "Return overlays for comment C in window W on BUF, or nil when hidden."
  (let ((expanded (codediff-comment--expanded-p st c)))
    (when (or expanded (not (codediff-comment--resolved-p c))
              codediff-comment-show-resolved)
      (when-let* ((loc (codediff-comment--locate s buf c)))
        (pcase-let* ((`(,l1 ,l2 ,outdated) loc)
                     (`(,start ,eol ,next) (codediff-comment--line-bounds buf l1 l2))
                     (id (gethash "id" c))
                     (after-nl (< eol next))
                     (ro (make-overlay start next buf))
                     (co (if after-nl (make-overlay next next buf)
                           (make-overlay eol eol buf))))
          (overlay-put ro 'window w)
          (overlay-put ro 'priority 2)
          (overlay-put ro 'codediff-comment-id id)
          (overlay-put ro 'codediff-comment-lines (cons l1 l2))
          (when expanded (overlay-put ro 'face 'codediff-comment-range))
          (overlay-put co 'window w)
          (overlay-put co 'priority 10)
          (overlay-put co 'codediff-comment-id id)
          (overlay-put co 'codediff-comment-card t)
          (overlay-put co (if after-nl 'before-string 'after-string)
                       (codediff-comment--format-card c l1 l2 outdated expanded after-nl))
          (list ro co))))))

(defun codediff-comment--render (s &optional rebalance)
  "Render comment overlays for visible windows in session S.
When REBALANCE is non-nil, reset tile heights for side-by-side alignment."
  (codediff-comment--clear s)
  (when-let* (((codediff--session-active s))
              (st (codediff--session-comments s))
              ((codediff-comment--state-data st))
              (comments (codediff-comment--comments s))
              ((> (length comments) 0)))
    (let (overlays)
      (dolist (w (codediff--session-windows s))
        (when-let* (((window-live-p w))
                    (buf (window-buffer w))
                    (path (codediff-comment--doc-path s buf)))
          (seq-doseq (c comments)
            (when (equal (gethash "path" c) path)
              (setq overlays (nconc (codediff-comment--render-one s st w buf c)
                                    overlays))))))
      (setf (codediff-comment--state-overlays st) (nreverse overlays))))
  (when (and rebalance (codediff--session-viewports s))
    (codediff--clear s)
    (codediff--update-view s)))

(defun codediff-comment--attach (s)
  "Initialize comment state for session S."
  (when codediff-comment-auto-load
    (ignore-errors
      (when (codediff-comment--load s t)
        (codediff-comment--render s)
        (force-mode-line-update t)))))

;;;; Target selection & compose buffer

(defun codediff-comment--region-lines ()
  "Return 1-based inclusive (L1 . L2) for the active region or current line."
  (if (use-region-p)
      (let* ((beg (region-beginning))
             (end (region-end))
             (l1 (line-number-at-pos beg))
             (l2 (save-excursion
                   (goto-char end)
                   (if (and (> end beg) (bolp))
                       (1- (line-number-at-pos end))
                     (line-number-at-pos end)))))
        (cons l1 (max l1 l2)))
    (let ((l (line-number-at-pos (point))))
      (cons l l))))

(defun codediff-comment--target-buffer-and-lines (s)
  "Determine (BUF L1 L2) for adding a comment from the selected window of S."
  (let* ((w (selected-window))
         (buf (window-buffer w))
         (pair (codediff-comment--region-lines)))
    (if (codediff-comment--doc-path s buf)
        (list buf (car pair) (cdr pair))
      ;; Cursor is in a snapshot/revision buffer without a file; map to the file pane.
      (let* ((active (codediff--active s))
             (target (car (last (codediff-comment--file-buffers s))))
             (k (codediff--slot s w))
             (tk (and target (cl-position target active))))
        (if (and target k tk (codediff--session-hunks s) (codediff--session-indices s))
            (let* ((r1 (codediff--row s k (1- (car pair))))
                   (r2 (codediff--row s k (1- (cdr pair))))
                   (max-l (with-current-buffer target
                            (max 1 (line-number-at-pos (point-max)))))
                   (tl1 (max 1 (min max-l (1+ (codediff--at-row s tk r1)))))
                   (tl2 (max tl1 (min max-l (1+ (codediff--at-row s tk r2))))))
              (list target tl1 tl2))
          (list (or target buf) (car pair) (cdr pair)))))))

(defun codediff-comment--at-point (s)
  "Return the comment hash-table at point in the selected window of S."
  (let* ((st (codediff--session-comments s))
         (w (selected-window))
         (line (line-number-at-pos (point)))
         (comments (codediff-comment--comments s))
         ids)
    (when st
      (dolist (o (codediff-comment--state-overlays st))
        (when-let* (((overlay-buffer o))
                    ((eq (overlay-get o 'window) w))
                    (bounds (overlay-get o 'codediff-comment-lines))
                    (id (overlay-get o 'codediff-comment-id))
                    ((<= (car bounds) line (cdr bounds))))
          (cl-pushnew id ids :test #'equal))))
    (setq ids (nreverse ids))
    (cond
     ((null ids) (user-error "No comment thread at point"))
     ((null (cdr ids)) (codediff-comment--find comments (car ids)))
     (t
      (let* ((choices
              (mapcar (lambda (id)
                        (let ((c (codediff-comment--find comments id)))
                          (cons (format "[%s] %s: %s"
                                        id (or (gethash "author" c) "")
                                        (codediff-comment--first-line (gethash "body" c)))
                                id)))
                      ids))
             (pick (completing-read "Thread: " choices nil t)))
        (codediff-comment--find comments (cdr (assoc pick choices))))))))

(defvar-local codediff-comment--submit-fn nil)
(defvar-local codediff-comment--return-window nil)

(defvar codediff-comment-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'codediff-comment-edit-submit)
    (define-key map (kbd "C-c C-k") #'codediff-comment-edit-cancel)
    map)
  "Keymap for composing a diff comment or reply.")

(define-derived-mode codediff-comment-edit-mode text-mode "Diff-Comment"
  "Major mode for writing a `codediff' review comment or reply.
Press \\`C-c C-c' to submit or \\`C-c C-k' to cancel.")

(defun codediff-comment-edit-submit ()
  "Submit the comment in the compose buffer."
  (interactive)
  (let ((body (string-trim (buffer-string)))
        (fn codediff-comment--submit-fn)
        (win codediff-comment--return-window)
        (buf (current-buffer)))
    (when (string-empty-p body) (user-error "Comment cannot be empty"))
    (quit-windows-on buf t)
    (when (window-live-p win) (select-window win))
    (funcall fn body)))

(defun codediff-comment-edit-cancel ()
  "Cancel composing the comment."
  (interactive)
  (let ((win codediff-comment--return-window))
    (quit-windows-on (current-buffer) t)
    (when (window-live-p win) (select-window win))
    (message "Comment cancelled")))

(defun codediff-comment--compose (title submit-fn)
  "Open a compose buffer with TITLE and invoke SUBMIT-FN with its text."
  (let ((origin (selected-window))
        (buf (get-buffer-create "*codediff-comment*")))
    (with-current-buffer buf
      (erase-buffer)
      (codediff-comment-edit-mode)
      (setq-local codediff-comment--submit-fn submit-fn
                  codediff-comment--return-window origin
                  header-line-format (format " %s  ·  C-c C-c submit  ·  C-c C-k cancel" title)))
    (when-let* ((w (display-buffer-below-selected buf '((window-height . 8)))))
      (select-window w))))

;;;; Interactive commands

(defun codediff-comment--do-add (s buf l1 l2 body)
  (let* ((st (codediff-comment--state s))
         (root (codediff-comment--state-root st))
         (path (or (codediff-comment--doc-path s buf) (buffer-name buf)))
         (text (with-current-buffer buf
                 (buffer-substring-no-properties (point-min) (point-max))))
         (blob (and (codediff-comment--write-git-blob root text)
                    (codediff-comment--blob-hash text)))
         (author (codediff-comment--author root))
         created)
    (codediff-comment--modify
     s
     (lambda (comments)
       (let ((c (codediff-comment--message author body)))
         (puthash "id" (codediff-comment--new-id comments) c)
         (puthash "path" path c)
         (puthash "lines" (vector l1 l2) c)
         (when blob (puthash "blob" blob c))
         (setq created c)
         (vconcat comments (vector c)))))
    (message "Added comment [%s] on %s %s"
             (gethash "id" created) path (codediff-comment--range-label l1 l2))
    created))

;;;###autoload
(defun codediff-comment-add (&optional body)
  "Add a comment on the active region or current line.
When BODY is non-nil, submit immediately without opening a compose buffer."
  (interactive)
  (let ((s (codediff--get)))
    (pcase-let ((`(,buf ,l1 ,l2) (codediff-comment--target-buffer-and-lines s)))
      (when (use-region-p) (deactivate-mark))
      (if body
          (codediff-comment--do-add s buf l1 l2 body)
        (let ((path (or (codediff-comment--doc-path s buf) (buffer-name buf))))
          (codediff-comment--compose
           (format "Comment on %s %s" path (codediff-comment--range-label l1 l2))
           (lambda (text) (codediff-comment--do-add s buf l1 l2 text))))))))

(defun codediff-comment--do-reply (s id body)
  (let ((author (codediff-comment--author
                 (codediff-comment--state-root (codediff-comment--state s)))))
    (codediff-comment--modify
     s
     (lambda (comments)
       (let ((c (or (codediff-comment--find comments id)
                    (user-error "Comment [%s] no longer exists" id))))
         (puthash "replies"
                  (vconcat (codediff-comment--replies c)
                           (vector (codediff-comment--message author body)))
                  c)
         comments)))
    (message "Replied to comment [%s]" id)))

;;;###autoload
(defun codediff-comment-reply (&optional body)
  "Reply to the comment thread at point.
When BODY is non-nil, submit immediately without opening a compose buffer."
  (interactive)
  (let* ((s (codediff--get))
         (c (codediff-comment--at-point s))
         (id (gethash "id" c)))
    (if body
        (codediff-comment--do-reply s id body)
      (codediff-comment--compose
       (format "Reply to [%s] (%s)" id (or (gethash "author" c) ""))
       (lambda (text) (codediff-comment--do-reply s id text))))))

;;;###autoload
(defun codediff-comment-toggle-resolve ()
  "Resolve or reopen the comment thread at point."
  (interactive)
  (let* ((s (codediff--get))
         (st (codediff-comment--state s))
         (id (gethash "id" (codediff-comment--at-point s)))
         now-resolved)
    (codediff-comment--modify
     s
     (lambda (comments)
       (let ((target (or (codediff-comment--find comments id)
                         (user-error "Comment [%s] no longer exists" id))))
         (if (codediff-comment--resolved-p target)
             (progn (remhash "resolved" target) (setq now-resolved nil))
           (puthash "resolved" t target)
           (setq now-resolved t))
         (setf (codediff-comment--state-expanded st)
               (assoc-delete-all id (codediff-comment--state-expanded st)))
         comments)))
    (message "Comment [%s] %s" id (if now-resolved "resolved" "reopened"))))

;;;###autoload
(defun codediff-comment-delete (&optional force)
  "Delete the comment thread at point.
With non-nil FORCE, skip confirmation."
  (interactive)
  (let* ((s (codediff--get))
         (id (gethash "id" (codediff-comment--at-point s))))
    (when (or force (y-or-n-p (format "Delete comment thread [%s]? " id)))
      (codediff-comment--modify
       s
       (lambda (comments)
         (vconcat (seq-remove (lambda (x) (equal (gethash "id" x) id)) comments))))
      (message "Deleted comment [%s]" id))))

;;;###autoload
(defun codediff-comment-toggle-expand (&optional all)
  "Toggle expanding the comment thread at point.
With prefix argument ALL, toggle expanding all threads in this session."
  (interactive "P")
  (let* ((s (codediff--get))
         (st (codediff-comment--state s)))
    (if all
        (let ((next (if (eq (codediff-comment--state-all-expanded st) 'all) 'none 'all)))
          (setf (codediff-comment--state-all-expanded st) next
                (codediff-comment--state-expanded st) nil)
          (codediff-comment--render s t)
          (message (if (eq next 'all) "Expanded all comments" "Collapsed all comments")))
      (let* ((c (codediff-comment--at-point s))
             (id (gethash "id" c))
             (next (not (codediff-comment--expanded-p st c)))
             (alist (assoc-delete-all id (codediff-comment--state-expanded st))))
        (setf (codediff-comment--state-all-expanded st) nil
              (codediff-comment--state-expanded st) (cons (cons id next) alist))
        (codediff-comment--render s t)))))

(defun codediff-comment--navigate (back)
  "Jump to the next (or previous if BACK) comment thread in this session."
  (let* ((s (codediff--get))
         (windows (codediff--session-windows s))
         (cur-idx (or (cl-position (selected-window) windows) 0))
         (cur-line (line-number-at-pos (point)))
         (comments (codediff-comment--comments s))
         entries)
    (cl-loop for w in windows for w-idx from 0
             when (window-live-p w) do
             (let* ((buf (window-buffer w))
                    (path (codediff-comment--doc-path s buf)))
               (when path
                 (seq-doseq (c comments)
                   (when (equal (gethash "path" c) path)
                     (when-let* ((loc (codediff-comment--locate s buf c)))
                       (push (list w-idx w (car loc) (gethash "id" c)) entries)))))))
    (unless entries (user-error "No comments in this comparison"))
    (setq entries
          (sort entries
                (lambda (a b)
                  (or (< (car a) (car b))
                      (and (= (car a) (car b)) (< (nth 2 a) (nth 2 b)))))))
    (let* ((ordered (if back (reverse entries) entries))
           (cmp (if back #'< #'>))
           (target (or (cl-find-if
                        (lambda (e)
                          (or (funcall cmp (car e) cur-idx)
                              (and (= (car e) cur-idx) (funcall cmp (nth 2 e) cur-line))))
                        ordered)
                       (car ordered))))
      (select-window (nth 1 target))
      (goto-char (point-min))
      (forward-line (1- (nth 2 target)))
      (recenter)
      (message "Comment %d of %d [%s]"
               (1+ (cl-position target entries :test #'eq))
               (length entries) (nth 3 target)))))

;;;###autoload
(defun codediff-comment-next ()
  "Jump to the next comment thread in the comparison."
  (interactive)
  (codediff-comment--navigate nil))

;;;###autoload
(defun codediff-comment-previous ()
  "Jump to the previous comment thread in the comparison."
  (interactive)
  (codediff-comment--navigate t))

;;;###autoload
(defun codediff-comment-open-file (&optional choose)
  "Visit the backing JSON review file for this session.
With prefix argument CHOOSE, select a different JSON review file to attach."
  (interactive "P")
  (let* ((s (codediff--get))
         (st (codediff-comment--state s)))
    (if choose
        (let ((file (expand-file-name
                     (read-file-name "Attach review JSON: "
                                     (file-name-directory (codediff-comment--state-file st))))))
          (setf (codediff-comment--state-file st) file
                (codediff-comment--state-data st) nil
                (codediff-comment--state-mtime st) nil
                (codediff-comment--state-expanded st) nil
                (codediff-comment--state-all-expanded st) nil)
          (codediff-comment--load s t)
          (codediff-comment--render s t)
          (force-mode-line-update t)
          (message "Attached review JSON %s" file))
      (let ((file (codediff-comment--state-file st)))
        (unless (file-exists-p file)
          (let ((data (or (codediff-comment--state-data st) [])))
            (setf (codediff-comment--state-data st) data
                  (codediff-comment--state-mtime st)
                  (codediff-comment--write-file file data))))
        (find-file-other-window file)))))

;;;; Keybindings & repeat-mode integration

(pcase-dolist (`(,key ,cmd ,repeat)
               '(("c" codediff-comment-add nil)
                 ("r" codediff-comment-reply nil)
                 ("X" codediff-comment-toggle-resolve t)
                 ("D" codediff-comment-delete nil)
                 ("o" codediff-comment-toggle-expand t)
                 ("N" codediff-comment-next t)
                 ("P" codediff-comment-previous t)
                 ("J" codediff-comment-open-file nil)))
  (define-key codediff-command-map (kbd key) cmd)
  (when repeat
    (define-key codediff-repeat-map (kbd key) cmd)
    (put cmd 'repeat-map 'codediff-repeat-map)))

(provide 'codediff-comment)
;;; codediff-comment.el ends here
