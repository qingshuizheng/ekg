;;; ekg-mobile-sync.el --- Sync ekg notes with the mobile service  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Qingshui Zheng

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The Mac is the only writer of the canonical ekg database.  This module
;; mirrors notes to the ekg-sync service on FNOS, and applies notes edited on
;; the iPhone:
;;
;;   ekg save/delete hooks  -> mark dirty -> POST /v1/sync (batches)
;;   a timer               -> GET  /v1/sync?since=cursor -> apply locally
;;
;; The sync unit is a note: id, title, body, mode, tags, timestamps.  Triples,
;; pinyin and inline commands stay an implementation detail of ekg -- remote
;; changes are applied through `ekg-note-create'/`ekg-save-note', never SQL, so
;; the FTS index, pinyin shadow table and vulpea mirror stay in step.
;;
;; Conflicts are never overwritten silently: when the server has a version the
;; Mac did not see, the local text is kept in a new note tagged `conflict' and
;; the server's version is applied under the original id.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'plz nil t)

(declare-function ekg-connect "ekg")
(declare-function ekg-get-note-with-id "ekg" (id))
(declare-function ekg-note-create "ekg" (&rest args))
(declare-function ekg-note-trash "ekg" (note))
(declare-function ekg-note-id "ekg" (note))
(declare-function ekg-note-text "ekg" (note))
(declare-function ekg-note-mode "ekg" (note))
(declare-function ekg-note-tags "ekg" (note))
(declare-function ekg-note-properties "ekg" (note))
(declare-function ekg-note-creation-time "ekg" (note))
(declare-function ekg-note-modified-time "ekg" (note))
(defvar ekg-db)
(declare-function ekg-save-note "ekg" (note))
(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-open-file "org" (path &optional in-emacs line search))
(declare-function plz "plz" (method url &rest args))
(declare-function triples-subjects-of-type "triples" (db type))

(defgroup ekg-mobile-sync nil
  "Mirror ekg notes to the ekg-sync service."
  :group 'ekg
  :prefix "ekg-mobile-sync-")

(defcustom ekg-mobile-sync-endpoint "http://10.100.90.12:8787"
  "Base URL of the ekg-sync service (no trailing slash)."
  :type 'string)

(defcustom ekg-mobile-sync-token nil
  "Bearer token, or nil to read `ekg-mobile-sync-token-file'."
  :type '(choice (const nil) string))

(defcustom ekg-mobile-sync-token-file "~/.config/ekg-mobile-sync/token"
  "File holding the bearer token when `ekg-mobile-sync-token' is nil."
  :type 'file)

(defcustom ekg-mobile-sync-interval 60
  "Seconds between pull attempts."
  :type 'integer)

(defcustom ekg-mobile-sync-conflict-tag "conflict"
  "Tag put on a note that keeps one side of a conflict."
  :type 'string)

(defcustom ekg-mobile-sync-state-file
  (expand-file-name "ekg-mobile-sync/state.json"
                    (or (getenv "XDG_CACHE_HOME") "~/Library/Caches"))
  "Where the cursor and per-note revisions are stored."
  :type 'file)

(defcustom ekg-mobile-sync-files-cache-dir
  (expand-file-name "ekg-mobile-sync/files"
                    (or (getenv "XDG_CACHE_HOME") "~/Library/Caches"))
  "Local cache directory for downloaded `ekg-file:' attachments."
  :type 'directory)

(defconst ekg-mobile-sync--batch 100
  "Mutations per push request.")

(defvar ekg-mobile-sync--state nil
  "Plist (:cursor N :revs hash :dirty hash).
`revs' maps note id to the last server rev the Mac has seen; `dirty' maps id
to either t (edited) or `deleted'.")

(defvar ekg-mobile-sync--busy nil)
(defvar ekg-mobile-sync--pulled nil
  "Non-nil when the last pull applied at least one remote change.")

(defvar ekg-mobile-sync--applying nil
  "Bound to t while a remote change is written, so hooks stay quiet.")
(defvar ekg-mobile-sync--timer nil)
(defvar ekg-mobile-sync--watch nil
  "Pending long-poll request for immediate remote changes.")
(defvar ekg-mobile-sync--debounce nil)
(defvar ekg-mobile-sync--log-buffer "*ekg-mobile-sync*")

;;; State

(defun ekg-mobile-sync--fresh-state ()
  (list :cursor 0
        :revs (make-hash-table :test #'equal)
        :dirty (make-hash-table :test #'equal)))

(defun ekg-mobile-sync--state-get ()
  (unless ekg-mobile-sync--state
    (setq ekg-mobile-sync--state (ekg-mobile-sync--fresh-state))
    (when (file-exists-p ekg-mobile-sync-state-file)
      (condition-case err
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (data (json-read-file ekg-mobile-sync-state-file)))
            (setf (plist-get ekg-mobile-sync--state :cursor)
                  (or (alist-get 'cursor data) 0))
            (dolist (cell (alist-get 'revs data))
              (puthash (ekg-mobile-sync--key (car cell)) (cdr cell)
                       (plist-get ekg-mobile-sync--state :revs)))
            (dolist (cell (alist-get 'dirty data))
              (puthash (ekg-mobile-sync--key (car cell))
                       (if (equal (cdr cell) "deleted") 'deleted t)
                       (plist-get ekg-mobile-sync--state :dirty))))
        (error
         (ekg-mobile-sync--log "cannot read state file %s: %s"
                               ekg-mobile-sync-state-file
                               (error-message-string err))))))
  ekg-mobile-sync--state)

(defun ekg-mobile-sync--state-save ()
  (let* ((state (ekg-mobile-sync--state-get))
         (revs nil) (dirty nil))
    (maphash (lambda (k v) (push (cons k v) revs)) (plist-get state :revs))
    (maphash (lambda (k v) (push (cons k (if (eq v 'deleted) "deleted" "1")) dirty))
             (plist-get state :dirty))
    (make-directory (file-name-directory ekg-mobile-sync-state-file) t)
    (with-temp-file ekg-mobile-sync-state-file
      (insert (json-encode `((cursor . ,(plist-get state :cursor))
                             (revs . ,revs)
                             (dirty . ,dirty)))))))

(defun ekg-mobile-sync--key (key)
  "Return KEY as the string note id used in the hash tables.
`json-read' turns object keys into symbols and ekg subjects are sometimes
numbers, so everything is normalised before it is stored or sent."
  (cond ((symbolp key) (symbol-name key))
        ((stringp key) key)
        (t (format "%s" key))))

(defun ekg-mobile-sync--find-note (id)
  "Find note ID, which may be a string or (for migrated notes) a number."
  (or (ekg-get-note-with-id id)
      (when (and (stringp id) (string-match-p "\\`[0-9]+\\'" id))
        (ekg-get-note-with-id (string-to-number id)))))

(defun ekg-mobile-sync--cursor ()
  (plist-get (ekg-mobile-sync--state-get) :cursor))

(defun ekg-mobile-sync--revs () (plist-get (ekg-mobile-sync--state-get) :revs))
(defun ekg-mobile-sync--dirty-table () (plist-get (ekg-mobile-sync--state-get) :dirty))

;;; Logging

(defun ekg-mobile-sync--log (fmt &rest args)
  (with-current-buffer (get-buffer-create ekg-mobile-sync--log-buffer)
    (goto-char (point-max))
    (insert (format-time-string "[%Y-%m-%d %H:%M:%S] ")
            (apply #'format fmt args) "\n")))

;;; Token and HTTP

(defun ekg-mobile-sync--token ()
  (or ekg-mobile-sync-token
      (when (file-readable-p ekg-mobile-sync-token-file)
        (string-trim
         (with-temp-buffer
           (insert-file-contents ekg-mobile-sync-token-file)
           (buffer-string))))))

(defun ekg-mobile-sync--url (path)
  (concat (string-remove-suffix "/" ekg-mobile-sync-endpoint) path))

(defun ekg-mobile-sync--request (method path &rest args)
  (let ((token (ekg-mobile-sync--token)))
    (unless token
      (error "ekg-mobile-sync: no token; set `ekg-mobile-sync-token' or %s"
             ekg-mobile-sync-token-file))
    (apply #'plz method (ekg-mobile-sync--url path)
           :headers `(("Authorization" . ,(concat "Bearer " token))
                      ("Content-Type" . "application/json"))
           :timeout 25
           :as 'string
           args)))

;;; Notes <-> mutations

(defun ekg-mobile-sync--uuid ()
  (secure-hash 'sha1 (format "%s-%s-%s" (float-time) (random) (emacs-pid))))

(defun ekg-mobile-sync--note-titles (note)
  "Return all of NOTE's titles; ekg allows a list in `:titled/title'."
  (let ((value (plist-get (ekg-note-properties note) :titled/title)))
    (cond ((stringp value) (list value))
          ((listp value) (seq-filter #'stringp value))
          (t nil))))

(defun ekg-mobile-sync--note-title (note)
  "Return NOTE's primary title, tolerating a string or a list."
  (or (car (ekg-mobile-sync--note-titles note)) ""))

(defun ekg-mobile-sync--strings (value)
  "Normalise VALUE to a vector of strings for JSON arrays."
  (cond ((null value) [])
        ((stringp value) (vector value))
        ((listp value) (vconcat (seq-filter #'stringp value)))
        (t (vector (format "%s" value)))))

(defun ekg-mobile-sync--set-org-time (props key value)
  "Set KEY to VALUE in PROPS, or remove it when VALUE is 0/nil."
  (if (and (integerp value) (> value 0))
      (plist-put props key value)
    (let (out (rest props))
      (while rest
        (let ((k (pop rest)) (v (pop rest)))
          (unless (eq k key) (push k out) (push v out))))
      (nreverse out))))

(defun ekg-mobile-sync--note-mode-name (note)
  (let ((mode (ekg-note-mode note)))
    (cond ((stringp mode) mode)
          ((symbolp mode) (symbol-name mode))
          (t "org-mode"))))

(defun ekg-mobile-sync--now ()
  (time-convert nil 'integer))

(defun ekg-mobile-sync--int (value &optional fallback)
  "Coerce VALUE to an integer timestamp for JSON, or FALLBACK (default 0)."
  (let ((v (if (consp value) (car value) value)))
    (cond ((integerp v) v)
          ((numberp v) (truncate v))
          ((and (stringp v) (string-match-p "\\`-?[0-9]+\\'" v))
           (string-to-number v))
          (t (or fallback 0)))))

(defun ekg-mobile-sync--string (value)
  "Coerce VALUE to a string for JSON, returning \"\" when nil."
  (cond ((null value) "")
        ((stringp value) value)
        (t (format "%s" value))))

(defun ekg-mobile-sync--note->mutation (id)
  "Return the mutation alist for dirty note ID, or nil when gone or invalid."
  (let* ((id (ekg-mobile-sync--key id))
         (dirty (gethash id (ekg-mobile-sync--dirty-table)))
         (base (or (gethash id (ekg-mobile-sync--revs)) ""))
         (mutation-id (ekg-mobile-sync--uuid)))
    (cond
     ((or (string-empty-p id) (> (string-bytes id) 512))
      (ekg-mobile-sync--log "skipping dirty note with invalid/oversized id (%d bytes): %.80s"
                            (string-bytes id) id)
      nil)
     ((eq dirty 'deleted)
      `(("mutation_id" . ,mutation-id)
        ("id" . ,id)
        ("base_rev" . ,base)
        ("deleted" . t)
        ("modified" . ,(ekg-mobile-sync--now))))
     (t
      (let ((note (ekg-mobile-sync--find-note id)))
        (when note
          `(("mutation_id" . ,mutation-id)
            ("id" . ,id)
            ("base_rev" . ,base)
            ("title" . ,(ekg-mobile-sync--note-title note))
            ("titles" . ,(ekg-mobile-sync--strings
                          (ekg-mobile-sync--note-titles note)))
            ("body" . ,(or (ekg-note-text note) ""))
            ("mode" . ,(ekg-mobile-sync--note-mode-name note))
            ("tags" . ,(ekg-mobile-sync--strings (ekg-note-tags note)))
            ("refs" . ,(ekg-mobile-sync--strings
                        (plist-get (ekg-note-properties note) :reffed/ref)))
            ("created" . ,(ekg-mobile-sync--int (ekg-note-creation-time note) 0))
            ("modified" . ,(ekg-mobile-sync--int (ekg-note-modified-time note)
                                                 (ekg-mobile-sync--now)))
            ("scheduled" . ,(ekg-mobile-sync--int
                            (plist-get (ekg-note-properties note) :org/scheduled) 0))
            ("deadline" . ,(ekg-mobile-sync--int
                           (plist-get (ekg-note-properties note) :org/deadline) 0))
            ("repeat_cron" . ,(ekg-mobile-sync--string (ekg-org-get-property note "REPEAT_CRON")))
            ("repeat_anchor" . ,(ekg-mobile-sync--string (ekg-org-get-property note "REPEAT_ANCHOR")))
            ("repeat_day_and" . ,(if (equal (ekg-org-get-property note "REPEAT_DAY_AND") "t") t :json-false))
            ("repeat_deadline" . ,(ekg-mobile-sync--string (ekg-org-get-property note "REPEAT_DEADLINE")))
            ("repeat_deadline_anchor" . ,(ekg-mobile-sync--string (ekg-org-get-property note "REPEAT_DEADLINE_ANCHOR")))
            ;; Omit `repeat_deadline_and' when false so older ekg-sync servers
            ;; running strict JSON decoders accept routine pushes without HTTP 400.
            ,@(when (equal (ekg-org-get-property note "REPEAT_DEADLINE_AND") "t")
                '(("repeat_deadline_and" . t)))
            ("repeat_filter" . ,(ekg-mobile-sync--string (ekg-org-get-property note "REPEAT_FILTER")))
            ("deleted" . :json-false))))))))

(defun ekg-mobile-sync--apply-cron-properties (note alist)
  "Copy REPEAT_* values from server ALIST onto NOTE."
  (dolist (pair '(("REPEAT_CRON" . repeat_cron)
                  ("REPEAT_ANCHOR" . repeat_anchor)
                  ("REPEAT_DAY_AND" . repeat_day_and)
                  ("REPEAT_DEADLINE" . repeat_deadline)
                  ("REPEAT_DEADLINE_ANCHOR" . repeat_deadline_anchor)
                  ("REPEAT_DEADLINE_AND" . repeat_deadline_and)
                  ("REPEAT_FILTER" . repeat_filter)))
    (let* ((key (car pair))
           (value (alist-get (cdr pair) alist)))
      (cond
       ((or (null value) (equal value "") (eq value :json-false))
        (ekg-org-remove-property note key))
       ((eq value t) (ekg-org-set-property note key "t"))
       (t (ekg-org-set-property note key (format "%s" value)))))))

(require 'ekg-org nil t)

;;; Applying remote notes

(defun ekg-mobile-sync--save-note-at (note modified)
  "Save NOTE while pretending MODIFIED is the current time.

`ekg-save-note' deliberately stamps modified-time with `current-time'.
A pull must preserve the server's timestamp instead of rewriting every
synced note to the moment it happened to arrive on this machine."
  (let ((epoch (or modified (ekg-mobile-sync--now))))
    (cl-letf (((symbol-function 'current-time)
               (lambda () (seconds-to-time epoch))))
      (ekg-save-note note))))

(defun ekg-mobile-sync--apply-note (note)
  "Write one note alist from the server into ekg."
  (let* ((id (alist-get 'id note))
         (deleted (eq (alist-get 'deleted note) t))
         (title (or (alist-get 'title note) ""))
         (titles (let ((value (alist-get 'titles note)))
                   (cond ((vectorp value) (append value nil))
                         ((listp value) value)
                         (t nil))))
         (titles (if titles titles (if (string-empty-p title) nil (list title))))
         (body (or (alist-get 'body note) ""))
         (mode (intern (or (alist-get 'mode note) "org-mode")))
         (tags (append (alist-get 'tags note) nil))
         (refs (append (alist-get 'refs note) nil))
         (existing (ekg-mobile-sync--find-note id))
         (ekg-mobile-sync--applying t))
    (cond
     (deleted
      (when (and existing
                 (not (member "trash" (ekg-note-tags existing))))
        (ekg-note-trash existing)))
     ((null existing)
      ;; `ekg-note-create' always stamps creation time with `current-time'.
      ;; Fake it to the server's created time; the struct's setf accessor is
      ;; not available in this build.  Save outside the let so modified time
      ;; is still "now".
      (let* ((created-at (or (alist-get 'created note) (ekg-mobile-sync--now)))
             (created
              (cl-letf (((symbol-function 'current-time)
                         (lambda () (seconds-to-time created-at))))
                (ekg-note-create
                 :id id
                 :text body
                 :mode mode
                 :tags tags
                 :properties
                 (let ((props (list :titled/title titles)))
                   (when refs (setq props (plist-put props :reffed/ref refs)))
                   (setq props (ekg-mobile-sync--set-org-time
                                props :org/scheduled
                                (alist-get 'scheduled note)))
                   (setq props (ekg-mobile-sync--set-org-time
                                props :org/deadline
                                (alist-get 'deadline note)))
                   props)))))
        (ekg-mobile-sync--apply-cron-properties created note)
        (ekg-mobile-sync--save-note-at created (alist-get 'modified note))))
     (t
      ;; The struct's (setf ekg-note-*) accessors are not available in this
      ;; ekg build, so build a fresh note object with the server fields and
      ;; let `ekg-save-note' replace the stored row.
      (let ((props (ekg-note-properties existing)))
        (setq props (plist-put props :titled/title titles))
        (setq props (plist-put props :reffed/ref refs))
        (setq props (ekg-mobile-sync--set-org-time
                     props :org/scheduled (alist-get 'scheduled note)))
        (setq props (ekg-mobile-sync--set-org-time
                     props :org/deadline (alist-get 'deadline note)))
        (let ((updated (make-ekg-note
                        :id (ekg-note-id existing)
                        :text body
                        :mode mode
                        :tags tags
                        :creation-time (ekg-note-creation-time existing)
                        :modified-time (ekg-mobile-sync--now)
                        :properties props
                        :inlines (ekg-note-inlines existing))))
          (ekg-mobile-sync--apply-cron-properties updated note)
          (ekg-mobile-sync--save-note-at updated (alist-get 'modified note))))))
    (puthash id (or (alist-get 'rev note) "") (ekg-mobile-sync--revs))
    id))

(defun ekg-mobile-sync--conflict-copy (note)
  "Save the local version of NOTE as a new `conflict'-tagged note."
  (let* ((title (ekg-mobile-sync--note-title note))
         (titles (or (ekg-mobile-sync--note-titles note) (list title)))
         (props (copy-sequence (ekg-note-properties note))))
    (setf (plist-get props :titled/title)
          (cons (format "[冲突] %s" (if (string-empty-p title) "无标题" title))
                (cdr titles)))
    (let ((copy (ekg-note-create
                 :id (ekg-mobile-sync--uuid)
                 :text (or (ekg-note-text note) "")
                 :mode (ekg-note-mode note)
                 :tags (cons ekg-mobile-sync-conflict-tag (ekg-note-tags note))
                 :properties props)))
      (ekg-save-note copy)
      (ekg-mobile-sync--log "conflict on %s: local copy kept as %s"
                            (ekg-note-id note) (ekg-note-id copy)))))

(defun ekg-mobile-sync--resolve-conflict (conflict)
  (let* ((id (alist-get 'id conflict))
         (server (alist-get 'server conflict))
         (local (ekg-mobile-sync--find-note id)))
    (when local
      (ekg-mobile-sync--conflict-copy local))
    (if server
        (ekg-mobile-sync--apply-note server)
      (remhash id (ekg-mobile-sync--revs)))
    (remhash id (ekg-mobile-sync--dirty-table))))

;;; Push

(defun ekg-mobile-sync--dirty-ids ()
  (let (ids)
    (maphash (lambda (k _) (push k ids)) (ekg-mobile-sync--dirty-table))
    ids))

(defun ekg-mobile-sync--push (done)
  "Push up to `ekg-mobile-sync--batch' dirty notes, then continue, then DONE."
  (let ((ids (seq-take (ekg-mobile-sync--dirty-ids) ekg-mobile-sync--batch)))
    (if (null ids)
        (funcall done)
      (let (mutations gone)
        (dolist (id ids)
          (let ((m (ekg-mobile-sync--note->mutation id)))
            (if m (push m mutations) (push id gone))))
        (dolist (id gone)
          (remhash id (ekg-mobile-sync--dirty-table)))
        (if (null mutations)
            (ekg-mobile-sync--push done)
          (ekg-mobile-sync--log "push %d notes" (length mutations))
          (ekg-mobile-sync--request
           'post "/v1/sync"
           :body (json-encode `(("device" . "mac")
                                ("mutations" . ,(vconcat mutations))))
           :body-type 'text
           :then (lambda (body)
                   (ekg-mobile-sync--handle-push body done))
           :else (lambda (err)
                   (ekg-mobile-sync--log-error "push" err)
                   ;; Still run DONE (pull) so a bad local dirty note never
                   ;; permanently blocks pulling remote notes from mobile.
                   (funcall done))))))))

(defun ekg-mobile-sync--handle-push (body done)
  (condition-case err
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (resp (json-read-from-string body))
             (applied (alist-get 'applied resp))
             (conflicts (alist-get 'conflicts resp)))
        (dolist (a applied)
          (let ((id (alist-get 'id a)))
            (puthash id (or (alist-get 'rev a) "") (ekg-mobile-sync--revs))
            (remhash id (ekg-mobile-sync--dirty-table))))
        (dolist (c conflicts)
          (ekg-mobile-sync--resolve-conflict c))
        (ekg-mobile-sync--state-save)
        (ekg-mobile-sync--push done))
    (error
     (ekg-mobile-sync--fail "push response" err))))

;;; Pull

(defun ekg-mobile-sync--pull ()
  (ekg-mobile-sync--log "pull since %d" (ekg-mobile-sync--cursor))
  (ekg-mobile-sync--request
   'get (format "/v1/sync?since=%d&limit=500" (ekg-mobile-sync--cursor))
   :then #'ekg-mobile-sync--handle-pull
   :else (lambda (err) (ekg-mobile-sync--fail "pull" err))))

(defun ekg-mobile-sync--handle-pull (body)
  (condition-case err
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (resp (json-read-from-string body))
             (notes (alist-get 'notes resp))
             (cursor (alist-get 'cursor resp))
             (more (eq (alist-get 'more resp) t)))
        (let ((failed nil))
          (dolist (note notes)
            (let* ((id (ekg-mobile-sync--key (alist-get 'id note)))
                   (known (gethash id (ekg-mobile-sync--revs)))
                   (rev (alist-get 'rev note)))
              ;; A locally dirty note is pushed first; the server answers with
              ;; a conflict and both sides survive.  An unchanged note is not
              ;; rewritten: saving thousands of identical notes would run
              ;; ekg's backup and hooks for nothing.
              (unless (or (gethash id (ekg-mobile-sync--dirty-table))
                          (equal known rev))
                (condition-case apply-err
                    (progn
                      (ekg-mobile-sync--apply-note note)
                      (setq ekg-mobile-sync--pulled t))
                  (error
                   (setq failed t)
                   (ekg-mobile-sync--log "apply %s failed: %s" id
                                         (error-message-string apply-err)))))))
          (if failed
              ;; Do not advance the cursor over a failed note, otherwise the
              ;; next pull silently skips its stale content forever.
              (ekg-mobile-sync--finish)
            (let ((state (ekg-mobile-sync--state-get)))
              (setf (plist-get state :cursor) cursor)
              (ekg-mobile-sync--state-save)
              (if more
                  (ekg-mobile-sync--pull)
                (ekg-mobile-sync--finish))))))
    (error
     (ekg-mobile-sync--fail "pull response" err))))

(defun ekg-mobile-sync--log-error (what err)
  (ekg-mobile-sync--log
   "%s failed: %s" what
   (if (and (fboundp 'plz-error-p) (plz-error-p err))
       (let* ((resp (ignore-errors (plz-error-response err)))
              (status (or (ignore-errors (plz-response-status resp)) "?"))
              (body (ignore-errors (string-trim (or (plz-response-body resp) "")))))
         (if (and body (not (string-empty-p body)))
             (format "%s (status %s): %.300s"
                     (or (plz-error-message err) "plz error") status body)
           (format "%s (status %s)"
                   (or (plz-error-message err) "plz error") status)))
     (format "%S" err))))

(defun ekg-mobile-sync--fail (what err)
  (ekg-mobile-sync--log-error what err)
  (ekg-mobile-sync--finish))

(defun ekg-mobile-sync--replace-edit-buffer (note)
  "Replace the current ekg-edit buffer with NOTE, preserving point."
  (let ((point (point)))
    (erase-buffer)
    (insert (ekg-insert-inlines-representation
             (ekg-note-text note) (ekg-note-inlines note)))
    (setq-local ekg-note (copy-ekg-note note)
                ekg-note-orig-note (copy-tree note)
                ekg-note-orig-id (ekg-note-id note))
    (goto-char (min point (point-max)))
    (set-buffer-modified-p nil)))

(defun ekg-mobile-sync--refresh-edit-buffers ()
  "Refresh `ekg-edit-mode' buffers from the database after a pull.
An open edit buffer is not repopulated by `ekg-edit' when it already has
content.  If a pull changes the note underneath it, the buffer keeps the old
body, and ekg's autosave can write that old body back over the remote edit.
Unmodified buffers are replaced with the remote note.  A modified buffer is
first saved as a `conflict'-tagged copy, then replaced, so neither side is
silently lost."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (bound-and-true-p ekg-edit-mode)
          (let* ((id (ignore-errors
                       (format "%s" (ekg-note-id ekg-note))))
                 (note (and id (ekg-mobile-sync--find-note id))))
            (when note
              (when (buffer-modified-p)
                (condition-case err
                    (let ((ekg-mobile-sync--applying t))
                      (ekg-note-update-from-buffer)
                      (ekg-mobile-sync--conflict-copy (copy-ekg-note ekg-note)))
                  (error
                   (ekg-mobile-sync--log
                    "backing up modified edit buffer %s failed: %s"
                    id (error-message-string err)))))
              (ekg-mobile-sync--replace-edit-buffer note))))))))


(defun ekg-mobile-sync--refresh-views ()
  "Refresh open ekg views after a pull.
Plain notes lists and edit buffers do not refresh themselves."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (derived-mode-p 'ekg-notes-mode)
                   (not (derived-mode-p 'ekg-org-view-mode)))
          (ignore-errors (ekg-notes-refresh))))))
  (ekg-mobile-sync--refresh-edit-buffers))

(defun ekg-mobile-sync--watch ()
  "Wait for a server change without polling the full sync endpoint."
  (unless (or ekg-mobile-sync--busy ekg-mobile-sync--watch
              (not (ekg-mobile-sync--token)))
    (let ((cursor (ekg-mobile-sync--cursor)))
      (setq ekg-mobile-sync--watch
            (ekg-mobile-sync--request
             'get (format "/v1/sync/wait?since=%d&limit=1&timeout=20" cursor)
             :then
             (lambda (body)
               (setq ekg-mobile-sync--watch nil)
               (let* ((json-object-type 'alist)
                      (resp (ignore-errors (json-read-from-string body)))
                      (notes (alist-get 'notes resp)))
                 (if (and notes (> (length notes) 0))
                     (ekg-mobile-sync-sync)
                   (ekg-mobile-sync--watch))))
             :else
             (lambda (_err)
               (setq ekg-mobile-sync--watch nil)
               (run-with-timer 3 nil #'ekg-mobile-sync--watch)))))))

(defun ekg-mobile-sync--finish ()
  (setq ekg-mobile-sync--busy nil)
  (ekg-mobile-sync--state-save)
  (when ekg-mobile-sync--pulled
    (setq ekg-mobile-sync--pulled nil)
    (ekg-mobile-sync--refresh-views)))

;;; Entry points

;;;###autoload
(defun ekg-mobile-sync-sync ()
  "Push local changes, then pull remote ones."
  (interactive)
  (unless ekg-mobile-sync--busy
    (setq ekg-mobile-sync--busy t
          ekg-mobile-sync--pulled nil)
    (condition-case err
        (progn
          (ekg-connect)
          (ekg-mobile-sync--push #'ekg-mobile-sync--pull))
      (error
       (ekg-mobile-sync--fail "sync" err)))))

;;;###autoload
(defun ekg-mobile-sync-seed ()
  "Mark every note dirty, then push them all (first-server-seed only)."
  (interactive)
  (ekg-connect)
  (let ((dirty (ekg-mobile-sync--dirty-table))
        (ids (triples-subjects-of-type ekg-db 'text)))
    (dolist (id ids)
      (puthash (ekg-mobile-sync--key id) t dirty))
    (ekg-mobile-sync--log "seeding %d notes" (length ids))
    (ekg-mobile-sync-sync)))

(defun ekg-mobile-sync--on-save (note)
  (unless ekg-mobile-sync--applying
    (puthash (ekg-mobile-sync--key (ekg-note-id note)) t (ekg-mobile-sync--dirty-table))
    (ekg-mobile-sync--schedule)))

(defun ekg-mobile-sync--on-delete (id)
  (unless ekg-mobile-sync--applying
    (puthash (ekg-mobile-sync--key id) 'deleted (ekg-mobile-sync--dirty-table))
    (ekg-mobile-sync--schedule)))

(defun ekg-mobile-sync--schedule ()
  (unless (timerp ekg-mobile-sync--debounce)
    (setq ekg-mobile-sync--debounce
          (run-with-timer 3 nil
                          (lambda ()
                            (setq ekg-mobile-sync--debounce nil)
                            (ekg-mobile-sync-sync))))))

(defun ekg-mobile-sync--tick ()
  (when (and (not ekg-mobile-sync--busy)
             (ekg-mobile-sync--token))
    (ekg-mobile-sync-sync)))

;;; Content-addressed attachments (`ekg-file:<sha256>')

(defconst ekg-mobile-sync--sha256-re "\\`[0-9a-f]\\{64\\}\\'"
  "Regexp matching a valid 64-character lowercase SHA-256 hex digest.")

(defun ekg-mobile-sync--mime-to-ext (mime)
  "Map HTTP Content-Type MIME string to a canonical file extension."
  (let ((clean (downcase (string-trim (car (split-string (or mime "") ";"))))))
    (pcase clean
      ("image/jpeg" ".jpg")
      ("image/png" ".png")
      ("image/webp" ".webp")
      ("image/gif" ".gif")
      ("image/heic" ".heic")
      ("image/heif" ".heif")
      ("image/svg+xml" ".svg")
      ("application/pdf" ".pdf")
      ("text/plain" ".txt")
      ("text/markdown" ".md")
      ("audio/mp4" ".m4a")
      ("audio/mpeg" ".mp3")
      ("video/mp4" ".mp4")
      (_ ""))))

(defun ekg-mobile-sync--file-mime (file)
  "Guess a MIME type for local FILE based on its extension."
  (pcase (downcase (or (file-name-extension file) ""))
    ((or "jpg" "jpeg") "image/jpeg")
    ("png" "image/png")
    ("webp" "image/webp")
    ("gif" "image/gif")
    ("heic" "image/heic")
    ("heif" "image/heif")
    ("svg" "image/svg+xml")
    ("pdf" "application/pdf")
    ("txt" "text/plain")
    ("md" "text/markdown")
    ("m4a" "audio/mp4")
    ("mp3" "audio/mpeg")
    ("mp4" "video/mp4")
    (_ "application/octet-stream")))

(defun ekg-mobile-sync--normalize-sha (path)
  "Normalize an `ekg-file:' link PATH to a lowercase 64-hex SHA-256 or nil."
  (let ((sha (downcase (string-trim (replace-regexp-in-string "\\`/+\\|\\?.*\\'" "" (or path ""))))))
    (when (string-match-p ekg-mobile-sync--sha256-re sha)
      sha)))

(defun ekg-mobile-sync--cached-file (sha)
  "Return local cached path for attachment SHA, or nil if not cached."
  (when (file-directory-p ekg-mobile-sync-files-cache-dir)
    (seq-find
     (lambda (f)
       (and (file-regular-p f)
            (not (string-suffix-p ".tmp" f))))
     (directory-files ekg-mobile-sync-files-cache-dir t
                      (concat "\\`" (regexp-quote sha) "\\(\\.[^.]+\\)?\\'")))))

(defun ekg-mobile-sync--parse-content-type (header-file)
  "Extract the last Content-Type header value from HEADER-FILE, or nil."
  (when (file-exists-p header-file)
    (with-temp-buffer
      (insert-file-contents header-file)
      (let ((mime nil))
        (goto-char (point-min))
        (while (re-search-forward "^[Cc]ontent-[Tt]ype:[[:space:]]*\\([^\\r\\n;]+\\)" nil t)
          (setq mime (string-trim (match-string 1))))
        mime))))

(defun ekg-mobile-sync-fetch-file (sha)
  "Ensure attachment SHA is downloaded to local cache and return its path."
  (let ((norm (ekg-mobile-sync--normalize-sha sha)))
    (unless norm
      (user-error "Invalid ekg-file SHA-256: %s" sha))
    (or (ekg-mobile-sync--cached-file norm)
        (let* ((token (or (ekg-mobile-sync--token)
                          (user-error "ekg-mobile-sync: missing auth token")))
               (url (ekg-mobile-sync--url (concat "/v1/files/" norm)))
               (dir (file-name-as-directory ekg-mobile-sync-files-cache-dir))
               (tmp (expand-file-name (concat norm ".tmp") dir))
               (hdr (make-temp-file "ekg-file-hdr-")))
          (make-directory dir t)
          (unwind-protect
              (let ((exit (call-process
                           "curl" nil nil nil
                           "-sS" "-f"
                           "-D" hdr
                           "-H" (concat "Authorization: Bearer " token)
                           "-o" tmp
                           url)))
                (unless (eq exit 0)
                  (ignore-errors (delete-file tmp))
                  (user-error "Failed to download ekg-file:%s (curl exit %s)" norm exit))
                (let* ((mime (ekg-mobile-sync--parse-content-type hdr))
                       (ext (ekg-mobile-sync--mime-to-ext mime))
                       (dest (expand-file-name (concat norm ext) dir)))
                  (rename-file tmp dest t)
                  dest))
            (ignore-errors (delete-file hdr))
            (when (file-exists-p tmp)
              (ignore-errors (delete-file tmp))))))))

(defun ekg-mobile-sync-upload-file (file)
  "Upload local FILE to `POST /v1/files', cache locally, and return its SHA-256."
  (let* ((abs (expand-file-name file))
         (token (or (ekg-mobile-sync--token)
                    (user-error "ekg-mobile-sync: missing auth token"))))
    (unless (file-regular-p abs)
      (user-error "File does not exist: %s" abs))
    (let* ((sha (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally abs)
                  (secure-hash 'sha256 (current-buffer))))
           (mime (ekg-mobile-sync--file-mime abs))
           (url (ekg-mobile-sync--url "/v1/files"))
           (resp-buf (generate-new-buffer " *ekg-file-upload*")))
      (unwind-protect
          (let ((exit (call-process
                       "curl" nil resp-buf nil
                       "-sS" "-f" "-X" "POST"
                       "-H" (concat "Authorization: Bearer " token)
                       "-H" (concat "Content-Type: " mime)
                       "-H" (concat "X-SHA256: " sha)
                       "--data-binary" (concat "@" abs)
                       url)))
            (unless (eq exit 0)
              (user-error "Failed to upload %s (curl exit %s)" abs exit))
            (let* ((server-sha
                    (with-current-buffer resp-buf
                      (goto-char (point-min))
                      (condition-case nil
                          (let* ((json-object-type 'alist)
                                 (data (json-read))
                                 (file-obj (alist-get 'file data)))
                            (alist-get 'sha256 file-obj))
                        (error nil))))
                   (final-sha (or (ekg-mobile-sync--normalize-sha server-sha) sha))
                   (ext (let ((e (file-name-extension abs)))
                          (if (and e (not (string-empty-p e)))
                              (concat "." (downcase e))
                            (ekg-mobile-sync--mime-to-ext mime))))
                   (dest (expand-file-name (concat final-sha ext)
                                           ekg-mobile-sync-files-cache-dir)))
              (make-directory ekg-mobile-sync-files-cache-dir t)
              (unless (file-exists-p dest)
                (copy-file abs dest t))
              final-sha))
        (kill-buffer resp-buf)))))

;;;###autoload
(defun ekg-mobile-sync-insert-file (file)
  "Upload FILE to the ekg-sync server and insert an `ekg-file:' Org link."
  (interactive "fAttach file: ")
  (let* ((sha (ekg-mobile-sync-upload-file file))
         (name (file-name-nondirectory file)))
    (insert (format "[[ekg-file:%s][%s]]" sha name))
    (message "Uploaded and inserted ekg-file:%s" sha)))

(defun ekg-mobile-sync--open-file-link (path &optional _arg)
  "Follow an `ekg-file:' Org link by fetching and opening the cached file."
  (let ((local (ekg-mobile-sync-fetch-file path)))
    (org-open-file local)))

(defun ekg-mobile-sync--file-image-data (_protocol link _description)
  "Return raw image bytes for Org inline preview of `ekg-file:' LINK."
  (condition-case err
      (when-let* ((local (ekg-mobile-sync-fetch-file link)))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally local)
          (buffer-string)))
    (error
     (ekg-mobile-sync--log "inline image %s failed: %s" link (error-message-string err))
     nil)))

(defun ekg-mobile-sync--export-file-link (path desc backend _info)
  "Export an `ekg-file:' link using its cached local file when available."
  (let* ((local (ignore-errors (ekg-mobile-sync-fetch-file path)))
         (target (or local (concat "ekg-file:" path)))
         (label (or desc path)))
    (pcase backend
      ('html (format "<a href=\"%s\">%s</a>" target label))
      ('md (format "[%s](%s)" label target))
      (_ (format "%s (%s)" label target)))))

(defun ekg-mobile-sync-register-file-link ()
  "Register the `ekg-file:' Org link type for inline preview and opening."
  (when (fboundp 'org-link-set-parameters)
    (org-link-set-parameters
     "ekg-file"
     :follow #'ekg-mobile-sync--open-file-link
     :image-data-fun #'ekg-mobile-sync--file-image-data
     :export #'ekg-mobile-sync--export-file-link)))

(with-eval-after-load 'ol
  (ekg-mobile-sync-register-file-link))

;;;###autoload
(defun ekg-mobile-sync-enable ()
  "Start mirroring ekg notes to the ekg-sync service."
  (interactive)
  (ekg-mobile-sync--state-get)
  (ekg-mobile-sync-register-file-link)
  (add-hook 'ekg-note-save-hook #'ekg-mobile-sync--on-save)
  (add-hook 'ekg-note-delete-hook #'ekg-mobile-sync--on-delete)
  (unless (timerp ekg-mobile-sync--timer)
    (setq ekg-mobile-sync--timer
          (run-with-timer 5 ekg-mobile-sync-interval #'ekg-mobile-sync--tick)))
  (ekg-mobile-sync--log "enabled (endpoint %s)" ekg-mobile-sync-endpoint))

;;;###autoload
(defun ekg-mobile-sync-disable ()
  "Stop mirroring."
  (interactive)
  (remove-hook 'ekg-note-save-hook #'ekg-mobile-sync--on-save)
  (remove-hook 'ekg-note-delete-hook #'ekg-mobile-sync--on-delete)
  (when (timerp ekg-mobile-sync--timer)
    (cancel-timer ekg-mobile-sync--timer)
    (setq ekg-mobile-sync--timer nil))
  (ekg-mobile-sync--log "disabled"))

(provide 'ekg-mobile-sync)
;;; ekg-mobile-sync.el ends here
