;;; macher-agent-locks.el --- Two-pass advisory locks and path watchers -*- lexical-binding: t; -*-

;; Author: Elijah Charles
;; Version: 0.8.3.70
;; Package-Requires: ((emacs "30.1") (macher-agent "0.8.3.70"))
;; Keywords: convenience, gptel, llm
;; URL: https://github.com/elij/macher-agent
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; Advisory re-entrant path locks and isolated multi-waiter path watchers
;; for `macher-agent-vfs'.  Actor reaping executes in two passes: Pass 1
;; atomically updates every lock, queue, and watcher table so no dying
;; actor retains ownership or membership, and Pass 2 invokes transferred
;; waiter callbacks inside error guards.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'macher-agent)

(defvar macher-agent-locks-table (make-hash-table :test 'equal)
  "Hash table mapping resource path keys to `(ACTOR-ID . REF-COUNT)'.")

(defvar macher-agent-locks-queues (make-hash-table :test 'equal)
  "Hash table mapping resource path keys to FIFO waiter lists `(ACTOR-ID . CB)'.")

(defvar macher-agent-locks-watchers (make-hash-table :test 'equal)
  "Hash table mapping resource path keys to lists of watcher plists.")

(defun macher-agent-locks--handoff-or-unlock (path)
  "Transfer PATH to the next queued waiter or unlock it atomically.
Return `(PATH NEXT-ACTOR NEXT-CB)' when transferred, or nil when unlocked."
  (let ((queue (gethash path macher-agent-locks-queues nil)))
    (if (and (consp queue) (consp (car queue)))
        (let* ((next (car queue))
               (next-actor (car next))
               (next-cb (cdr next)))
          (if (cdr queue)
              (puthash path (cdr queue) macher-agent-locks-queues)
            (remhash path macher-agent-locks-queues))
          (puthash path (cons next-actor 1) macher-agent-locks-table)
          (list path next-actor next-cb))
      (remhash path macher-agent-locks-table)
      (remhash path macher-agent-locks-queues)
      nil)))

(defun macher-agent-locks--invoke-wake (wake)
  "Invoke WAKE tuple `(PATH NEXT-ACTOR NEXT-CB)' inside an error guard.
If the callback signals an error while NEXT-ACTOR still owns PATH,
release PATH so no lock is leaked."
  (pcase-let ((`(,path ,next-actor ,next-cb) wake))
    (when (and (functionp next-cb) (not (eq next-cb #'ignore)))
      (condition-case err
          (funcall next-cb "Resource lock acquired.")
        (error
         (display-warning
          'macher-agent-locks
          (format "Lock wake callback for '%s' (%s) failed: %s"
                  path next-actor (error-message-string err))
          :warning)
         (when (equal (car-safe (gethash path macher-agent-locks-table)) next-actor)
           (macher-agent-locks-release path next-actor)))))))

(defun macher-agent-locks-acquire (path actor-id &optional callback)
  "Acquire a re-entrant advisory lock on PATH for ACTOR-ID.
When unlocked or already held by ACTOR-ID, increment the reference count,
invoke CALLBACK immediately if callable, and return t.  Otherwise queue
ACTOR-ID with CALLBACK (updating in place if already queued) and return nil."
  (cl-check-type path string)
  (when (or (string-empty-p path) (null actor-id))
    (error "Macher-Agent locks: path and actor-id are required"))
  (let* ((state (gethash path macher-agent-locks-table))
         (owner (car-safe state))
         (ref-count (or (cdr-safe state) 0)))
    (if (or (null state) (equal owner actor-id))
        (progn
          (puthash path (cons actor-id (1+ ref-count)) macher-agent-locks-table)
          (when (and (functionp callback) (not (eq callback #'ignore)))
            (funcall callback "Resource lock acquired."))
          t)
      (if (functionp callback)
          (let* ((queue (gethash path macher-agent-locks-queues nil))
                 (existing (assoc actor-id queue)))
            (if existing
                (setcdr existing callback)
              (puthash path (append queue (list (cons actor-id callback)))
                       macher-agent-locks-queues)))
        (display-warning 'macher-agent-locks
                         (format "Resource '%s' is locked by %s." path owner)
                         :warning))
      nil)))

(defun macher-agent-locks-release (path actor-id)
  "Release one reference to PATH held by ACTOR-ID.
Requires non-nil ACTOR-ID matching the current owner.  Return non-nil
when released or transferred."
  (cl-check-type path string)
  (when actor-id
    (let* ((state (gethash path macher-agent-locks-table))
           (owner (car-safe state))
           (ref-count (or (cdr-safe state) 0)))
      (when (and state (equal owner actor-id))
        (if (> ref-count 1)
            (puthash path (cons owner (1- ref-count)) macher-agent-locks-table)
          (when-let* ((wake (macher-agent-locks--handoff-or-unlock path)))
            (macher-agent-locks--invoke-wake wake)))
        t))))

(defun macher-agent-locks-reap-actor (actor-ids)
  "Reap all locks, queued requests, and watchers owned by ACTOR-IDS.
ACTOR-IDS may be a single actor identifier or a list of identifiers.
Executes Pass 1 (atomic table updates across queues, watchers, and held
locks) before Pass 2 (invoking transferred waiter callbacks)."
  (let ((actors (cl-remove-if #'null (if (listp actor-ids) actor-ids (list actor-ids)))))
    (when actors
      ;; Pass 1a: scrub dying actors from every wait queue.
      (when (hash-table-p macher-agent-locks-queues)
        (let ((empty-keys nil))
          (maphash
           (lambda (path queue)
             (when (listp queue)
               (let ((filtered (cl-remove-if (lambda (item)
                                               (member (car item) actors))
                                             queue)))
                 (if filtered
                     (puthash path filtered macher-agent-locks-queues)
                   (push path empty-keys)))))
           macher-agent-locks-queues)
          (dolist (k empty-keys)
            (remhash k macher-agent-locks-queues))))
      ;; Pass 1b: scrub dying actors from every path watcher list.
      (when (hash-table-p macher-agent-locks-watchers)
        (let ((empty-keys nil))
          (maphash
           (lambda (key watchers)
             (let ((filtered (cl-remove-if (lambda (w)
                                             (member (plist-get w :actor) actors))
                                           watchers)))
               (if filtered
                   (puthash key filtered macher-agent-locks-watchers)
                 (push key empty-keys))))
           macher-agent-locks-watchers)
          (dolist (k empty-keys)
            (remhash k macher-agent-locks-watchers))))
      ;; Pass 1c: atomically transfer or unlock every path held by dying actors.
      (let ((paths-to-release nil)
            (pending-wakes nil))
        (when (hash-table-p macher-agent-locks-table)
          (maphash
           (lambda (path state)
             (when (member (car-safe state) actors)
               (push path paths-to-release)))
           macher-agent-locks-table)
          (dolist (path paths-to-release)
            (when-let* ((wake (macher-agent-locks--handoff-or-unlock path)))
              (push wake pending-wakes))))
        ;; Pass 2: invoke queued waiter callbacks after all table state is clean.
        (dolist (wake (nreverse pending-wakes))
          (macher-agent-locks--invoke-wake wake))
        (length paths-to-release)))))

(defun macher-agent-locks--remove-watcher (watcher)
  "Mark WATCHER fired and unlink it from every registered key."
  (plist-put watcher :fired t)
  (when (hash-table-p macher-agent-locks-watchers)
    (dolist (k (plist-get watcher :keys))
      (let ((rem (delq watcher (copy-sequence (gethash k macher-agent-locks-watchers)))))
        (if rem
            (puthash k rem macher-agent-locks-watchers)
          (remhash k macher-agent-locks-watchers))))))

(defun macher-agent-locks-watch-path (keys actor-id callback)
  "Register a one-shot path watcher on KEYS for ACTOR-ID invoking CALLBACK.
KEYS may be a path string or list of alias strings.  Multiple watchers
may concurrently observe the same path.  Return a zero-arg cancel thunk."
  (cl-check-type callback function)
  (let* ((raw-keys (if (listp keys) keys (list keys)))
         (norm-keys (delete-dups
                     (cl-remove-if-not
                      (lambda (k) (and (stringp k) (not (string-empty-p k))))
                      raw-keys)))
         (watcher (list :actor actor-id :cb callback :keys norm-keys :fired nil)))
    (unless (hash-table-p macher-agent-locks-watchers)
      (setq macher-agent-locks-watchers (make-hash-table :test 'equal)))
    (dolist (k norm-keys)
      (puthash k (append (gethash k macher-agent-locks-watchers) (list watcher))
               macher-agent-locks-watchers))
    (lambda ()
      (macher-agent-locks--remove-watcher watcher))))

(defun macher-agent-locks-notify-path (keys content)
  "Wake all one-shot watchers registered under KEYS with CONTENT.
Unlinks every matched watcher before invoking callbacks inside error guards."
  (when (and (hash-table-p macher-agent-locks-watchers)
             (> (hash-table-count macher-agent-locks-watchers) 0))
    (let* ((raw-keys (if (listp keys) keys (list keys)))
           (to-fire nil))
      (dolist (k raw-keys)
        (when (stringp k)
          (dolist (w (gethash k macher-agent-locks-watchers))
            (unless (or (plist-get w :fired) (memq w to-fire))
              (push w to-fire)))))
      (when to-fire
        (setq to-fire (nreverse to-fire))
        (dolist (w to-fire)
          (macher-agent-locks--remove-watcher w))
        (let ((payload (or content "")))
          (dolist (w to-fire)
            (let ((cb (plist-get w :cb)))
              (when (functionp cb)
                (condition-case err
                    (funcall cb payload)
                  (error
                   (display-warning
                    'macher-agent-locks
                    (format "Path watcher callback failed: %s"
                            (error-message-string err))
                    :warning)))))))))))

(defun macher-agent-locks-a2a-dispatch (payload)
  "Process `ACQUIRE_LOCK' and `RELEASE_LOCK' requests from A2A PAYLOAD."
  (let* ((type (plist-get payload :type))
         (meta (plist-get payload :metadata))
         (path (or (when meta (or (plist-get meta :resource_path)
                                  (plist-get meta :resource-path)
                                  (plist-get meta :path)))
                   (plist-get payload :resource_path)
                   (plist-get payload :resource-path)
                   (plist-get payload :path)))
         (task-id (plist-get payload :task-id)))
    (when (and (stringp path) (not (string-empty-p path)))
      (cond
       ((eq type 'ACQUIRE_LOCK)
        (macher-agent-locks-acquire
         path
         (or task-id (format "anon-%s" (sxhash (list (current-time) (random)))))
         (plist-get payload :callback)))
       ((eq type 'RELEASE_LOCK)
        (macher-agent-locks-release path task-id))))))

(defun macher-agent-locks--on-kill-buffer ()
  "Reap any locks or path watchers owned by the buffer being killed."
  (when (or (> (hash-table-count macher-agent-locks-table) 0)
            (> (hash-table-count macher-agent-locks-queues) 0)
            (> (hash-table-count macher-agent-locks-watchers) 0))
    (let ((actors (delq nil (list (buffer-name (current-buffer))
                                  (bound-and-true-p macher-agent-current-task-id)))))
      (when actors
        (macher-agent-locks-reap-actor actors)))))

(defun macher-agent-locks-clear-all ()
  "Clear all lock, wait-queue, and path-watcher tables."
  (when (hash-table-p macher-agent-locks-table)
    (clrhash macher-agent-locks-table))
  (when (hash-table-p macher-agent-locks-queues)
    (clrhash macher-agent-locks-queues))
  (when (hash-table-p macher-agent-locks-watchers)
    (clrhash macher-agent-locks-watchers)))

(defun macher-agent-locks-install ()
  "Install actor-reap and buffer-kill hooks for `macher-agent-locks'."
  (add-hook 'macher-agent-actor-reap-hook #'macher-agent-locks-reap-actor)
  (add-hook 'kill-buffer-hook #'macher-agent-locks--on-kill-buffer))

(defun macher-agent-locks-uninstall ()
  "Uninstall hooks for `macher-agent-locks'."
  (remove-hook 'macher-agent-actor-reap-hook #'macher-agent-locks-reap-actor)
  (remove-hook 'kill-buffer-hook #'macher-agent-locks--on-kill-buffer))

(provide 'macher-agent-locks)
;;; macher-agent-locks.el ends here
