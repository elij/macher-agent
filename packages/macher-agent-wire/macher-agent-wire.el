;;; macher-agent-wire.el --- Lossless shadow wire buffer for Macher Agent -*- lexical-binding: t; -*-

;; Author: Elijah Charles
;; Version: 0.8.3.72
;; Package-Requires: ((emacs "30.1") (gptel "0.9.9.6") (macher-agent "0.8.3.75"))
;; Keywords: convenience, gptel, llm
;; URL: https://github.com/elij/macher-agent
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; Maintains a lossless hidden shadow wire buffer for multi-turn replay in
;; Macher Agent.  Captures provider wire entries (`thoughtSignature',
;; reasoning blocks, tool calls, and full tool results) independently of
;; visible chat buffer display settings and reconciles user edits, turn
;; deletions, branch cloning, and quantised context compaction epochs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent)

(declare-function gptel--create-prompt-buffer "gptel-request" (&optional prompt-end))
(declare-function gptel--parse-buffer "gptel-request" (backend max-entries))
(declare-function gptel--parse-list "gptel-request" (backend prompt-list))
(declare-function gptel--parse-list-and-insert "gptel-request" (prompts))
(declare-function gptel--parse-directive "gptel-request" (directive &optional raw))
(declare-function gptel--inject-prompt "gptel-request" (backend data new-prompt &optional position))
(declare-function gptel--handle-wait "gptel-request" (fsm))
(declare-function gptel--json-encode "gptel-request" (object))
(declare-function gptel--insert-response "gptel" (response info &optional raw))
(declare-function gptel-curl--stream-insert-response "gptel" (response info &optional raw))
(declare-function gptel-prompt-prefix-string "gptel" ())
(declare-function gptel-response-prefix-string "gptel" ())
(declare-function gptel-context--collect-media "gptel-context" ())

(defvar gptel-backend)
(defvar gptel-cache)
(defvar gptel-context)
(defvar gptel-include-reasoning)
(defvar gptel--num-messages-to-send)
(defvar gptel-prompt-transform-functions)
(defvar gptel-response-separator)
(defvar gptel-system-prompt)
(defvar gptel-track-response)
(defvar gptel-use-context)
(defvar gptel-use-curl)
(defvar gptel--bounds)
(defvar gptel-send--transitions)
(defvar gptel-send--handlers)

(defconst macher-agent-wire--package-dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing the `macher-agent-wire' library.")

(defun macher-agent-wire-skills-directory ()
  "Return the bundled asset root directory for `macher-agent-wire', or nil."
  (when (and macher-agent-wire--package-dir
             (or (file-directory-p (expand-file-name "skills" macher-agent-wire--package-dir))
                 (file-directory-p (expand-file-name "commands" macher-agent-wire--package-dir))))
    macher-agent-wire--package-dir))

(defgroup macher-agent-wire nil
  "Lossless shadow wire buffer integration for Macher Agent."
  :group 'macher-agent
  :prefix "macher-agent-wire-")

(funcall #'defvaralias 'macher-context-signal 'macher-agent-wire-context-signal-enabled
         "Global toggle appending cache-friendly context usage signals to user turns.")

(defcustom macher-agent-wire-context-signal-enabled nil
  "When non-nil, append a one-line context usage signal to each user prompt.
The signal is injected only into the transient transmission buffer after
the user message, preserving KV prefix caches across the system prompt
and prior turns without mutating the user's live chat buffer."
  :type 'boolean
  :group 'macher-agent-wire)

(defcustom macher-agent-wire-context-signal-threshold 0.0
  "Minimum context usage fraction (0.0 to 1.0) before emitting a signal.
When 0.0, emits the signal on every turn that has prior wire history."
  :type 'number
  :group 'macher-agent-wire)

(defvar-local macher-agent-wire--pending-context-edits nil
  "Staged context edit plan queued for commit on turn completion.")
(put 'macher-agent-wire--pending-context-edits 'permanent-local t)

(defcustom macher-agent-wire-buffer-mode t
  "When non-nil, maintain a lossless shadow wire buffer for multi-turn replay.
Captures provider wire entries (`thoughtSignature', reasoning blocks,
tool calls, and full tool results) in a hidden shadow buffer and replays
them across turns independently of user-buffer display settings such as
`gptel-include-reasoning' and `gptel-include-tool-results'.  When nil,
the shadow wire buffer is disabled and `gptel' parses the visible chat
buffer directly."
  :type 'boolean
  :group 'macher-agent-wire)

(defcustom macher-agent-wire-open-turn-horizon-enabled t
  "When non-nil, prune older in-flight tool steps when an open turn overflows.
Applies quantised epoch eviction inside `macher-agent-wire--handle-wait'
whenever a single open tool-call loop grows past
`macher-agent-get-horizon-chars', reclaiming down to the fraction left by
`macher-agent-wire-open-turn-compaction-ratio' while preserving the
active user prompt, the latest tool step, provider tool-call/result
pairing, and KV prefix caching between epochs."
  :type 'boolean
  :group 'macher-agent-wire)

(defcustom macher-agent-wire-open-turn-compaction-ratio 0.70
  "Fraction of the horizon budget reclaimed on an open-turn eviction epoch.
Under providers with steep cached-input discounts, reclaiming a larger
fraction (default 0.70, retaining roughly 30% of the open-turn budget)
minimises the uncached re-prefill penalty on epoch transitions and
extends the cached run before the next epoch.  When nil, falls back to
`macher-agent-context-compaction-ratio'."
  :type '(choice (const :tag "Use macher-agent-context-compaction-ratio" nil)
                 number)
  :group 'macher-agent-wire)

(defcustom macher-agent-wire-failed-step-max-chars 4000
  "Minimum character footprint for pruning non-latest failed open-turn steps.
When an open tool loop exceeds `macher-agent-get-horizon-chars', earlier
non-latest tool-step groups whose tool results all failed and whose wire
footprint is at least this many characters are dropped atomically before
evicting successful steps from the front.  This preserves the KV cache
prefix prior to the failed step without mutating `thoughtSignature'
payloads.  Set to nil or 0 to disable failed-step pruning."
  :type '(choice (const :tag "Disable failed-step pruning" nil) integer)
  :group 'macher-agent-wire)

(defvar-local macher-agent-wire-buffer nil
  "Hidden shadow buffer storing lossless wire entries and verbose transcripts.")
(put 'macher-agent-wire-buffer 'permanent-local t)

(defvar-local macher-agent-wire-origin-buffer nil
  "User-facing chat buffer associated with the current shadow wire buffer.")
(put 'macher-agent-wire-origin-buffer 'permanent-local t)

(defvar-local macher-agent-wire-turn-counter 0
  "Monotonic turn counter assigning `macher-agent-turn-id' values.")
(put 'macher-agent-wire-turn-counter 'permanent-local t)

(defvar-local macher-agent-wire-horizon-turn-id nil
  "Pinned truncation epoch horizon (`turn-id' integer or `(gap . span-id)').")
(put 'macher-agent-wire-horizon-turn-id 'permanent-local t)

(defvar-local macher-agent-wire-horizon-lines-deleted nil
  "Pinned truncated line count for the active quantised compaction epoch.")
(put 'macher-agent-wire-horizon-lines-deleted 'permanent-local t)

(defvar-local macher-agent-wire-dedup-turn-id nil
  "Upper `turn-id' boundary pinned for epoch wire tool-result deduplication.")
(put 'macher-agent-wire-dedup-turn-id 'permanent-local t)

(defvar-local macher-agent-wire-backend nil
  "Backend instance associated with committed spans in the shadow wire buffer.")
(put 'macher-agent-wire-backend 'permanent-local t)

(defvar-local macher-agent-wire--span-counter 0
  "Monotonic span counter inside a shadow wire buffer.")
(put 'macher-agent-wire--span-counter 'permanent-local t)

(defvar-local macher-agent-wire--last-media-hash nil
  "Hash of `gptel-context' media already injected into cached wire history.")
(put 'macher-agent-wire--last-media-hash 'permanent-local t)

(defvar-local macher-agent-wire--last-api-tokens nil
  "Last single-API-call token usage plist reported by `gptel' for this buffer.")
(put 'macher-agent-wire--last-api-tokens 'permanent-local t)

(defvar-local macher-agent-wire--last-api-tokens-stale nil
  "Non-nil when partial context edits occurred after last API token report.")
(put 'macher-agent-wire--last-api-tokens-stale 'permanent-local t)

(defvar-local macher-agent-wire--detached-ranges nil
  "List of `(BEG-MARKER . END-MARKER)' display-only ranges in `orig_buf'.
Ranges detached by `edit_context' or event-horizon advancement remain
untouched in `orig_buf' for display while `sync-spans' skips them so
detached display-only history never resurrects into `wbuf'.")
(put 'macher-agent-wire--detached-ranges 'permanent-local t)

(defvar macher-agent-wire-pending-push-prompt nil
  "Dynamically bound synthetic user prompt for an active wire-only push turn.")

(defvar macher-agent-wire-pending-prompt-suffix nil
  "Dynamically bound wire-only suffix appended to the user prompt in `temp-buf'.")

(defvar macher-agent-wire-prompt-suffix-function nil
  "Optional function `(BUF FSM)' returning a wire-only prompt suffix string.
Invoked once during FSM hijack on non-push turns so queued async push
results can be folded into user-initiated sends without mutating `orig_buf'.")

;;; Shadow Buffer Lifecycle and Inspection

(defun macher-agent-wire--clear-detached-ranges (orig-buf)
  "Detach and clear all display-only detached ranges tracked on ORIG-BUF."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (with-current-buffer orig-buf
      (dolist (pair macher-agent-wire--detached-ranges)
        (when (markerp (car-safe pair)) (set-marker (car pair) nil))
        (when (markerp (cdr-safe pair)) (set-marker (cdr pair) nil)))
      (setq-local macher-agent-wire--detached-ranges nil))))

(defun macher-agent-wire--record-detached-range (orig-buf beg end)
  "Record display-only detached range `[BEG, END)' on ORIG-BUF."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (with-current-buffer orig-buf
      (save-restriction
        (widen)
        (let* ((bpos (if (markerp beg) (and (eq (marker-buffer beg) orig-buf) (marker-position beg)) beg))
               (epos (if (markerp end) (and (eq (marker-buffer end) orig-buf) (marker-position end)) end)))
          (when (and (integerp bpos) (integerp epos))
            (let ((b (max (point-min) (min (point-max) bpos)))
                  (e (max (point-min) (min (point-max) epos))))
              (when (< b e)
                (let ((bm (set-marker (make-marker) b orig-buf))
                      (em (set-marker (make-marker) e orig-buf)))
                  (set-marker-insertion-type bm (> b (point-min)))
                  (set-marker-insertion-type em nil)
                  (push (cons bm em) macher-agent-wire--detached-ranges))))))))))

(defun macher-agent-wire--has-detached-ranges-p (orig-buf)
  "Return non-nil when ORIG-BUF tracks any non-empty detached display range."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (with-current-buffer orig-buf
      (cl-some (lambda (pair)
                 (let ((bm (car-safe pair))
                       (em (cdr-safe pair)))
                   (and (markerp bm) (markerp em)
                        (eq (marker-buffer bm) orig-buf)
                        (eq (marker-buffer em) orig-buf)
                        (< (marker-position bm) (marker-position em)))))
               macher-agent-wire--detached-ranges))))

(defun macher-agent-wire--subtract-detached-ranges (orig-buf beg end)
  "Return sub-intervals of `[BEG, END)' in ORIG-BUF outside detached ranges."
  (if (not (and (bufferp orig-buf) (buffer-live-p orig-buf) (< beg end)))
      nil
    (let* ((raw (with-current-buffer orig-buf
                  (cl-loop for pair in macher-agent-wire--detached-ranges
                           for bm = (car-safe pair)
                           for em = (cdr-safe pair)
                           when (and (markerp bm) (markerp em)
                                     (eq (marker-buffer bm) orig-buf)
                                     (eq (marker-buffer em) orig-buf)
                                     (< (marker-position bm) (marker-position em)))
                           collect (cons (marker-position bm) (marker-position em)))))
           (sorted (sort raw (lambda (a b) (< (car a) (car b)))))
           (cur beg)
           (out nil))
      (dolist (rng sorted)
        (let ((db (car rng))
              (de (cdr rng)))
          (when (and (> de cur) (< db end))
            (when (< cur db)
              (push (cons cur (min db end)) out))
            (setq cur (max cur (min de end))))))
      (when (< cur end)
        (push (cons cur end) out))
      (nreverse out))))

(defun macher-agent-wire--has-untracked-non-detached-p (orig-buf beg end)
  "Return non-nil when `[BEG, END)' in ORIG-BUF has non-blank non-detached text."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf) (< beg end))
    (with-current-buffer orig-buf
      (cl-some (lambda (iv)
                 (not (string-blank-p
                       (buffer-substring-no-properties (car iv) (cdr iv)))))
               (macher-agent-wire--subtract-detached-ranges orig-buf beg end)))))

(defun macher-agent-wire--clear-buffer-markers (wbuf &optional beg end)
  "Detach markers stored on text properties in WBUF between BEG and END."
  (when (and (bufferp wbuf) (buffer-live-p wbuf))
    (with-current-buffer wbuf
      (let ((pos (or beg (point-min)))
            (limit (or end (point-max))))
        (while (< pos limit)
          (dolist (prop '(macher-agent-orig-beg
                          macher-agent-orig-end
                          macher-agent-prompt-beg
                          macher-agent-prompt-end))
            (let ((m (get-text-property pos prop)))
              (when (markerp m)
                (set-marker m nil))))
          (setq pos (next-property-change pos wbuf limit)))))))

(defun macher-agent-wire--cleanup-buffer ()
  "Detach markers and kill the shadow wire buffer owned by `current-buffer'."
  (macher-agent-wire--clear-detached-ranges (current-buffer))
  (let ((wbuf (bound-and-true-p macher-agent-wire-buffer)))
    (setq-local macher-agent-wire-buffer nil)
    (when (and (bufferp wbuf) (buffer-live-p wbuf))
      (macher-agent-wire--clear-buffer-markers wbuf)
      (let ((kill-buffer-query-functions nil))
        (kill-buffer wbuf)))))

(defun macher-agent-wire-buffer-for (buf &optional create)
  "Return live shadow wire buffer for BUF, creating it when CREATE is non-nil."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((existing (buffer-local-value 'macher-agent-wire-buffer buf)))
      (cond
       ((and (bufferp existing) (buffer-live-p existing))
        existing)
       (create
        (let ((wbuf (generate-new-buffer
                     (format " *macher-agent-wire:%s*" (buffer-name buf)))))
          (with-current-buffer wbuf
            (fundamental-mode)
            (buffer-disable-undo)
            (setq-local bidi-display-reordering nil)
            (setq-local bidi-paragraph-direction 'left-to-right)
            (setq-local font-lock-mode nil)
            (setq-local jit-lock-mode nil)
            (setq-local gptel-track-response t)
            (setq-local macher-agent-wire-origin-buffer buf))
          (with-current-buffer buf
            (setq-local macher-agent-wire-buffer wbuf)
            (add-hook 'kill-buffer-hook #'macher-agent-wire--cleanup-buffer nil t))
          wbuf))
       (t nil)))))

(defun macher-agent-wire-has-spans-p (buf)
  "Return non-nil when BUF owns a shadow wire buffer with committed spans."
  (when-let* ((wbuf (macher-agent-wire-buffer-for buf nil)))
    (with-current-buffer wbuf
      (and (> (buffer-size) 0)
           (not (null (text-property-not-all
                       (point-min) (point-max) 'macher-agent-turn-id nil)))))))

(defun macher-agent-wire-total-chars (buf)
  "Return total wire character count tracked in shadow buffer for BUF."
  (if-let* ((wbuf (macher-agent-wire-buffer-for buf nil)))
      (with-current-buffer wbuf
        (let ((pos (point-min))
              (total 0))
          (while (< pos (point-max))
            (let ((sid (get-text-property pos 'macher-agent-span-id))
                  (next (next-single-property-change
                         pos 'macher-agent-span-id wbuf (point-max)))
                  (chars (get-text-property pos 'macher-agent-wire-chars)))
              (when (and sid (integerp chars))
                (setq total (+ total chars)))
              (setq pos next)))
          (if (> total 0) total (buffer-size))))
    0))

(defun macher-agent-wire-history-chars (buf)
  "Return history character count for BUF across visible and wire buffers."
  (max (macher-agent-default-history-chars buf)
       (macher-agent-wire-total-chars buf)))

(defun macher-agent-wire-source-buffer (orig-buf)
  "Return populated shadow wire buffer for ORIG-BUF, or ORIG-BUF itself."
  (if (and (bufferp orig-buf) (buffer-live-p orig-buf)
           (macher-agent-wire-has-spans-p orig-buf))
      (or (macher-agent-wire-buffer-for orig-buf nil) orig-buf)
    orig-buf))

(defun macher-agent-wire-has-prior-response-p (buf)
  "Return non-nil when BUF has committed wire spans or prior responses."
  (when (and (bufferp buf) (buffer-live-p buf))
    (or (macher-agent-wire-has-spans-p buf)
        (with-current-buffer buf
          (not (null (text-property-any (point-min) (point-max) 'gptel 'response)))))))

(defun macher-agent-wire--enabled-p (buf &optional info)
  "Return non-nil when shadow wire caching is enabled for BUF and FSM INFO."
  (and macher-agent-wire-buffer-mode
       (bufferp buf)
       (buffer-live-p buf)
       (or (buffer-local-value 'macher-agent-is-workspace buf)
           (and (boundp 'macher-agent-mode)
                (buffer-local-value 'macher-agent-mode buf))
           (and (macher-agent-plist-p info)
                (macher-agent-valid-context-p
                 (or (plist-get info :macher-agent-context)
                     (plist-get info :context))))
           (macher-agent-valid-context-p
            (buffer-local-value 'macher-agent-persistent-context buf)))))

(defun macher-agent-wire-deep-copy-data (obj)
  "Return an immutable deep copy of wire structure OBJ without text properties."
  (cond
   ((stringp obj) (substring-no-properties obj))
   ((vectorp obj)
    (let* ((len (length obj))
           (vec (make-vector len nil)))
      (dotimes (i len)
        (aset vec i (macher-agent-wire-deep-copy-data (aref obj i))))
      vec))
   ((consp obj)
    (let ((head nil)
          (cur obj))
      (while (consp cur)
        (push (macher-agent-wire-deep-copy-data (car cur)) head)
        (setq cur (cdr cur)))
      (let ((tail (macher-agent-wire-deep-copy-data cur)))
        (dolist (elt head tail)
          (setq tail (cons elt tail))))))
   (t obj)))

(defun macher-agent-wire-estimate-chars (entries)
  "Estimate JSON character footprint of wire ENTRIES."
  (cond
   ((null entries) 0)
   ((fboundp 'gptel--json-encode)
    (condition-case nil
        (length (gptel--json-encode (vconcat entries)))
      (error (length (prin1-to-string entries)))))
   (t (length (prin1-to-string entries)))))

(defun macher-agent-wire--normalize-text (str &optional prompt-pfx response-pfx)
  "Return whitespace-normalised canonical form of STR.
Strips optional PROMPT-PFX and RESPONSE-PFX before collapsing whitespace."
  (if (not (stringp str))
      ""
    (let ((s (string-trim str)))
      (dolist (pfx (list prompt-pfx response-pfx))
        (when (and (stringp pfx)
                   (not (string-empty-p (string-trim pfx)))
                   (string-prefix-p (string-trim pfx) s))
          (setq s (string-trim-left (substring s (length (string-trim pfx)))))))
      (when (string-match "\\`\\(?:#+\\|\\*+\\|>+\\)[ \t]+" s)
        (setq s (substring s (match-end 0))))
      (string-trim (replace-regexp-in-string "[ \t\r\n]+" " " s)))))

(defun macher-agent-wire-norm-hash (buf beg end)
  "Compute normalised content hash of BUF between BEG and END."
  (if (not (and (bufferp buf) (buffer-live-p buf)))
      (sxhash-equal "")
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let* ((b (max (point-min) (min (point-max) (if (markerp beg) (marker-position beg) beg))))
               (e (max (point-min) (min (point-max) (if (markerp end) (marker-position end) end))))
               (raw (if (< b e) (buffer-substring-no-properties b e) ""))
               (ppfx (when (fboundp 'gptel-prompt-prefix-string)
                       (ignore-errors (gptel-prompt-prefix-string))))
               (rpfx (when (fboundp 'gptel-response-prefix-string)
                       (ignore-errors (gptel-response-prefix-string)))))
          (sxhash-equal (macher-agent-wire--normalize-text raw ppfx rpfx)))))))

(defun macher-agent-wire--range-has-gptel-reply-p (beg end)
  "Return non-nil when `[BEG, END)' carries a `gptel' reply property.
Checks every property run in `[BEG, END)' for `response' or `tool'
values on the `gptel' text property."
  (let ((pos beg)
        (limit (min (point-max) end))
        (found nil))
    (while (and (not found) (< pos limit))
      (let ((prop (get-text-property pos 'gptel)))
        (if (memq (car-safe (ensure-list prop)) '(response tool))
            (setq found t)
          (setq pos (next-single-property-change pos 'gptel nil limit)))))
    found))

(defun macher-agent-wire--trailing-footer-start ()
  "Return start position of a trailing file-local variables footer, or nil.
Scans backwards from widened `point-max' for contiguous HTML
`Local Variables:' blocks, preceding `macher-agent-gptel-bounds'
comments, or a generic trailing `Local Variables: ... End:' footer
within Emacs's 3000-character end-of-file window.  Rejects candidates
overlapping `gptel' `response' or `tool' properties or free-form prose."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-max))
      (skip-chars-backward " \t\r\n")
      (let ((eof-limit (max (point-min) (- (point-max) 3000)))
            (strip-beg nil)
            (keep t))
        (while (and keep (> (point) (point-min)))
          (let ((lbeg (line-beginning-position))
                (lend (line-end-position)))
            (cond
             ((save-excursion
                (goto-char lbeg)
                (looking-at "[ \t]*<!--+[ \t]*End:[ \t]*--+>[ \t]*$"))
              (goto-char lbeg)
              (if (and (not (macher-agent-wire--range-has-gptel-reply-p lbeg lend))
                       (re-search-backward
                        "^[ \t]*<!--+[ \t]*Local Variables:[ \t]*--+>[ \t]*$"
                        (max (point-min) (- lend 262144)) t))
                  (let* ((beg (match-beginning 0))
                         (body-beg (save-excursion
                                     (goto-char (match-end 0))
                                     (forward-line 1)
                                     (point)))
                         (valid-html
                          (and (not (macher-agent-wire--range-has-gptel-reply-p beg lend))
                               (save-excursion
                                 (goto-char body-beg)
                                 (let ((ok t))
                                   (while (and ok (< (point) lbeg))
                                     (unless (looking-at "[ \t]*<!--.*--+>[ \t]*$")
                                       (setq ok nil))
                                     (forward-line 1))
                                   ok)))))
                    (if valid-html
                        (progn
                          (setq strip-beg beg)
                          (goto-char beg)
                          (skip-chars-backward " \t\r\n"))
                      (setq keep nil)))
                (setq keep nil)))
             ((save-excursion
                (goto-char lbeg)
                (looking-at "[ \t]*<!--+[ \t]*macher-agent-gptel-bounds:.*--+>[ \t]*$"))
              (if (macher-agent-wire--range-has-gptel-reply-p lbeg lend)
                  (setq keep nil)
                (setq strip-beg lbeg)
                (goto-char lbeg)
                (skip-chars-backward " \t\r\n")))
             ((and (null strip-beg)
                   (>= lbeg eof-limit)
                   (not (macher-agent-wire--range-has-gptel-reply-p lbeg lend))
                   (save-excursion
                     (goto-char lbeg)
                     (looking-at "^\\([ \t]*[^[:alnum:]\n]*\\)End:\\([^[:alnum:]\n]*\\)[ \t]*$")))
              (let* ((prefix (match-string-no-properties 1))
                     (suffix (string-trim-right (match-string-no-properties 2) "[ \t]+"))
                     (open-re (concat "^"
                                      (regexp-quote prefix)
                                      "Local Variables:"
                                      (regexp-quote suffix)
                                      "[ \t]*$")))
                (goto-char lbeg)
                (when (re-search-backward open-re eof-limit t)
                  (let* ((beg (match-beginning 0))
                         (body-beg (save-excursion
                                     (goto-char (match-end 0))
                                     (forward-line 1)
                                     (point)))
                         (valid-generic
                          (and (not (macher-agent-wire--range-has-gptel-reply-p beg lend))
                               (save-excursion
                                 (goto-char body-beg)
                                 (let ((ok t)
                                       (first-line t))
                                   (while (and ok (< (point) lbeg))
                                     (let* ((line (buffer-substring-no-properties
                                                   (line-beginning-position)
                                                   (line-end-position)))
                                            (rtrim (string-trim-right line "[ \t]+")))
                                       (if (or (string-blank-p line)
                                               (not (string-prefix-p prefix line))
                                               (not (string-suffix-p suffix rtrim))
                                               (< (length rtrim) (+ (length prefix) (length suffix))))
                                           (setq ok nil)
                                         (let ((inner (substring rtrim
                                                                 (length prefix)
                                                                 (- (length rtrim) (length suffix)))))
                                           (when (or (string-blank-p inner)
                                                     (and first-line
                                                          (not (string-match-p
                                                                "\\`[ \t]*[A-Za-z_][^ \t\n:]*:"
                                                                inner))))
                                             (setq ok nil))
                                           (setq first-line nil))))
                                     (forward-line 1))
                                   ok)))))
                    (when valid-generic
                      (setq strip-beg beg)))))
              (setq keep nil))
             (t (setq keep nil)))))
        strip-beg))))

(defun macher-agent-wire-strip-local-variables ()
  "Strip trailing file-local variables block from current wire buffer."
  (save-restriction
    (widen)
    (when-let* ((strip-beg (macher-agent-wire--trailing-footer-start)))
      (delete-region strip-beg (point-max)))))

(defun macher-agent-wire--org-preamble-end ()
  "Return end position of top-of-file Org preamble in the current buffer.
Covers leading `:PROPERTIES: ... :END:' drawers and `#+KEYWORD:' lines
before the first heading or body text.  Returns widened `point-min' when
the buffer is not in `org-mode' or has no leading preamble."
  (save-excursion
    (save-restriction
      (widen)
      (if (not (derived-mode-p 'org-mode))
          (point-min)
        (goto-char (point-min))
        (let ((case-fold-search t)
              (preamble-end (point-min))
              (keep t))
          (while (and keep (not (eobp)))
            (cond
             ((looking-at "[ \t]*$")
              (forward-line 1))
             ((and (looking-at "[ \t]*:PROPERTIES:[ \t]*$")
                   (not (memq (car-safe (ensure-list (get-text-property (point) 'gptel)))
                              '(response tool))))
              (let ((drawer-beg (point)))
                (forward-line 1)
                (if (re-search-forward "^[ \t]*:END:[ \t]*$" nil t)
                    (if (save-excursion
                          (goto-char drawer-beg)
                          (re-search-forward "^\\*+ " (match-beginning 0) t))
                        (setq keep nil)
                      (forward-line 1)
                      (setq preamble-end (point)))
                  (setq keep nil))))
             ((and (looking-at "[ \t]*#\\+[A-Za-z][A-Za-z0-9_-]*:")
                   (not (memq (car-safe (ensure-list (get-text-property (point) 'gptel)))
                              '(response tool))))
              (forward-line 1)
              (setq preamble-end (point)))
             (t
              (setq keep nil))))
          preamble-end)))))

(defun macher-agent-wire--extract-trailing-draft (raw-tail sep pfx)
  "Extract real unsent user draft text from RAW-TAIL, or return nil.
Discards whitespace and bare SEP + PFX prompt prefixes inserted by
`gptel--handle-post-insert'.  When real draft text remains, ensures it
starts with PFX without duplicating an existing prompt prefix."
  (when (and (stringp raw-tail) (not (string-blank-p raw-tail)))
    (let* ((s raw-tail)
           (pfx-str (if (stringp pfx) pfx ""))
           (pfx-trim (string-trim-right pfx-str))
           (bare-pfx-re
            (when (not (string-empty-p pfx-trim))
              (concat "\\`[ \t\r\n]*"
                      (regexp-quote pfx-trim)
                      "[ \t]*\\(?:[\r\n]+\\|\\'\\)"))))
      ;; Discard one leading sep+pfx inserted by gptel--handle-post-insert
      ;; when it stands alone on an empty line or precedes another pfx.
      (when (and (stringp sep) (not (string-empty-p pfx-str))
                 (string-prefix-p (concat sep pfx-str) s))
        (let ((after (substring s (+ (length sep) (length pfx-str)))))
          (when (or (string-blank-p after)
                    (string-prefix-p "\n" after)
                    (string-prefix-p "\r" after)
                    (string-prefix-p pfx-str after)
                    (and (not (string-empty-p pfx-trim))
                         (string-match-p
                          (concat "\\`[ \t]*" (regexp-quote pfx-trim) "\\(?:[ \t]\\|$\\)")
                          after)))
            (setq s after))))
      ;; Discard any remaining leading bare prompt-prefix-only lines
      (when bare-pfx-re
        (while (string-match bare-pfx-re s)
          (setq s (substring s (match-end 0)))))
      (setq s (replace-regexp-in-string "\\`\\(?:[ \t]*[\r\n]+\\)+" "" s))
      (setq s (replace-regexp-in-string "[\r\n]+\\'" "" s))
      (unless (string-blank-p s)
        (cond
         ((string-empty-p pfx-str) s)
         ((or (string-prefix-p pfx-str s)
              (and (not (string-empty-p pfx-trim))
                   (string-match-p
                    (concat "\\`" (regexp-quote pfx-trim) "\\(?:[ \t\r\n]\\|\\'\\)")
                    s)))
          s)
         (t (concat pfx-str s)))))))

(defun macher-agent-wire--prompt-slice-empty-p (buf beg end)
  "Return non-nil when BUF slice [BEG, END) has no prompt body text.
Ignores whitespace, leading prompt prefixes (`### ', `*** ', `> '), and
inline `@skill' directives."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((b (max (point-min) (min (point-max) beg)))
             (e (max (point-min) (min (point-max) end)))
             (raw (if (< b e) (buffer-substring-no-properties b e) "")))
        (if (string-blank-p raw)
            t
          (let* ((pfx (when (fboundp 'gptel-prompt-prefix-string)
                        (ignore-errors (gptel-prompt-prefix-string))))
                 (s (string-trim raw)))
            (when (and (stringp pfx) (not (string-empty-p pfx))
                       (string-prefix-p (string-trim-right pfx) s))
              (setq s (string-trim (substring s (length (string-trim-right pfx))))))
            (setq s (replace-regexp-in-string
                     "\\`\\(?:\\(?:#+\\|\\*+\\|>+\\)[ \t]*\\)+" "" s))
            (setq s (replace-regexp-in-string
                     "\\(?:\\`\\|[ \t\n\r]+\\)@[[:alnum:]_-]+\\b" "" s))
            (string-blank-p s)))))))

(defun macher-agent-wire-last-committed-pos (buf &optional before-pos)
  "Return largest committed position in BUF up to BEFORE-POS.
Accounts for both live anchored shadow spans and display-only detached ranges."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((limit (or before-pos (with-current-buffer buf (point-max))))
          (dead-turns (make-hash-table :test 'equal))
          (best nil))
      (when-let* ((wbuf (macher-agent-wire-buffer-for buf nil)))
        (with-current-buffer wbuf
          (let ((pos (point-min)))
            (while (< pos (point-max))
              (let ((next (next-single-property-change
                           pos 'macher-agent-span-id wbuf (point-max)))
                    (tid (get-text-property pos 'macher-agent-turn-id))
                    (kind (get-text-property pos 'macher-agent-span-kind))
                    (detached (get-text-property pos 'macher-agent-wire-detached))
                    (end-m (get-text-property pos 'macher-agent-orig-end))
                    (beg-m (get-text-property pos 'macher-agent-orig-beg))
                    (nonempty (get-text-property pos 'macher-agent-orig-nonempty))
                    (nhash (get-text-property pos 'macher-agent-norm-hash)))
                (when (and (not detached)
                           tid (memq kind '(user-prompt gap))
                           nonempty
                           (or (not (and (markerp beg-m) (markerp end-m)
                                         (eq (marker-buffer beg-m) buf)
                                         (eq (marker-buffer end-m) buf)))
                               (let* ((b (marker-position beg-m))
                                      (e (marker-position end-m))
                                      (cur-h (and (< b e) (macher-agent-wire-norm-hash buf b e))))
                                 (or (>= b e)
                                     (eql cur-h (sxhash-equal ""))
                                     (and (not (eql cur-h nhash))
                                          (macher-agent-wire--prompt-slice-empty-p buf b e))))))
                  (puthash tid t dead-turns))
                (when (and (not detached)
                           (not (and tid (gethash tid dead-turns)))
                           (markerp end-m)
                           (eq (marker-buffer end-m) buf)
                           (<= (marker-position end-m) limit)
                           (or (not nonempty)
                               (and (markerp beg-m)
                                    (< (marker-position beg-m) (marker-position end-m)))))
                  (let ((ep (marker-position end-m)))
                    (when (or (null best) (> ep best))
                      (setq best ep))))
                (setq pos next))))))
      (with-current-buffer buf
        (dolist (pair macher-agent-wire--detached-ranges)
          (let ((bm (car-safe pair))
                (em (cdr-safe pair)))
            (when (and (markerp bm) (markerp em)
                       (eq (marker-buffer bm) buf)
                       (eq (marker-buffer em) buf)
                       (< (marker-position bm) (marker-position em))
                       (<= (marker-position em) limit))
              (let ((ep (marker-position em)))
                (when (or (null best) (> ep best))
                  (setq best ep)))))))
      best)))

(defun macher-agent-wire-push-insert-position (buf)
  "Return `(POS . HAS-TRAILING-P)' for inserting a push reply above any draft.
POS is the committed conversation end in BUF; HAS-TRAILING-P is non-nil when
non-blank text (such as an unsent user draft or prompt prefix) follows POS."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((committed (macher-agent-wire-last-committed-pos buf (point-max)))
             (resp-end
              (unless committed
                (save-excursion
                  (goto-char (point-max))
                  (let ((found nil))
                    (while (and (not found) (> (point) (point-min)))
                      (let ((prev (previous-single-property-change (point) 'gptel buf (point-min))))
                        (when (eq (get-text-property prev 'gptel) 'response)
                          (setq found (point)))
                        (goto-char prev)))
                    found))))
             (pos (or committed resp-end (point-min)))
             (tail (buffer-substring-no-properties pos (point-max)))
             (has-trailing (not (string-blank-p tail))))
        (cons pos has-trailing)))))

(defun macher-agent-wire-prepare-push-position (buf)
  "Prepare an insertion marker in BUF above any unsent user draft.
Returns `(:position MARKER :in-place IN-PLACE)' without altering any draft
text or moving point when point is inside the draft."
  (when-let* ((res (macher-agent-wire-push-insert-position buf)))
    (let* ((pos (car res))
           (has-trailing (cdr res)))
      (with-current-buffer buf
        (let ((saved-pt (copy-marker (point) t)))
          (unwind-protect
              (let ((inhibit-read-only t))
                (goto-char pos)
                (when (> pos (point-min))
                  (let ((sep (cond
                              ((looking-back "\n\n" (max (point-min) (- pos 2))) "")
                              ((eq (char-before pos) ?\n) "\n")
                              (t "\n\n"))))
                    (unless (string-empty-p sep)
                      (let ((sb (point)))
                        (insert sep)
                        (add-text-properties sb (point)
                                             '(gptel ignore rear-nonsticky (gptel)))))))
                (let ((ins-pos (point)))
                  (when (and has-trailing
                             (not (looking-at "\n\n")))
                    (let ((sep (if (looking-at "\n") "\n" "\n\n")))
                      (save-excursion
                        (let ((sb (point)))
                          (insert sep)
                          (add-text-properties sb (point)
                                               '(gptel ignore rear-nonsticky (gptel)))))))
                  (let ((m (set-marker (make-marker) ins-pos buf)))
                    (set-marker-insertion-type m nil)
                    (list :position m :in-place has-trailing))))
            (goto-char (marker-position saved-pt))
            (set-marker saved-pt nil)))))))

(defun macher-agent-wire-send-push-turn (buf push-prompt &rest request-args)
  "Send a wire-only async push turn for BUF with PUSH-PROMPT above any draft.
Optional REQUEST-ARGS are forwarded to `gptel-request'.  Any unsent user
draft below the committed conversation end remains untouched in BUF."
  (when (and (bufferp buf) (buffer-live-p buf) (stringp push-prompt))
    (when-let* ((prep (macher-agent-wire-prepare-push-position buf)))
      (let ((pos-m (plist-get prep :position))
            (in-place (plist-get prep :in-place))
            (fsm (or (plist-get request-args :fsm)
                     (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                     :handlers (copy-alist gptel-send--handlers)))))
        (with-current-buffer buf
          (save-excursion
            (goto-char (marker-position pos-m))
            (let ((macher-agent-wire-pending-push-prompt push-prompt))
              (apply #'gptel-request nil
                     :buffer buf
                     :position pos-m
                     :in-place in-place
                     :fsm fsm
                     :stream (if (plist-member request-args :stream)
                                 (plist-get request-args :stream)
                               gptel-stream)
                     :transforms (if (plist-member request-args :transforms)
                                     (plist-get request-args :transforms)
                                   gptel-prompt-transform-functions)
                     (cl-loop for (k v) on request-args by #'cddr
                              unless (memq k '(:buffer :position :in-place :fsm :stream :transforms))
                              append (list k v))))))))))

;;; Shadow Transcript Appenders and Callback Wrapper

(defun macher-agent-wire--shadow-close-reasoning-fence (wbuf fsm)
  "Close an open reasoning fence in shadow buffer WBUF for FSM."
  (when (and fsm (bufferp wbuf) (buffer-live-p wbuf))
    (let ((info (gptel-fsm-info fsm)))
      (when (and (macher-agent-plist-p info)
                 (plist-get info :macher-agent-shadow-in-reasoning))
        (with-current-buffer wbuf
          (let ((inhibit-read-only t)
                (inhibit-modification-hooks t)
                (pt (point-max)))
            (save-excursion
              (goto-char pt)
              (unless (eq (char-before) ?\n)
                (insert "\n"))
              (insert "```\n\n")
              (put-text-property pt (point) 'gptel 'ignore))))
        (setq info (plist-put info :macher-agent-shadow-in-reasoning nil))
        (macher-agent-set-fsm-info fsm info)))))

(defun macher-agent-wire--close-open-visible-reasoning (fsm target-buf)
  "Close any unclosed streaming reasoning fence for FSM in TARGET-BUF.
Guards against OpenAI-compatible streaming backends emitting reasoning
directly into a tool call without a text delta (leaving `:reasoning-block'
in state `in' across `TRET' -> `WAIT' or `DONE')."
  (when (and fsm (fboundp 'gptel-fsm-info)
             (bufferp target-buf) (buffer-live-p target-buf))
    (let* ((info (gptel-fsm-info fsm))
           (wbuf (macher-agent-wire-buffer-for target-buf nil)))
      (when wbuf
        (macher-agent-wire--shadow-close-reasoning-fence wbuf fsm))
      (when (and (macher-agent-plist-p info)
                 (eq (plist-get info :reasoning-block) 'in)
                 (markerp (plist-get info :reasoning-marker))
                 (eq (marker-buffer (plist-get info :reasoning-marker)) target-buf))
        (let ((cb (plist-get info :callback)))
          (when (functionp cb)
            (funcall cb '(reasoning . t) info)))
        (let ((upd (copy-sequence (gptel-fsm-info fsm))))
          (setq upd (plist-put upd :reasoning-block 'done))
          (macher-agent-set-fsm-info fsm upd)
          (setf (gptel-fsm-info fsm) upd))))))

(defun macher-agent-wire--shadow-append-reasoning (wbuf fsm chunk)
  "Append reasoning CHUNK into shadow buffer WBUF for FSM."
  (when (and (bufferp wbuf) (buffer-live-p wbuf))
    (if (eq chunk t)
        (macher-agent-wire--shadow-close-reasoning-fence wbuf fsm)
      (when (and (stringp chunk) (not (string-empty-p chunk)))
        (let ((info (and fsm (gptel-fsm-info fsm))))
          (with-current-buffer wbuf
            (let ((inhibit-read-only t)
                  (inhibit-modification-hooks t)
                  (pt (point-max)))
              (save-excursion
                (goto-char pt)
                (unless (and (macher-agent-plist-p info)
                             (plist-get info :macher-agent-shadow-in-reasoning))
                  (unless (or (bobp) (eq (char-before) ?\n))
                    (insert "\n"))
                  (insert "``` reasoning\n")
                  (when (macher-agent-plist-p info)
                    (setq info (plist-put info :macher-agent-shadow-in-reasoning t))
                    (macher-agent-set-fsm-info fsm info)))
                (insert (substring-no-properties chunk))
                (put-text-property pt (point) 'gptel 'ignore)))))))))

(defun macher-agent-wire--shadow-append-tool-results (wbuf fsm tool-results info)
  "Append formatted TOOL-RESULTS into shadow buffer WBUF for FSM using INFO."
  (when (and (bufferp wbuf) (buffer-live-p wbuf) (listp tool-results) tool-results)
    (macher-agent-wire--shadow-close-reasoning-fence wbuf fsm)
    (let ((tool-use (and (macher-agent-plist-p info) (plist-get info :tool-use)))
          (used-ids (make-hash-table :test 'equal)))
      (with-current-buffer wbuf
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (save-excursion
            (goto-char (point-max))
            (pcase-dolist (`(,tool ,args ,result) tool-results)
              (let* ((name (or (and (gptel-tool-p tool) (gptel-tool-name tool))
                               (macher-agent-canonical-tool-name tool)
                               "unknown_tool"))
                     (matched-tu
                      (or (cl-find-if
                           (lambda (tu)
                             (and (equal (plist-get tu :name) name)
                                  (equal (plist-get tu :args) args)
                                  (not (and (plist-get tu :id)
                                            (gethash (plist-get tu :id) used-ids)))))
                           tool-use)
                          (cl-find-if
                           (lambda (tu)
                             (and (equal (plist-get tu :name) name)
                                  (not (and (plist-get tu :id)
                                            (gethash (plist-get tu :id) used-ids)))))
                           tool-use)))
                     (id (and (listp matched-tu) (plist-get matched-tu :id)))
                     (call-str (prin1-to-string `(:name ,name :args ,args)))
                     (res-str (if (stringp result)
                                  (substring-no-properties result)
                                (format "%s" (or result ""))))
                     (head-str (truncate-string-to-width
                                (string-replace "\n" " " (format "(%s %S)" name args))
                                80 0 nil " ...)"))
                     (f1-beg nil)
                     (body-beg nil)
                     (f2-beg nil))
                (when id (puthash id t used-ids))
                (unless (or (bobp) (eq (char-before) ?\n))
                  (insert "\n"))
                (setq f1-beg (point))
                (insert (format "``` tool %s" head-str))
                (put-text-property f1-beg (point) 'gptel 'ignore)
                (setq body-beg (point))
                (insert "\n" call-str "\n\n" res-str)
                (put-text-property body-beg (point) 'gptel (cons 'tool id))
                (setq f2-beg (point))
                (insert "\n```\n\n")
                (put-text-property f2-beg (point) 'gptel 'ignore)))
            (when (and fsm (macher-agent-plist-p info))
              (let* ((cur-info (gptel-fsm-info fsm))
                     (cur-data (and (macher-agent-plist-p cur-info)
                                    (plist-get cur-info :data)))
                     (post-tret-len (length (macher-agent-existing-prompts-from-data cur-data))))
                (setq cur-info (plist-put cur-info :macher-agent-wire-shadow-tools-end (point)))
                (setq cur-info (plist-put cur-info :macher-agent-wire-shadow-final-written nil))
                (setq cur-info (plist-put cur-info :macher-agent-wire-wait-len post-tret-len))
                (macher-agent-set-fsm-info fsm cur-info)))))))))

(defun macher-agent-wire--shadow-append-response-chunk (wbuf fsm text)
  "Append assistant response TEXT into shadow buffer WBUF for FSM."
  (when (and (bufferp wbuf) (buffer-live-p wbuf)
             (stringp text) (not (string-empty-p text)))
    (macher-agent-wire--shadow-close-reasoning-fence wbuf fsm)
    (with-current-buffer wbuf
      (let ((inhibit-read-only t)
            (inhibit-modification-hooks t)
            (pt (point-max)))
        (save-excursion
          (goto-char pt)
          (insert (substring-no-properties text))
          (put-text-property pt (point) 'gptel 'response))))
    (when fsm
      (let ((cur-info (gptel-fsm-info fsm)))
        (when (macher-agent-plist-p cur-info)
          (setq cur-info (plist-put cur-info :macher-agent-wire-shadow-final-written t))
          (macher-agent-set-fsm-info fsm cur-info))))))

(defun macher-agent-wire--make-wrapped-callback (actual-fsm target-buf inner-cb)
  "Build wire-recording FSM callback wrapping INNER-CB for ACTUAL-FSM.
Records reasoning, tool results, and response chunks into the shadow
wire buffer owned by TARGET-BUF."
  (lambda (&rest cb-args)
    (let* ((first-arg (car cb-args))
           (cb-info (cadr cb-args))
           (fsm-info (and actual-fsm (fboundp 'gptel-fsm-info)
                          (ignore-errors (gptel-fsm-info actual-fsm))))
           (eff-info (if (macher-agent-plist-p fsm-info) fsm-info cb-info))
           (wire-active (and target-buf
                             (macher-agent-wire--enabled-p target-buf eff-info)
                             (macher-agent-plist-p eff-info)
                             (plist-get eff-info :macher-agent-turn-started)
                             (not (plist-get eff-info :macher-agent-wire-turn-invalidated))))
           (wbuf (when wire-active
                   (macher-agent-wire-buffer-for target-buf t))))
      (cond
       ((and (consp first-arg) (eq (car first-arg) 'reasoning))
        (when wbuf
          (macher-agent-wire--shadow-append-reasoning wbuf actual-fsm (cdr first-arg)))
        (when (or (not wire-active)
                  (and (buffer-live-p target-buf)
                       (with-current-buffer target-buf
                         (bound-and-true-p gptel-include-reasoning))))
          (let* ((chunk (cdr first-arg))
                 (inc-r (or (and (macher-agent-plist-p cb-info)
                                 (plist-get cb-info :include-reasoning))
                            (and (macher-agent-plist-p eff-info)
                                 (plist-get eff-info :include-reasoning))))
                 (tm (or (and (macher-agent-plist-p cb-info)
                              (plist-get cb-info :tracking-marker))
                         (and (macher-agent-plist-p eff-info)
                              (plist-get eff-info :tracking-marker))))
                 (rm (or (and (macher-agent-plist-p cb-info)
                              (plist-get cb-info :reasoning-marker))
                         (and (macher-agent-plist-p eff-info)
                              (plist-get eff-info :reasoning-marker))))
                 (pm (or (and (macher-agent-plist-p cb-info)
                              (plist-get cb-info :position))
                         (and (macher-agent-plist-p eff-info)
                              (plist-get eff-info :position))))
                 (rm-live (and (markerp rm) (eq (marker-buffer rm) target-buf)))
                 (drop-spurious-close
                  (and wire-active
                       (eq chunk t)
                       (not (stringp inc-r))
                       (not rm-live))))
            (unless drop-spurious-close
              (when (and (stringp chunk)
                         (not (string-empty-p chunk))
                         (buffer-live-p target-buf)
                         (not (stringp inc-r)))
                (let ((ins-m (cond
                              ((and (markerp tm) (eq (marker-buffer tm) target-buf)) tm)
                              ((and (markerp pm) (eq (marker-buffer pm) target-buf)
                                    (or (and (macher-agent-plist-p cb-info) (plist-get cb-info :in-place))
                                        (and (macher-agent-plist-p eff-info) (plist-get eff-info :in-place))))
                               pm)
                              (t nil))))
                  (when (and ins-m
                             (not (and rm-live
                                       (= (marker-position rm) (marker-position ins-m)))))
                    (with-current-buffer target-buf
                      (save-excursion
                        (let ((inhibit-read-only t)
                              (pos (marker-position ins-m)))
                          (when (> pos (point-min))
                            (goto-char pos)
                            (unless (looking-back "\n\n" (max (point-min) (- pos 2)))
                              (let ((sep (if (eq (char-before pos) ?\n) "\n" "\n\n"))
                                    (sb pos))
                                (insert sep)
                                (add-text-properties sb (point)
                                                     '(gptel ignore rear-nonsticky (gptel)))
                                (when (< (marker-position ins-m) (point))
                                  (set-marker ins-m (point))))))))))))
              (apply inner-cb cb-args)))))
       ((and (consp first-arg) (eq (car first-arg) 'tool-result))
        (let ((raw-tr (cdr first-arg)))
          (when wbuf
            (macher-agent-wire--shadow-append-tool-results wbuf actual-fsm raw-tr cb-info))
          (apply inner-cb cb-args)
          (when (and wire-active actual-fsm (buffer-live-p target-buf))
            (let* ((cur-info (gptel-fsm-info actual-fsm))
                   (tm (and (macher-agent-plist-p cur-info)
                            (plist-get cur-info :tracking-marker)))
                   (pm (and (macher-agent-plist-p cur-info)
                            (plist-get cur-info :position)))
                   (orig-tend (cond
                               ((and (markerp tm) (eq (marker-buffer tm) target-buf))
                                (marker-position tm))
                               ((and (markerp pm) (eq (marker-buffer pm) target-buf))
                                (marker-position pm))
                               (t nil))))
              (when (and orig-tend (macher-agent-plist-p cur-info))
                (setq cur-info (plist-put cur-info :macher-agent-orig-tools-end orig-tend))
                (macher-agent-set-fsm-info actual-fsm cur-info))))))
       ((stringp first-arg)
        (when (and wbuf (null (nth 2 cb-args)))
          (macher-agent-wire--shadow-append-response-chunk wbuf actual-fsm first-arg))
        (apply inner-cb cb-args))
       (t
        (when wbuf
          (macher-agent-wire--shadow-close-reasoning-fence wbuf actual-fsm))
        (apply inner-cb cb-args))))))

;;; Shadow Span Parsing, Reconciliation, and Deduplication

(defun macher-agent-wire--parse-buffer-slice (buf beg end backend &optional strip-skills orig-ref-buf id-tables-cell)
  "Parse BUF between BEG and END into BACKEND prompts.
When STRIP-SKILLS is non-nil, strip inline `@skill' tags relative to
ORIG-REF-BUF.  When ID-TABLES-CELL is a cons cell, store `(COUNTS . USED)'
in its car."
  (when (and (bufferp buf) (buffer-live-p buf)
             backend (fboundp 'gptel--create-prompt-buffer))
    (with-current-buffer buf
      (let ((b (max (point-min) (min (point-max) beg)))
            (e (max (point-min) (min (point-max) end))))
        (when (and (< b e)
                   (not (string-blank-p (buffer-substring-no-properties b e))))
          (save-excursion
            (save-restriction
              (narrow-to-region b e)
              (goto-char (point-max))
              (let* ((mark-active nil)
                     (copy-buf (gptel--create-prompt-buffer (point))))
                (unwind-protect
                    (with-current-buffer copy-buf
                      (macher-agent-wire-strip-local-variables)
                      (when strip-skills
                        (macher-agent-extract-inline-skills
                         (point-min) (or orig-ref-buf buf)))
                      (let ((tables (macher-agent-assign-missing-buffer-tool-ids)))
                        (when (consp id-tables-cell)
                          (setcar id-tables-cell tables)))
                      (setq-local gptel-track-response t)
                      (setq-local gptel-backend backend)
                      (goto-char (point-max))
                      (unless (string-blank-p
                               (buffer-substring-no-properties (point-min) (point-max)))
                        (gptel--parse-buffer backend nil)))
                  (when (buffer-live-p copy-buf)
                    (kill-buffer copy-buf)))))))))))

(defun macher-agent-wire-collect-spans (wbuf)
  "Scan shadow wire buffer WBUF and return ordered list of span plists."
  (when (and (bufferp wbuf) (buffer-live-p wbuf))
    (with-current-buffer wbuf
      (let ((pos (point-min))
            (spans nil))
        (while (< pos (point-max))
          (let ((sid (get-text-property pos 'macher-agent-span-id))
                (next (next-single-property-change
                       pos 'macher-agent-span-id wbuf (point-max))))
            (when sid
              (push (list :span-id sid
                          :turn-id (get-text-property pos 'macher-agent-turn-id)
                          :kind (get-text-property pos 'macher-agent-span-kind)
                          :entries (get-text-property pos 'macher-agent-wire-entries)
                          :backend-type (get-text-property pos 'macher-agent-wire-backend-type)
                          :chars (or (get-text-property pos 'macher-agent-wire-chars) 0)
                          :orig-beg (get-text-property pos 'macher-agent-orig-beg)
                          :orig-end (get-text-property pos 'macher-agent-orig-end)
                          :prompt-beg (get-text-property pos 'macher-agent-prompt-beg)
                          :prompt-end (get-text-property pos 'macher-agent-prompt-end)
                          :detached (get-text-property pos 'macher-agent-wire-detached)
                          :nonempty (get-text-property pos 'macher-agent-orig-nonempty)
                          :norm-hash (get-text-property pos 'macher-agent-norm-hash)
                          :sbeg pos
                          :send next)
                    spans))
            (setq pos next)))
        (nreverse spans)))))

(defun macher-agent-wire--find-shadow-span-bounds (wbuf span-id)
  "Return live `(SBEG . SEND)' bounds for SPAN-ID in shadow buffer WBUF."
  (when (and span-id (bufferp wbuf) (buffer-live-p wbuf))
    (with-current-buffer wbuf
      (let ((pos (point-min))
            (found nil))
        (while (and (not found) (< pos (point-max)))
          (let ((sid (get-text-property pos 'macher-agent-span-id))
                (next (next-single-property-change
                       pos 'macher-agent-span-id wbuf (point-max))))
            (when (eql sid span-id)
              (setq found (cons pos next)))
            (setq pos next)))
        found))))

(defun macher-agent-wire--prune-shadow-spans (wbuf spans &optional orig-buf)
  "Delete SPANS from shadow wire buffer WBUF and detach unreferenced markers.
When ORIG-BUF (or `macher-agent-wire-origin-buffer') is live and any
span is removed, run `macher-agent-wire-invalidated-hook' with `pruned'."
  (when (and spans (bufferp wbuf) (buffer-live-p wbuf))
    (let ((target-orig (or orig-buf
                           (buffer-local-value 'macher-agent-wire-origin-buffer wbuf)))
          (removed nil))
      (with-current-buffer wbuf
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t)
              (candidate-markers nil)
              (still-used (make-hash-table :test 'eq))
              (ranges nil))
          (let ((seen-sids (make-hash-table :test 'eql)))
            (dolist (sp spans)
              (let ((sid (plist-get sp :span-id)))
                (unless (and sid (gethash sid seen-sids))
                  (when sid (puthash sid t seen-sids))
                  (let* ((live (when sid
                                 (macher-agent-wire--find-shadow-span-bounds wbuf sid)))
                         (sb (max (point-min) (min (point-max)
                                                   (or (car-safe live) (plist-get sp :sbeg)))))
                         (se (max (point-min) (min (point-max)
                                                   (or (cdr-safe live) (plist-get sp :send))))))
                    (when (< sb se)
                      (push (cons sb se) ranges)))))))
          (setq ranges (sort (delete-dups ranges)
                             (lambda (a b) (> (car a) (car b)))))
          (dolist (rng ranges)
            (let ((sb (max (point-min) (min (point-max) (car rng))))
                  (se (max (point-min) (min (point-max) (cdr rng)))))
              (when (< sb se)
                (setq removed t)
                (let ((pos sb))
                  (while (< pos se)
                    (dolist (prop '(macher-agent-orig-beg
                                    macher-agent-orig-end
                                    macher-agent-prompt-beg
                                    macher-agent-prompt-end))
                      (let ((m (get-text-property pos prop)))
                        (when (markerp m)
                          (push m candidate-markers))))
                    (setq pos (next-property-change pos wbuf se))))
                (delete-region sb se))))
          (when candidate-markers
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (dolist (prop '(macher-agent-orig-beg
                                macher-agent-orig-end
                                macher-agent-prompt-beg
                                macher-agent-prompt-end))
                  (let ((m (get-text-property pos prop)))
                    (when (markerp m)
                      (puthash m t still-used))))
                (setq pos (next-property-change pos wbuf (point-max)))))
            (dolist (m candidate-markers)
              (unless (gethash m still-used)
                (set-marker m nil))))))
      (when (and removed (bufferp target-orig) (buffer-live-p target-orig))
        (unless (macher-agent-wire-has-spans-p target-orig)
          (with-current-buffer target-orig
            (setq-local macher-agent-wire-horizon-turn-id nil)
            (setq-local macher-agent-wire-horizon-lines-deleted nil)
            (setq-local macher-agent-wire-dedup-turn-id nil)))
        (run-hook-with-args 'macher-agent-wire-invalidated-hook target-orig 'pruned)))))

(defun macher-agent-wire--insert-slice-with-shadow-props (wbuf orig-buf beg end kind)
  "Insert ORIG-BUF `[BEG, END)' text into WBUF at point for span KIND.
Preserves `gptel' response/tool semantics and ensures trailing newline
separation.  Returns `(INS-BEG . INS-END)' in WBUF."
  (let* ((raw-str (with-current-buffer orig-buf
                    (let ((b (max (point-min) (min (point-max) beg)))
                          (e (max (point-min) (min (point-max) end))))
                      (if (< b e) (buffer-substring b e) ""))))
         (trimmed (string-trim-right raw-str))
         (is-resp-kind (memq kind '(model-final tool-step)))
         (ins-beg nil)
         (ins-end nil))
    (with-current-buffer wbuf
      (setq ins-beg (point))
      (unless (string-empty-p trimmed)
        (insert trimmed)
        (let ((pos ins-beg)
              (lim (point)))
          (while (< pos lim)
            (let ((gp (get-text-property pos 'gptel))
                  (next (next-single-property-change pos 'gptel wbuf lim)))
              (cond
               ((eq kind 'user-prompt)
                (set-text-properties pos next nil))
               (is-resp-kind
                (if (or (eq gp 'ignore) (and (consp gp) (eq (car gp) 'tool)))
                    (set-text-properties pos next (list 'gptel gp))
                  (set-text-properties pos next '(gptel response))))
               (t
                (if (or (eq gp 'response)
                        (eq gp 'ignore)
                        (and (consp gp) (eq (car gp) 'tool)))
                    (set-text-properties pos next (list 'gptel gp))
                  (set-text-properties pos next nil))))
              (setq pos next)))))
      (let ((sep-start (point)))
        (insert "\n\n")
        (if is-resp-kind
            (set-text-properties sep-start (point) '(gptel ignore))
          (set-text-properties sep-start (point) nil)))
      (setq ins-end (point)))
    (cons ins-beg ins-end)))

(defun macher-agent-wire--update-shadow-span (wbuf span new-entries new-hash backend-type &optional orig-buf)
  "Update SPAN in WBUF with edited ORIG-BUF text and NEW-ENTRIES.
Stores NEW-HASH and BACKEND-TYPE on the updated span."
  (when (and (bufferp wbuf) (buffer-live-p wbuf))
    (let* ((target-orig (or orig-buf
                            (buffer-local-value 'macher-agent-wire-origin-buffer wbuf)))
           (live (when-let* ((sid (plist-get span :span-id)))
                   (macher-agent-wire--find-shadow-span-bounds wbuf sid)))
           (copied (macher-agent-wire-deep-copy-data new-entries))
           (updated nil))
      (with-current-buffer wbuf
        (let* ((inhibit-read-only t)
               (inhibit-modification-hooks t)
               (sb (max (point-min) (min (point-max)
                                         (or (car-safe live) (plist-get span :sbeg)))))
               (se (max (point-min) (min (point-max)
                                         (or (cdr-safe live) (plist-get span :send))))))
          (when (< sb se)
            (let* ((sid (or (plist-get span :span-id)
                            (get-text-property sb 'macher-agent-span-id)))
                   (tid (or (plist-get span :turn-id)
                            (get-text-property sb 'macher-agent-turn-id)))
                   (kind (or (plist-get span :kind)
                             (get-text-property sb 'macher-agent-span-kind)))
                   (ob-m (or (plist-get span :orig-beg)
                             (get-text-property sb 'macher-agent-orig-beg)))
                   (oe-m (or (plist-get span :orig-end)
                             (get-text-property sb 'macher-agent-orig-end)))
                   (pb-m (or (plist-get span :prompt-beg)
                             (get-text-property sb 'macher-agent-prompt-beg)))
                   (pe-m (or (plist-get span :prompt-end)
                             (get-text-property sb 'macher-agent-prompt-end)))
                   (nonempty (not (eql new-hash (sxhash-equal ""))))
                   (span-props
                    (append
                     (list 'macher-agent-span-id sid
                           'macher-agent-turn-id tid
                           'macher-agent-span-kind kind
                           'macher-agent-wire-entries copied
                           'macher-agent-norm-hash new-hash
                           'macher-agent-wire-backend-type backend-type
                           'macher-agent-wire-chars (macher-agent-wire-estimate-chars copied)
                           'macher-agent-orig-beg ob-m
                           'macher-agent-orig-end oe-m
                           'macher-agent-orig-nonempty nonempty)
                     (when pb-m (list 'macher-agent-prompt-beg pb-m))
                     (when pe-m (list 'macher-agent-prompt-end pe-m)))))
              (if (and (bufferp target-orig) (buffer-live-p target-orig)
                       (markerp ob-m) (markerp oe-m)
                       (eq (marker-buffer ob-m) target-orig)
                       (eq (marker-buffer oe-m) target-orig))
                  (save-excursion
                    (delete-region sb se)
                    (goto-char sb)
                    (pcase-let ((`(,nb . ,ne)
                                 (macher-agent-wire--insert-slice-with-shadow-props
                                  wbuf target-orig
                                  (marker-position ob-m)
                                  (marker-position oe-m)
                                  kind)))
                      (when (< nb ne)
                        (add-text-properties nb ne span-props))))
                (add-text-properties sb se span-props))
              (setq updated t)))))
      (when (and updated (bufferp target-orig) (buffer-live-p target-orig))
        (run-hook-with-args 'macher-agent-wire-invalidated-hook target-orig 'updated)))))

(defun macher-agent-wire--insert-shadow-gap-span (wbuf orig-buf beg end insert-pos entries turn-id &optional kind backend-type)
  "Insert untracked ORIG-BUF `[BEG, END)' gap span into WBUF at INSERT-POS.
Uses ENTRIES, TURN-ID (or `(gap . span-id)' when nil), KIND, and BACKEND-TYPE.
Fires `macher-agent-wire-invalidated-hook' with `updated'."
  (when (and (bufferp wbuf) (buffer-live-p wbuf)
             (bufferp orig-buf) (buffer-live-p orig-buf)
             entries (< beg end))
    (let* ((ob-m (with-current-buffer orig-buf
                   (let ((m (set-marker (make-marker)
                                        (max (point-min) (min (point-max) beg))
                                        orig-buf)))
                     (set-marker-insertion-type m nil)
                     m)))
           (oe-m (with-current-buffer orig-buf
                   (let ((m (set-marker (make-marker)
                                        (max (point-min) (min (point-max) end))
                                        orig-buf)))
                     (set-marker-insertion-type m nil)
                     m)))
           (norm-h (macher-agent-wire-norm-hash orig-buf beg end))
           (nonempty (not (eql norm-h (sxhash-equal ""))))
           (copied (macher-agent-wire-deep-copy-data entries))
           (eff-kind (or kind 'gap))
           (chars (macher-agent-wire-estimate-chars copied)))
      (with-current-buffer wbuf
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (save-excursion
            (goto-char (max (point-min) (min (point-max) (or insert-pos (point-max)))))
            (unless (or (bobp) (eq (char-before) ?\n))
              (let ((nl-pt (point)))
                (insert "\n")
                (set-text-properties nl-pt (point) nil)))
            (setq-local macher-agent-wire--span-counter
                        (1+ macher-agent-wire--span-counter))
            (let* ((sid macher-agent-wire--span-counter)
                   (eff-tid (or turn-id (cons 'gap sid))))
              (pcase-let ((`(,nb . ,ne)
                           (macher-agent-wire--insert-slice-with-shadow-props
                            wbuf orig-buf beg end eff-kind)))
                (when (< nb ne)
                  (add-text-properties
                   nb ne
                   (list 'macher-agent-span-id sid
                         'macher-agent-turn-id eff-tid
                         'macher-agent-span-kind eff-kind
                         'macher-agent-wire-entries copied
                         'macher-agent-wire-backend-type backend-type
                         'macher-agent-wire-chars chars
                         'macher-agent-orig-beg ob-m
                         'macher-agent-orig-end oe-m
                         'macher-agent-orig-nonempty nonempty
                         'macher-agent-norm-hash norm-h))))))))
      (run-hook-with-args 'macher-agent-wire-invalidated-hook orig-buf 'updated))))

(defun macher-agent-wire--group-spans-by-turn (spans)
  "Group ordered SPANS list into chronological `(TURN-ID . SPAN-LIST)' cells."
  (let ((groups nil))
    (dolist (sp spans)
      (let* ((tid (plist-get sp :turn-id))
             (cell (assoc tid groups)))
        (if cell
            (setcdr cell (append (cdr cell) (list sp)))
          (push (cons tid (list sp)) groups))))
    (nreverse groups)))

(defun macher-agent-wire--span-live-in-buf-p (sp buf)
  "Return non-nil when SPAN SP has live markers attached to BUF."
  (let ((bm (plist-get sp :orig-beg))
        (em (plist-get sp :orig-end)))
    (and (markerp bm) (markerp em)
         (eq (marker-buffer bm) buf)
         (eq (marker-buffer em) buf))))

(defun macher-agent-wire--span-deleted-p (sp buf)
  "Return non-nil when SPAN SP was deleted or cleared to blank in BUF.
Detached or wire-only spans (`:detached' non-nil) are never deleted by
`orig_buf' checks."
  (unless (plist-get sp :detached)
    (or (not (macher-agent-wire--span-live-in-buf-p sp buf))
        (and (plist-get sp :nonempty)
             (let* ((b (marker-position (plist-get sp :orig-beg)))
                    (e (marker-position (plist-get sp :orig-end)))
                    (cur-h (and (< b e) (macher-agent-wire-norm-hash buf b e)))
                    (old-h (plist-get sp :norm-hash)))
               (or (>= b e)
                   (eql cur-h (sxhash-equal ""))
                   (and (memq (plist-get sp :kind) '(user-prompt gap))
                        (not (eql cur-h old-h))
                        (macher-agent-wire--prompt-slice-empty-p buf b e))))))))

(defun macher-agent-wire--format-truncation-alert-prompt (backend lines-deleted)
  "Build synthetic user alert prompt for BACKEND after truncating LINES-DELETED."
  (let ((msg (format "[... SYSTEM ALERT: macher-agent truncated %d lines of early history to conserve tokens. If you need this context, use the `search_conversation_history` tool ...]"
                     lines-deleted)))
    (or (and backend
             (fboundp 'gptel--parse-list)
             (let ((gptel-backend backend)
                   (gptel-cache nil))
               (car (ignore-errors (gptel--parse-list backend (list msg))))))
        (list :role "user" :content msg))))

(defun macher-agent-wire--prompt-prefix-regexp ()
  "Return regexp matching a `gptel' user prompt prefix line in current buffer."
  (let* ((raw (when (fboundp 'gptel-prompt-prefix-string)
                (ignore-errors (gptel-prompt-prefix-string))))
         (pfx (and (stringp raw)
                   (replace-regexp-in-string "\\`[ \t\r\n]+" "" raw))))
    (if (and pfx (not (string-empty-p pfx)))
        (concat "^[ \t]*" (regexp-quote pfx))
      "^[ \t]*\\(?:###\\|\\*\\*\\*\\)[ \t]+")))

(defun macher-agent-wire--restore-response-props (buf beg end)
  "Restore `gptel' `response' property on unpropertised text in BUF `[BEG, END)'.
Stops before any unpropertised user prompt heading so later prompts are
never painted as assistant responses."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (with-silent-modifications
        (let* ((p (max (point-min) beg))
               (lim (min (point-max) end))
               (pfx-re (macher-agent-wire--prompt-prefix-regexp))
               (stop nil))
          (while (and (not stop) (< p lim))
            (let ((gp (get-text-property p 'gptel))
                  (nx (next-single-property-change p 'gptel buf lim)))
              (unless gp
                (let ((boundary
                       (save-excursion
                         (goto-char p)
                         (when (re-search-forward pfx-re nx t)
                           (match-beginning 0)))))
                  (if boundary
                      (progn
                        (when (< p boundary)
                          (add-text-properties
                           p boundary '(gptel response rear-nonsticky (gptel))))
                        (setq stop t))
                    (add-text-properties
                     p nx '(gptel response rear-nonsticky (gptel))))))
              (setq p nx))))))))

(defun macher-agent-wire-sync-spans (orig-buf limit-pos effective-backend &optional id-tables-cell)
  "Synchronise shadow wire spans of ORIG-BUF up to LIMIT-POS.
Prunes deleted anchored spans, updates edited spans in place, and
materialises manual gap insertions outside detached display ranges for
EFFECTIVE-BACKEND into `wbuf'.  Optionally records parsed ID tables in
ID-TABLES-CELL."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
           (target-btype (and effective-backend (type-of effective-backend)))
           (spans (and wbuf (macher-agent-wire-collect-spans wbuf)))
           (groups (macher-agent-wire--group-spans-by-turn spans))
           (to-prune nil)
           (prev-orig-pos (with-current-buffer orig-buf
                            (macher-agent-wire--org-preamble-end)))
           (stop-after-limit nil))
      (cl-flet ((emit-gaps (from-pos to-pos ins-span-id fallback-pos gap-tid)
                  (dolist (iv (macher-agent-wire--subtract-detached-ranges orig-buf from-pos to-pos))
                    (when-let* ((gap-prompts
                                 (macher-agent-wire--parse-buffer-slice
                                  orig-buf (car iv) (cdr iv) effective-backend t orig-buf id-tables-cell)))
                      (unless wbuf
                        (setq wbuf (macher-agent-wire-buffer-for orig-buf t)))
                      (let ((ins-pos
                             (if ins-span-id
                                 (or (car-safe (macher-agent-wire--find-shadow-span-bounds
                                                wbuf ins-span-id))
                                     fallback-pos)
                               (with-current-buffer wbuf (point-max)))))
                        (macher-agent-wire--insert-shadow-gap-span
                         wbuf orig-buf (car iv) (cdr iv) ins-pos gap-prompts gap-tid 'gap target-btype))))))
        (let ((tail groups))
          (while tail
            (let* ((grp (car tail))
                   (next-turn-beg
                    (cl-loop for ngrp in (cdr tail)
                             for nsp = (cl-find-if
                                        (lambda (s)
                                          (and (not (plist-get s :detached))
                                               (macher-agent-wire--span-live-in-buf-p s orig-buf)
                                               (not (macher-agent-wire--span-deleted-p s orig-buf))))
                                        (cdr ngrp))
                             when nsp
                             return (marker-position (plist-get nsp :orig-beg))))
                   (tid (car grp))
                   (gspans (cdr grp))
                   (u-sp (cl-find 'user-prompt gspans :key (lambda (s) (plist-get s :kind))))
                   (t-sp (cl-find 'tool-step gspans :key (lambda (s) (plist-get s :kind))))
                   (f-sp (cl-find 'model-final gspans :key (lambda (s) (plist-get s :kind))))
                   (g-sp (cl-find 'gap gspans :key (lambda (s) (plist-get s :kind))))
                   (standalone-gap-p (and g-sp (not u-sp) (not t-sp) (not f-sp)))
                   (all-detached (cl-every (lambda (s) (plist-get s :detached)) gspans))
                   (live-anchor-sp
                    (cl-find-if (lambda (s)
                                  (and (not (plist-get s :detached))
                                       (macher-agent-wire--span-live-in-buf-p s orig-buf)))
                                gspans))
                   (reply-only-deleted
                    (and u-sp (plist-get u-sp :detached)
                         f-sp (not (plist-get f-sp :detached))
                         (macher-agent-wire--span-deleted-p f-sp orig-buf)
                         (not (cl-some (lambda (s)
                                         (and (eq (plist-get s :kind) 'tool-step)
                                              (not (macher-agent-wire--span-deleted-p s orig-buf))))
                                       gspans)))))
              (setq tail (cdr tail))
              (cond
               ;; Fully detached turn (pre-horizon, compacted, replace_all, or wire-only): keep untouched
               (all-detached nil)
               ;; Reply-only push turn whose visible reply was deleted by user: prune entire turn
               (reply-only-deleted
                (setq to-prune (append to-prune gspans)))
               ((not live-anchor-sp)
                (setq to-prune (append to-prune gspans)))
               ((and u-sp (not (plist-get u-sp :detached))
                     (macher-agent-wire--span-deleted-p u-sp orig-buf))
                (setq to-prune (append to-prune gspans)))
               ((and standalone-gap-p (not (plist-get g-sp :detached))
                     (macher-agent-wire--span-deleted-p g-sp orig-buf))
                (setq to-prune (append to-prune gspans)))
               ((>= (marker-position (plist-get live-anchor-sp :orig-beg)) limit-pos)
                (dolist (sp gspans)
                  (when (and (not (plist-get sp :detached))
                             (macher-agent-wire--span-deleted-p sp orig-buf))
                    (push sp to-prune)))
                (setq stop-after-limit t))
               ((not stop-after-limit)
                (let ((f-deleted (and f-sp (not (plist-get f-sp :detached))
                                      (macher-agent-wire--span-deleted-p f-sp orig-buf))))
                  (dolist (sp gspans)
                    (unless (plist-get sp :detached)
                      (let* ((sp-kind (plist-get sp :kind))
                             (sp-live (macher-agent-wire--span-live-in-buf-p sp orig-buf))
                             (sp-deleted
                              (or (not sp-live)
                                  (macher-agent-wire--span-deleted-p sp orig-buf)
                                  (and (eq sp-kind 'tool-step)
                                       f-deleted
                                       (not (plist-get sp :nonempty)))))
                             (sp-beg (and sp-live (marker-position (plist-get sp :orig-beg))))
                             (sp-end (and sp-live (marker-position (plist-get sp :orig-end)))))
                        (cond
                         (sp-deleted
                          (push sp to-prune))
                         ((or stop-after-limit
                              (and (not (eq sp-kind 'user-prompt))
                                   (not standalone-gap-p)
                                   (> sp-beg limit-pos)))
                          (setq stop-after-limit t))
                         (t
                          (let* ((is-prompt-like (memq sp-kind '(user-prompt gap)))
                                 (bounded-end (if (and (not is-prompt-like)
                                                       next-turn-beg
                                                       (> sp-end next-turn-beg)
                                                       (>= next-turn-beg sp-beg))
                                                  next-turn-beg
                                                sp-end))
                                 (sp-end-c (min limit-pos bounded-end))
                                 (gap-tid (unless (or standalone-gap-p (eq sp-kind 'user-prompt))
                                            tid)))
                            (when (> sp-beg prev-orig-pos)
                              (emit-gaps prev-orig-pos sp-beg
                                         (plist-get sp :span-id) (plist-get sp :sbeg) gap-tid)
                              (setq prev-orig-pos sp-beg))
                            (when (and (= sp-end-c sp-end)
                                       (eq (plist-get sp :backend-type) target-btype))
                              (let ((cur-hash (macher-agent-wire-norm-hash orig-buf sp-beg sp-end-c)))
                                (unless (eql cur-hash (plist-get sp :norm-hash))
                                  (unless is-prompt-like
                                    (macher-agent-wire--restore-response-props orig-buf sp-beg sp-end-c))
                                  (if-let* ((reparsed (macher-agent-wire--parse-buffer-slice
                                                       orig-buf sp-beg sp-end-c
                                                       effective-backend is-prompt-like orig-buf id-tables-cell)))
                                      (macher-agent-wire--update-shadow-span
                                       wbuf sp reparsed cur-hash target-btype orig-buf)
                                    (if (eq sp-kind 'user-prompt)
                                        (setq to-prune (append to-prune gspans))
                                      (push sp to-prune))))))
                            (setq prev-orig-pos (max prev-orig-pos sp-end-c))))))))))))))
        (when (< prev-orig-pos limit-pos)
          (emit-gaps prev-orig-pos limit-pos nil nil nil)))
      (when (and wbuf to-prune)
        (macher-agent-wire--prune-shadow-spans wbuf (delete-dups to-prune) orig-buf)))))

(defun macher-agent-wire--canonical-tool-args (args)
  "Return canonicalised representation of tool ARGS with sorted keys."
  (let ((parsed
         (if (stringp args)
             (or (ignore-errors
                   (json-parse-string args :object-type 'plist
                                      :null-object :null :false-object :json-false))
                 (string-trim args))
           args)))
    (cl-labels
        ((canon (obj)
           (cond
            ((and (consp obj) (keywordp (car obj)))
             (let ((pairs nil)
                   (cur obj))
               (while (consp cur)
                 (let ((k (pop cur))
                       (v (when (consp cur) (pop cur))))
                   (push (cons k (canon v)) pairs)))
               (sort pairs (lambda (a b)
                             (string< (symbol-name (car a))
                                      (symbol-name (car b)))))))
            ((vectorp obj)
             (mapcar #'canon (append obj nil)))
            ((consp obj)
             (mapcar #'canon obj))
            (t obj))))
      (canon parsed))))

(defun macher-agent-wire--collect-dedup-sites (entries)
  "Collect `(SIG . MUTATOR)' tool-result deduplication sites in ENTRIES."
  (let ((omitted "{\"status\": \"omitted\", \"reason\": \"duplicate\"}")
        (sites nil)
        (id-sigs (make-hash-table :test 'equal))
        (vec (vconcat entries))
        (i 0)
        (len (length entries)))
    (while (< i len)
      (let ((msg (aref vec i)))
        (when (listp msg)
          (cond
           ;; Gemini: model :parts (:functionCall) paired with next user :parts (:functionResponse)
           ((and (equal (plist-get msg :role) "model")
                 (vectorp (plist-get msg :parts))
                 (< (1+ i) len)
                 (listp (aref vec (1+ i)))
                 (equal (plist-get (aref vec (1+ i)) :role) "user")
                 (vectorp (plist-get (aref vec (1+ i)) :parts)))
            (let ((fc-parts
                   (cl-remove-if-not (lambda (p) (and (listp p) (plist-member p :functionCall)))
                                     (append (plist-get msg :parts) nil)))
                  (fr-parts
                   (cl-remove-if-not (lambda (p) (and (listp p) (plist-member p :functionResponse)))
                                     (append (plist-get (aref vec (1+ i)) :parts) nil))))
              (cl-loop for fc-p in fc-parts
                       for fr-p in fr-parts
                       do (let* ((fc (plist-get fc-p :functionCall))
                                 (fr (plist-get fr-p :functionResponse))
                                 (fname (and (listp fc) (plist-get fc :name)))
                                 (rname (and (listp fr) (plist-get fr :name))))
                            (when (and fname (or (null rname) (equal fname rname)))
                              (let ((sig (cons fname (macher-agent-wire--canonical-tool-args
                                                      (plist-get fc :args))))
                                    (target-fr fr))
                                (push (cons sig
                                            (lambda ()
                                              (let ((resp (plist-get target-fr :response)))
                                                (when (listp resp)
                                                  (plist-put resp :content omitted)))))
                                      sites)))))))
           ;; Anthropic: assistant :content vector (tool_use) -> user :content vector (tool_result)
           ((and (equal (plist-get msg :role) "assistant")
                 (vectorp (plist-get msg :content)))
            (cl-loop for blk across (plist-get msg :content)
                     when (and (listp blk) (equal (plist-get blk :type) "tool_use"))
                     do (when-let* ((id (plist-get blk :id))
                                    (name (plist-get blk :name)))
                          (puthash id (cons name (macher-agent-wire--canonical-tool-args
                                                  (plist-get blk :input)))
                                   id-sigs))))
           ((and (equal (plist-get msg :role) "user")
                 (vectorp (plist-get msg :content)))
            (cl-loop for blk across (plist-get msg :content)
                     when (and (listp blk) (equal (plist-get blk :type) "tool_result"))
                     do (when-let* ((uid (plist-get blk :tool_use_id))
                                    (sig (gethash uid id-sigs)))
                          (let ((target-blk blk))
                            (push (cons sig (lambda () (plist-put target-blk :content omitted)))
                                  sites)))))
           ;; OpenAI Chat: assistant :tool_calls -> :role "tool"
           ((and (equal (plist-get msg :role) "assistant")
                 (vectorp (plist-get msg :tool_calls)))
            (cl-loop for tc across (plist-get msg :tool_calls)
                     when (listp tc)
                     do (let* ((id (plist-get tc :id))
                               (fn (plist-get tc :function))
                               (name (and (listp fn) (plist-get fn :name)))
                               (args (and (listp fn) (plist-get fn :arguments))))
                          (when (and id name)
                            (puthash id (cons name (macher-agent-wire--canonical-tool-args args))
                                     id-sigs)))))
           ((equal (plist-get msg :role) "tool")
            (when-let* ((tid (plist-get msg :tool_call_id))
                        (sig (gethash tid id-sigs)))
              (let ((target-msg msg))
                (push (cons sig (lambda () (plist-put target-msg :content omitted)))
                      sites))))
           ;; OpenAI Responses: function_call -> function_call_output
           ((equal (plist-get msg :type) "function_call")
            (when-let* ((cid (plist-get msg :call_id))
                        (name (plist-get msg :name)))
              (puthash cid (cons name (macher-agent-wire--canonical-tool-args
                                       (plist-get msg :arguments)))
                       id-sigs)))
           ((equal (plist-get msg :type) "function_call_output")
            (when-let* ((cid (plist-get msg :call_id))
                        (sig (gethash cid id-sigs)))
              (let ((target-msg msg))
                (push (cons sig (lambda () (plist-put target-msg :output omitted)))
                      sites)))))))
      (setq i (1+ i)))
    sites))

(defun macher-agent-wire-deduplicate-bundles (bundles up-to-turn-id)
  "Deduplicate older duplicate tool results in BUNDLES up to UP-TO-TURN-ID.
Deep-copies modified bundle `:entries' without mutating shadow buffer
properties and returns the updated bundle list."
  (if (or (null bundles)
          (null up-to-turn-id)
          (not (integerp up-to-turn-id))
          (null macher-agent-max-duplicate-tools)
          (<= macher-agent-max-duplicate-tools 0))
      bundles
    (let ((seen-tools (make-hash-table :test 'equal))
          (copied-bundles
           (mapcar (lambda (b)
                     (let ((tid (plist-get b :turn-id)))
                       (if (and (integerp tid) (<= tid up-to-turn-id))
                           (let ((nb (copy-sequence b)))
                             (plist-put nb :entries
                                        (macher-agent-wire-deep-copy-data
                                         (plist-get b :entries))))
                         b)))
                   bundles)))
      (dolist (b (reverse copied-bundles))
        (let ((tid (plist-get b :turn-id)))
          (when (and (integerp tid) (<= tid up-to-turn-id))
            (let ((sites (macher-agent-wire--collect-dedup-sites (plist-get b :entries)))
                  (dirty nil))
              (dolist (site sites)
                (let* ((sig (car site))
                       (mutator (cdr site))
                       (cnt (gethash sig seen-tools 0)))
                  (if (>= cnt macher-agent-max-duplicate-tools)
                      (progn
                        (funcall mutator)
                        (setq dirty t))
                    (puthash sig (1+ cnt) seen-tools))))
              (when dirty
                (plist-put b :chars
                           (macher-agent-wire-estimate-chars
                            (plist-get b :entries))))))))
      copied-bundles)))

(defun macher-agent-wire-build-turn-bundles (wbuf &optional orig-buf limit-pos effective-backend id-tables-cell)
  "Build chronological turn bundles from WBUF up to LIMIT-POS in ORIG-BUF.
Each bundle is a plist `(:turn-id :entries :chars :sbeg :send)'.  When
EFFECTIVE-BACKEND is nil, reuses stored span entries directly and passes
optional ID-TABLES-CELL when re-parsing slices."
  (when (and (bufferp wbuf) (buffer-live-p wbuf))
    (let* ((spans (macher-agent-wire-collect-spans wbuf))
           (groups (macher-agent-wire--group-spans-by-turn spans))
           (target-btype (and effective-backend (type-of effective-backend)))
           (bundles nil)
           (stop-after-limit nil))
      (dolist (grp groups)
        (let* ((tid (car grp))
               (gspans (cdr grp))
               (all-detached (cl-every (lambda (s) (plist-get s :detached)) gspans))
               (live-anchor-sp
                (cl-find-if (lambda (s)
                              (and (not (plist-get s :detached))
                                   (or (null orig-buf)
                                       (macher-agent-wire--span-live-in-buf-p s orig-buf))))
                            gspans))
               (anchor-beg (and live-anchor-sp
                                (markerp (plist-get live-anchor-sp :orig-beg))
                                (marker-position (plist-get live-anchor-sp :orig-beg)))))
          (cond
           ((not (or all-detached (null orig-buf) live-anchor-sp))
            nil)
           ((and limit-pos anchor-beg (>= anchor-beg limit-pos))
            (setq stop-after-limit t))
           ((not stop-after-limit)
            (let ((turn-entries nil)
                  (turn-chars 0)
                  (turn-sbeg (plist-get (car gspans) :sbeg))
                  (turn-send (plist-get (car (last gspans)) :send)))
              (dolist (sp gspans)
                (let* ((sp-kind (plist-get sp :kind))
                       (sp-detached (plist-get sp :detached))
                       (sp-ob (unless sp-detached (plist-get sp :orig-beg)))
                       (sp-oe (unless sp-detached (plist-get sp :orig-end)))
                       (ob-pos (and (markerp sp-ob) (marker-position sp-ob)))
                       (oe-pos (and (markerp sp-oe) (marker-position sp-oe)))
                       (oe-clamped (if (and limit-pos oe-pos) (min limit-pos oe-pos) oe-pos))
                       (deleted (and (not sp-detached) orig-buf
                                     (macher-agent-wire--span-deleted-p sp orig-buf))))
                  (when (and (not deleted)
                             (or sp-detached (null limit-pos) (null ob-pos) (<= ob-pos limit-pos)))
                    (let* ((same-b (or (null target-btype)
                                       (eq (plist-get sp :backend-type) target-btype)))
                           (full-slice (or sp-detached (null limit-pos) (null oe-pos) (= oe-clamped oe-pos)))
                           (hash-ok (or sp-detached
                                        (null orig-buf)
                                        (null ob-pos)
                                        (null oe-clamped)
                                        (eql (macher-agent-wire-norm-hash orig-buf ob-pos oe-clamped)
                                             (plist-get sp :norm-hash)))))
                      (if (and same-b full-slice hash-ok)
                          (progn
                            (setq turn-entries
                                  (append turn-entries
                                          (macher-agent-wire-deep-copy-data
                                           (plist-get sp :entries))))
                            (setq turn-chars (+ turn-chars (or (plist-get sp :chars) 0))))
                        (when (and (not sp-detached) orig-buf effective-backend ob-pos oe-clamped)
                          (when (memq sp-kind '(tool-step model-final))
                            (macher-agent-wire--restore-response-props orig-buf ob-pos oe-clamped))
                          (let ((reparsed
                                 (macher-agent-wire--parse-buffer-slice
                                  orig-buf ob-pos oe-clamped effective-backend
                                  (not (memq sp-kind '(tool-step model-final)))
                                  orig-buf id-tables-cell)))
                            (setq turn-entries (append turn-entries reparsed))
                            (setq turn-chars
                                  (+ turn-chars
                                     (macher-agent-wire-estimate-chars reparsed))))))))))
              (when turn-entries
                (push (list :turn-id tid
                            :entries turn-entries
                            :chars turn-chars
                            :sbeg turn-sbeg
                            :send turn-send)
                      bundles)))))))
      (nreverse bundles))))

(defun macher-agent-wire--detach-spans-through-horizon (orig-buf wbuf horizon)
  "Detach `orig_buf' markers on WBUF spans at or before HORIZON.
Keeps full unfontified text and wire entries intact in WBUF for Zero-Mem
while recording detached display ranges on ORIG-BUF so pre-horizon text
never resurrects as gaps."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf)
             (bufferp wbuf) (buffer-live-p wbuf)
             horizon)
    (let* ((spans (macher-agent-wire-collect-spans wbuf))
           (candidate-markers nil)
           (still-used (make-hash-table :test 'eq))
           (match-p
            (lambda (tid)
              (cond
               ((integerp horizon) (and (integerp tid) (<= tid horizon)))
               ((consp horizon) (equal tid horizon))
               (t nil)))))
      (with-current-buffer wbuf
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (dolist (sp spans)
            (when (and (not (plist-get sp :detached))
                       (funcall match-p (plist-get sp :turn-id)))
              (let ((ob (plist-get sp :orig-beg))
                    (oe (plist-get sp :orig-end))
                    (pb (plist-get sp :prompt-beg))
                    (pe (plist-get sp :prompt-end))
                    (sb (plist-get sp :sbeg))
                    (se (plist-get sp :send)))
                (when (and (markerp ob) (markerp oe)
                           (eq (marker-buffer ob) orig-buf)
                           (eq (marker-buffer oe) orig-buf))
                  (macher-agent-wire--record-detached-range orig-buf ob oe))
                (dolist (m (list ob oe pb pe))
                  (when (markerp m) (push m candidate-markers)))
                (remove-text-properties
                 sb se
                 '(macher-agent-orig-beg nil
                   macher-agent-orig-end nil
                   macher-agent-prompt-beg nil
                   macher-agent-prompt-end nil
                   macher-agent-orig-nonempty nil
                   macher-agent-norm-hash nil))
                (put-text-property sb se 'macher-agent-wire-detached t))))
          (when candidate-markers
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (dolist (prop '(macher-agent-orig-beg
                                macher-agent-orig-end
                                macher-agent-prompt-beg
                                macher-agent-prompt-end))
                  (let ((m (get-text-property pos prop)))
                    (when (markerp m)
                      (puthash m t still-used))))
                (setq pos (next-property-change pos wbuf (point-max)))))
            (dolist (m candidate-markers)
              (unless (gethash m still-used)
                (set-marker m nil)))))))))

(defun macher-agent-wire-resolve-horizon (orig-buf bundles max-chars)
  "Resolve quantised truncation horizon and dedup epoch for ORIG-BUF.
Inspects chronological BUNDLES against MAX-CHARS and returns
`(:retained :horizon-send :lines-deleted)'."
  (if (or (null bundles) (null max-chars) (<= max-chars 0))
      (list :retained bundles :horizon-send nil :lines-deleted nil)
    (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
           (total-all (cl-loop for b in bundles sum (or (plist-get b :chars) 0)))
           (horizon (buffer-local-value 'macher-agent-wire-horizon-turn-id orig-buf))
           (pinned-lines (buffer-local-value 'macher-agent-wire-horizon-lines-deleted orig-buf))
           (dedup-tid (buffer-local-value 'macher-agent-wire-dedup-turn-id orig-buf))
           (match-horizon-p
            (lambda (tid h)
              (cond
               ((integerp h) (and (integerp tid) (<= tid h)))
               ((consp h) (equal tid h))
               (t nil)))))
      (when (or (<= total-all max-chars)
                (and horizon
                     (not (cl-some (lambda (b)
                                     (funcall match-horizon-p (plist-get b :turn-id) horizon))
                                   bundles))))
        (setq horizon nil
              pinned-lines nil
              dedup-tid nil)
        (with-current-buffer orig-buf
          (setq-local macher-agent-wire-horizon-turn-id nil)
          (setq-local macher-agent-wire-horizon-lines-deleted nil)
          (setq-local macher-agent-wire-dedup-turn-id nil)))
      (let ((retained (copy-sequence bundles))
            (dropped-send nil))
        (when horizon
          (let ((last-idx nil)
                (idx 0))
            (dolist (b retained)
              (when (funcall match-horizon-p (plist-get b :turn-id) horizon)
                (setq last-idx idx))
              (setq idx (1+ idx)))
            (when last-idx
              (let ((last-dropped (nth last-idx retained)))
                (setq dropped-send (plist-get last-dropped :send))
                (setq retained (nthcdr (1+ last-idx) retained))))))
        (when (and dedup-tid
                   macher-agent-max-duplicate-tools
                   (> macher-agent-max-duplicate-tools 0))
          (setq retained (macher-agent-wire-deduplicate-bundles retained dedup-tid)))
        (let ((rem (cl-loop for b in retained sum (or (plist-get b :chars) 0))))
          (when (> rem max-chars)
            (let ((max-int-tid
                   (cl-loop for b in retained
                            for tid = (plist-get b :turn-id)
                            when (integerp tid) maximize tid into mx
                            finally return (and (integerp mx) mx))))
              (when (and max-int-tid
                         macher-agent-max-duplicate-tools
                         (> macher-agent-max-duplicate-tools 0)
                         (not (eql max-int-tid dedup-tid)))
                (setq dedup-tid max-int-tid)
                (with-current-buffer orig-buf
                  (setq-local macher-agent-wire-dedup-turn-id dedup-tid))
                (setq retained (macher-agent-wire-deduplicate-bundles retained dedup-tid))
                (setq rem (cl-loop for b in retained sum (or (plist-get b :chars) 0)))))
            (when (> rem max-chars)
              (let* ((ratio (max 0.0 (min 0.99 (float (or macher-agent-context-compaction-ratio 0.25)))))
                     (target-chars (floor (* max-chars (- 1.0 ratio))))
                     (last-popped nil))
                (while (and (> rem target-chars) retained)
                  (let ((dropped (pop retained)))
                    (setq rem (- rem (or (plist-get dropped :chars) 0)))
                    (setq last-popped dropped)))
                (when last-popped
                  (setq dropped-send (plist-get last-popped :send))
                  (let* ((new-horizon (plist-get last-popped :turn-id))
                         (clamped-send (and wbuf (buffer-live-p wbuf) (integerp dropped-send)
                                            (with-current-buffer wbuf
                                              (max (point-min) (min (point-max) dropped-send)))))
                         (new-lines
                          (if clamped-send
                              (with-current-buffer wbuf
                                (max 1 (count-lines (point-min) clamped-send)))
                            1))
                         (shadow-line
                          (if clamped-send
                              (with-current-buffer wbuf
                                (line-number-at-pos clamped-send))
                            new-lines)))
                    (setq horizon new-horizon
                          pinned-lines new-lines)
                    (with-current-buffer orig-buf
                      (setq-local macher-agent-wire-horizon-turn-id new-horizon)
                      (setq-local macher-agent-wire-horizon-lines-deleted new-lines)
                      (setq-local macher-agent-wire-dedup-turn-id dedup-tid))
                    (macher-agent-wire--detach-spans-through-horizon orig-buf wbuf new-horizon)
                    (run-hook-with-args 'macher-agent-wire-pre-truncate-hook
                                        orig-buf dropped-send shadow-line)))))))
        (list :retained retained
              :horizon-send dropped-send
              :lines-deleted (or pinned-lines
                                 (buffer-local-value 'macher-agent-wire-horizon-lines-deleted orig-buf)))))))

(defun macher-agent-wire-horizon-bounds (orig-buf &optional max-chars)
  "Return wire-managed event horizon plist for ORIG-BUF within MAX-CHARS.
Returns `(:line L :offset O :dedup-line DL :dedup-offset DO :tick T
:wire-managed t)' when ORIG-BUF owns committed shadow spans, or nil.
When MAX-CHARS is nil and a horizon or dedup epoch is already pinned on
ORIG-BUF, return the pinned bounds without clearing or mutating them."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf)
             (macher-agent-wire-has-spans-p orig-buf))
    (when-let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil)))
      (let* ((pinned-horizon (buffer-local-value 'macher-agent-wire-horizon-turn-id orig-buf))
             (pinned-dedup (buffer-local-value 'macher-agent-wire-dedup-turn-id orig-buf))
             (read-only-pinned (and (null max-chars)
                                    (or pinned-horizon pinned-dedup)))
             (horizon-send
              (if read-only-pinned
                  (when pinned-horizon
                    (with-current-buffer wbuf
                      (let ((pos (point-min))
                            (max-end nil))
                        (while (< pos (point-max))
                          (let ((tid (get-text-property pos 'macher-agent-turn-id))
                                (next (next-single-property-change
                                       pos 'macher-agent-span-id wbuf (point-max))))
                            (when (cond
                                   ((integerp pinned-horizon)
                                    (and (integerp tid) (<= tid pinned-horizon)))
                                   ((consp pinned-horizon)
                                    (equal tid pinned-horizon))
                                   (t nil))
                              (setq max-end next))
                            (setq pos next)))
                        max-end)))
                (let* ((active-model
                        (when (null max-chars)
                          (let ((fsm (macher-agent-get-active-fsm)))
                            (when fsm
                              (ignore-errors
                                (plist-get (macher-agent-extract-fsm-info fsm) :model))))))
                       (effective-max (or max-chars
                                          (macher-agent-get-horizon-chars orig-buf active-model)))
                       (wire-backend (buffer-local-value 'macher-agent-wire-backend orig-buf))
                       (bundles (macher-agent-wire-build-turn-bundles
                                 wbuf orig-buf nil wire-backend))
                       (horizon-res (macher-agent-wire-resolve-horizon orig-buf bundles effective-max)))
                  (plist-get horizon-res :horizon-send))))
             (tick (+ (buffer-chars-modified-tick orig-buf)
                      (buffer-chars-modified-tick wbuf)))
             (h-bounds
              (if (integerp horizon-send)
                  (with-current-buffer wbuf
                    (let ((clamped (max (point-min) (min (point-max) horizon-send))))
                      (cons (line-number-at-pos clamped) clamped)))
                (cons 1 1)))
             (dedup-tid (buffer-local-value 'macher-agent-wire-dedup-turn-id orig-buf))
             (dedup-bounds
              (when (integerp dedup-tid)
                (with-current-buffer wbuf
                  (let ((pos (point-min))
                        (max-end nil))
                    (while (< pos (point-max))
                      (let ((tid (get-text-property pos 'macher-agent-turn-id))
                            (next (next-single-property-change
                                   pos 'macher-agent-span-id wbuf (point-max))))
                        (when (and (integerp tid) (<= tid dedup-tid))
                          (setq max-end next))
                        (setq pos next)))
                    (when (integerp max-end)
                      (let ((clamped (max (point-min) (min (point-max) max-end))))
                        (cons (line-number-at-pos clamped) clamped))))))))
        (list :line (car h-bounds)
              :offset (cdr h-bounds)
              :dedup-line (car-safe dedup-bounds)
              :dedup-offset (cdr-safe dedup-bounds)
              :tick tick
              :wire-managed t)))))

(defun macher-agent-wire--reconcile-history (orig-buf limit-pos effective-backend &optional max-turns max-chars id-tables-cell)
  "Reconcile shadow wire history of ORIG-BUF up to LIMIT-POS.
Formats prompts for EFFECTIVE-BACKEND, bounding turns by MAX-TURNS and
MAX-CHARS.  Stores parsed ID tables in ID-TABLES-CELL when provided."
  (macher-agent-wire-sync-spans orig-buf limit-pos effective-backend id-tables-cell)
  (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
         (turn-bundles (and wbuf
                            (macher-agent-wire-build-turn-bundles
                             wbuf orig-buf limit-pos effective-backend id-tables-cell)))
         (horizon-res (macher-agent-wire-resolve-horizon orig-buf turn-bundles max-chars))
         (retained (plist-get horizon-res :retained))
         (horizon-send (plist-get horizon-res :horizon-send))
         (lines-del (plist-get horizon-res :lines-deleted)))
    (when (and (integerp max-turns) (> max-turns 0))
      (let ((keep (max 0 (1- max-turns))))
        (when (> (length retained) keep)
          (setq retained (last retained keep)))))
    (let* ((truncated-alert
            (when (and horizon-send lines-del)
              (macher-agent-wire--format-truncation-alert-prompt
               effective-backend (max 1 lines-del))))
           (flat (cl-loop for b in retained append (plist-get b :entries))))
      (if truncated-alert
          (cons truncated-alert flat)
        flat))))

(defun macher-agent-wire-rebuild-prompts (buf backend tool-use &optional info)
  "Rebuild BACKEND prompt list from shadow spans of BUF and open TOOL-USE.
Uses optional FSM INFO and falls back to
`macher-agent-build-prompts-from-buffer' when BUF has no matching shadow
wire spans."
  (if (and (bufferp buf) (buffer-live-p buf)
           (macher-agent-wire-has-spans-p buf)
           (eq backend (buffer-local-value 'macher-agent-wire-backend buf)))
      (let* ((tracking (and (macher-agent-plist-p info) (plist-get info :tracking-marker)))
             (pos (and (macher-agent-plist-p info) (plist-get info :position)))
             (end-pos (or (and (markerp tracking) (eq (marker-buffer tracking) buf)
                               (marker-position tracking))
                          (and (markerp pos) (eq (marker-buffer pos) buf)
                               (marker-position pos))))
             (id-tables-cell (list nil))
             (pbounds (and (macher-agent-plist-p info)
                           (plist-get info :macher-agent-prompt-bounds)))
             (limit (or (car-safe pbounds)
                        (with-current-buffer buf
                          (macher-agent-prompt-start-pos (or end-pos (point-max))))))
             (max-chars (macher-agent-get-horizon-chars
                         buf (and (macher-agent-plist-p info)
                                  (plist-get info :model))))
             (hist (macher-agent-wire--reconcile-history
                    buf limit backend
                    (with-current-buffer buf (bound-and-true-p gptel--num-messages-to-send))
                    max-chars id-tables-cell))
             (active-tail
              (macher-agent-wire--parse-buffer-slice
               buf limit (or end-pos (with-current-buffer buf (point-max)))
               backend t buf id-tables-cell))
             (prompts (append hist active-tail))
             (id-tables (car id-tables-cell))
             (_ (macher-agent-ensure-tool-use-ids
                 tool-use (car id-tables) (cdr id-tables)))
             (open-prompts
              (when (and tool-use (fboundp 'gptel--parse-list-and-insert))
                (macher-agent-merge-parallel-open-prompts
                 (with-temp-buffer
                   (setq-local gptel-track-response t)
                   (setq-local gptel-backend backend)
                   (let ((acc nil))
                     (dolist (tc tool-use (nreverse acc))
                       (erase-buffer)
                       (gptel--parse-list-and-insert
                        (list (cons 'tool
                                    (list :id (plist-get tc :id)
                                          :name (plist-get tc :name)
                                          :args (plist-get tc :args)
                                          :result "pending"))))
                       (goto-char (point-max))
                       (dolist (p (butlast (gptel--parse-buffer backend nil)))
                         (push p acc)))))))))
        (append prompts open-prompts))
    (macher-agent-build-prompts-from-buffer buf backend tool-use info)))

;;; FSM Lifecycle Handlers

(defun macher-agent-wire--apply-prefix-to-fsm (fsm)
  "Splice pending `:macher-agent-wire-prefix' into FSM `:data' idempotently."
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let ((info (gptel-fsm-info fsm)))
      (when (and (macher-agent-plist-p info)
                 (plist-member info :macher-agent-wire-prefix)
                 (listp (plist-get info :data))
                 (keywordp (car (plist-get info :data))))
        (let* ((prefix (plist-get info :macher-agent-wire-prefix))
               (backend (plist-get info :backend))
               (data (plist-get info :data))
               (new-info (copy-sequence info))
               (user-len (length (macher-agent-existing-prompts-from-data data))))
          (cl-remf new-info :macher-agent-wire-prefix)
          (when (and prefix backend (fboundp 'gptel--inject-prompt))
            (let* ((msgs (plist-get data :messages))
                   (inject-pos
                    (if (vectorp msgs)
                        (cl-loop for m across msgs
                                 while (and (listp m)
                                            (member (plist-get m :role) '("system" "developer")))
                                 count 1)
                      0)))
              (gptel--inject-prompt backend data (macher-agent-wire-deep-copy-data prefix) inject-pos)))
          (setq new-info (plist-put new-info :macher-agent-wire-prefix-len (length prefix)))
          (setq new-info (plist-put new-info :macher-agent-wire-user-len user-len))
          (macher-agent-set-fsm-info fsm new-info)
          (setf (gptel-fsm-info fsm) new-info)))))
  fsm)

(defun macher-agent-wire-finalize-transform (async-fn fsm)
  "Invoke ASYNC-FN and splice pending wire prefix onto FSM `:data'."
  (when (functionp async-fn)
    (funcall async-fn))
  (when fsm
    (macher-agent-wire--apply-prefix-to-fsm fsm)))

(defun macher-agent-wire--replace-data-prompts (data new-prompts)
  "Replace non-system prompts in encoded request DATA with NEW-PROMPTS.
Preserves leading `system' or `developer' entries in `:messages' and
keeps the original `:contents', `:input', or `:messages' key and
vector or list container type."
  (let* ((key (cond
               ((plist-member data :contents) :contents)
               ((plist-member data :input) :input)
               ((plist-member data :messages) :messages)))
         (orig (and key (plist-get data key))))
    (when (and key (or (vectorp orig) (listp orig)))
      (let* ((was-vec (vectorp orig))
             (sys-msgs (cl-remove-if-not
                        (lambda (msg)
                          (and (listp msg)
                               (member (plist-get msg :role) '("system" "developer"))))
                        (append orig nil)))
             (combined (append sys-msgs new-prompts)))
        (plist-put (copy-sequence data) key
                   (if was-vec (vconcat combined) combined))))))

(defun macher-agent-wire--tool-result-entry-p (entry)
  "Return non-nil when wire ENTRY is a provider tool-result message."
  (when (listp entry)
    (let ((role (plist-get entry :role))
          (etype (plist-get entry :type))
          (parts (plist-get entry :parts))
          (content (plist-get entry :content)))
      (or
       (equal role "tool")
       (equal etype "function_call_output")
       (and (equal role "user")
            (or (vectorp parts) (consp parts))
            (cl-some (lambda (p) (and (listp p) (plist-member p :functionResponse)))
                     (append parts nil)))
       (and (equal role "user")
            (or (vectorp content) (consp content))
            (cl-some (lambda (b)
                       (and (listp b)
                            (member (plist-get b :type) '("tool_result" tool_result))))
                     (append content nil)))))))

(defun macher-agent-wire--tool-call-entry-p (entry)
  "Return non-nil when wire ENTRY is a provider model or tool-call message."
  (when (and (listp entry) (not (macher-agent-wire--tool-result-entry-p entry)))
    (let ((role (plist-get entry :role))
          (etype (plist-get entry :type)))
      (or (member role '("model" "assistant"))
          (member etype '("reasoning" "message" "function_call"))))))

(defun macher-agent-wire--group-open-tool-steps (entries)
  "Group in-flight tool ENTRIES into `(GROUPS . REMAINDER)'.
Each group is a plist `(:entries LIST :chars INT)' pairing one model
tool-call step with all immediately following tool-result entries across
Gemini, Anthropic, OpenAI Chat, and OpenAI Responses formats.  Any
unrecognised or incomplete trailing items are preserved in REMAINDER."
  (let* ((vec (vconcat entries))
         (len (length vec))
         (i 0)
         (groups nil)
         (stopped nil))
    (while (and (< i len) (not stopped))
      (if (not (macher-agent-wire--tool-call-entry-p (aref vec i)))
          (setq stopped t)
        (let ((start-i i)
              (calls nil)
              (results nil))
          (while (and (< i len)
                      (macher-agent-wire--tool-call-entry-p (aref vec i)))
            (push (aref vec i) calls)
            (setq i (1+ i)))
          (while (and (< i len)
                      (macher-agent-wire--tool-result-entry-p (aref vec i)))
            (push (aref vec i) results)
            (setq i (1+ i)))
          (if (and calls results)
              (let ((step-entries (append (nreverse calls) (nreverse results))))
                (push (list :entries step-entries
                            :chars (macher-agent-wire-estimate-chars step-entries))
                      groups))
            (setq i start-i)
            (setq stopped t)))))
    (cons (nreverse groups)
          (when (< i len)
            (cl-loop for j from i below len collect (aref vec j))))))

(defun macher-agent-wire--format-open-turn-alert-entries (backend data evicted-steps)
  "Build synthetic alert entries for EVICTED-STEPS using BACKEND and DATA.
Returns an assistant/model alert followed by a short user continuation
prompt placed right after the active user prompt so strict role
alternation holds across Gemini, Anthropic, and OpenAI backends."
  (let* ((step-word (if (= evicted-steps 1) "step" "steps"))
         (asst-msg (format "[... SYSTEM ALERT: macher-agent evicted %d earlier in-flight tool %s in this turn to stay within the event horizon ...]"
                           evicted-steps step-word))
         (user-msg "Continue the current task using the remaining tool results below.")
         (pair (when (and backend (fboundp 'gptel--parse-list))
                 (macher-agent-wire--make-synthetic-turn-entries
                  backend user-msg asst-msg))))
    (if (and pair (consp (car pair)) (consp (cdr pair)))
        (append (cdr pair) (car pair))
      (if (plist-member data :contents)
          (list (list :role "model" :parts (vector (list :text asst-msg)))
                (list :role "user" :parts (vector (list :text user-msg))))
        (list (list :role "assistant" :content asst-msg)
              (list :role "user" :content user-msg))))))

(defun macher-agent-wire--deduplicate-open-tool-groups (groups)
  "Deduplicate repeated tool results in open-turn GROUPS.
Returns `(UPDATED-GROUPS . CHANGED-P)' with older duplicate results
replaced by a compact omission marker while keeping the latest call."
  (if (or (null groups)
          (null macher-agent-max-duplicate-tools)
          (<= macher-agent-max-duplicate-tools 0))
      (cons groups nil)
    (let ((seen-tools (make-hash-table :test 'equal))
          (copied (mapcar (lambda (g)
                            (list :entries (macher-agent-wire-deep-copy-data
                                            (plist-get g :entries))
                                  :chars (plist-get g :chars)))
                          groups))
          (any-dirty nil))
      (dolist (g (reverse copied))
        (let ((sites (macher-agent-wire--collect-dedup-sites (plist-get g :entries)))
              (dirty nil))
          (dolist (site sites)
            (let* ((sig (car site))
                   (mutator (cdr site))
                   (cnt (gethash sig seen-tools 0)))
              (if (>= cnt macher-agent-max-duplicate-tools)
                  (progn
                    (funcall mutator)
                    (setq dirty t)
                    (setq any-dirty t))
                (puthash sig (1+ cnt) seen-tools))))
          (when dirty
            (plist-put g :chars
                       (macher-agent-wire-estimate-chars (plist-get g :entries))))))
      (cons copied any-dirty))))

(defun macher-agent-wire--error-result-text-p (text)
  "Return non-nil when tool result TEXT indicates a tool execution error."
  (when (stringp text)
    (let ((trimmed (string-trim-left text))
          (case-fold-search t))
      (or (string-match-p
           "\\`\"?\\(?:error:\\|tool error:\\|execution failed:\\|syntax error:\\|permission denied:\\)"
           trimmed)
          (string-match-p
           "\\`{[ \t\r\n]*\"error\"[ \t\r\n]*:"
           trimmed)))))

(defun macher-agent-wire--tool-result-entry-error-p (entry)
  "Return non-nil when every tool result inside wire ENTRY reports an error."
  (when (listp entry)
    (let ((role (plist-get entry :role))
          (etype (plist-get entry :type))
          (parts (plist-get entry :parts))
          (content (plist-get entry :content)))
      (cond
       ((equal role "tool")
        (macher-agent-wire--error-result-text-p content))
       ((equal etype "function_call_output")
        (macher-agent-wire--error-result-text-p (plist-get entry :output)))
       ((and (equal role "user") (or (vectorp parts) (consp parts)))
        (let ((fr-parts (cl-remove-if-not
                         (lambda (p) (and (listp p) (plist-member p :functionResponse)))
                         (append parts nil))))
          (and fr-parts
               (cl-every
                (lambda (p)
                  (let* ((fr (plist-get p :functionResponse))
                         (resp (and (listp fr) (plist-get fr :response))))
                    (and (listp resp)
                         (or (let ((err-val (plist-get resp :error)))
                               (and err-val (not (memq err-val '(:json-false :false false)))))
                             (macher-agent-wire--error-result-text-p
                              (plist-get resp :content))))))
                fr-parts))))
       ((and (equal role "user") (or (vectorp content) (consp content)))
        (let ((tr-blocks (cl-remove-if-not
                          (lambda (b)
                            (and (listp b)
                                 (member (plist-get b :type) '("tool_result" tool_result))))
                          (append content nil))))
          (and tr-blocks
               (cl-every
                (lambda (b)
                  (or (let ((is-err (plist-get b :is_error)))
                        (and is-err (not (memq is-err '(:json-false :false false)))))
                      (macher-agent-wire--error-result-text-p (plist-get b :content))))
                tr-blocks))))
       (t nil)))))

(defun macher-agent-wire--failed-tool-step-group-p (group)
  "Return non-nil when every tool-result entry in step GROUP failed."
  (let ((res-entries (cl-remove-if-not
                      #'macher-agent-wire--tool-result-entry-p
                      (plist-get group :entries))))
    (and res-entries
         (cl-every #'macher-agent-wire--tool-result-entry-error-p res-entries))))

(defun macher-agent-wire--prune-failed-open-tool-groups (groups threshold)
  "Drop non-latest failed tool-step GROUPS at or above THRESHOLD chars.
Returns `(UPDATED-GROUPS . DROPPED-COUNT)'.  Always preserves the final
tool-step group so the model can inspect and recover from its latest
error."
  (if (or (null threshold) (not (integerp threshold)) (<= threshold 0)
          (<= (length groups) 1))
      (cons groups 0)
    (let ((candidates (butlast groups))
          (latest (last groups))
          (kept nil)
          (dropped 0))
      (dolist (g candidates)
        (if (and (>= (or (plist-get g :chars) 0) threshold)
                 (macher-agent-wire--failed-tool-step-group-p g))
            (setq dropped (1+ dropped))
          (push g kept)))
      (cons (append (nreverse kept) latest) dropped))))

(defun macher-agent-wire--plain-user-entry-p (entry)
  "Return non-nil when wire ENTRY starts a non-tool-result user turn."
  (and (listp entry)
       (equal (plist-get entry :role) "user")
       (not (macher-agent-wire--tool-result-entry-p entry))))

(defun macher-agent-wire--split-prefix-turns (entries)
  "Split committed prefix wire ENTRIES into chronological turn chunks.
Each chunk is a plist `(:entries LIST :chars INT)' starting at a
non-tool-result user message so dropping leading chunks preserves
provider role alternation and tool-call/result pairing."
  (let ((chunks nil)
        (cur nil))
    (dolist (e entries)
      (when (and cur (macher-agent-wire--plain-user-entry-p e))
        (let ((es (nreverse cur)))
          (push (list :entries es
                      :chars (macher-agent-wire-estimate-chars es))
                chunks))
        (setq cur nil))
      (push e cur))
    (when cur
      (let ((es (nreverse cur)))
        (push (list :entries es
                    :chars (macher-agent-wire-estimate-chars es))
              chunks)))
    (nreverse chunks)))

(defun macher-agent-wire--prune-open-turn-data (orig-buf info)
  "Quantise and prune in-flight open-turn tool steps in FSM INFO for ORIG-BUF.
Returns an updated INFO plist when pruning occurred, or nil when `:data'
is within `macher-agent-get-horizon-chars' or has no prunable steps.
When committed prior-turn prefix entries crowd the active turn, trims
oldest committed prefix turns first and always guarantees an active-turn
working budget so open-turn pruning cannot degenerate into per-step
amnesia."
  (when (and macher-agent-wire-open-turn-horizon-enabled
             (bufferp orig-buf)
             (buffer-live-p orig-buf)
             (macher-agent-plist-p info))
    (let* ((data (plist-get info :data))
           (backend (plist-get info :backend))
           (model (plist-get info :model))
           (max-chars (macher-agent-get-horizon-chars orig-buf model)))
      (when (and (listp data) (keywordp (car data))
                 (integerp max-chars) (> max-chars 0))
        (let* ((all-prompts (macher-agent-existing-prompts-from-data data))
               (total-len (length all-prompts))
               (prefix-len (min total-len (or (plist-get info :macher-agent-wire-prefix-len) 0)))
               (user-len (min (- total-len prefix-len)
                              (or (plist-get info :macher-agent-wire-user-len) 0)))
               (tools-start (+ prefix-len user-len))
               (prev-alert-len (min (- total-len tools-start)
                                    (or (plist-get info :macher-agent-wire-open-alert-len) 0)))
               (prev-evicted (or (plist-get info :macher-agent-wire-open-evicted-steps) 0)))
          (when (< (+ tools-start prev-alert-len) total-len)
            (let ((total-chars (macher-agent-wire-estimate-chars all-prompts)))
              (when (> total-chars max-chars)
                (let* ((prefix-entries (seq-subseq all-prompts 0 prefix-len))
                       (user-entries (seq-subseq all-prompts prefix-len tools-start))
                       (head-entries (append prefix-entries user-entries))
                       (prev-alert-entries (seq-subseq all-prompts tools-start
                                                       (+ tools-start prev-alert-len)))
                       (step-slice (nthcdr (+ tools-start prev-alert-len) all-prompts))
                       (grouped (macher-agent-wire--group-open-tool-steps step-slice))
                       (groups (car grouped))
                       (remainder (cdr grouped)))
                  (when groups
                    (let* ((dedup-res (macher-agent-wire--deduplicate-open-tool-groups groups))
                           (retained (car dedup-res))
                           (dedup-changed (cdr dedup-res))
                           (head-chars (macher-agent-wire-estimate-chars head-entries))
                           (prev-alert-chars (macher-agent-wire-estimate-chars prev-alert-entries))
                           (rem-tail-chars (macher-agent-wire-estimate-chars remainder))
                           (steps-chars (cl-loop for g in retained sum (plist-get g :chars)))
                           (rem-after-dedup (+ head-chars prev-alert-chars steps-chars rem-tail-chars))
                           (failed-threshold (buffer-local-value
                                              'macher-agent-wire-failed-step-max-chars orig-buf))
                           (failed-dropped 0)
                           (prefix-trimmed nil)
                           (new-prefix-len prefix-len)
                           (dropped-count 0))
                      ;; Phase 1b: drop non-latest oversized failed steps before touching prefix or successful steps
                      (when (> rem-after-dedup max-chars)
                        (let ((fail-res (macher-agent-wire--prune-failed-open-tool-groups
                                         retained failed-threshold)))
                          (when (> (cdr fail-res) 0)
                            (setq retained (car fail-res))
                            (setq failed-dropped (cdr fail-res))
                            (setq steps-chars (cl-loop for g in retained sum (plist-get g :chars)))
                            (setq rem-after-dedup (+ head-chars prev-alert-chars steps-chars rem-tail-chars)))))
                      ;; Phase 1c: if committed prior-turn prefix crowds out the active turn, trim oldest prefix turns first
                      (when (and (> rem-after-dedup max-chars)
                                 (> prefix-len 0)
                                 (> head-chars (floor (* max-chars 0.50))))
                        (let* ((prefix-chunks (macher-agent-wire--split-prefix-turns prefix-entries))
                               (prefix-target (floor (* max-chars 0.50)))
                               (cur-rem rem-after-dedup)
                               (trimmed-any nil))
                          (while (and prefix-chunks
                                      (> cur-rem prefix-target))
                            (let ((chunk (pop prefix-chunks)))
                              (setq cur-rem (- cur-rem (plist-get chunk :chars)))
                              (setq trimmed-any t)))
                          (when trimmed-any
                            (setq prefix-trimmed t)
                            (setq prefix-entries
                                  (cl-loop for c in prefix-chunks append (plist-get c :entries)))
                            (setq new-prefix-len (length prefix-entries))
                            (setq head-entries (append prefix-entries user-entries))
                            (setq head-chars (macher-agent-wire-estimate-chars head-entries))
                            (setq rem-after-dedup (+ head-chars prev-alert-chars steps-chars rem-tail-chars)))))
                      ;; Phase 2: quantised open-turn step eviction with guaranteed working budget
                      (let* ((open-budget (max (- max-chars head-chars)
                                               (floor (* max-chars 0.35))))
                             (effective-max (+ head-chars open-budget)))
                        (when (and (> rem-after-dedup effective-max)
                                   (> (length retained) 1))
                          (let* ((raw-ratio
                                  (or (buffer-local-value
                                       'macher-agent-wire-open-turn-compaction-ratio orig-buf)
                                      (buffer-local-value
                                       'macher-agent-context-compaction-ratio orig-buf)
                                      0.70))
                                 (ratio (max 0.0 (min 0.99 (float raw-ratio))))
                                 (target-chars (+ head-chars (floor (* open-budget (- 1.0 ratio)))))
                                 (alert-est (if (> prev-alert-len 0) prev-alert-chars 260))
                                 (rem (+ head-chars alert-est steps-chars rem-tail-chars)))
                            (while (and (> rem target-chars)
                                        (> (length retained) 1))
                              (let ((dropped (pop retained)))
                                (setq rem (- rem (plist-get dropped :chars)))
                                (setq dropped-count (1+ dropped-count)))))))
                      (cond
                       ((> dropped-count 0)
                        (let* ((total-evicted (+ prev-evicted dropped-count failed-dropped))
                               (alert-entries (macher-agent-wire--format-open-turn-alert-entries
                                               backend data total-evicted))
                               (new-prompts (append head-entries
                                                    alert-entries
                                                    (cl-loop for g in retained
                                                             append (plist-get g :entries))
                                                    remainder))
                               (new-data (macher-agent-wire--replace-data-prompts data new-prompts)))
                          (when new-data
                            (let ((upd (copy-sequence info)))
                              (setq upd (plist-put upd :data new-data))
                              (when prefix-trimmed
                                (setq upd (plist-put upd :macher-agent-wire-prefix-len new-prefix-len)))
                              (setq upd (plist-put upd :macher-agent-wire-open-evicted-steps total-evicted))
                              (setq upd (plist-put upd :macher-agent-wire-open-alert-len (length alert-entries)))
                              (setq upd (plist-put upd :macher-agent-wire-wait-len (length new-prompts)))
                              upd))))
                       ((or dedup-changed (> failed-dropped 0) prefix-trimmed)
                        (let* ((new-prompts (append head-entries
                                                    prev-alert-entries
                                                    (cl-loop for g in retained
                                                             append (plist-get g :entries))
                                                    remainder))
                               (new-data (macher-agent-wire--replace-data-prompts data new-prompts)))
                          (when new-data
                            (let ((upd (copy-sequence info)))
                              (setq upd (plist-put upd :data new-data))
                              (when prefix-trimmed
                                (setq upd (plist-put upd :macher-agent-wire-prefix-len new-prefix-len)))
                              (setq upd (plist-put upd :macher-agent-wire-wait-len (length new-prompts)))
                              upd))))
                       (t nil)))))))))))))

(defun macher-agent-wire--handle-wait (fsm)
  "Prepare shadow wire state and callback wrapping on FSM entry to `WAIT'."
  (macher-agent-wire--apply-prefix-to-fsm fsm)
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let* ((info (gptel-fsm-info fsm))
           (target-buf (and (macher-agent-plist-p info) (plist-get info :buffer))))
      (when (and (macher-agent-plist-p info)
                 (not (plist-get info :macher-agent-wire-turn-invalidated))
                 (macher-agent-wire--enabled-p target-buf info))
        (if (plist-get info :macher-agent-turn-started)
            (progn
              (macher-agent-wire--close-open-visible-reasoning fsm target-buf)
              (let* ((new-info (copy-sequence (gptel-fsm-info fsm)))
                     (pruned-info (macher-agent-wire--prune-open-turn-data target-buf new-info))
                     (_ (when pruned-info (setq new-info pruned-info)))
                     (data (plist-get new-info :data))
                     (wait-len (length (macher-agent-existing-prompts-from-data data)))
                     (tm (plist-get new-info :tracking-marker))
                     (prev-tend (plist-get new-info :macher-agent-orig-tools-end)))
                (when (and (markerp tm)
                           (eq (marker-buffer tm) target-buf)
                           (or (null prev-tend)
                               (> (marker-position tm) prev-tend)))
                  (setq new-info (plist-put new-info :macher-agent-orig-tools-end
                                            (marker-position tm))))
                (dolist (k '(:reasoning :reasoning-chunks :reasoning-block
                                        :reasoning-marker :partial_reasoning
                                        :signature))
                  (cl-remf new-info k))
                (setq new-info (plist-put new-info :macher-agent-wire-wait-len wait-len))
                (setq new-info (plist-put new-info :macher-agent-wire-post-tool-wait t))
                (macher-agent-set-fsm-info fsm new-info)
                (setf (gptel-fsm-info fsm) new-info)))
          (let* ((wbuf (macher-agent-wire-buffer-for target-buf t))
                 (data (plist-get info :data))
                 (prefix-len (or (plist-get info :macher-agent-wire-prefix-len) 0))
                 (total-now (length (macher-agent-existing-prompts-from-data data)))
                 (user-len (or (plist-get info :macher-agent-wire-user-len)
                               (max 0 (- total-now prefix-len))))
                 (is-push-turn (plist-get info :macher-agent-wire-push-turn))
                 (pbounds (plist-get info :macher-agent-prompt-bounds))
                 (pos-m (plist-get info :position))
                 (pbeg (if is-push-turn
                           nil
                         (or (car-safe pbounds)
                             (with-current-buffer target-buf
                               (macher-agent-prompt-start-pos
                                (or (and (markerp pos-m) (eq (marker-buffer pos-m) target-buf)
                                         (marker-position pos-m))
                                    (point-max)))))))
                 (pend (if is-push-turn
                           nil
                         (or (cdr-safe pbounds)
                             (and (markerp pos-m) (eq (marker-buffer pos-m) target-buf)
                                  (marker-position pos-m))
                             (with-current-buffer target-buf (point-max)))))
                 (prompt-text
                  (or (plist-get info :macher-agent-clean-prompt-text)
                      (and is-push-turn (plist-get info :macher-agent-wire-push-prompt))
                      (if (and pbeg pend)
                          (with-current-buffer target-buf
                            (let ((b (max (point-min) (min (point-max) pbeg)))
                                  (e (max (point-min) (min (point-max) pend))))
                              (if (< b e) (buffer-substring-no-properties b e) "")))
                        "")))
                 (pbeg-m (when (integerp pbeg)
                           (with-current-buffer target-buf
                             (let ((m (set-marker (make-marker)
                                                  (max (point-min) (min (point-max) pbeg))
                                                  target-buf)))
                               (set-marker-insertion-type m nil)
                               m))))
                 (pend-m (when (integerp pend)
                           (with-current-buffer target-buf
                             (let ((m (set-marker (make-marker)
                                                  (max (point-min) (min (point-max) pend))
                                                  target-buf)))
                               (set-marker-insertion-type m nil)
                               m))))
                 (shadow-start nil)
                 (shadow-uend nil)
                 (new-info (copy-sequence info)))
            (with-current-buffer wbuf
              (let ((inhibit-read-only t)
                    (inhibit-modification-hooks t))
                (save-excursion
                  (goto-char (point-max))
                  (setq shadow-start (point))
                  (let ((txt (if (string-empty-p (string-trim prompt-text))
                                 "### \n\n"
                               (concat (string-trim-right prompt-text) "\n\n"))))
                    (insert txt)
                    (remove-text-properties shadow-start (point) '(gptel nil front-sticky nil)))
                  (setq shadow-uend (point)))))
            (setq new-info (plist-put new-info :macher-agent-turn-started t))
            (setq new-info (plist-put new-info :macher-agent-wire-prefix-len prefix-len))
            (setq new-info (plist-put new-info :macher-agent-wire-user-len user-len))
            (setq new-info (plist-put new-info :macher-agent-wire-wait-len total-now))
            (setq new-info (plist-put new-info :macher-agent-wire-open-evicted-steps 0))
            (setq new-info (plist-put new-info :macher-agent-wire-open-alert-len 0))
            (setq new-info (plist-put new-info :macher-agent-prompt-markers (cons pbeg-m pend-m)))
            (setq new-info (plist-put new-info :macher-agent-orig-tools-end nil))
            (setq new-info (plist-put new-info :macher-agent-wire-shadow-turn-start shadow-start))
            (setq new-info (plist-put new-info :macher-agent-wire-shadow-user-end shadow-uend))
            (setq new-info (plist-put new-info :macher-agent-wire-shadow-tools-end shadow-uend))
            (setq new-info (plist-put new-info :macher-agent-wire-shadow-final-written nil))
            (unless (plist-get new-info :macher-agent-wire-cb-wrapped)
              (let* ((base-cb (or (plist-get new-info :callback)
                                  (if (and (plist-get new-info :stream)
                                           (bound-and-true-p gptel-use-curl))
                                      #'gptel-curl--stream-insert-response
                                    #'gptel--insert-response)))
                     (core-cb (if (plist-get new-info :macher-agent-cb-wrapped)
                                  base-cb
                                (macher-agent-wrap-fsm-callback fsm target-buf base-cb)))
                     (wrapped (macher-agent-wire--make-wrapped-callback fsm target-buf core-cb)))
                (setq new-info (plist-put new-info :callback wrapped))
                (setq new-info (plist-put new-info :macher-agent-cb-wrapped t))
                (setq new-info (plist-put new-info :macher-agent-wire-cb-wrapped t))))
            (macher-agent-set-fsm-info fsm new-info)
            (setf (gptel-fsm-info fsm) new-info)))))))

(defun macher-agent-wire--part-visible-p (part)
  "Return non-nil when Gemini content PART carries visible non-thought output."
  (when (macher-agent-plist-p part)
    (or (plist-get part :functionCall)
        (plist-get part :functionResponse)
        (plist-get part :inlineData)
        (plist-get part :fileData)
        (and (not (plist-get part :thought))
             (let ((txt (plist-get part :text)))
               (and (stringp txt) (not (string-empty-p txt))))))))

(defun macher-agent-wire--content-block-visible-p (blk)
  "Return non-nil when OpenAI/Anthropic block BLK carries visible output."
  (when (macher-agent-plist-p blk)
    (let ((btype (plist-get blk :type)))
      (unless (member btype '("thinking" "redacted_thinking" thinking redacted_thinking))
        (or (member btype '("tool_use" "tool_result" "image" tool_use tool_result image))
            (let ((txt (or (plist-get blk :text) (plist-get blk :content))))
              (and (stringp txt) (not (string-empty-p txt)))))))))

(defun macher-agent-wire--entry-has-visible-output-p (entry)
  "Return non-nil when wire message ENTRY contains visible non-thought output."
  (when (macher-agent-plist-p entry)
    (let ((parts (plist-get entry :parts))
          (content (plist-get entry :content))
          (tool-calls (plist-get entry :tool_calls)))
      (cond
       ((and tool-calls (> (length tool-calls) 0)) t)
       ((or (vectorp parts) (consp parts))
        (cl-some #'macher-agent-wire--part-visible-p (append parts nil)))
       ((stringp content)
        (not (string-empty-p content)))
       ((or (vectorp content) (consp content))
        (cl-some #'macher-agent-wire--content-block-visible-p (append content nil)))
       (t nil)))))

(defun macher-agent-wire--ensure-entry-visible-text (entry fallback-text)
  "Return copy of wire message ENTRY with visible FALLBACK-TEXT populated.
Preserves existing thought blocks and thought signatures so providers
that strip prior-turn thoughts do not collapse ENTRY into an empty turn."
  (let ((copy (copy-sequence entry)))
    (cond
     ((plist-member copy :parts)
      (let* ((raw-parts (plist-get copy :parts))
             (was-vec (vectorp raw-parts))
             (plist-parts (append raw-parts nil))
             (replaced nil)
             (updated
              (mapcar (lambda (p)
                        (if (and (not replaced)
                                 (macher-agent-plist-p p)
                                 (not (plist-get p :thought))
                                 (stringp (plist-get p :text))
                                 (string-empty-p (plist-get p :text)))
                            (progn
                              (setq replaced t)
                              (plist-put (copy-sequence p) :text fallback-text))
                          p))
                      plist-parts)))
        (unless replaced
          (setq updated (append updated (list (list :text fallback-text)))))
        (plist-put copy :parts (if was-vec (vconcat updated) updated))))
     ((and (plist-member copy :content)
           (or (vectorp (plist-get copy :content))
               (and (listp (plist-get copy :content))
                    (macher-agent-plist-p (car (plist-get copy :content))))))
      (let* ((raw-c (plist-get copy :content))
             (was-vec (vectorp raw-c))
             (updated (append (append raw-c nil)
                              (list (list :type "text" :text fallback-text)))))
        (plist-put copy :content (if was-vec (vconcat updated) updated))))
     (t
      (plist-put copy :content fallback-text)))))

(defun macher-agent-wire--ensure-final-entry (fsm final-text)
  "Ensure FSM `:data' contains the final assistant message for FINAL-TEXT."
  (let* ((info (gptel-fsm-info fsm))
         (backend (and (macher-agent-plist-p info) (plist-get info :backend)))
         (data (and (macher-agent-plist-p info) (plist-get info :data)))
         (wait-len (or (plist-get info :macher-agent-wire-wait-len) 0))
         (cur-len (length (macher-agent-existing-prompts-from-data data))))
    (when (and backend
               (listp data)
               (keywordp (car data))
               (<= cur-len wait-len)
               (stringp final-text)
               (not (string-empty-p final-text))
               (fboundp 'gptel--parse-list)
               (fboundp 'gptel--inject-prompt))
      (let* ((gptel-backend backend)
             (gptel-cache nil)
             (parsed (ignore-errors (gptel--parse-list backend (list nil final-text))))
             (asst-msg (car parsed)))
        (when asst-msg
          (gptel--inject-prompt backend data asst-msg))))))

(defun macher-agent-wire--extract-shadow-final-text (wbuf from-pos)
  "Extract `'response'-propertised text in shadow buffer WBUF from FROM-POS."
  (when (and (bufferp wbuf) (buffer-live-p wbuf) (integerp from-pos))
    (with-current-buffer wbuf
      (let ((pos (max (point-min) (min (point-max) from-pos)))
            (limit (point-max))
            (parts nil))
        (while (< pos limit)
          (let ((prop (get-text-property pos 'gptel))
                (next (next-single-property-change pos 'gptel wbuf limit)))
            (when (eq prop 'response)
              (push (buffer-substring-no-properties pos next) parts))
            (setq pos next)))
        (apply #'concat (nreverse parts))))))

(defun macher-agent-wire-annotate-shadow-span (wbuf sbeg send props)
  "Attach PROPS plist with a fresh `macher-agent-span-id' on WBUF `[SBEG, SEND)'."
  (with-current-buffer wbuf
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (b (max (point-min) (min (point-max) sbeg)))
          (e (max (point-min) (min (point-max) send))))
      (when (<= b e)
        (when (= b e)
          (save-excursion
            (goto-char b)
            (insert "\n")
            (put-text-property b (point) 'gptel 'ignore)
            (setq e (point))))
        (setq-local macher-agent-wire--span-counter (1+ macher-agent-wire--span-counter))
        (add-text-properties
         b e
         (append (list 'macher-agent-span-id macher-agent-wire--span-counter)
                 props)))
      e)))

(defun macher-agent-wire--record-api-tokens (fsm)
  "Capture single-call `:tokens' from FSM onto its origin buffer."
  (when (and fsm (fboundp 'gptel-fsm-info))
    (when-let* ((info (ignore-errors (gptel-fsm-info fsm)))
                ((macher-agent-plist-p info))
                (tokens (plist-get info :tokens))
                ((macher-agent-plist-p tokens))
                (target-buf (plist-get info :buffer))
                ((buffer-live-p target-buf)))
      (with-current-buffer target-buf
        (setq-local macher-agent-wire--last-api-tokens (copy-sequence tokens))
        (setq-local macher-agent-wire--last-api-tokens-stale nil)))))

(defun macher-agent-wire--capture-done (fsm)
  "Commit lossless wire entries and markers for FSM into shadow wire buffer."
  (macher-agent-wire--record-api-tokens fsm)
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let* ((info (gptel-fsm-info fsm))
           (target-buf (and (macher-agent-plist-p info) (plist-get info :buffer))))
      (when (and (macher-agent-plist-p info)
                 (plist-get info :macher-agent-turn-started)
                 (not (plist-get info :macher-agent-wire-turn-invalidated))
                 (not (plist-get info :macher-agent-wire-done-captured))
                 (macher-agent-wire--enabled-p target-buf info))
        (macher-agent-wire--close-open-visible-reasoning fsm target-buf)
        (setq info (gptel-fsm-info fsm))
        (let* ((wbuf (macher-agent-wire-buffer-for target-buf t))
               (backend (plist-get info :backend))
               (btype (and backend (type-of backend)))
               (start-m (plist-get info :position))
               (track-m (or (plist-get info :tracking-marker) start-m))
               (rbeg (if (and (markerp start-m) (eq (marker-buffer start-m) target-buf))
                         (marker-position start-m)
                       (with-current-buffer target-buf (point-max))))
               (rend (if (and (markerp track-m) (eq (marker-buffer track-m) target-buf))
                         (marker-position track-m)
                       rbeg))
               (s-start (plist-get info :macher-agent-wire-shadow-turn-start))
               (s-uend (plist-get info :macher-agent-wire-shadow-user-end))
               (s-tend (plist-get info :macher-agent-wire-shadow-tools-end))
               (post-tool-wait (plist-get info :macher-agent-wire-post-tool-wait))
               (orig-tools-end (plist-get info :macher-agent-orig-tools-end))
               (final-vis-beg (if (and (integerp orig-tools-end) (> orig-tools-end rbeg))
                                  (min rend orig-tools-end)
                                rbeg))
               (vis-text (with-current-buffer target-buf
                           (let ((b (max (point-min) (min (point-max) final-vis-beg)))
                                 (e (max (point-min) (min (point-max) rend))))
                             (if (< b e)
                                 (macher-agent-extract-turn-response-text b e)
                               ""))))
               (raw-md-text (when (plist-get info :macher-agent-wire-shadow-final-written)
                              (macher-agent-wire--extract-shadow-final-text wbuf s-tend)))
               (wire-final-text (if (and (stringp raw-md-text)
                                         (not (string-empty-p raw-md-text)))
                                    raw-md-text
                                  vis-text))
               (ensured-final-text
                (if (and (string-empty-p wire-final-text) post-tool-wait)
                    "[No visible response]"
                  wire-final-text)))
          (macher-agent-wire--shadow-close-reasoning-fence wbuf fsm)
          (macher-agent-wire--ensure-final-entry fsm ensured-final-text)
          (let* ((data (plist-get (gptel-fsm-info fsm) :data))
                 (all-prompts (macher-agent-existing-prompts-from-data data))
                 (total-len (length all-prompts))
                 (prefix-len (min total-len
                                  (or (plist-get info :macher-agent-wire-prefix-len) 0)))
                 (user-len (min (- total-len prefix-len)
                                (or (plist-get info :macher-agent-wire-user-len) 0)))
                 (tools-start (+ prefix-len user-len))
                 (wait-len (max tools-start
                                (min total-len
                                     (or (plist-get info :macher-agent-wire-wait-len)
                                         tools-start))))
                 (user-entries (macher-agent-wire-deep-copy-data
                                (seq-subseq all-prompts prefix-len tools-start)))
                 (tool-entries (macher-agent-wire-deep-copy-data
                                (seq-subseq all-prompts tools-start wait-len)))
                 (raw-final-entries (macher-agent-wire-deep-copy-data
                                     (nthcdr wait-len all-prompts)))
                 (final-entries
                  (if (and raw-final-entries
                           (null tool-entries)
                           (not (cl-some #'macher-agent-wire--entry-has-visible-output-p
                                         raw-final-entries)))
                      (let* ((fallback (if (and (stringp wire-final-text)
                                                (not (string-empty-p wire-final-text)))
                                           wire-final-text
                                         "[No visible response]"))
                             (head (butlast raw-final-entries))
                             (tail (car (last raw-final-entries))))
                        (append head
                                (list (macher-agent-wire--ensure-entry-visible-text
                                       tail fallback))))
                    raw-final-entries))
                 (orig-tend (cond
                             ((and tool-entries final-entries)
                              (max rbeg (min rend
                                             (or (plist-get info :macher-agent-orig-tools-end)
                                                 rbeg))))
                             (tool-entries rend)
                             (t rbeg)))
                 (pmarkers (plist-get info :macher-agent-prompt-markers))
                 (pbeg-m (car-safe pmarkers))
                 (pend-m (cdr-safe pmarkers))
                 (rbeg-m (with-current-buffer target-buf
                           (let ((m (set-marker (make-marker)
                                                (max (point-min) (min (point-max) rbeg))
                                                target-buf)))
                             (set-marker-insertion-type m nil)
                             m)))
                 (orig-tend-m (with-current-buffer target-buf
                                (let ((m (set-marker (make-marker)
                                                     (max (point-min) (min (point-max) orig-tend))
                                                     target-buf)))
                                  (set-marker-insertion-type m nil)
                                  m)))
                 (rend-m (with-current-buffer target-buf
                           (let ((m (set-marker (make-marker)
                                                (max (point-min) (min (point-max) rend))
                                                target-buf)))
                             (set-marker-insertion-type m nil)
                             m)))
                 (u-hash (and pbeg-m pend-m
                              (macher-agent-wire-norm-hash target-buf pbeg-m pend-m)))
                 (u-nonempty (and u-hash (not (eql u-hash (sxhash-equal "")))))
                 (t-hash (macher-agent-wire-norm-hash target-buf rbeg-m orig-tend-m))
                 (t-nonempty (not (eql t-hash (sxhash-equal ""))))
                 (f-hash (macher-agent-wire-norm-hash target-buf orig-tend-m rend-m))
                 (f-nonempty (not (eql f-hash (sxhash-equal ""))))
                 (r-nonempty (or t-nonempty f-nonempty))
                 (turn-id (with-current-buffer target-buf
                            (setq-local macher-agent-wire-backend backend)
                            (setq-local macher-agent-wire-turn-counter
                                        (1+ macher-agent-wire-turn-counter)))))
            (when (not r-nonempty)
              (with-current-buffer target-buf
                (let ((p (marker-position rend-m)))
                  (when (and (> p (point-min)) (eq (char-before p) ?\n))
                    (with-silent-modifications
                      (add-text-properties
                       (1- p) p '(gptel ignore rear-nonsticky (gptel))))))))
            (when (and (= prefix-len 0)
                       (with-current-buffer target-buf
                         (and (bound-and-true-p gptel-context)
                              (bound-and-true-p gptel-use-context)))
                       (fboundp 'gptel-context--collect-media))
              (with-current-buffer target-buf
                (when-let* ((mlist (ignore-errors (gptel-context--collect-media))))
                  (setq-local macher-agent-wire--last-media-hash (sxhash-equal mlist)))))
            (with-current-buffer wbuf
              (let ((inhibit-read-only t)
                    (inhibit-modification-hooks t))
                (when (and final-entries
                           (not (plist-get info :macher-agent-wire-shadow-final-written))
                           (not (string-empty-p wire-final-text)))
                  (save-excursion
                    (goto-char (point-max))
                    (let ((pt (point)))
                      (insert wire-final-text)
                      (put-text-property pt (point) 'gptel 'response))))
                (save-excursion
                  (goto-char (point-max))
                  (unless (eq (char-before) ?\n)
                    (let ((pt (point)))
                      (insert "\n\n")
                      (put-text-property pt (point) 'gptel 'ignore))))))
            (let ((is-push-turn (plist-get info :macher-agent-wire-push-turn)))
              (when (and user-entries (integerp s-start) (integerp s-uend)
                         (or is-push-turn (and pbeg-m pend-m)))
                (let ((new-uend
                       (macher-agent-wire-annotate-shadow-span
                        wbuf s-start s-uend
                        (if is-push-turn
                            (list 'macher-agent-turn-id turn-id
                                  'macher-agent-span-kind 'user-prompt
                                  'macher-agent-wire-entries user-entries
                                  'macher-agent-wire-backend-type btype
                                  'macher-agent-wire-chars (macher-agent-wire-estimate-chars user-entries)
                                  'macher-agent-wire-detached t)
                          (list 'macher-agent-turn-id turn-id
                                'macher-agent-span-kind 'user-prompt
                                'macher-agent-wire-entries user-entries
                                'macher-agent-wire-backend-type btype
                                'macher-agent-wire-chars (macher-agent-wire-estimate-chars user-entries)
                                'macher-agent-orig-beg pbeg-m
                                'macher-agent-orig-end pend-m
                                'macher-agent-orig-nonempty u-nonempty
                                'macher-agent-norm-hash u-hash)))))
                  (when (= s-tend s-uend)
                    (setq s-tend new-uend))
                  (setq s-uend new-uend))))
            (when (and tool-entries (integerp s-uend) (integerp s-tend))
              (setq s-tend
                    (macher-agent-wire-annotate-shadow-span
                     wbuf s-uend s-tend
                     (list 'macher-agent-turn-id turn-id
                           'macher-agent-span-kind 'tool-step
                           'macher-agent-wire-entries tool-entries
                           'macher-agent-wire-backend-type btype
                           'macher-agent-wire-chars (macher-agent-wire-estimate-chars tool-entries)
                           'macher-agent-orig-beg rbeg-m
                           'macher-agent-orig-end orig-tend-m
                           'macher-agent-prompt-beg pbeg-m
                           'macher-agent-prompt-end pend-m
                           'macher-agent-orig-nonempty t-nonempty
                           'macher-agent-norm-hash t-hash))))
            (when (and final-entries (integerp s-tend))
              (macher-agent-wire-annotate-shadow-span
               wbuf s-tend (with-current-buffer wbuf (point-max))
               (list 'macher-agent-turn-id turn-id
                     'macher-agent-span-kind 'model-final
                     'macher-agent-wire-entries final-entries
                     'macher-agent-wire-backend-type btype
                     'macher-agent-wire-chars (macher-agent-wire-estimate-chars final-entries)
                     'macher-agent-orig-beg orig-tend-m
                     'macher-agent-orig-end rend-m
                     'macher-agent-prompt-beg pbeg-m
                     'macher-agent-prompt-end rend-m
                     'macher-agent-orig-nonempty f-nonempty
                     'macher-agent-norm-hash f-hash)))
            (let ((done-info (copy-sequence (gptel-fsm-info fsm))))
              (setq done-info (plist-put done-info :macher-agent-wire-done-captured t))
              (setq done-info (plist-put done-info :macher-agent-wire-captured-turn-id turn-id))
              (when r-nonempty
                (setq done-info (plist-put done-info :macher-agent-response-end-marker rend-m)))
              (macher-agent-set-fsm-info fsm done-info)
              (setf (gptel-fsm-info fsm) done-info))))))))

(defun macher-agent-wire--finalize-done (fsm)
  "Keep response end-marker locked and commit staged context edits on FSM `DONE'."
  (when (and fsm (fboundp 'gptel-fsm-state) (eq (gptel-fsm-state fsm) 'DONE))
    (when-let* ((info (ignore-errors (gptel-fsm-info fsm)))
                ((macher-agent-plist-p info))
                (target-buf (plist-get info :buffer))
                ((buffer-live-p target-buf)))
      (let* ((rend-m (plist-get info :macher-agent-response-end-marker))
             (track-m (plist-get info :tracking-marker))
             (pos-m (plist-get info :position))
             (captured-tid (plist-get info :macher-agent-wire-captured-turn-id))
             (active-end
              (cond
               ((and (markerp rend-m) (eq (marker-buffer rend-m) target-buf))
                (marker-position rend-m))
               ((and (markerp track-m) (eq (marker-buffer track-m) target-buf))
                (marker-position track-m))
               ((and (markerp pos-m) (eq (marker-buffer pos-m) target-buf))
                (marker-position pos-m))
               (t nil))))
        (with-current-buffer target-buf
          (when (and (markerp rend-m)
                     (eq (marker-buffer rend-m) target-buf))
            (set-marker-insertion-type rend-m nil)))
        (when (buffer-local-value 'macher-agent-wire--pending-context-edits target-buf)
          (macher-agent-wire-apply-pending-context-edits target-buf captured-tid active-end))))))

(defun macher-agent-wire--unclosed-fence-closer (buf beg end _info)
  "Return closing fence string if BUF `[BEG, END)' has an unclosed block.
Checks Org reasoning tags or Markdown triple-backtick parity in `[BEG, END)'."
  (with-current-buffer buf
    (save-excursion
      (if (derived-mode-p 'org-mode)
          (let ((opens 0)
                (closes 0)
                (case-fold-search t))
            (goto-char beg)
            (while (re-search-forward "^[ \t]*#\\+begin_reasoning\\b" end t)
              (setq opens (1+ opens)))
            (goto-char beg)
            (while (re-search-forward "^[ \t]*#\\+end_reasoning\\b" end t)
              (setq closes (1+ closes)))
            (when (> opens closes)
              "\n#+end_reasoning"))
        (let ((fences 0))
          (goto-char beg)
          (while (re-search-forward "^[ \t]*```" end t)
            (setq fences (1+ fences)))
          (when (cl-oddp fences)
            "\n```"))))))

(defun macher-agent-wire--sanitize-aborted-response (target-buf info)
  "Sanitise partial streamed output in TARGET-BUF from FSM INFO on `ERRS'/`ABRT'.
Closes any unclosed reasoning or code fence, marks the aborted turn
region `gptel' `ignore' with `rear-nonsticky' so typing never inherits
response properties or leaves dangling duplicate user prompts, and
appends an unpropertised prompt separator when active."
  (when (and (bufferp target-buf) (buffer-live-p target-buf)
             (macher-agent-plist-p info))
    (let ((start-m (plist-get info :position))
          (track-m (plist-get info :tracking-marker))
          (pmarkers (plist-get info :macher-agent-prompt-markers)))
      (when (and (markerp start-m) (eq (marker-buffer start-m) target-buf)
                 (markerp track-m) (eq (marker-buffer track-m) target-buf))
        (with-current-buffer target-buf
          (set-marker-insertion-type track-m nil)
          (let* ((start-pos (max (point-min) (min (point-max) (marker-position start-m))))
                 (end-pos (max start-pos (min (point-max) (marker-position track-m))))
                 (pbeg-m (car-safe pmarkers))
                 (pbeg-pos (when (and (markerp pbeg-m) (eq (marker-buffer pbeg-m) target-buf))
                             (max (point-min) (min start-pos (marker-position pbeg-m)))))
                 (mark-beg (if (and pbeg-pos (< pbeg-pos start-pos))
                               pbeg-pos
                             start-pos)))
            (when (< start-pos end-pos)
              (save-excursion
                (when-let* ((closer (macher-agent-wire--unclosed-fence-closer
                                     target-buf start-pos end-pos info)))
                  (goto-char end-pos)
                  (insert closer)
                  (setq end-pos (point)))
                (remove-text-properties mark-beg end-pos '(front-sticky nil))
                (add-text-properties
                 mark-beg end-pos
                 '(gptel ignore macher-agent-aborted t))
                ;; Preserve any existing rear-nonsticky properties while adding gptel & macher-agent-aborted
                (let ((p mark-beg))
                  (while (< p end-pos)
                    (let* ((nx (next-single-property-change p 'rear-nonsticky target-buf end-pos))
                           (existing (get-text-property p 'rear-nonsticky))
                           (merged
                            (cond
                             ((eq existing t) t)
                             ((listp existing)
                              (let ((lst (copy-sequence existing)))
                                (unless (memq 'macher-agent-aborted lst)
                                  (push 'macher-agent-aborted lst))
                                (unless (memq 'gptel lst)
                                  (push 'gptel lst))
                                lst))
                             (t '(gptel macher-agent-aborted)))))
                      (put-text-property p nx 'rear-nonsticky merged)
                      (setq p nx))))
                (when (and (bound-and-true-p gptel-mode)
                           (not (plist-get info :in-place)))
                  (let* ((raw-sep (or (bound-and-true-p gptel-response-separator) "\n\n"))
                         (sep (substring-no-properties (if (stringp raw-sep) raw-sep "\n\n")))
                         (raw-pfx (when (fboundp 'gptel-prompt-prefix-string)
                                    (ignore-errors (gptel-prompt-prefix-string))))
                         (pfx (substring-no-properties (if (stringp raw-pfx) raw-pfx "")))
                         (pfx-trim (replace-regexp-in-string "\\`[ \t\r\n]+" "" pfx))
                         (tail-str (buffer-substring-no-properties end-pos (point-max)))
                         (already-has-tail
                          (or (not (string-blank-p tail-str))
                              (and (not (string-empty-p pfx-trim))
                                   (string-prefix-p pfx-trim (string-trim-left tail-str))))))
                    (unless already-has-tail
                      (goto-char end-pos)
                      (when (string-blank-p tail-str)
                        (delete-region end-pos (point-max)))
                      (insert sep pfx))))))))))))

(defun macher-agent-wire--rollback-turn (fsm)
  "Roll back uncommitted shadow wire turn output on FSM `ERRS' or `ABRT'."
  (macher-agent-wire--record-api-tokens fsm)
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let* ((info (gptel-fsm-info fsm))
           (target-buf (and (macher-agent-plist-p info) (plist-get info :buffer))))
      ;; Always clear staged context edits and replace-all stop flag on ERRS/ABRT
      (when (and (bufferp target-buf) (buffer-live-p target-buf))
        (with-current-buffer target-buf
          (setq-local macher-agent-wire--pending-context-edits nil))
        (macher-agent-turn-clear-stop target-buf :replace-all))
      (when (and (macher-agent-plist-p info)
                 (plist-get info :macher-agent-turn-started)
                 (not (plist-get info :macher-agent-wire-done-captured)))
        (macher-agent-wire--sanitize-aborted-response target-buf info)
        (when-let* ((pmarkers (plist-get info :macher-agent-prompt-markers)))
          (when (markerp (car-safe pmarkers)) (set-marker (car pmarkers) nil))
          (when (markerp (cdr-safe pmarkers)) (set-marker (cdr pmarkers) nil)))
        (when-let* ((wbuf (and target-buf (macher-agent-wire-buffer-for target-buf nil)))
                    (s-start (plist-get info :macher-agent-wire-shadow-turn-start)))
          (with-current-buffer wbuf
            (let ((inhibit-read-only t)
                  (inhibit-modification-hooks t)
                  (b (max (point-min) (min (point-max) s-start))))
              (when (< b (point-max))
                (macher-agent-wire--clear-buffer-markers wbuf b (point-max))
                (delete-region b (point-max))))))
        (let ((clean-info (plist-put (copy-sequence info)
                                     :macher-agent-turn-started nil)))
          (macher-agent-set-fsm-info fsm clean-info)
          (setf (gptel-fsm-info fsm) clean-info))))))

;;; Branch Cloning, Clearing, and Interactive Inspection

(defun macher-agent-wire-clone-buffer (parent-buf child-buf)
  "Clone shadow wire buffer from PARENT-BUF into CHILD-BUF with fresh markers."
  (when (and (bufferp parent-buf) (buffer-live-p parent-buf)
             (bufferp child-buf) (buffer-live-p child-buf)
             (macher-agent-wire-has-spans-p parent-buf))
    (when-let* ((parent-wbuf (macher-agent-wire-buffer-for parent-buf nil))
                (child-wbuf (macher-agent-wire-buffer-for child-buf t)))
      (let ((raw-copy (with-current-buffer parent-wbuf (buffer-string)))
            (turn-cnt (buffer-local-value 'macher-agent-wire-turn-counter parent-buf))
            (horizon-tid (buffer-local-value 'macher-agent-wire-horizon-turn-id parent-buf))
            (horizon-lines (buffer-local-value 'macher-agent-wire-horizon-lines-deleted parent-buf))
            (dedup-tid (buffer-local-value 'macher-agent-wire-dedup-turn-id parent-buf))
            (span-cnt (buffer-local-value 'macher-agent-wire--span-counter parent-wbuf))
            (media-h (buffer-local-value 'macher-agent-wire--last-media-hash parent-buf))
            (last-toks (buffer-local-value 'macher-agent-wire--last-api-tokens parent-buf))
            (toks-stale (buffer-local-value 'macher-agent-wire--last-api-tokens-stale parent-buf))
            (wire-b (buffer-local-value 'macher-agent-wire-backend parent-buf))
            (parent-detached (buffer-local-value 'macher-agent-wire--detached-ranges parent-buf))
            (marker-map (make-hash-table :test 'eq)))
        (macher-agent-wire--clear-detached-ranges child-buf)
        (with-current-buffer child-buf
          (setq-local macher-agent-wire-turn-counter turn-cnt)
          (setq-local macher-agent-wire-horizon-turn-id horizon-tid)
          (setq-local macher-agent-wire-horizon-lines-deleted horizon-lines)
          (setq-local macher-agent-wire-dedup-turn-id dedup-tid)
          (setq-local macher-agent-wire--last-media-hash media-h)
          (setq-local macher-agent-wire--last-api-tokens
                      (and (listp last-toks) (copy-sequence last-toks)))
          (setq-local macher-agent-wire--last-api-tokens-stale toks-stale)
          (setq-local macher-agent-wire-backend wire-b)
          (dolist (pair parent-detached)
            (let ((bm (car-safe pair))
                  (em (cdr-safe pair)))
              (when (and (markerp bm) (markerp em)
                         (eq (marker-buffer bm) parent-buf)
                         (eq (marker-buffer em) parent-buf))
                (macher-agent-wire--record-detached-range
                 child-buf (marker-position bm) (marker-position em))))))
        (with-current-buffer child-wbuf
          (let ((inhibit-read-only t)
                (inhibit-modification-hooks t))
            (erase-buffer)
            (insert raw-copy)
            (setq-local macher-agent-wire--span-counter span-cnt)
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (let ((next (next-single-property-change
                             pos 'macher-agent-span-id child-wbuf (point-max))))
                  (when (get-text-property pos 'macher-agent-span-id)
                    (dolist (prop '(macher-agent-orig-beg
                                    macher-agent-orig-end
                                    macher-agent-prompt-beg
                                    macher-agent-prompt-end))
                      (let ((pm (get-text-property pos prop)))
                        (when (and (markerp pm) (eq (marker-buffer pm) parent-buf))
                          (let ((cm (or (gethash pm marker-map)
                                        (with-current-buffer child-buf
                                          (let ((m (set-marker
                                                    (make-marker)
                                                    (min (point-max)
                                                         (max (point-min) (marker-position pm)))
                                                    child-buf)))
                                            (set-marker-insertion-type m (marker-insertion-type pm))
                                            (puthash pm m marker-map)
                                            m)))))
                            (put-text-property pos next prop cm)))))
                    (when-let* ((ents (get-text-property pos 'macher-agent-wire-entries)))
                      (put-text-property
                       pos next 'macher-agent-wire-entries
                       (macher-agent-wire-deep-copy-data ents))))
                  (setq pos next))))))))))

(defun macher-agent-wire-clear-buffer (&optional buffer)
  "Clear committed spans and markers in shadow wire buffer for BUFFER."
  (interactive)
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (macher-agent-wire--clear-detached-ranges buf)
      (with-current-buffer buf
        (setq-local macher-agent-wire--last-media-hash nil)
        (setq-local macher-agent-wire--last-api-tokens nil)
        (setq-local macher-agent-wire--last-api-tokens-stale nil)
        (setq-local macher-agent-wire-backend nil)
        (setq-local macher-agent-wire-turn-counter 0)
      (setq-local macher-agent-wire--pending-context-edits nil)
        (setq-local macher-agent-wire-horizon-turn-id nil)
        (setq-local macher-agent-wire-horizon-lines-deleted nil)
        (setq-local macher-agent-wire-dedup-turn-id nil)
        (when-let* ((fsm (bound-and-true-p macher-agent-active-fsm))
                    ((fboundp 'gptel-fsm-info))
                    (info (ignore-errors (gptel-fsm-info fsm)))
                    ((macher-agent-plist-p info)))
          (let ((was-started (plist-get info :macher-agent-turn-started)))
            (when-let* ((pmarkers (plist-get info :macher-agent-prompt-markers)))
              (when (markerp (car-safe pmarkers)) (set-marker (car pmarkers) nil))
              (when (markerp (cdr-safe pmarkers)) (set-marker (cdr pmarkers) nil)))
            (dolist (k '(:macher-agent-turn-started
                         :macher-agent-wire-prefix
                         :macher-agent-wire-prefix-len
                         :macher-agent-wire-user-len
                         :macher-agent-wire-wait-len
                         :macher-agent-prompt-markers
                         :macher-agent-orig-tools-end
                         :macher-agent-wire-shadow-turn-start
                         :macher-agent-wire-shadow-user-end
                         :macher-agent-wire-shadow-tools-end
                         :macher-agent-wire-shadow-final-written
                         :macher-agent-shadow-in-reasoning))
              (when (plist-member info k)
                (setq info (plist-put info k nil))))
            (when was-started
              (setq info (plist-put info :macher-agent-wire-turn-invalidated t)))
            (macher-agent-set-fsm-info fsm info)
            (setf (gptel-fsm-info fsm) info))))
      (when-let* ((wbuf (macher-agent-wire-buffer-for buf nil)))
        (macher-agent-wire--clear-buffer-markers wbuf)
        (with-current-buffer wbuf
          (let ((inhibit-read-only t)
                (inhibit-modification-hooks t))
            (erase-buffer)
            (setq-local macher-agent-wire--span-counter 0))))
      (run-hook-with-args 'macher-agent-wire-invalidated-hook buf 'cleared))))

(defun macher-agent-wire-inspect-buffer (&optional buffer)
  "Display the hidden shadow wire buffer associated with BUFFER."
  (interactive)
  (let* ((buf (or buffer (current-buffer)))
         (wbuf (macher-agent-wire-buffer-for buf nil)))
    (if (not wbuf)
        (user-error "No shadow wire buffer recorded for %s" (buffer-name buf))
      (pop-to-buffer wbuf))))

;;; Core Hook Adapters

(defun macher-agent-wire--insert-before (handler target funcs)
  "Insert HANDLER into FUNCS immediately before TARGET, or at end."
  (if (memq handler funcs)
      funcs
    (let ((acc nil)
          (inserted nil))
      (dolist (fn funcs)
        (when (and (not inserted) (eq fn target))
          (push handler acc)
          (setq inserted t))
        (push fn acc))
      (unless inserted
        (push handler acc))
      (nreverse acc))))

(defun macher-agent-wire--stamp-push-state (fsm target-buf)
  "Stamp pending wire-only push prompt or suffix onto FSM info once for TARGET-BUF."
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let ((inf (gptel-fsm-info fsm)))
      (when (and (macher-agent-plist-p inf)
                 (not (plist-get inf :macher-agent-wire-push-stamped)))
        (let ((upd (copy-sequence inf)))
          (setq upd (plist-put upd :macher-agent-wire-push-stamped t))
          (cond
           ((and (stringp macher-agent-wire-pending-push-prompt)
                 (not (plist-get upd :macher-agent-wire-push-turn)))
            (setq upd (plist-put upd :macher-agent-wire-push-turn t))
            (setq upd (plist-put upd :macher-agent-wire-push-prompt
                                 macher-agent-wire-pending-push-prompt)))
           ((not (plist-get upd :macher-agent-wire-push-turn))
            (let* ((suffix-fn (or macher-agent-wire-prompt-suffix-function
                                  macher-agent-consume-prompt-suffix-function))
                   (sfx (or (and (stringp macher-agent-wire-pending-prompt-suffix)
                                 macher-agent-wire-pending-prompt-suffix)
                            (and (not (plist-get upd :dry-run))
                                 (functionp suffix-fn)
                                 (funcall suffix-fn target-buf fsm)))))
              (when (and (stringp sfx) (not (string-empty-p (string-trim sfx))))
                (setq upd (plist-put upd :macher-agent-wire-prompt-suffix sfx))))))
          (macher-agent-set-fsm-info fsm upd)
          (setf (gptel-fsm-info fsm) upd))))))

(defun macher-agent-wire--on-fsm-hijack (fsm target-buf)
  "Install wire callback wrapper and state handlers on FSM for TARGET-BUF."
  (when fsm
    (macher-agent-wire--stamp-push-state fsm target-buf)
    (let* ((inf (gptel-fsm-info fsm))
           (orig-cb (and (macher-agent-plist-p inf) (plist-get inf :callback))))
      (when (and orig-cb (not (plist-get inf :macher-agent-wire-cb-wrapped)))
        (let ((wrapped (macher-agent-wire--make-wrapped-callback fsm target-buf orig-cb)))
          (setq inf (plist-put (copy-sequence inf) :callback wrapped))
          (setq inf (plist-put inf :macher-agent-wire-cb-wrapped t))
          (macher-agent-set-fsm-info fsm inf)
          (setf (gptel-fsm-info fsm) inf))))
    (let* ((handlers (gptel-fsm-handlers fsm))
           (all-states (delete-dups (append (mapcar #'car handlers) '(INIT WAIT TPRE DONE ERRS ABRT))))
           (augmented
            (cl-loop for state in all-states
                     for funcs = (alist-get state handlers)
                     collect (cons state
                                   (cond
                                    ((eq state 'INIT)
                                     (if (memq #'macher-agent-wire--apply-prefix-to-fsm funcs)
                                         funcs
                                       (append funcs (list #'macher-agent-wire--apply-prefix-to-fsm))))
                                    ((eq state 'WAIT)
                                     (let ((f (macher-agent-wire--insert-before
                                               #'macher-agent-wire--handle-wait
                                               #'gptel--handle-wait funcs)))
                                       (unless (memq #'macher-agent-wire--apply-prefix-to-fsm f)
                                         (setq f (cons #'macher-agent-wire--apply-prefix-to-fsm f)))
                                       f))
                                    ((eq state 'TPRE)
                                     (if (memq #'macher-agent-wire--record-api-tokens funcs)
                                         funcs
                                       (cons #'macher-agent-wire--record-api-tokens funcs)))
                                    ((eq state 'DONE)
                                     (let ((f funcs))
                                       (unless (memq #'macher-agent-wire--capture-done f)
                                         (setq f (cons #'macher-agent-wire--capture-done f)))
                                       (setq f (macher-agent-wire--insert-before
                                                #'macher-agent-wire--finalize-done
                                                #'macher-agent-gptel-trigger-flush f))
                                       f))
                                    ((memq state '(ERRS ABRT))
                                     (if (memq #'macher-agent-wire--rollback-turn funcs)
                                         funcs
                                       (cons #'macher-agent-wire--rollback-turn funcs)))
                                    (t funcs))))))
      (macher-agent-set-fsm-handlers fsm augmented)
      (setf (gptel-fsm-handlers fsm) augmented))))

(defun macher-agent-wire--pipe-check-backend-switch (state)
  "Clear stale shadow wire buffer in STATE if inline `@skill' changed backend.
Runs before Zero-Mem transmission steps so horizon/graph queries never
observe a cross-backend wire buffer."
  (cl-check-type state macher-agent-transmission-state)
  (let* ((orig-buf (macher-agent-transmission-state-target-buffer state))
         (eff-backend (macher-agent-transmission-state-backend state)))
    (when (and (bufferp orig-buf) (buffer-live-p orig-buf) eff-backend)
      (let ((prev-wire-backend (buffer-local-value 'macher-agent-wire-backend orig-buf)))
        (when (and prev-wire-backend (not (eq eff-backend prev-wire-backend)))
          (macher-agent-wire-clear-buffer orig-buf)))))
  state)

(defun macher-agent-wire--on-pre-prompt-compile (active-fsm temp-buf orig-buf info)
  "Synchronise shadow spans on ORIG-BUF prior to prompt compilation.
Runs for ACTIVE-FSM, TEMP-BUF, ORIG-BUF, and FSM INFO."
  (when active-fsm
    (macher-agent-wire--stamp-push-state active-fsm orig-buf)
    (setq info (gptel-fsm-info active-fsm)))
  (when (and active-fsm
             (not (eq temp-buf orig-buf))
             (buffer-live-p orig-buf)
             (macher-agent-wire--enabled-p orig-buf info)
             (eq (buffer-local-value 'major-mode temp-buf)
                 (buffer-local-value 'major-mode orig-buf))
             (not (with-current-buffer orig-buf (use-region-p))))
    (let ((prev-wire-backend (buffer-local-value 'macher-agent-wire-backend orig-buf))
          (cur-buf-backend (or (and info (plist-get info :backend))
                               (buffer-local-value 'gptel-backend orig-buf))))
      (when (and prev-wire-backend cur-buf-backend
                 (not (eq cur-buf-backend prev-wire-backend)))
        (macher-agent-wire-clear-buffer orig-buf))
      (let* ((pm (and (macher-agent-plist-p info) (plist-get info :position)))
             (is-push-turn (and (macher-agent-plist-p info)
                                (plist-get info :macher-agent-wire-push-turn)))
             (send-end (if (and (markerp pm) (eq (marker-buffer pm) orig-buf))
                           (marker-position pm)
                         (with-current-buffer orig-buf (point-max))))
             (orig-prompt-beg (if is-push-turn
                                  send-end
                                (with-current-buffer orig-buf
                                  (macher-agent-prompt-start-pos send-end))))
             (has-spans (macher-agent-wire-has-spans-p orig-buf))
             (has-untracked
              (and (not has-spans)
                   (not (plist-get info :dry-run))
                   (macher-agent-wire--has-untracked-non-detached-p
                    orig-buf (with-current-buffer orig-buf (point-min)) orig-prompt-beg))))
        (when (or has-spans has-untracked)
          (when (and has-untracked cur-buf-backend
                     (not (buffer-local-value 'macher-agent-wire-backend orig-buf)))
            (with-current-buffer orig-buf
              (setq-local macher-agent-wire-backend cur-buf-backend)))
          (macher-agent-wire-sync-spans
           orig-buf orig-prompt-beg
           (or (buffer-local-value 'macher-agent-wire-backend orig-buf)
               cur-buf-backend)))))))

;;; Agent-Driven Context Inspection, Editing, and Signals

(defun macher-agent-wire--preview-text (text &optional max-len)
  "Return a single-line preview of TEXT truncated to MAX-LEN characters."
  (let* ((limit (or max-len 120))
         (collapsed (string-trim (replace-regexp-in-string "[ \t\r\n]+" " " (or text "")))))
    (if (> (length collapsed) limit)
        (concat (substring collapsed 0 (max 0 (- limit 3))) "...")
      collapsed)))

(defun macher-agent-wire--span-preview-text (wbuf span &optional orig-buf)
  "Extract preview text for SPAN from WBUF or ORIG-BUF."
  (let* ((kind (plist-get span :kind))
         (ob (plist-get span :orig-beg))
         (oe (plist-get span :orig-end))
         (raw (cond
               ((and (bufferp orig-buf) (buffer-live-p orig-buf)
                     (markerp ob) (markerp oe)
                     (eq (marker-buffer ob) orig-buf)
                     (eq (marker-buffer oe) orig-buf)
                     (< (marker-position ob) (marker-position oe)))
                (with-current-buffer orig-buf
                  (let* ((b (marker-position ob))
                         (e (marker-position oe))
                         (extracted (when (eq kind 'model-final)
                                      (macher-agent-extract-turn-response-text b e))))
                    (if (and (stringp extracted) (not (string-empty-p extracted)))
                        extracted
                      (buffer-substring-no-properties b e)))))
               ((and (bufferp wbuf) (buffer-live-p wbuf)
                     (integerp (plist-get span :sbeg))
                     (integerp (plist-get span :send)))
                (with-current-buffer wbuf
                  (let* ((b (max (point-min) (min (point-max) (plist-get span :sbeg))))
                         (e (max (point-min) (min (point-max) (plist-get span :send))))
                         (extracted (when (and (< b e) (eq kind 'model-final))
                                      (macher-agent-extract-turn-response-text b e))))
                    (cond
                     ((and (stringp extracted) (not (string-empty-p extracted))) extracted)
                     ((< b e) (buffer-substring-no-properties b e))
                     (t "")))))
               (t ""))))
    (macher-agent-wire--preview-text raw 110)))

(defun macher-agent-wire--completed-turn-groups (orig-buf)
  "Return completed `(TURN-ID . SPANS)' groups for ORIG-BUF from shadow wire."
  (when-let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
              (spans (macher-agent-wire-collect-spans wbuf)))
    (macher-agent-wire--group-spans-by-turn spans)))

(defun macher-agent-wire--active-api-tokens (orig-buf)
  "Return `(TOKENS . STALE-P)' for ORIG-BUF from active FSM or cached last call."
  (let ((fsm-tokens
         (when-let* ((fsm (or (and (fboundp 'macher-agent-get-active-fsm)
                                   (macher-agent-get-active-fsm))
                              (buffer-local-value 'macher-agent-active-fsm orig-buf)))
                     ((fboundp 'gptel-fsm-info))
                     (info (ignore-errors (gptel-fsm-info fsm)))
                     ((macher-agent-plist-p info))
                     ((eq (plist-get info :buffer) orig-buf))
                     (toks (plist-get info :tokens))
                     ((macher-agent-plist-p toks)))
           toks)))
    (if fsm-tokens
        (cons fsm-tokens nil)
      (cons (buffer-local-value 'macher-agent-wire--last-api-tokens orig-buf)
            (buffer-local-value 'macher-agent-wire--last-api-tokens-stale orig-buf)))))

(defun macher-agent-wire--context-stats (orig-buf &optional model)
  "Compute API token and wire statistics plist for ORIG-BUF and optional MODEL."
  (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
         (groups (macher-agent-wire--completed-turn-groups orig-buf))
         (total-chars 0)
         (tool-chars 0)
         (turn-count (length groups))
         (tok-pair (macher-agent-wire--active-api-tokens orig-buf))
         (api-tokens (car tok-pair))
         (stale (cdr tok-pair))
         (input-tokens (when api-tokens (or (plist-get api-tokens :input) 0)))
         (cached-tokens (when api-tokens (or (plist-get api-tokens :cached) 0)))
         (output-tokens (when api-tokens (or (plist-get api-tokens :output) 0)))
         (prompt-tokens (when api-tokens (+ input-tokens cached-tokens)))
         (used-tokens (when api-tokens (+ prompt-tokens output-tokens)))
         (window-tokens (with-current-buffer orig-buf
                          (macher-agent-get-context-window-tokens orig-buf model)))
         (ratio (when (and used-tokens window-tokens (> window-tokens 0))
                  (/ (float used-tokens) (float window-tokens)))))
    (dolist (grp groups)
      (dolist (sp (cdr grp))
        (let ((c (or (plist-get sp :chars) 0)))
          (setq total-chars (+ total-chars c))
          (when (eq (plist-get sp :kind) 'tool-step)
            (setq tool-chars (+ tool-chars c))))))
    (list :wbuf wbuf
          :groups groups
          :turn-count turn-count
          :total-chars total-chars
          :tool-chars tool-chars
          :api-tokens api-tokens
          :input-tokens input-tokens
          :cached-tokens cached-tokens
          :output-tokens output-tokens
          :prompt-tokens prompt-tokens
          :used-tokens used-tokens
          :window-tokens window-tokens
          :ratio ratio
          :stale stale)))

(defun macher-agent-wire--format-context-signal (orig-buf &optional model)
  "Format one-line ephemeral context telemetry suffix for ORIG-BUF and MODEL."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (let* ((stats (macher-agent-wire--context-stats orig-buf model))
           (turns (plist-get stats :turn-count))
           (tools (plist-get stats :tool-chars))
           (used (plist-get stats :used-tokens))
           (window (plist-get stats :window-tokens))
           (ratio (plist-get stats :ratio))
           (stale (plist-get stats :stale))
           (stale-tag (if stale " [stale after edit]" ""))
           (turn-word (if (= turns 1) "turn" "turns"))
           (thresh (or macher-agent-wire-context-signal-threshold 0.0)))
      (when (> turns 0)
        (cond
         ((and used window ratio)
          (when (>= ratio thresh)
            (format "[context: %d/%d tokens (%d%%)%s, %d %s, %d chars in tool steps]"
                    used window (round (* 100.0 ratio)) stale-tag
                    turns turn-word tools)))
         (used
          (when (<= thresh 0.0)
            (format "[context: %d tokens (window unknown)%s, %d %s, %d chars in tool steps]"
                    used stale-tag turns turn-word tools)))
         ((<= thresh 0.0)
          (format "[context: awaiting API token usage, %d %s, %d chars in tool steps]"
                  turns turn-word tools)))))))

(defun macher-agent-wire-inspect-context (&optional buffer)
  "Return a structured human-readable report of completed turns in BUFFER."
  (let* ((orig-buf (or (and (bufferp buffer) (buffer-live-p buffer) buffer)
                       (current-buffer)))
         (stats (macher-agent-wire--context-stats orig-buf))
         (wbuf (plist-get stats :wbuf))
         (groups (plist-get stats :groups))
         (total (plist-get stats :total-chars))
         (tools (plist-get stats :tool-chars))
         (used (plist-get stats :used-tokens))
         (input-t (plist-get stats :input-tokens))
         (cached-t (plist-get stats :cached-tokens))
         (output-t (plist-get stats :output-tokens))
         (window (plist-get stats :window-tokens))
         (ratio (plist-get stats :ratio))
         (stale (plist-get stats :stale))
         (pending (buffer-local-value 'macher-agent-wire--pending-context-edits orig-buf))
         (token-summary
          (cond
           ((and used window ratio)
            (format "%d/%d tokens (%d%%; last API: %d input + %d cached + %d output)"
                    used window (round (* 100.0 ratio)) input-t cached-t output-t))
           (used
            (format "%d tokens (window unknown; last API: %d input + %d cached + %d output)"
                    used input-t cached-t output-t))
           (window
            (format "awaiting API token usage (window: %d tokens)" window))
           (t
            "awaiting API token usage (window unknown)")))
         (flags (concat (if stale " [stale after edit]" "")
                        (if pending " [pending edit staged]" ""))))
    (if (null groups)
        (format "Context summary for %s: 0 completed turns (%s).%s"
                (buffer-name orig-buf) token-summary flags)
      (let ((lines
             (list (format "Context summary for %s: %d completed %s, %s, %d wire chars, %d chars in tool steps%s"
                           (buffer-name orig-buf)
                           (length groups)
                           (if (= (length groups) 1) "turn" "turns")
                           token-summary total tools flags))))
        (dolist (grp groups)
          (let* ((tid (car grp))
                 (gspans (cdr grp))
                 (u-sp (cl-find 'user-prompt gspans :key (lambda (s) (plist-get s :kind))))
                 (t-sp (cl-find 'tool-step gspans :key (lambda (s) (plist-get s :kind))))
                 (f-sp (cl-find 'model-final gspans :key (lambda (s) (plist-get s :kind))))
                 (g-sp (cl-find 'gap gspans :key (lambda (s) (plist-get s :kind))))
                 (t-chars (if t-sp (or (plist-get t-sp :chars) 0) 0))
                 (t-msgs (if t-sp (length (plist-get t-sp :entries)) 0))
                 (turn-chars (cl-loop for sp in gspans sum (or (plist-get sp :chars) 0))))
            (if (or (and (consp tid) (eq (car tid) 'gap))
                    (and g-sp (not u-sp) (not t-sp) (not f-sp)))
                (let ((gap-label (if (and (consp tid) (eq (car tid) 'gap) (integerp (cdr tid)))
                                     (format "gap:%d" (cdr tid))
                                   (format "%s" tid)))
                      (g-prev (if g-sp
                                  (macher-agent-wire--span-preview-text wbuf g-sp orig-buf)
                                "<none>")))
                  (push (format "- Gap %s (%d chars | standalone gap, droppable via drop_turns [\"%s\"])\n    text: %s"
                                gap-label turn-chars gap-label g-prev)
                        lines))
              (let ((u-prev (if u-sp (macher-agent-wire--span-preview-text wbuf u-sp orig-buf) "<none>"))
                    (f-prev (if f-sp (macher-agent-wire--span-preview-text wbuf f-sp orig-buf) "<none>"))
                    (prune-tag (cond
                                ((and t-sp f-sp) ", prunable")
                                ((and t-sp u-sp) ", prunable (no final reply; will replace with placeholder)")
                                (t-sp ", prunable (orphaned tool-step)")
                                (t ""))))
                (push (format "- Turn %s (%d chars | tool-step: %d chars, %d msgs%s)\n    user: %s\n    assistant: %s"
                              tid turn-chars t-chars t-msgs prune-tag u-prev f-prev)
                      lines)))))
        (string-join (nreverse lines) "\n")))))

(defconst macher-agent-wire--pruned-tool-placeholder "[Tool-step trace pruned]"
  "Compact placeholder replacing pruned tool-step traces lacking a final reply.")

(defun macher-agent-wire--span-has-visible-text-p (span)
  "Return non-nil if SPAN contains at least one non-empty visible text entry.
Handles OpenAI `:content' strings, Anthropic `:content' text blocks,
and Gemini `:parts' text blocks."
  (when span
    (cl-some
     (lambda (entry)
       (when (listp entry)
         (let ((content (plist-get entry :content))
               (parts (plist-get entry :parts)))
           (or (and (stringp content)
                    (not (string-empty-p (string-trim content))))
               (and (or (vectorp content) (listp content))
                    (cl-some (lambda (blk)
                               (and (listp blk)
                                    (let ((txt (plist-get blk :text)))
                                      (and (stringp txt)
                                           (not (string-empty-p (string-trim txt)))))))
                             (if (vectorp content) (append content nil) content)))
               (and (or (vectorp parts) (listp parts))
                    (cl-some (lambda (p)
                               (and (listp p)
                                    (not (plist-get p :thought))
                                    (let ((txt (plist-get p :text)))
                                      (and (stringp txt)
                                           (not (string-empty-p (string-trim txt)))))))
                             (if (vectorp parts) (append parts nil) parts)))))))
     (plist-get span :entries))))

(defun macher-agent-wire--normalize-bool (val)
  "Coerce VAL into an Elisp boolean (t or nil).
Treats nil, `:json-false', `:false', `false', `:json-null', `:null',
`null', numeric 0, and falsy strings as nil."
  (cond
   ((null val) nil)
   ((memq val '(:json-false :false false :json-null :null null)) nil)
   ((and (numberp val) (zerop val)) nil)
   ((stringp val)
    (let ((s (downcase (string-trim val))))
      (not (member s '("" "false" "nil" "null" "0" "no" "off")))))
   (t t)))

(defun macher-agent-wire--parse-turn-id (raw)
  "Fuzzily parse RAW into an integer turn ID or `(gap . N)' cons cell.
Return nil if RAW cannot be parsed as a valid turn or gap identifier."
  (cond
   ((integerp raw) raw)
   ((and (floatp raw) (= raw (truncate raw)))
    (truncate raw))
   ((and (consp raw) (eq (car raw) 'gap) (integerp (cdr raw)))
    (cons 'gap (cdr raw)))
   ((and (consp raw) (eq (car raw) 'gap) (consp (cdr raw))
         (integerp (cadr raw)) (null (cddr raw)))
    (cons 'gap (cadr raw)))
   ((stringp raw)
    (let ((s (string-trim raw))
          (case-fold-search t))
      (cond
       ((string-empty-p s) nil)
       ((string-match "\\`\\(?:#\\|turn[-_[:space:]]*\\|t\\)?\\([0-9]+\\)\\'" s)
        (string-to-number (match-string 1 s)))
       ((string-match "\\`(?[[:space:]]*gap\\(?:[[:space:]]*\\.[[:space:]]*\\|[:_[:space:]-]*\\)\\([0-9]+\\)[[:space:]]*)?\\'" s)
        (cons 'gap (string-to-number (match-string 1 s))))
       (t nil))))
   (t nil)))

(defun macher-agent-wire--normalize-turn-id-list-ex (raw &optional field-name)
  "Fuzzily normalise RAW into `(IDS . SKIPPED-NOTES)' for FIELD-NAME.
Deduplicates parsed IDs with `equal' while collecting descriptive skip
notes for any unparseable entries."
  (cond
   ((or (null raw) (memq raw '(:json-false :false false :json-null :null null)))
    (cons nil nil))
   ((and (stringp raw) (string-empty-p (string-trim raw)))
    (cons nil nil))
   (t
    (let* ((fname (or field-name "turn_ids"))
           (items (cond
                   ((vectorp raw) (append raw nil))
                   ((and (consp raw) (eq (car raw) 'gap)
                         (or (integerp (cdr raw))
                             (and (consp (cdr raw)) (integerp (cadr raw)) (null (cddr raw)))))
                    (list raw))
                   ((listp raw) raw)
                   ((stringp raw)
                    (if (macher-agent-wire--parse-turn-id raw)
                        (list raw)
                      (if (string-match-p "," raw)
                          (split-string raw "," t "[[:space:]]+")
                        (list raw))))
                   (t (list raw))))
           (parsed nil)
           (skipped nil))
      (dolist (x items)
        (unless (or (null x)
                    (memq x '(:json-null :null null :json-false :false false))
                    (and (stringp x) (string-empty-p (string-trim x))))
          (let ((tid (macher-agent-wire--parse-turn-id x)))
            (if tid
                (push tid parsed)
              (push (format "%s: ignored unparseable turn ID %S" fname x) skipped)))))
      (cons (cl-delete-duplicates (nreverse parsed) :test #'equal :from-end t)
            (nreverse skipped))))))

(defun macher-agent-wire--normalize-turn-id-list (raw)
  "Normalise RAW into a deduplicated list of turn or gap IDs."
  (let ((res (macher-agent-wire--normalize-turn-id-list-ex raw)))
    (when (and (null (car res)) (cdr res))
      (error "Invalid turn ID list: %s" (string-join (cdr res) "; ")))
    (car res)))

(defun macher-agent-wire--extract-compact-spec (raw)
  "Extract validated `(:from :to :summary :swapped)' plist from RAW compact spec."
  (unless (or (null raw)
              (memq raw '(:json-false :false false :json-null :null null))
              (and (stringp raw) (string-empty-p (string-trim raw)))
              (and (vectorp raw) (zerop (length raw)))
              (and (hash-table-p raw) (zerop (hash-table-count raw))))
    (let* ((get-field
            (lambda (&rest keys)
              (cl-loop for k in keys
                       for sname = (if (keywordp k) (substring (symbol-name k) 1) (symbol-name k))
                       for sym = (intern sname)
                       for val = (cond
                                  ((hash-table-p raw)
                                   (or (gethash k raw)
                                       (gethash sym raw)
                                       (gethash sname raw)))
                                  ((macher-agent-plist-p raw)
                                   (plist-get raw k))
                                  ((and (listp raw) (consp (car raw)))
                                   (or (alist-get k raw)
                                       (alist-get sym raw)
                                       (alist-get sname raw nil nil #'equal)))
                                  (t nil))
                       when val return val)))
           (from-raw (funcall get-field :from_turn :from-turn :from))
           (to-raw (funcall get-field :to_turn :to-turn :to))
           (summary (funcall get-field :summary :content :text))
           (from-id (macher-agent-wire--parse-turn-id from-raw))
           (to-id (macher-agent-wire--parse-turn-id to-raw))
           (from (and (integerp from-id) from-id))
           (to (and (integerp to-id) to-id))
           (swapped nil))
      (unless (and (integerp from) (integerp to))
        (error "Compact_turns requires valid integer :from_turn and :to_turn, got: %S" raw))
      (when (> from to)
        (let ((tmp from))
          (setq from to to tmp swapped t)))
      (unless (and (stringp summary) (not (string-empty-p (string-trim summary))))
        (error "Compact_turns requires a non-empty :summary string"))
      (list :from from :to to :summary (string-trim summary) :swapped swapped))))

(defun macher-agent-wire--install-replace-all-done-edge (target-buf)
  "Request unified `:replace-all' stop on TARGET-BUF's active FSM."
  (when-let* ((fsm (macher-agent-get-active-fsm))
              ((fboundp 'gptel-fsm-state))
              ((memq (gptel-fsm-state fsm) '(TOOL TPRE)))
              ((fboundp 'gptel-fsm-info))
              (info (ignore-errors (gptel-fsm-info fsm)))
              ((macher-agent-plist-p info))
              ((eq (plist-get info :buffer) target-buf)))
    (macher-agent-turn-request-stop target-buf :replace-all fsm)))

(defun macher-agent-wire--validate-context-edit (orig-buf drop-turns drop-tool-steps compact-spec replace-all &optional drop-current-tool-steps initial-skipped)
  "Validate context edit arguments against ORIG-BUF using fuzzy best-effort rules.
Checks DROP-TURNS, DROP-TOOL-STEPS, COMPACT-SPEC, REPLACE-ALL, optional
DROP-CURRENT-TOOL-STEPS, and INITIAL-SKIPPED notes while preserving
`User -> Assistant' alternation on modified turns and tolerating
untouched standalone gap spans or pre-existing partial turns."
  (let* ((drop-cur (macher-agent-wire--normalize-bool drop-current-tool-steps))
         (clean-replace (and (stringp replace-all)
                             (let ((s (string-trim replace-all)))
                               (unless (string-empty-p s) s)))))
    (if clean-replace
        (progn
          (when (or drop-turns drop-tool-steps compact-spec drop-cur initial-skipped)
            (error "Replace_all cannot be combined with drop_turns, drop_tool_steps, compact_turns, or drop_current_tool_steps"))
          (list :mode 'replace-all
                :replace-all clean-replace
                :estimated-freed (macher-agent-wire-total-chars orig-buf)))
      (unless (or drop-turns drop-tool-steps compact-spec drop-cur initial-skipped)
        (error "Provide at least one of drop_turns, drop_tool_steps, compact_turns, drop_current_tool_steps, or replace_all"))
      (let* ((groups (macher-agent-wire--completed-turn-groups orig-buf))
             (by-id (make-hash-table :test 'equal))
             (skipped (nreverse (copy-sequence initial-skipped)))
             (freed 0)
             (eff-compact-spec nil)
             (compact-ids nil)
             (eff-drops nil)
             (eff-tool-drops nil)
             (eff-tool-replaces nil))
        (when (and (null groups) (not drop-cur))
          (error "No completed turns exist in wire buffer to edit"))
        (dolist (grp groups)
          (puthash (car grp) (cdr grp) by-id))
        ;; 1. Resolve compact_turns (sweeping any interleaved gap spans within range)
        (when compact-spec
          (let ((from (plist-get compact-spec :from))
                (to (plist-get compact-spec :to))
                (first-idx nil)
                (last-idx nil)
                (idx 0))
            (when (plist-get compact-spec :swapped)
              (push (format "compact_turns: swapped reversed range to %d..%d" from to) skipped))
            (dolist (grp groups)
              (let ((tid (car grp)))
                (when (and (integerp tid) (<= from tid) (<= tid to))
                  (unless first-idx (setq first-idx idx))
                  (setq last-idx idx)))
              (setq idx (1+ idx)))
            (if first-idx
                (let ((i 0))
                  (dolist (grp groups)
                    (when (and (<= first-idx i) (<= i last-idx))
                      (push (car grp) compact-ids))
                    (setq i (1+ i)))
                  (setq compact-ids (nreverse compact-ids)
                        eff-compact-spec compact-spec))
              (push (format "compact_turns %d..%d: no completed turns in range" from to)
                    skipped))))
        ;; 2. Resolve drop_turns (supports integer IDs and `(gap . N)' IDs)
        (dolist (tid drop-turns)
          (cond
           ((member tid compact-ids)
            (push (format "drop_turns %s: covered by compact_turns %d..%d"
                          tid (plist-get eff-compact-spec :from)
                          (plist-get eff-compact-spec :to))
                  skipped))
           ((not (gethash tid by-id))
            (push (format "drop_turns %s: not a completed turn" tid) skipped))
           (t
            (push tid eff-drops))))
        (setq eff-drops (nreverse eff-drops))
        ;; 3. Resolve drop_tool_steps (complete tool turns -> drop; partial tool turns -> replace with placeholder)
        (dolist (tid drop-tool-steps)
          (cond
           ((member tid eff-drops)
            (push (format "drop_tool_steps %s: turn already dropped" tid) skipped))
           ((member tid compact-ids)
            (push (format "drop_tool_steps %s: covered by compact_turns %d..%d"
                          tid (plist-get eff-compact-spec :from)
                          (plist-get eff-compact-spec :to))
                  skipped))
           ((not (gethash tid by-id))
            (push (format "drop_tool_steps %s: not a completed turn" tid) skipped))
           (t
            (let* ((gspans (gethash tid by-id))
                   (u-sp (cl-find 'user-prompt gspans :key (lambda (s) (plist-get s :kind))))
                   (t-sps (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'tool-step)) gspans))
                   (f-sp (cl-find 'model-final gspans :key (lambda (s) (plist-get s :kind))))
                   (f-visible (and f-sp (macher-agent-wire--span-has-visible-text-p f-sp))))
              (cond
               ((not t-sps)
                (push (format "drop_tool_steps %s: turn has no tool-step span" tid) skipped))
               (f-visible
                (push tid eff-tool-drops))
               (u-sp
                (push tid eff-tool-replaces))
               (t
                (push tid eff-tool-drops)))))))
        (setq eff-tool-drops (nreverse eff-tool-drops)
              eff-tool-replaces (nreverse eff-tool-replaces)
              skipped (nreverse skipped))
        ;; 4. Guard against zero effective edits
        (unless (or eff-drops eff-tool-drops eff-tool-replaces eff-compact-spec drop-cur)
          (error "No applicable context edits to apply%s"
                 (if skipped
                     (format " (%s)" (string-join skipped "; "))
                   "")))
        ;; 5. Simulate modified turns and verify User -> Assistant alternation without rejecting untouched gaps
        (let ((surviving nil)
              (compact-chars 0))
          (dolist (grp groups)
            (let* ((tid (car grp))
                   (gspans (cdr grp))
                   (u-sp (cl-find 'user-prompt gspans :key (lambda (s) (plist-get s :kind))))
                   (t-sps (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'tool-step)) gspans))
                   (t-chars (cl-loop for s in t-sps sum (or (plist-get s :chars) 0)))
                   (f-sp (cl-find 'model-final gspans :key (lambda (s) (plist-get s :kind))))
                   (had-complete (and u-sp (or f-sp t-sps) t)))
              (cond
               ((member tid eff-drops)
                (setq freed (+ freed (cl-loop for s in gspans sum (or (plist-get s :chars) 0)))))
               ((and eff-compact-spec (member tid compact-ids))
                (setq compact-chars
                      (+ compact-chars (cl-loop for s in gspans sum (or (plist-get s :chars) 0))))
                (when (equal tid (car compact-ids))
                  (push (list :tid tid :modified t :had-complete t :has-user t :has-asst t) surviving)))
               ((member tid eff-tool-drops)
                (setq freed (+ freed t-chars))
                (when (or u-sp f-sp)
                  (push (list :tid tid :modified t :had-complete had-complete
                              :has-user (and u-sp t) :has-asst (and f-sp t))
                        surviving)))
               ((member tid eff-tool-replaces)
                (setq freed (+ freed (max 0 (- t-chars
                                               (length macher-agent-wire--pruned-tool-placeholder)))))
                (push (list :tid tid :modified t :had-complete had-complete
                            :has-user (and u-sp t) :has-asst t)
                      surviving))
               (t nil))))
          (when eff-compact-spec
            (setq freed (+ freed (max 0 (- compact-chars
                                           (length (plist-get eff-compact-spec :summary)))))))
          (dolist (st (nreverse surviving))
            (when (and (plist-get st :modified) (plist-get st :had-complete))
              (unless (and (plist-get st :has-user) (plist-get st :has-asst))
                (error "Edit would leave incomplete turn %s violating User -> Assistant alternation"
                       (plist-get st :tid))))))
        (list :mode 'partial
              :drop-turns eff-drops
              :drop-tool-steps eff-tool-drops
              :replace-tool-steps eff-tool-replaces
              :drop-current-tool-steps drop-cur
              :compact-turns eff-compact-spec
              :compact-ids compact-ids
              :skipped skipped
              :estimated-freed freed)))))

(defun macher-agent-wire-stage-context-edit (orig-buf &optional drop-turns drop-tool-steps compact-turns replace-all drop-current-tool-steps)
  "Validate and stage a context edit plan on ORIG-BUF for turn completion.
DROP-TURNS removes full completed turns (integer or gap IDs),
DROP-TOOL-STEPS removes tool-step spans (replacing tool-steps on turns
lacking a final reply with a compact placeholder), COMPACT-TURNS replaces
a turn range with a summary pair, REPLACE-ALL replaces all turns with a
distilled context summary, and DROP-CURRENT-TOOL-STEPS prunes the active
turn's tool trace on `DONE'."
  (let* ((buf (or (and (bufferp orig-buf) (buffer-live-p orig-buf) orig-buf)
                  (current-buffer)))
         (drops-res (macher-agent-wire--normalize-turn-id-list-ex drop-turns "drop_turns"))
         (tools-res (macher-agent-wire--normalize-turn-id-list-ex drop-tool-steps "drop_tool_steps"))
         (norm-drops (car drops-res))
         (norm-tools (car tools-res))
         (initial-skipped (append (cdr drops-res) (cdr tools-res)))
         (norm-compact (macher-agent-wire--extract-compact-spec compact-turns))
         (plan (macher-agent-wire--validate-context-edit
                buf norm-drops norm-tools norm-compact replace-all
                drop-current-tool-steps initial-skipped)))
    (with-current-buffer buf
      (setq-local macher-agent-wire--pending-context-edits plan))
    (if (eq (plist-get plan :mode) 'replace-all)
        (macher-agent-wire--install-replace-all-done-edge buf)
      ;; Disarm any prior replace_all TRET -> DONE shortcut when overwritten by a partial edit
      (macher-agent-turn-clear-stop buf :replace-all))
    (let ((freed (or (plist-get plan :estimated-freed) 0)))
      (if (eq (plist-get plan :mode) 'replace-all)
          (format "SUCCESS: Scheduled full context replacement upon turn completion (~%d chars replaced)." freed)
        (let ((eff-compact (plist-get plan :compact-turns))
              (replaces (plist-get plan :replace-tool-steps))
              (skipped (plist-get plan :skipped)))
          (concat
           (format "SUCCESS: Scheduled context edit upon turn completion (drop_turns=%S, drop_tool_steps=%S%s, drop_current_tool_steps=%S, compact=%s; ~%d chars freed)."
                   (plist-get plan :drop-turns)
                   (plist-get plan :drop-tool-steps)
                   (if replaces (format ", replace_tool_steps=%S" replaces) "")
                   (plist-get plan :drop-current-tool-steps)
                   (if eff-compact
                       (format "%d..%d" (plist-get eff-compact :from) (plist-get eff-compact :to))
                     "none")
                   freed)
           (if skipped
               (format " Skipped: %s." (string-join skipped "; "))
             "")))))))

(defun macher-agent-wire--make-synthetic-turn-entries (backend user-text asst-text)
  "Encode synthetic USER-TEXT and ASST-TEXT pair for BACKEND."
  (let* ((u-entries
          (or (and backend (fboundp 'gptel--parse-list)
                   (let ((gptel-backend backend)
                         (gptel-cache nil))
                     (ignore-errors (gptel--parse-list backend (list user-text)))))
              (list (list :role "user" :content user-text))))
         (f-entries
          (or (and backend (fboundp 'gptel--parse-list)
                   (let ((gptel-backend backend)
                         (gptel-cache nil))
                     (ignore-errors (gptel--parse-list backend (list nil asst-text)))))
              (list (list :role "assistant" :content asst-text)))))
    (cons u-entries f-entries)))

(defun macher-agent-wire--insert-synthetic-span (wbuf insert-pos text kind turn-id entries backend-type &optional orig-buf orig-beg-m orig-end-m)
  "Insert a synthetic shadow span with TEXT into WBUF at INSERT-POS.
Populates KIND, TURN-ID, ENTRIES, and BACKEND-TYPE.  When live markers
ORIG-BEG-M and ORIG-END-M in ORIG-BUF are provided, anchors the span to
ORIG-BUF; otherwise marks the span `:detached' (wire-only)."
  (with-current-buffer wbuf
    (let* ((inhibit-read-only t)
           (inhibit-modification-hooks t)
           (pos (max (point-min) (min (point-max) insert-pos)))
           (copied (macher-agent-wire-deep-copy-data entries))
           (chars (macher-agent-wire-estimate-chars copied))
           (has-markers (and (bufferp orig-buf) (buffer-live-p orig-buf)
                             (markerp orig-beg-m) (markerp orig-end-m)
                             (eq (marker-buffer orig-beg-m) orig-buf)
                             (eq (marker-buffer orig-end-m) orig-buf)
                             (marker-position orig-beg-m)
                             (marker-position orig-end-m)))
           (nhash (when has-markers
                    (macher-agent-wire-norm-hash orig-buf orig-beg-m orig-end-m)))
           (nonempty (and has-markers
                          (< (marker-position orig-beg-m) (marker-position orig-end-m))
                          t)))
      (goto-char pos)
      (let ((sbeg (point)))
        (insert text)
        (when (eq kind 'model-final)
          (put-text-property sbeg (point) 'gptel 'response))
        (insert "\n")
        (let ((send (point)))
          (macher-agent-wire-annotate-shadow-span
           wbuf sbeg send
           (if has-markers
               (list 'macher-agent-turn-id turn-id
                     'macher-agent-span-kind kind
                     'macher-agent-wire-entries copied
                     'macher-agent-wire-backend-type backend-type
                     'macher-agent-wire-chars chars
                     'macher-agent-orig-beg orig-beg-m
                     'macher-agent-orig-end orig-end-m
                     'macher-agent-orig-nonempty nonempty
                     'macher-agent-norm-hash nhash)
             (list 'macher-agent-turn-id turn-id
                   'macher-agent-span-kind kind
                   'macher-agent-wire-entries copied
                   'macher-agent-wire-backend-type backend-type
                   'macher-agent-wire-chars chars
                   'macher-agent-wire-detached t)))
          send)))))

(defun macher-agent-wire--record-spans-detached (target-buf spans &optional contiguous)
  "Record display-only detached ranges on TARGET-BUF covering SPANS.
When CONTIGUOUS is non-nil, record one coalesced range spanning the
minimum start to maximum end across SPANS."
  (let ((bounds (cl-loop for s in spans
                         for ob = (plist-get s :orig-beg)
                         for oe = (plist-get s :orig-end)
                         when (and (not (plist-get s :detached))
                                   (markerp ob) (markerp oe)
                                   (eq (marker-buffer ob) target-buf)
                                   (eq (marker-buffer oe) target-buf)
                                   (< (marker-position ob) (marker-position oe)))
                         collect (cons (marker-position ob) (marker-position oe)))))
    (when bounds
      (if contiguous
          (macher-agent-wire--record-detached-range
           target-buf
           (apply #'min (mapcar #'car bounds))
           (apply #'max (mapcar #'cdr bounds)))
        (dolist (iv bounds)
          (macher-agent-wire--record-detached-range target-buf (car iv) (cdr iv)))))))

(defun macher-agent-wire-apply-pending-context-edits (target-buf &optional current-turn-id active-end-pos)
  "Commit staged context edits for TARGET-BUF upon turn completion.
Partial edits (`drop_turns', `drop_tool_steps', `compact_turns',
`drop_current_tool_steps') update only the shadow wire buffer while
leaving TARGET-BUF untouched and detaching edited display regions so
`sync-spans' never resurrects them as gaps.  Full `replace-all'
replacement replaces the conversation body in TARGET-BUF (preserving
top-of-file Org preambles, trailing `Local Variables:' footers, and any
unsent user draft after ACTIVE-END-POS) in a single undoable step and
anchors Turn 1 spans in `wbuf' to live TARGET-BUF markers; when
TARGET-BUF is read-only, falls back to detached wire-only replacement.
Optional CURRENT-TURN-ID identifies the turn just captured on `DONE' for
`:drop-current-tool-steps'.  Fires `macher-agent-wire-invalidated-hook'
with `context-edited'."
  (when (and (bufferp target-buf) (buffer-live-p target-buf))
    (let ((plan (with-current-buffer target-buf
                  (prog1 macher-agent-wire--pending-context-edits
                    (setq-local macher-agent-wire--pending-context-edits nil)))))
      (when plan
        (let* ((backend (with-current-buffer target-buf
                          (or (bound-and-true-p macher-agent-wire-backend)
                              (bound-and-true-p gptel-backend))))
               (btype (and backend (type-of backend)))
               (pfx (with-current-buffer target-buf
                      (or (and (fboundp 'gptel-prompt-prefix-string)
                               (ignore-errors (gptel-prompt-prefix-string)))
                          "### "))))
          (if (eq (plist-get plan :mode) 'replace-all)
              (let* ((summary (plist-get plan :replace-all))
                     (user-label "[Compacted Context]")
                     (pair (macher-agent-wire--make-synthetic-turn-entries
                            backend user-label summary))
                     (u-entries (car pair))
                     (f-entries (cdr pair))
                     (existing-end (macher-agent-wire-last-committed-pos target-buf))
                     (read-only-p (buffer-local-value 'buffer-read-only target-buf)))
                (if read-only-p
                    ;; Read-only buffer: fall back gracefully to detached wire-only replacement
                    (let* ((bounds (with-current-buffer target-buf
                                     (save-restriction
                                       (widen)
                                       (cons (point-min) (point-max)))))
                           (buf-min (car bounds))
                           (buf-max (cdr bounds))
                           (detach-end
                            (max (or existing-end buf-min)
                                 (cond
                                  ((integerp active-end-pos)
                                   (max buf-min (min buf-max active-end-pos)))
                                  (t buf-max)))))
                      (macher-agent-wire-clear-buffer target-buf)
                      (when (> detach-end buf-min)
                        (macher-agent-wire--record-detached-range target-buf buf-min detach-end))
                      (with-current-buffer target-buf
                        (setq-local macher-agent-wire-backend backend)
                        (setq-local macher-agent-wire-turn-counter 1))
                      (let* ((wbuf (macher-agent-wire-buffer-for target-buf t))
                             (next-pos (macher-agent-wire--insert-synthetic-span
                                        wbuf (with-current-buffer wbuf (point-min))
                                        (concat pfx user-label) 'user-prompt 1
                                        u-entries btype)))
                        (macher-agent-wire--insert-synthetic-span
                         wbuf next-pos summary 'model-final 1
                         f-entries btype)))
                  ;; Writable buffer: widen, replace conversation body in target-buf, and anchor live markers
                  (let (u-beg-pos u-end-pos f-beg-pos f-end-pos ready-pos)
                    (with-current-buffer target-buf
                      (widen)
                      (let* ((resp-pfx (or (and (fboundp 'gptel-response-prefix-string)
                                                (ignore-errors (gptel-response-prefix-string)))
                                           ""))
                             (sep (or (bound-and-true-p gptel-response-separator) "\n\n"))
                             (preamble-end (macher-agent-wire--org-preamble-end))
                             (raw-footer (macher-agent-wire--trailing-footer-start))
                             (has-footer (and (integerp raw-footer)
                                              (>= raw-footer preamble-end)))
                             (footer-start (if has-footer
                                               raw-footer
                                             (point-max)))
                             (draft-start
                              (if (integerp active-end-pos)
                                  (min footer-start
                                       (max preamble-end
                                            (or existing-end preamble-end)
                                            active-end-pos))
                                footer-start))
                             (raw-tail (if (< draft-start footer-start)
                                           (buffer-substring-no-properties draft-start footer-start)
                                         ""))
                             (trailing-draft (macher-agent-wire--extract-trailing-draft
                                              raw-tail sep pfx)))
                        (unless (eq buffer-undo-list t)
                          (undo-boundary))
                        (atomic-change-group
                          (delete-region preamble-end footer-start)
                          (goto-char preamble-end)
                          (when (> preamble-end (point-min))
                            (cond
                             ((not (eq (char-before) ?\n))
                              (insert "\n\n"))
                             ((not (looking-back "\n\n" (max (point-min) (- (point) 2))))
                              (insert "\n"))))
                          (setq u-beg-pos (point))
                          (insert pfx user-label)
                          (setq u-end-pos (point))
                          (insert "\n\n" resp-pfx)
                          (setq f-beg-pos (point))
                          (insert summary)
                          (setq f-end-pos (point))
                          (add-text-properties f-beg-pos f-end-pos
                                               '(gptel response rear-nonsticky (gptel)))
                          (insert "\n\n")
                          (if trailing-draft
                              (insert trailing-draft)
                            (insert pfx))
                          (setq ready-pos (point))
                          (when has-footer
                            (insert "\n\n")))
                        (unless (eq buffer-undo-list t)
                          (undo-boundary))
                        (when (and (integerp ready-pos)
                                   (>= ready-pos (point-min))
                                   (<= ready-pos (point-max)))
                          (goto-char ready-pos)
                          (when-let* ((win (get-buffer-window target-buf 'visible)))
                            (set-window-point win ready-pos)))))
                    (macher-agent-wire-clear-buffer target-buf)
                    (with-current-buffer target-buf
                      (setq-local macher-agent-wire-backend backend)
                      (setq-local macher-agent-wire-turn-counter 1))
                    (let* ((wbuf (macher-agent-wire-buffer-for target-buf t))
                           (u-beg-m (with-current-buffer target-buf
                                      (let ((m (set-marker (make-marker) u-beg-pos target-buf)))
                                        (set-marker-insertion-type m nil)
                                        m)))
                           (u-end-m (with-current-buffer target-buf
                                      (let ((m (set-marker (make-marker) u-end-pos target-buf)))
                                        (set-marker-insertion-type m nil)
                                        m)))
                           (f-beg-m (with-current-buffer target-buf
                                      (let ((m (set-marker (make-marker) f-beg-pos target-buf)))
                                        (set-marker-insertion-type m nil)
                                        m)))
                           (f-end-m (with-current-buffer target-buf
                                      (let ((m (set-marker (make-marker) f-end-pos target-buf)))
                                        (set-marker-insertion-type m nil)
                                        m)))
                           (next-pos (macher-agent-wire--insert-synthetic-span
                                      wbuf (with-current-buffer wbuf (point-min))
                                      (concat pfx user-label) 'user-prompt 1
                                      u-entries btype target-buf u-beg-m u-end-m)))
                      (macher-agent-wire--insert-synthetic-span
                       wbuf next-pos summary 'model-final 1
                       f-entries btype target-buf f-beg-m f-end-m))))
                (run-hook-with-args 'macher-agent-wire-invalidated-hook target-buf 'context-edited))
            ;; Partial edits: drop-turns, drop-tool-steps, replace-tool-steps, compact-turns
            (when-let* ((wbuf (macher-agent-wire-buffer-for target-buf nil))
                        (groups (macher-agent-wire--completed-turn-groups target-buf)))
              (let* ((drop-turns (plist-get plan :drop-turns))
                     (drop-tools (copy-sequence (plist-get plan :drop-tool-steps)))
                     (replace-tools (copy-sequence (plist-get plan :replace-tool-steps)))
                     (drop-cur-tools (plist-get plan :drop-current-tool-steps))
                     (compact-spec (plist-get plan :compact-turns))
                     (compact-ids (plist-get plan :compact-ids))
                     (cur-tid (or current-turn-id
                                  (buffer-local-value 'macher-agent-wire-turn-counter target-buf)))
                     (actions nil)
                     (compact-spans nil))
                (when (and drop-cur-tools (integerp cur-tid)
                           (not (member cur-tid drop-turns))
                           (not (member cur-tid drop-tools))
                           (not (member cur-tid replace-tools))
                           (not (member cur-tid compact-ids)))
                  (when-let* ((cur-grp (assoc cur-tid groups))
                              (cur-spans (cdr cur-grp))
                              ((cl-find 'tool-step cur-spans :key (lambda (s) (plist-get s :kind)))))
                    (let ((u-sp (cl-find 'user-prompt cur-spans :key (lambda (s) (plist-get s :kind))))
                          (f-sp (cl-find 'model-final cur-spans :key (lambda (s) (plist-get s :kind)))))
                      (cond
                       ((and f-sp (macher-agent-wire--span-has-visible-text-p f-sp))
                        (push cur-tid drop-tools))
                       (u-sp (push cur-tid replace-tools))
                       (t (push cur-tid drop-tools))))))
                (dolist (grp groups)
                  (let* ((tid (car grp))
                         (gspans (cdr grp)))
                    (cond
                     ((member tid drop-turns)
                      (push (list :op 'drop :spans gspans :contiguous t
                                  :sbeg (plist-get (car gspans) :sbeg))
                            actions))
                     ((and compact-spec (member tid compact-ids))
                      (setq compact-spans (append compact-spans gspans)))
                     ((member tid drop-tools)
                      (when-let* ((t-sps (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'tool-step)) gspans)))
                        (push (list :op 'drop :spans t-sps :contiguous nil
                                    :sbeg (plist-get (car t-sps) :sbeg))
                              actions)))
                     ((member tid replace-tools)
                      (when-let* ((t-sps (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'tool-step)) gspans)))
                        (let* ((empty-finals
                                (cl-remove-if-not
                                 (lambda (s)
                                   (and (eq (plist-get s :kind) 'model-final)
                                        (not (macher-agent-wire--span-has-visible-text-p s))))
                                 gspans))
                               (target-spans (append t-sps empty-finals)))
                          (push (list :op 'replace-tool-step
                                      :turn-id tid
                                      :spans target-spans
                                      :sbeg (plist-get (car target-spans) :sbeg))
                                actions)))))))
                (when (and compact-spec compact-spans)
                  (push (list :op 'compact
                              :from (plist-get compact-spec :from)
                              :to (plist-get compact-spec :to)
                              :compact-tid (or (cl-find-if #'integerp compact-ids)
                                               (plist-get compact-spec :from))
                              :summary (plist-get compact-spec :summary)
                              :spans compact-spans
                              :sbeg (plist-get (car compact-spans) :sbeg))
                        actions))
                ;; Sort descending by shadow buffer start so earlier wbuf positions do not shift
                (setq actions
                      (sort actions (lambda (a b)
                                      (> (or (plist-get a :sbeg) 0)
                                         (or (plist-get b :sbeg) 0)))))
                (dolist (act actions)
                  (let ((op (plist-get act :op))
                        (spans (plist-get act :spans)))
                    (pcase op
                      ('drop
                       (macher-agent-wire--record-spans-detached
                        target-buf spans (plist-get act :contiguous))
                       (macher-agent-wire--prune-shadow-spans wbuf spans target-buf))
                      ('replace-tool-step
                       (let* ((tid (plist-get act :turn-id))
                              (placeholder macher-agent-wire--pruned-tool-placeholder)
                              (pair (macher-agent-wire--make-synthetic-turn-entries
                                     backend "" placeholder))
                              (f-entries (cdr pair))
                              (shadow-pos
                               (apply #'min
                                      (mapcar (lambda (s)
                                                (or (car-safe (macher-agent-wire--find-shadow-span-bounds
                                                               wbuf (plist-get s :span-id)))
                                                    (plist-get s :sbeg)
                                                    (with-current-buffer wbuf (point-min))))
                                              spans))))
                         (macher-agent-wire--record-spans-detached target-buf spans nil)
                         (macher-agent-wire--prune-shadow-spans wbuf spans target-buf)
                         (macher-agent-wire--insert-synthetic-span
                          wbuf shadow-pos placeholder 'model-final tid
                          f-entries btype)))
                      ('compact
                       (let* ((from (plist-get act :from))
                              (to (plist-get act :to))
                              (compact-tid (or (plist-get act :compact-tid) from))
                              (summary (plist-get act :summary))
                              (user-label (format "[Compacted context: turns %d-%d]" from to))
                              (pair (macher-agent-wire--make-synthetic-turn-entries
                                     backend user-label summary))
                              (u-entries (car pair))
                              (f-entries (cdr pair))
                              (shadow-pos
                               (apply #'min
                                      (mapcar (lambda (s)
                                                (or (car-safe (macher-agent-wire--find-shadow-span-bounds
                                                               wbuf (plist-get s :span-id)))
                                                    (plist-get s :sbeg)
                                                    (with-current-buffer wbuf (point-min))))
                                              spans))))
                         (macher-agent-wire--record-spans-detached target-buf spans t)
                         (macher-agent-wire--prune-shadow-spans wbuf spans target-buf)
                         (let ((next-pos (macher-agent-wire--insert-synthetic-span
                                          wbuf shadow-pos (concat pfx user-label) 'user-prompt compact-tid
                                          u-entries btype)))
                           (macher-agent-wire--insert-synthetic-span
                            wbuf next-pos summary 'model-final compact-tid
                            f-entries btype)))))))
                (with-current-buffer target-buf
                  (setq-local macher-agent-wire-horizon-turn-id nil)
                  (setq-local macher-agent-wire-horizon-lines-deleted nil)
                  (setq-local macher-agent-wire-dedup-turn-id nil)
                  (when macher-agent-wire--last-api-tokens
                    (setq-local macher-agent-wire--last-api-tokens-stale t)))
                (run-hook-with-args 'macher-agent-wire-invalidated-hook target-buf 'context-edited)))))))))

(defun macher-agent-wire--on-prepare-prompt (active-fsm temp-buf orig-buf _state payload prompt-start-marker)
  "Reconcile shadow wire prefix and trim TEMP-BUF history for ACTIVE-FSM.
Uses ORIG-BUF, PAYLOAD, and PROMPT-START-MARKER.  Supports wire-only
async push turns (`:macher-agent-wire-push-turn') and wire-only prompt
suffixes (`:macher-agent-wire-prompt-suffix') without modifying
ORIG-BUF."
  (let* ((cur-info (and active-fsm (gptel-fsm-info active-fsm)))
         (wire-ok (and active-fsm
                       (not (eq temp-buf orig-buf))
                       (buffer-live-p orig-buf)
                       (macher-agent-wire--enabled-p orig-buf cur-info)
                       (eq (buffer-local-value 'major-mode temp-buf)
                           (buffer-local-value 'major-mode orig-buf))
                       (not (with-current-buffer orig-buf (use-region-p)))))
         (_ (when wire-ok
              (let ((eff-backend (plist-get payload :backend))
                    (prev-wire-backend (buffer-local-value 'macher-agent-wire-backend orig-buf)))
                (when (and prev-wire-backend
                           (not (eq eff-backend prev-wire-backend)))
                  (macher-agent-wire-clear-buffer orig-buf))
                (when (or (not (plist-get cur-info :dry-run))
                          (eq eff-backend (buffer-local-value 'gptel-backend orig-buf)))
                  (with-current-buffer orig-buf
                    (setq-local macher-agent-wire-backend eff-backend))))))
         (is-push-turn (and (macher-agent-plist-p cur-info)
                            (plist-get cur-info :macher-agent-wire-push-turn)))
         (push-prompt (and is-push-turn
                           (plist-get cur-info :macher-agent-wire-push-prompt)))
         (prompt-suffix (and (macher-agent-plist-p cur-info)
                             (plist-get cur-info :macher-agent-wire-prompt-suffix)))
         (pos-m (and (macher-agent-plist-p cur-info) (plist-get cur-info :position)))
         (send-end (if (and (markerp pos-m) (eq (marker-buffer pos-m) orig-buf))
                       (marker-position pos-m)
                     (with-current-buffer orig-buf (point-max))))
         (orig-prompt-beg (when wire-ok
                            (if is-push-turn
                                send-end
                              (with-current-buffer orig-buf
                                (macher-agent-prompt-start-pos send-end)))))
         (has-wire-spans (and wire-ok (macher-agent-wire-has-spans-p orig-buf)))
         (has-detached (and wire-ok (macher-agent-wire--has-detached-ranges-p orig-buf)))
         (has-untracked-pre
          (and wire-ok
               (not has-wire-spans)
               (not (plist-get cur-info :dry-run))
               (macher-agent-wire--has-untracked-non-detached-p
                orig-buf (with-current-buffer orig-buf (point-min)) orig-prompt-beg))))
    (when wire-ok
      (when (null gptel-include-reasoning)
        (setq-local gptel-include-reasoning t))
      (let* ((ps-pos (if is-push-turn
                         (point-max)
                       (marker-position prompt-start-marker)))
             (upd-info (copy-sequence (gptel-fsm-info active-fsm))))
        (when (and (not is-push-turn)
                   (stringp prompt-suffix)
                   (not (string-empty-p (string-trim prompt-suffix))))
          (save-excursion
            (goto-char (point-max))
            (unless (or (bobp) (eq (char-before) ?\n))
              (insert "\n"))
            (insert "\n" prompt-suffix)))
        (let ((clean-prompt-txt
               (if is-push-turn
                   (or push-prompt "")
                 (buffer-substring-no-properties ps-pos (point-max)))))
          (setq upd-info (plist-put upd-info :macher-agent-prompt-bounds
                                    (cons orig-prompt-beg send-end)))
          (setq upd-info (plist-put upd-info :macher-agent-clean-prompt-text
                                    clean-prompt-txt))
          (cond
           ((or has-wire-spans has-untracked-pre has-detached is-push-turn)
            (let* ((horizon-max (macher-agent-get-horizon-chars
                                 orig-buf (plist-get payload :model)))
                   (prefix-max
                    (if (and (integerp horizon-max) (>= horizon-max 10000))
                        (let ((prompt-chars (length clean-prompt-txt))
                              (floor-budget (max 1 (floor (* horizon-max 0.25)))))
                          (max floor-budget (- horizon-max prompt-chars)))
                      horizon-max))
                   (wire-prefix
                    (macher-agent-wire--reconcile-history
                     orig-buf
                     orig-prompt-beg
                     (plist-get payload :backend)
                     (with-current-buffer orig-buf
                       (bound-and-true-p gptel--num-messages-to-send))
                     prefix-max)))
              (if is-push-turn
                  (progn
                    (delete-region (point-min) (point-max))
                    (insert (or push-prompt "")))
                (when (> ps-pos (point-min))
                  (delete-region (point-min) ps-pos)))
              (when (and macher-agent-wire-context-signal-enabled
                         (or has-wire-spans (macher-agent-wire-has-spans-p orig-buf)))
                (when-let* ((sig (macher-agent-wire--format-context-signal
                                  orig-buf (plist-get payload :model))))
                  (save-excursion
                    (goto-char (point-max))
                    (insert "\n\n" sig))))
              (when wire-prefix
                (when (consp gptel-system-prompt)
                  (setq-local gptel-system-prompt
                              (car (gptel--parse-directive gptel-system-prompt 'raw))))
                (when (and (bound-and-true-p gptel-context)
                           (bound-and-true-p gptel-use-context)
                           (fboundp 'gptel-context--collect-media))
                  (let ((prev-mh (buffer-local-value 'macher-agent-wire--last-media-hash orig-buf))
                        (cur-mh (when-let* ((ml (ignore-errors (gptel-context--collect-media))))
                                  (sxhash-equal ml))))
                    (when (and prev-mh cur-mh (eql prev-mh cur-mh))
                      (setq-local gptel-context nil)))))
              (setq upd-info (plist-put upd-info :macher-agent-wire-prefix wire-prefix))))
           ((> ps-pos (point-min))
            (save-restriction
              (narrow-to-region (point-min) ps-pos)
              (macher-agent-extract-inline-skills (point-min) orig-buf))))
          (macher-agent-set-fsm-info active-fsm upd-info)
          (setf (gptel-fsm-info active-fsm) upd-info))))))

;;; Installation and Uninstallation

;;;###autoload
(defun macher-agent-wire-install ()
  "Install shadow wire buffer protocol bindings and hooks into `macher-agent'."
  (interactive)
  (when-let* ((skills-dir (macher-agent-wire-skills-directory)))
    (macher-agent-register-skill-directory skills-dir))
  (setq macher-agent-history-chars-function #'macher-agent-wire-history-chars)
  (setq macher-agent-conversation-source-buffer-function #'macher-agent-wire-source-buffer)
  (setq macher-agent-horizon-bounds-function #'macher-agent-wire-horizon-bounds)
  (setq macher-agent-has-prior-response-function #'macher-agent-wire-has-prior-response-p)
  (setq macher-agent-last-committed-pos-function #'macher-agent-wire-last-committed-pos)
  (setq macher-agent-strip-wire-vars-function #'macher-agent-wire-strip-local-variables)
  (setq macher-agent-rebuild-prompts-function #'macher-agent-wire-rebuild-prompts)
  (setq macher-agent-send-push-turn-function #'macher-agent-wire-send-push-turn)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-wire--pipe-check-backend-switch 42)
  (add-hook 'macher-agent-fsm-hijack-hook #'macher-agent-wire--on-fsm-hijack)
  (add-hook 'macher-agent-pre-prompt-compile-hook #'macher-agent-wire--on-pre-prompt-compile)
  (add-hook 'macher-agent-prepare-wire-prompt-hook #'macher-agent-wire--on-prepare-prompt)
  (add-hook 'macher-agent-post-prompt-transform-hook #'macher-agent-wire--apply-prefix-to-fsm)
  (add-hook 'macher-agent-branch-chat-hook #'macher-agent-wire-clone-buffer)
  (add-hook 'macher-agent-backend-changed-hook #'macher-agent-wire-clear-buffer)
  (add-hook 'gptel-prompt-transform-functions #'macher-agent-wire-finalize-transform 90))

;;;###autoload
(defun macher-agent-wire-uninstall ()
  "Remove shadow wire buffer hooks and restore default `macher-agent' protocol."
  (interactive)
  (when-let* ((skills-dir (macher-agent-wire-skills-directory)))
    (macher-agent-unregister-skill-directory skills-dir))
  (macher-agent-unregister-pipeline-step 'transmission #'macher-agent-wire--pipe-check-backend-switch)
  (remove-hook 'gptel-prompt-transform-functions #'macher-agent-wire-finalize-transform)
  (remove-hook 'macher-agent-fsm-hijack-hook #'macher-agent-wire--on-fsm-hijack)
  (remove-hook 'macher-agent-pre-prompt-compile-hook #'macher-agent-wire--on-pre-prompt-compile)
  (remove-hook 'macher-agent-prepare-wire-prompt-hook #'macher-agent-wire--on-prepare-prompt)
  (remove-hook 'macher-agent-post-prompt-transform-hook #'macher-agent-wire--apply-prefix-to-fsm)
  (remove-hook 'macher-agent-branch-chat-hook #'macher-agent-wire-clone-buffer)
  (remove-hook 'macher-agent-backend-changed-hook #'macher-agent-wire-clear-buffer)
  (when (eq macher-agent-history-chars-function #'macher-agent-wire-history-chars)
    (setq macher-agent-history-chars-function #'macher-agent-default-history-chars))
  (when (eq macher-agent-conversation-source-buffer-function #'macher-agent-wire-source-buffer)
    (setq macher-agent-conversation-source-buffer-function #'identity))
  (when (eq macher-agent-horizon-bounds-function #'macher-agent-wire-horizon-bounds)
    (setq macher-agent-horizon-bounds-function nil))
  (when (eq macher-agent-has-prior-response-function #'macher-agent-wire-has-prior-response-p)
    (setq macher-agent-has-prior-response-function nil))
  (when (eq macher-agent-last-committed-pos-function #'macher-agent-wire-last-committed-pos)
    (setq macher-agent-last-committed-pos-function nil))
  (when (eq macher-agent-strip-wire-vars-function #'macher-agent-wire-strip-local-variables)
    (setq macher-agent-strip-wire-vars-function nil))
  (when (eq macher-agent-rebuild-prompts-function #'macher-agent-wire-rebuild-prompts)
    (setq macher-agent-rebuild-prompts-function nil))
  (when (eq macher-agent-send-push-turn-function #'macher-agent-wire-send-push-turn)
    (setq macher-agent-send-push-turn-function nil)))

(add-hook 'macher-agent-install-hook #'macher-agent-wire-install)
(add-hook 'macher-agent-uninstall-hook #'macher-agent-wire-uninstall)
(when (and (boundp 'gptel-prompt-transform-functions)
           (memq #'macher-agent-fsm-hijack-transform
                 (default-value 'gptel-prompt-transform-functions)))
  (macher-agent-wire-install))

(provide 'macher-agent-wire)
;;; macher-agent-wire.el ends here
