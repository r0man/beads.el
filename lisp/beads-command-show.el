;;; beads-command-show.el --- Show command class for beads -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module defines the `beads-command-show' EIEIO class for the
;; `bd show' command.  The class includes full slot metadata for
;; automatic transient menu generation via `beads-defcommand'.
;;
;; The bd show command displays detailed information about one or more
;; issues, including their metadata, description, relationships, and
;; history.
;;
;; Features:
;; - Show single or multiple issues at once
;; - Children view shows only direct children
;; - Refs view shows issues that reference the target
;; - Short format for compact one-line output
;; - Thread view for message conversations
;; - Full 1.3.0 flag surface: --long, --as-of, --refs, --children,
;;   --local-time, --include-dependents, --brief-deps, and
;;   --include-comments (JSON-only data flags)
;;
;; Usage:
;;   (beads-command-execute (beads-command-show :issue-ids '("bd-1")))
;;   (beads-execute 'beads-command-show)  ; convenience function

;;; Code:

(require 'beads)
(require 'beads-actions)
(require 'beads-agent-display)
(require 'beads-agent-keys)
(require 'beads-buffer)
(require 'beads-command)
(require 'beads-command-dep)
(require 'beads-faces)
(require 'beads-eldoc)
(require 'beads-command-label)
(require 'beads-command-update)
(require 'beads-completion)
(require 'beads-meta)
(require 'beads-cursor)
(require 'beads-option)
(require 'beads-worktree-session)
(require 'beads-agent-session)
(require 'beads-types)
(require 'button)
(require 'cl-lib)
(require 'goto-addr)
(require 'transient)
(require 'beads-prefix)
(require 'xref)
(require 'beads-thing)
(require 'bookmark)

;; Forward declarations
(declare-function org-link-set-parameters "org" (type &rest parameters))
(declare-function beads-formula-distill "beads-formula-edit" (&optional epic-id))
(declare-function beads--get-database-path "beads-util" ())
(declare-function beads-agent--get-backend "beads-agent-backend" (name))
(declare-function beads-agent-backend-get-buffer "beads-agent-backend"
                  (backend session))
(declare-function outline-invisible-p "outline" (&optional pos))
(declare-function outline-show-subtree "outline" (&optional event))
(declare-function outline-hide-subtree "outline" (&optional event))
(declare-function org-link-store-props "org" (&rest args))
(declare-function beads-sling-for-issue "beads-sling" ())

;; Forward declarations for the optional live layer: the show buffer
;; integrates with `beads-live' and the pure `beads-event' model when
;; they are loaded, and stays static otherwise.
(declare-function beads-live-attach "beads-live" (&optional buffer &rest args))
(declare-function beads-live-subscribe "beads-live" (fn &optional buffer))
(declare-function beads-live-header-string "beads-live" (&optional dir))
(declare-function beads-live-model "beads-live" (stream))
(declare-function beads-live--model-logs "beads-live" (model))
(declare-function beads-event-record-diff "beads-event" (record &optional previous))
(declare-function beads-event-diff-string "beads-event" (change))
(declare-function beads-event-actor-description "beads-event" (record))
(declare-function beads-event-time "beads-event" (record))
(declare-function beads-event-window-seconds "beads-event" (window))

;;; Show Command

(beads-defcommand beads-command-show (beads-command-global-options)
  ((issue-ids
    :long-option "id"
    :type (list-of string)
    :separator nil
    :short-option "i"
    :argument "--id="
    :prompt "Issue ID(s): "
    :reader beads--read-issue-at-point-or-prompt
    :documentation "Issue ID (use for IDs that look like flags, e.g., --id=gt--xyz)"
    :group "Show Issue"
    :level 1
    :order 1
    :required t)
   (children
    :type boolean
    :short-option "c"
    :group "View Options"
    :level 1
    :order 1)
   (refs
    :type boolean
    :short-option "r"
    :group "View Options"
    :level 1
    :order 2)
   (short
    :type boolean
    :short-option "s"
    :group "View Options"
    :level 1
    :order 3)
   (thread
    :type boolean
    :short-option "t"
    :group "View Options"
    :level 2
    :order 1)
   (as-of
    :type (or null string)
    :long-option "as-of"
    :group "Options"
    :level 3)
   (current
    :type boolean
    :group "Options"
    :level 3)
   (local-time
    :type boolean
    :short-option "l"
    :group "Options"
    :level 3)
   (long
    :type boolean
    :short-option "L"
    :group "Options"
    :level 2)
   (watch
    :type boolean
    :short-option "w"
    :group "Options"
    :level 3)
   (include-dependents
    :type boolean
    :long-option "include-dependents"
    :group "Options"
    :level 3
    :documentation "Include downstream relationship data in the result.
Passes --include-dependents so the JSON adds dependents[] (CHILDREN
via parent-child, BLOCKS via blocks) plus epic_total_children,
epic_closed_children, and epic_closeable.  Plain `bd show --json'
omits dependents[] (only dependent_count), so this flag is required
to render the CHILDREN and BLOCKS sections in the show buffer.")
   (brief-deps
    :type boolean
    :long-option "brief-deps"
    :group "Options"
    :level 3
    :documentation "Reduce each dependency to its identity fields in the result.
JSON-only flag: drops description, design, notes and acceptance
criteria from dependency entries, trading detail for payload size.
bd 1.3.0 flag (bd show --help).")
   (include-comments
    :type boolean
    :long-option "include-comments"
    :transient-key "C"
    :group "Options"
    :level 3
    :documentation "Stream full comment bodies in the result.
JSON-only flag: plain `bd show --json' omits comment bodies, so this
flag is required to render the COMMENTS section in the show buffer.
May be slow on issues with many comments (bd 1.3.0 help note)."))
  :documentation "Represents bd show command.
Shows detailed information about one or more issues.
When executed with :json t, returns beads-issue instance (or list
of instances when multiple IDs provided)."
  :result (list-of beads-issue)
  :transient :manual)

(cl-defmethod beads-command-parse ((command beads-command-show) _stdout)
  "Parse show COMMAND output from STDOUT.
Delegates JSON→domain parsing to the base method via :result,
then unwraps single-element results for caller convenience.
Many callers expect a single beads-issue, not a list."
  (with-slots (json issue-ids) command
    (if (not json)
        (cl-call-next-method)
      (let ((issues (cl-call-next-method)))
        (if (and (listp issues) issue-ids (= (length issue-ids) 1))
            (car issues)
          issues)))))


;;; Transient Menu

;; Generate the complete transient menu from slot metadata
;;;###autoload (autoload 'beads-show-transient "beads-command-show" nil t)
(beads-meta-define-transient beads-command-show "beads-show-transient"
  "Show detailed information about one or more issues.

Displays issue metadata, description, relationships, and history.
Use view options to control output format and content.

Transient levels control which options are visible (cycle with C-x l):
  Level 1: Issue IDs, children, refs, short
  Level 2: Thread, long
  Level 3: as-of, current, local-time, watch, include-dependents,
           brief-deps, include-comments (bd 1.3.0 JSON-only flags)"
  beads-option-global-section)
;;; Customization

(defgroup beads-show nil
  "Issue detail view settings."
  :group 'beads
  :prefix "beads-show-")

(defcustom beads-show-section-separator "\n"
  "Separator between sections in show buffer."
  :type 'string
  :group 'beads-show)

(defcustom beads-show-wrap-lines t
  "Whether to wrap long lines in show buffers."
  :type 'boolean
  :group 'beads-show)

(defcustom beads-show-dependency-title-max-length 50
  "Maximum length for dependency titles before truncation.
Set to nil to disable truncation."
  :type '(choice (integer :tag "Maximum length")
                 (const :tag "No truncation" nil))
  :group 'beads-show)

(defcustom beads-show-live t
  "Whether show buffers attach to their store's live events journal.
When non-nil, the buffer subscribes when the live layer is loaded and
re-renders itself after a debounced batch that touches its issue.
When nil, the buffer is static and only `g' refreshes it."
  :type 'boolean
  :group 'beads-show)

(defcustom beads-show-activity-limit 20
  "Maximum number of journal records kept in a show buffer's ACTIVITY log."
  :type 'natnum
  :group 'beads-show)

;;; Faces

(defface beads-show-header-face
  '((t :inherit beads-face-section))
  "Face for section headers in show buffer.
Derived from the canonical `beads-face-section'."
  :group 'beads-show)

(defface beads-show-label-face
  '((t :inherit beads-face-key :weight bold))
  "Face for metadata labels in show buffer.
Derived from the canonical `beads-face-key'."
  :group 'beads-show)

(defface beads-show-value-face
  '((t :inherit default))
  "Face for metadata values in show buffer."
  :group 'beads-show)

(defface beads-show-status-open-face
  '((t :inherit beads-face-status-open))
  "Face for open status.
Derived from the canonical `beads-face-status-open'."
  :group 'beads-show)

(defface beads-show-status-in-progress-face
  '((t :inherit beads-face-status-in-progress))
  "Face for in_progress status.
Derived from the canonical `beads-face-status-in-progress'."
  :group 'beads-show)

(defface beads-show-status-blocked-face
  '((t :inherit beads-face-status-blocked))
  "Face for blocked status.
Derived from the canonical `beads-face-status-blocked'."
  :group 'beads-show)

(defface beads-show-status-closed-face
  '((t :inherit beads-face-status-closed))
  "Face for closed status.
Derived from the canonical `beads-face-status-closed'."
  :group 'beads-show)

(defface beads-show-priority-critical-face
  '((t :inherit beads-face-priority-critical))
  "Face for priority 0 (critical).
Derived from the canonical `beads-face-priority-critical'."
  :group 'beads-show)

(defface beads-show-priority-high-face
  '((t :inherit beads-face-priority-high))
  "Face for priority 1 (high).
Derived from the canonical `beads-face-priority-high'."
  :group 'beads-show)

(defface beads-show-priority-medium-face
  '((t :inherit beads-face-priority-medium))
  "Face for priority 2 (medium).
Derived from the canonical `beads-face-priority-medium'."
  :group 'beads-show)

(defface beads-show-priority-low-face
  '((t :inherit beads-face-priority-low))
  "Face for priority 3-4 (low/backlog).
Derived from the canonical `beads-face-priority-low'."
  :group 'beads-show)

(defface beads-show-code-face
  '((t :inherit font-lock-string-face))
  "Face for inline code in markdown."
  :group 'beads-show)

(defface beads-show-heading-face
  '((t :inherit font-lock-function-name-face :weight bold :height 1.2))
  "Face for markdown headings."
  :group 'beads-show)

(defface beads-show-sub-issue-id-face
  '((t :inherit link))
  "Face for sub-issue IDs in epic view."
  :group 'beads-show)

(defface beads-show-sub-issue-title-face
  '((t :inherit default))
  "Face for sub-issue titles in epic view."
  :group 'beads-show)

(defface beads-show-sub-issue-progress-face
  '((t :inherit font-lock-comment-face))
  "Face for sub-issue progress summary."
  :group 'beads-show)

(defface beads-show-label-tag-face
  '((t :inherit font-lock-builtin-face :weight bold))
  "Face for label tags/badges."
  :group 'beads-show)

(defface beads-show-dependency-arrow-face
  '((t :inherit font-lock-keyword-face))
  "Face for dependency arrows (→, ↳)."
  :group 'beads-show)

(defface beads-show-none-face
  '((t :inherit shadow :slant italic))
  "Face for dim informational notes in the show buffer.
Used for notes like \"(N comments omitted)\"; empty sections are
now skipped entirely instead of showing a placeholder.")

(defface beads-show-activity-changed-face
  '((t :inherit (beads-event-changed warning)))
  "Face for the live-change marker in the show ACTIVITY section.
Inherits `beads-event-changed' from the live layer and falls back to
`warning' when that face is not defined."
  :group 'beads-show)

;;; Constants

(defconst beads-show-issue-id-regexp beads-issue-id-regexp
  "Regexp matching beads issue IDs; `beads-issue-id-regexp'.
Kept as a name for callers of this file; prefer the shared constant
and `beads-issue-id-search-forward', which also checks boundaries.")

;;; Variables

(defvar-local beads-show--issue-id nil
  "Issue ID displayed in current show buffer.")

(defvar-local beads-show--issue-data nil
  "Full issue data for current show buffer.")

(defvar-local beads-show--project-dir nil
  "Project directory for bd command execution.
THIS IS PART OF THE IDENTITY - buffer is keyed by (issue-id, project-dir).
Set from the caller's directory when the buffer is created or refreshed.
Used to ensure commands run in the correct project context, which is
essential for git worktree support.")

;; Directory-aware buffer identity (beads.el-4pgx)
;; Key principle: Directory is identity, branch is metadata.

(defvar-local beads-show--branch nil
  "Git branch name.
This is METADATA for display, not identity.
Updated on refresh to reflect current branch.")

(defvar-local beads-show--proj-name nil
  "Project name for display.
Used when multiple projects have show buffers open.")

(defvar beads-show--live-inhibit noninteractive
  "When non-nil, `beads-show' does not attach to a live stream.
Initialized from `noninteractive': a live stream is an interactive
feature, so batch runs (including the test suite) never spawn one.
Tests that exercise the wiring rebind this to nil.")

(defvar-local beads-show--live-stream nil
  "The live stream this show buffer is attached to, or nil.")

(defvar-local beads-show--live-handle nil
  "The `beads-live-subscribe' handle for this show buffer, or nil.")

(defvar-local beads-show--activity nil
  "Newest-first list of `beads-event-record' for this buffer's issue.
Seeded from the store's live model when available and appended by the
live subscriber; bounded by `beads-show-activity-limit'.")

(defvar-local beads-show--activity-dirty nil
  "Non-nil when a live record for this issue arrived since the last render.")

;;; Buffer Lookup by Project Directory
;;
;; Show buffers are identified by (issue-id, project-dir) pair.
;; Same issue in different directories = different buffers.
;; This is important for git worktrees.

(defun beads-show--normalize-directory (dir)
  "Normalize DIR for consistent comparison.
Strips trailing slashes and expands to absolute path.
Uses `expand-file-name' (not `file-truename') for Tramp compatibility."
  (directory-file-name (expand-file-name dir)))

(defun beads-show--find-buffer-for-issue (issue-id &optional project-dir)
  "Find existing show buffer for ISSUE-ID in PROJECT-DIR.
PROJECT-DIR defaults to the current project root.
Return buffer or nil if not found."
  (let ((normalized-dir (beads-show--normalize-directory
                         (or project-dir
                             (beads--project-root)
                             default-directory))))
    (cl-find-if
     (lambda (buf)
       (with-current-buffer buf
         (and (derived-mode-p 'beads-show-mode)
              beads-show--project-dir
              beads-show--issue-id
              (equal beads-show--issue-id issue-id)
              (equal (beads-show--normalize-directory beads-show--project-dir)
                     normalized-dir))))
     (buffer-list))))

(defun beads-show--find-visible-buffer (&optional project-dir)
  "Find a visible beads-show buffer for PROJECT-DIR in current frame.
If PROJECT-DIR is nil, use current project.
Returns the buffer or nil if none is visible."
  (let* ((proj-dir (beads-show--normalize-directory
                    (or project-dir
                        (beads--project-root)
                        default-directory))))
    (seq-find (lambda (buf)
                (and (buffer-live-p buf)
                     (get-buffer-window buf)
                     (with-current-buffer buf
                       (and (derived-mode-p 'beads-show-mode)
                            beads-show--project-dir
                            (equal (beads-show--normalize-directory
                                    beads-show--project-dir)
                                   proj-dir)))))
              (buffer-list))))

(defun beads-show--get-or-create-buffer (issue-id &optional title project-dir)
  "Get or create show buffer for ISSUE-ID.
TITLE is used for buffer name display (truncated if too long).
PROJECT-DIR, when non-nil, is the project directory (e.g. an explicit
store); otherwise it is resolved from `default-directory'.
Reuses existing buffer for same (project-dir, issue-id) pair.
Buffer is named *beads-show[PROJECT]/ISSUE-ID TITLE*."
  (let* ((project-dir (or project-dir (beads--project-root) default-directory))
         (existing (beads-show--find-buffer-for-issue issue-id project-dir)))
    (or existing
        (let* ((proj-name (beads--project-name-for-root project-dir))
               (buf-name (beads-buffer-name-show issue-id title proj-name))
               (buffer (get-buffer-create buf-name)))
          (with-current-buffer buffer
            ;; Anchor the buffer to its store: refreshes and renames run
            ;; with the buffer current, and both bd resolution and the
            ;; remote buffer-name qualifier follow `default-directory' —
            ;; inheriting whatever buffer happened to be current at
            ;; creation would re-resolve against the wrong (e.g. local
            ;; instead of TRAMP-remote) store.
            (setq default-directory (file-name-as-directory project-dir))
            (setq beads-show--project-dir project-dir)
            (setq beads-show--issue-id issue-id)
            (setq beads-show--branch (beads-show--branch-for project-dir))
            (setq beads-show--proj-name proj-name))
          buffer))))

(defun beads-show-update-buffer (issue-id buffer)
  "Update BUFFER to display ISSUE-ID without selecting it.
This is used by `beads-list-follow-mode' to update the show buffer when
navigating in beads-list.  Returns BUFFER."
  (with-current-buffer buffer
    (unless (derived-mode-p 'beads-show-mode)
      (beads-show-mode))
    (setq beads-show--issue-id issue-id)
    ;; A follow navigation switches the buffer to another issue, so the
    ;; ACTIVITY log is for the previous one; reset it and re-seed.
    (setq beads-show--activity nil
          beads-show--activity-dirty nil)
    (beads-show--live-attach))
  (beads-show--load buffer issue-id)
  buffer)

;;; Loading

(defcustom beads-show-async t
  "Whether show buffers fetch their issue asynchronously.
t (the default): always — `bd show' takes about a second even on a
local store, and nothing that needs no input may block Emacs; `remote':
only for a store on a remote host; nil: never (synchronous).  An async
fetch opens the buffer at once with a loading line and fills it when bd
answers, bounded by `beads-show-async-timeout'."
  :type '(choice (const :tag "Remote stores only" remote)
                 (const :tag "Always" t)
                 (const :tag "Never" nil))
  :group 'beads)

(defcustom beads-show-async-timeout 30
  "Seconds before an asynchronous show fetch is abandoned."
  :type 'natnum
  :group 'beads)

(defun beads-show--branch-for (project-dir)
  "Return the git branch of PROJECT-DIR, or nil for a remote one.
The branch is display metadata; finding it walks the VC tree and runs
git, synchronous TRAMP I/O at open time for a remote store."
  (unless (file-remote-p project-dir)
    (let ((default-directory project-dir))
      (beads-git-get-branch))))

(defun beads-show--async-p ()
  "Return non-nil when this buffer should fetch asynchronously."
  (pcase beads-show-async
    ('remote (and (file-remote-p default-directory) t))
    ('nil nil)
    (_ t)))

(defun beads-show--command-args (issue-id)
  "Return the `beads-command-show' initargs for rendering ISSUE-ID.
The buffer's store, if any, is passed as :directory."
  (append (list :issue-ids (list issue-id)
                :long t :include-comments t :include-dependents t)
          (when beads-store-directory
            (list :directory (directory-file-name beads-store-directory)))))

(defun beads-show--display-issue (buffer issue-id issue)
  "Render ISSUE (fetched for ISSUE-ID) into BUFFER.
Ignored when BUFFER was killed or switched to another issue meanwhile."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (equal beads-show--issue-id issue-id)
        (setq beads-show--issue-data issue)
        ;; Rename buffer to include title now that we have it
        (let ((new-name (beads-buffer-name-show
                         issue-id (oref issue title) beads-show--proj-name)))
          (unless (string= (buffer-name) new-name)
            (rename-buffer new-name t)))
        (beads-show--render-issue issue)
        t))))

(defun beads-show--display-error (buffer err)
  "Replace BUFFER's contents with the error ERR."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Error loading issue\n\n" 'face 'error))
        ;; A sync failure is an error condition; an async one arrives
        ;; as the failure text (from a sentinel: must never signal).
        (insert (beads-command-error-message err))
        (goto-char (point-min))))))

(cl-defun beads-show--load (buffer issue-id &key after on-error)
  "Fetch ISSUE-ID and render it into BUFFER.
Runs bd with BUFFER current, so its `default-directory' and
`beads-store-directory' pick the store.  Synchronous, or asynchronous
with a `beads-show-async-timeout' deadline per `beads-show--async-p';
an async first load shows a loading line meanwhile.  AFTER, when
non-nil, is called with BUFFER current once the issue is rendered.
ON-ERROR, when non-nil, is called with the error instead of showing it
in BUFFER."
  (let ((fail (lambda (err)
                (if on-error
                    (funcall on-error err)
                  (beads-show--display-error buffer err))))
        (done (lambda (issue)
                (when (and (beads-show--display-issue buffer issue-id issue)
                           after)
                  (with-current-buffer buffer (funcall after))))))
    (with-current-buffer buffer
      (if (beads-show--async-p)
          (progn
            (unless beads-show--issue-data
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (propertize (format "Loading %s…\n" issue-id)
                                    'face 'shadow))))
            (condition-case err
                (beads-command-execute-async
                 (apply #'beads-command-show :json t
                        (beads-show--command-args issue-id))
                 done
                 (lambda (err)
                   (when (buffer-live-p buffer) (funcall fail err)))
                 :timeout beads-show-async-timeout)
              (error (funcall fail err))))
        (condition-case err
            (funcall done (apply #'beads-execute 'beads-command-show
                                 (beads-show--command-args issue-id)))
          (error (funcall fail err)))))))

;;; Live journal integration (WI-LIVE-14)
;;
;; A show buffer displays exactly one issue, so live integration is per
;; issue: a subscriber records this issue's journal records into a
;; bounded buffer-local log, and a debounced batch re-fetches and
;; re-renders only when one of those records arrived.  The ACTIVITY
;; section renders that log.  Every `beads-live' / `beads-event' entry
;; point is resolved at call time and guarded by `fboundp', so this file
;; loads and behaves statically when the live layer is absent.

(defun beads-show--activity-add (record)
  "Prepend RECORD to this buffer's bounded ACTIVITY log."
  (push record beads-show--activity)
  (when (and (natnump beads-show-activity-limit)
             (> (length beads-show--activity) beads-show-activity-limit))
    (setq beads-show--activity
          (seq-take beads-show--activity beads-show-activity-limit))))

(defun beads-show--live-record (record)
  "Handle one raw journal RECORD for the current show buffer.
Runs with the show buffer current; records for other issues are
ignored, so a busy store does not churn this buffer."
  (when (and beads-show--issue-id
             (equal (oref record issue-id) beads-show--issue-id))
    (beads-show--activity-add record)
    (setq beads-show--activity-dirty t)))

(defun beads-show--activity-seed ()
  "Seed the ACTIVITY log from the store's live model, when present.
The model's per-issue log is newest-first and gives a freshly opened
buffer its recent history.  Any error (no model, no log, an older live
layer) leaves the buffer-local log untouched."
  (when (and beads-show--live-stream
             beads-show--issue-id
             (fboundp 'beads-live-model)
             (fboundp 'beads-live--model-logs))
    (condition-case nil
        (let* ((model (beads-live-model beads-show--live-stream))
               (logs (and model (beads-live--model-logs model)))
               (records (and logs (gethash beads-show--issue-id logs))))
          (when records
            (setq beads-show--activity
                  (seq-take records beads-show-activity-limit))))
      (error nil))))

(defun beads-show--live-attach ()
  "Attach the current show buffer to its store's live journal.
A no-op when `beads-show-live' is nil, in a batch run (see
`beads-show--live-inhibit'), or when the live layer is not loaded."
  (when (and beads-show-live
             (not beads-show--live-inhibit)
             (require 'beads-live nil t))
    (setq beads-show--live-stream
          (beads-live-attach (current-buffer)
                             :refresh #'beads-show--live-refresh
                             :kinds '(show)))
    (when (and (fboundp 'beads-live-subscribe)
               (null beads-show--live-handle))
      (setq beads-show--live-handle
            (beads-live-subscribe #'beads-show--live-record
                                  (current-buffer))))
    (beads-show--activity-seed))
  beads-show--live-stream)

(defun beads-show--live-refresh ()
  "Re-render the current show buffer after a debounced live batch.
`beads-live-attach' calls this with the buffer current, and only when
a record for this issue arrived, so it re-fetches just this issue and
preserves point.  Other show buffers are untouched."
  (when (and beads-show--activity-dirty
             beads-show--issue-id
             (derived-mode-p 'beads-show-mode))
    (setq beads-show--activity-dirty nil)
    (beads-show--refresh-preserving-point)))

(defun beads-show--refresh-preserving-point ()
  "Re-fetch and re-render the current show issue, restoring point.
Restores the semantic `beads-show-anchor' line (section + relative
offset), so text that grows or shrinks above point does not shift it to
a different section line.  A line without an anchor keeps its captured
line index, clamped into the new buffer."
  (let ((cursor (beads-cursor-capture #'beads-show--cursor-id))
        (id beads-show--issue-id)
        (buffer (current-buffer)))
    (beads-show--load
     buffer id
     :after (lambda ()
              (beads-cursor-restore cursor #'beads-show--cursor-id)))))

(defun beads-show--live-string ()
  "Return the live status chip for this buffer's store, or nil."
  (when (fboundp 'beads-live-header-string)
    (condition-case nil
        (beads-live-header-string
         (or beads-store-directory default-directory))
      (error nil))))

(defun beads-show--insert-live-chip ()
  "Append the live status chip to the title line, when a stream exists."
  (when-let* ((chip (beads-show--live-string)))
    (save-excursion
      (goto-char (point-min))
      (end-of-line)
      (insert "  " chip))))

(defun beads-show--activity-actor (record)
  "Return RECORD's actor for display, or \"system\" when absent."
  (if (fboundp 'beads-event-actor-description)
      (beads-event-actor-description record)
    (let ((actor (oref record actor)))
      (if (and (stringp actor) (not (string-empty-p actor)))
          actor
        "system"))))

(defun beads-show--activity-time (record)
  "Return RECORD's timestamp as a float, or 0 when absent/unparseable."
  (if (fboundp 'beads-event-time)
      (beads-event-time record)
    (let ((ts (oref record ts)))
      (if (and (stringp ts) (not (string-empty-p ts)))
          (condition-case nil (float-time (date-to-time ts)) (error 0))
        0))))

(defun beads-show--activity-changed-p (record)
  "Return non-nil when RECORD falls inside the live change window."
  (let* ((window (if (boundp 'beads-live-change-window)
                     beads-live-change-window
                   30))
         (seconds (cond
                   ((numberp window) window)
                   ((and (stringp window)
                         (fboundp 'beads-event-window-seconds))
                    (beads-event-window-seconds window))
                   (t 30)))
         (at (beads-show--activity-time record)))
    (and (> at 0) (<= (- (float-time) at) seconds))))

(defun beads-show--activity-diff (record previous)
  "Return RECORD's field-diff display lines against PREVIOUS.
Uses the pure `beads-event' model when loaded, and a minimal op line
otherwise, so the ACTIVITY section renders with or without it."
  (if (fboundp 'beads-event-record-diff)
      (condition-case nil
          (mapcar (lambda (change)
                    (if (fboundp 'beads-event-diff-string)
                        (beads-event-diff-string change)
                      (format "%S" change)))
                  (beads-event-record-diff record previous))
        (error nil))
    (pcase (oref record op)
      ("comment"
       (let ((body (alist-get 'text (oref record comment))))
         (when (and (stringp body) (not (string-empty-p body)))
           (list (format "comment %S" body)))))
      ((or "dep_add" "dep_remove")
       (list (format "%s %s" (oref record op)
                     (or (alist-get 'target (oref record dep)) ""))))
      ("delete" (list (format "deleted %s" (or (oref record issue-id) ""))))
      ("create" (list (format "create %s" (or (oref record issue-id) ""))))
      (_ (list (or (oref record op) ""))))))

(defun beads-show--insert-activity-entry (record diff-lines)
  "Insert one ACTIVITY row for RECORD, followed by DIFF-LINES."
  (let ((seq (oref record seq))
        (actor (beads-show--activity-actor record))
        (time (beads-show--activity-time record)))
    (insert "  ")
    (if (beads-show--activity-changed-p record)
        (insert (propertize "◈ " 'face 'beads-show-activity-changed-face))
      (insert "  "))
    (insert (propertize (if (integerp seq) (format "#%d" seq) "#?")
                        'face 'shadow))
    (insert "  ")
    (when (> time 0)
      (insert (propertize (format-time-string "%H:%M:%S" time) 'face 'shadow))
      (insert "  "))
    (insert (propertize (if (equal actor "system")
                            "system"
                          (format "@%s" actor))
                        'face 'beads-show-label-face))
    (insert "\n")
    (dolist (line diff-lines)
      (insert "      " (propertize line 'face 'beads-show-value-face) "\n"))))

(defun beads-show--render-activity ()
  "Insert this buffer's ACTIVITY rows, newest first.
Inserts nothing when the log is empty, so the section disappears like
every other empty section.  A record's diff is computed against the
next-older record's issue snapshot, which the journal guarantees is
the state the newer record applied to."
  (let* ((records (vconcat beads-show--activity))
         (count (length records)))
    (dotimes (i count)
      (let* ((record (aref records i))
             (older (and (< (1+ i) count) (aref records (1+ i))))
             (diff (beads-show--activity-diff
                    record (and older (oref older issue)))))
        (beads-show--insert-activity-entry record diff)))))

(defun beads-show--insert-activity-section ()
  "Insert the live ACTIVITY section, hidden when there is no activity."
  (beads-show--insert-section-with "ACTIVITY"
    (lambda ()
      (when beads-show--activity
        (beads-show--render-activity)))))

;;; Worktree Session Integration
;;
;; Show buffers are registered with worktree sessions for lifecycle management.
;; Sessions are keyed by directory, not branch.

(defun beads-show--register-with-session ()
  "Register current buffer with worktree session.
Should be called after the buffer is fully initialized."
  (when-let* ((session (beads-worktree-session-ensure)))
    (beads-worktree-session-add-buffer session (current-buffer))))

(defun beads-show--unregister-from-session ()
  "Remove current buffer from worktree session.
Called from `kill-buffer-hook' to clean up session state."
  (when-let* ((session (beads-worktree-session-for-buffer (current-buffer))))
    (beads-worktree-session-remove-buffer session (current-buffer))
    (beads-worktree-session-cleanup session)))

;;; Mode Definition

(defvar beads-show-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Refresh/quit
    (define-key map (kbd "g") #'beads-refresh-show)
    (define-key map (kbd "q") #'quit-window)

    ;; Copy issue ID
    (define-key map (kbd "w") #'beads-show-copy-id)        ; copy (like eww, info)
    (define-key map (kbd "C-w") #'beads-show-copy-id)      ; copy (override kill-region)

    ;; Section navigation (simple)
    (define-key map (kbd "n") #'beads-show-next-section)
    (define-key map (kbd "p") #'beads-show-previous-section)

    ;; Paragraph navigation (markdown-mode style)
    (define-key map (kbd "M-{") #'beads-show-backward-paragraph)
    (define-key map (kbd "M-}") #'beads-show-forward-paragraph)
    (define-key map (kbd "M-h") #'beads-show-mark-paragraph)

    ;; Block navigation (markdown-mode style)
    (define-key map (kbd "C-M-{") #'beads-show-backward-block)
    (define-key map (kbd "C-M-}") #'beads-show-forward-block)

    ;; Section boundary navigation (markdown-mode style)
    (define-key map (kbd "C-M-a") #'beads-show-beginning-of-section)
    (define-key map (kbd "C-M-e") #'beads-show-end-of-section)
    (define-key map (kbd "C-M-h") #'beads-show-mark-section)

    ;; Outline navigation (markdown-mode style)
    (define-key map (kbd "C-c C-n") #'beads-show-outline-next)
    (define-key map (kbd "C-c C-p") #'beads-show-outline-previous)
    (define-key map (kbd "C-c C-f") #'beads-show-outline-next-same-level)
    (define-key map (kbd "C-c C-b") #'beads-show-outline-previous-same-level)
    (define-key map (kbd "C-c C-u") #'beads-show-outline-up)

    ;; Field editing
    (define-key map (kbd "C-c C-e") #'beads-show-edit-field)

    ;; Reference navigation (like compilation-mode)
    (define-key map (kbd "[") #'beads-show-previous-reference)
    (define-key map (kbd "]") #'beads-show-next-reference)
    ;; TAB/S-TAB/SPC: thing motion and folding, ? dispatches,
    ;; C-c b reserved for extensions (dashboard-v3 §5.4, design.md §3.3)
    (beads-mode--install-navigation-keys map)

    ;; Markdown-mode-style aliases for reference navigation
    (define-key map (kbd "M-n") #'beads-show-next-reference)
    (define-key map (kbd "M-p") #'beads-show-previous-reference)

    ;; Follow reference
    (define-key map (kbd "RET") #'beads-show-follow-reference)
    (define-key map (kbd "C-c C-o") #'beads-show-follow-reference)  ; markdown-mode alias
    (define-key map (kbd "o") #'beads-show-follow-reference-other-window)

    ;; AI Agent commands (a prefix)
    (define-key map (kbd "a") beads-agent-prefix-map)

    ;; Agent session management (CIDER/ESS convention)
    (define-key map (kbd "C-c C-s") beads-agent-session-map)

    ;; Quick actions transient: `?' is installed by
    ;; `beads-mode--install-navigation-keys' and `beads-dispatch'
    ;; opens `beads-show-actions' in show buffers.
    (define-key map (kbd "s") #'beads-actions-set-status)
    (define-key map (kbd "e") #'beads-show-edit-field)
    (define-key map (kbd "d") #'beads-actions-close)
    ;; Distill the issue/epic into a reusable formula (REQ-SF-063).
    (define-key map (kbd "D") #'beads-formula-distill)
    (define-key map (kbd "C") #'beads-actions-claim)
    (define-key map (kbd "#") #'beads-actions-set-priority)
    ;; Open the sling transient with the shown bead seeded (REQ-001).
    (define-key map (kbd "S") #'beads-sling-for-issue)

    ;; Pattern 3: Buffer-based editing
    (define-key map (kbd "E") #'beads-show-compose-edit)
    (define-key map (kbd "N") #'beads-show-compose-comment)
    ;; Detail-redesign aliases: `c' comments (mockup §5e), `j' jumps to
    ;; the agent session at point, `^' returns to the originating view.
    (define-key map (kbd "c") #'beads-show-compose-comment)
    (define-key map (kbd "j") #'beads-show-attach-session-at-point)
    (define-key map (kbd "^") #'beads-show-goto-origin)
    map)
  "Keymap for `beads-show-mode'.")

;; Imenu expression must be defined before mode definition
(defvar beads-show-imenu-expression
  '(("Sections" "^\\([A-Z][A-Z ]+\\)$" 1)
    ("Headings" "^\\(##+ .+\\)$" 1))
  "Imenu generic expression for beads-show buffers.")

(define-derived-mode beads-show-mode special-mode "Beads-Show"
  "Major mode for displaying Beads issue details.

Key bindings:
\\{beads-show-mode-map}"
  (setq truncate-lines (not beads-show-wrap-lines))
  (setq buffer-read-only t)
  ;; Register cleanup hook for worktree session integration
  (add-hook 'kill-buffer-hook #'beads-show--unregister-from-session nil t)
  ;; Imenu integration for section navigation
  (setq-local imenu-generic-expression beads-show-imenu-expression)
  (setq-local imenu-create-index-function #'beads-show--imenu-create-index)
  ;; Which-func-mode integration
  (setq-local which-func-functions '(beads-show--which-func))
  ;; Eldoc integration for issue ID hover
  (add-hook 'eldoc-documentation-functions #'beads-show--eldoc-function nil t)
  ;; Xref backend for M-. on issue IDs
  (add-hook 'xref-backend-functions #'beads-show--xref-backend nil t)
  ;; Outline-minor-mode support for folding
  (setq-local outline-regexp "^[A-Z][A-Z ]+$\\|^##+ ")
  (setq-local outline-level #'beads-show--outline-level)
  ;; Bookmark support
  (setq-local bookmark-make-record-function #'beads-show--bookmark-make-record))

;;; Imenu Integration

(defun beads-show--imenu-create-index ()
  "Create imenu index for beads-show buffer.
Returns alist of (NAME . POSITION) for sections."
  (let ((index nil))
    (save-excursion
      (goto-char (point-min))
      ;; Find issue title line (e.g., "beads.el-7bea: Title here")
      (when (re-search-forward
             (concat "^" beads-show-issue-id-regexp ":")
             nil t)
        (let ((name (match-string 1))
              (pos (match-beginning 0)))
          (push (cons name pos) index)))
      ;; Find main sections (DEPENDS ON, CHILDREN, BLOCKS, Notes, etc.)
      (goto-char (point-min))
      (while (re-search-forward "^\\([A-Z][A-Za-z ]+\\)$" nil t)
        (let ((name (match-string 1))
              (pos (match-beginning 0)))
          ;; Skip the title line separator (═══)
          (unless (string-match "^═+$" name)
            (push (cons name pos) index))))
      ;; Find markdown headings in content
      (goto-char (point-min))
      (while (re-search-forward "^\\(##+ .+\\)$" nil t)
        (let ((name (match-string 1))
              (pos (match-beginning 0)))
          (push (cons name pos) index))))
    (nreverse index)))

;;; Which-func-mode Integration

(defun beads-show--which-func ()
  "Return name of current section for which-func-mode."
  (save-excursion
    (beginning-of-line)
    ;; Search backward for section header
    (when (re-search-backward "^\\([A-Z][A-Za-z ]+\\)$\\|^\\(##+ .+\\)$" nil t)
      (or (match-string 1) (match-string 2)))))

;;; Eldoc Integration

(defun beads-show--eldoc-function (callback)
  "Eldoc function for issue IDs in beads-show buffers.
CALLBACK receives a one-line summary.  The lookup goes through the
shared asynchronous eldoc cache (`beads-eldoc--request-issue'), so a
remote store never stalls redisplay; a late result is dropped unless
the same id is still at point."
  (when-let* ((issue-id (beads-show--extract-issue-at-point)))
    (let* ((buffer (current-buffer))
           (delivered nil)
           (state (beads-eldoc--request-issue
                   issue-id
                   (lambda (issue)
                     (when (and issue
                                (beads-eldoc--request-current-p buffer issue-id))
                       (setq delivered t)
                       (funcall callback
                                (format "%s: %s [%s P%s]"
                                        issue-id
                                        (or (oref issue title) "Untitled")
                                        (upcase (or (oref issue status) "?"))
                                        (or (oref issue priority) "?"))))))))
      (pcase state
        ('pending t)
        ('cached delivered)
        (_ nil)))))

;;; Xref Integration

(defun beads-show--xref-backend ()
  "Return xref backend for beads-show mode."
  'beads-show)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql beads-show)))
  "Return issue ID at point for xref."
  (beads-show--extract-issue-at-point))

(cl-defmethod xref-backend-definitions ((_backend (eql beads-show)) identifier)
  "Return xref definition for IDENTIFIER (issue ID)."
  (when identifier
    (list (xref-make
           (format "Issue %s" identifier)
           (xref-make-buffer-location
            (beads-show--get-or-create-buffer identifier)
            1)))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql beads-show)))
  "Return completion table for issue IDs."
  (beads-completion-issue-table))

;;; Outline Integration

(defun beads-show--outline-level ()
  "Return outline level for current line."
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Main sections (DEPENDS ON, CHILDREN, etc.) are level 1
     ((looking-at "^[A-Z][A-Z ]+$") 1)
     ;; Markdown headings: ## = 2, ### = 3, etc.
     ((looking-at "^\\(#+\\) ")
      (1+ (length (match-string 1))))
     ;; Default
     (t 0))))

;;; Bookmark Integration

(defun beads-show--bookmark-make-record ()
  "Create bookmark record for current beads-show buffer."
  `(,(format "beads:%s" beads-show--issue-id)
    (issue-id . ,beads-show--issue-id)
    (project-dir . ,beads-show--project-dir)
    (handler . beads-show--bookmark-handler)))

(defun beads-show--bookmark-handler (bookmark)
  "Handler to restore BOOKMARK for beads-show buffer."
  (let ((issue-id (bookmark-prop-get bookmark 'issue-id))
        (project-dir (bookmark-prop-get bookmark 'project-dir)))
    (when issue-id
      (let ((default-directory (or project-dir default-directory)))
        (beads-show issue-id)))))

;;; Desktop Integration

(defun beads-show--desktop-buffer-misc-data (_desktop-dirname)
  "Return misc data for desktop save."
  (list beads-show--issue-id beads-show--project-dir))

(defun beads-show--desktop-restore-buffer (_file-name _buffer-name misc-data)
  "Restore beads-show buffer from desktop MISC-DATA."
  (when misc-data
    (let ((issue-id (car misc-data))
          (project-dir (cadr misc-data)))
      (when issue-id
        (let ((default-directory (or project-dir default-directory)))
          (beads-show issue-id)
          (current-buffer))))))

(add-to-list 'desktop-buffer-mode-handlers
             '(beads-show-mode . beads-show--desktop-restore-buffer))

;;; Org-link Integration

(defun beads-show--org-link-follow (issue-id _arg)
  "Follow beads link to ISSUE-ID."
  (beads-show issue-id))

(defun beads-show--org-link-export (issue-id description backend _info)
  "Export beads link for ISSUE-ID with DESCRIPTION for BACKEND."
  (let ((desc (or description issue-id)))
    (pcase backend
      ('html (format "<code>%s</code>" desc))
      ('latex (format "\\texttt{%s}" desc))
      ('ascii desc)
      (_ desc))))

(defun beads-show--org-link-store ()
  "Store org link to current issue."
  (when (derived-mode-p 'beads-show-mode)
    (when beads-show--issue-id
      (let ((title (when beads-show--issue-data
                     (oref beads-show--issue-data title))))
        (org-link-store-props
         :type "beads"
         :link (concat "beads:" beads-show--issue-id)
         :description (or title beads-show--issue-id))))))

;;;###autoload
(defun beads-show-setup-org-integration ()
  "Set up Org mode integration for beads issue links.
This function registers the beads: link type with Org mode, allowing
you to create links like [[beads:bd-123]] in Org documents.

This function should be called after Org mode is loaded, typically in
your init.el:

  (with-eval-after-load \\='org
    (beads-show-setup-org-integration))

Alternatively, if you load beads.el after org, you can call this
function directly in your configuration."
  (interactive)
  (if (not (require 'org nil t))
      (user-error "Org mode is not available")
    (org-link-set-parameters
     "beads"
     :follow #'beads-show--org-link-follow
     :export #'beads-show--org-link-export
     :store #'beads-show--org-link-store)
    (message "Beads Org link integration enabled")))

;; Auto-setup org integration if org is already loaded.
(when (featurep 'org)
  (beads-show-setup-org-integration))

;;; Utility Functions

(defun beads-show--status-icon (status)
  "Return the canonical status icon for STATUS.
Uses the one palette glyph set (`beads-face-status-glyph'):
  ○ = open
  ◐ = in_progress
  ⛔ = blocked
  ✓ = closed"
  (beads-face-status-glyph status))

(defun beads-show--status-face (status)
  "Return the module face for STATUS (a palette alias).
With `beads-faces.el' the returned face inherits the canonical
`beads-face-status-*' face."
  (pcase status
    ("open" 'beads-show-status-open-face)
    ("in_progress" 'beads-show-status-in-progress-face)
    ("blocked" 'beads-show-status-blocked-face)
    ("closed" 'beads-show-status-closed-face)
    (_ 'default)))

(defun beads-show--priority-face (priority)
  "Return the module face for PRIORITY (a palette alias).
With `beads-faces.el' the returned face inherits the canonical
`beads-face-priority-*' face."
  (pcase priority
    (0 'beads-show-priority-critical-face)
    (1 'beads-show-priority-high-face)
    (2 'beads-show-priority-medium-face)
    (_ 'beads-show-priority-low-face)))

(defun beads-show--format-status (status)
  "Return formatted STATUS string with appropriate face."
  (let ((text (upcase (or status "UNKNOWN")))
        (face (beads-show--status-face status)))
    (propertize text 'face face)))

(defun beads-show--format-priority (priority)
  "Return formatted PRIORITY string with appropriate face."
  (when priority
    (let* ((text (format "%d" priority))
           (label (pcase priority
                    (0 "Critical")
                    (1 "High")
                    (2 "Medium")
                    (3 "Low")
                    (4 "Backlog")
                    (_ "Unknown")))
           (face (beads-show--priority-face priority)))
      (propertize (format "%s (%s)" text label) 'face face))))

(defun beads-show--format-date (date-string &optional short)
  "Format DATE-STRING for display.
If SHORT is non-nil, return just the date portion (YYYY-MM-DD).
The full timestamp is available via help-echo."
  (if date-string
      (let* ((cleaned (replace-regexp-in-string "\\.[0-9]+.*$" ""
                                                date-string))
             (without-z (replace-regexp-in-string "Z$" "" cleaned))
             (full-date (replace-regexp-in-string "T" " " without-z))
             (short-date (if (string-match "^\\([0-9]+-[0-9]+-[0-9]+\\)" full-date)
                             (match-string 1 full-date)
                           full-date)))
        (if short
            (propertize short-date
                        'help-echo (concat "Full timestamp: " full-date)
                        'mouse-face 'highlight)
          full-date))
    "N/A"))

(defun beads-show--insert-header (label value &optional value-face)
  "Insert a metadata header line with LABEL and VALUE.
Optional VALUE-FACE can be used for custom face."
  (insert (propertize label 'face 'beads-show-label-face))
  (insert ": ")
  (when value
    (insert (propertize (format "%s" value)
                       'face (or value-face 'beads-show-value-face))))
  (insert "\n"))

(defun beads-show--insert-section-with (title renderer)
  "Insert a section with TITLE and a body produced by RENDERER.
RENDERER is a function that inserts the section body; when it
inserts nothing the section is skipped entirely — no header and no
placeholder — so empty sections never add noise to the show buffer.
Section header is uppercase without underline, matching DEPENDS ON
style."
  (let ((section-start (point)))
    (insert beads-show-section-separator)
    (insert (propertize (upcase title) 'face 'beads-show-header-face))
    (insert "\n\n")
    (let ((body-start (point)))
      (funcall renderer)
      ;; Renderer inserted nothing: drop the just-inserted header so
      ;; the empty section disappears completely.
      (when (= (point) body-start)
        (delete-region section-start (point))))))

(defun beads-show--insert-section (title content)
  "Insert a section with TITLE and CONTENT.
CONTENT is a string or nil.  When CONTENT is nil or blank the
section is skipped entirely — no header and no placeholder.  When
present, content is fontified like markdown and issue references
are made clickable."
  (beads-show--insert-section-with title
    (lambda ()
      (when (and content (not (string-empty-p (string-trim content))))
        (let ((start (point)))
          (insert content)
          (insert "\n")
          ;; Apply markdown-like fontification
          (beads-show--fontify-markdown start (point))
          ;; Make issue references clickable
          (beads-show--buttonize-references start (point)))))))

(defun beads-show--insert-labels (labels)
  "Insert the LABELS section as visually distinct badges.
A nil LABELS (the absent `labels' JSON key) and an empty label list
are rendered identically — the section is skipped entirely."
  (beads-show--insert-section-with "Labels"
    (lambda ()
      (when (and labels (not (seq-empty-p labels)))
        (insert "  ")
        (let ((first t))
          (dolist (label labels)
            (unless first (insert " "))
            (insert (propertize (format "[%s]" label)
                                'face 'beads-show-label-tag-face))
            (setq first nil)))
        (insert "\n")))))

(defun beads-show--insert-metadata-section (metadata)
  "Insert the METADATA map section for the METADATA alist.
Keys are rendered sorted; string values verbatim, other JSON scalar
values via their printed representation.  Nil METADATA (the absent
`metadata' key) skips the section entirely."
  (beads-show--insert-section-with "Metadata"
    (lambda ()
      (when metadata
        (let ((start (point)))
          (dolist (pair (sort (copy-sequence metadata)
                              (lambda (a b)
                                (string< (beads-show--key-string (car a))
                                         (beads-show--key-string (car b))))))
            (insert "  ")
            (insert (propertize (beads-show--key-string (car pair))
                                'face 'beads-show-label-face))
            (insert ": ")
            (insert (beads-show--format-metadata-value (cdr pair)))
            (insert "\n"))
          (beads-show--buttonize-references start (point)))))))

(defun beads-show--format-metadata-value (value)
  "Format a METADATA map VALUE for display.
Strings are shown verbatim; numbers and other scalars via their
printed representation; a nil value (JSON false/null after
coercion) shows as \"false\"; nested objects show as printed Elisp.
Issue-id-looking values become clickable via the caller's
buttonizing pass."
  (cond
   ((stringp value) value)
   ((numberp value) (format "%s" value))
   ((null value) "false")
   (t (format "%s" value))))

(defun beads-show--key-string (key)
  "Return KEY as a display/lookup string.
JSON object keys arrive interned as symbols (e.g. \"gc.outcome\" →
the symbol named \"gc.outcome\"); `symbol-name' keeps dots intact
while `format' would escape them (\"gc\\.outcome\")."
  (if (symbolp key) (symbol-name key) (format "%s" key)))

(defun beads-show--metadata-value (metadata key)
  "Return the METADATA alist value whose key prints as the string KEY.
JSON object keys are interned as symbols (e.g. \"gc.outcome\" → the
symbol named \"gc.outcome\"), so comparison goes through the key's
printed representation."
  (when metadata
    (cdr (cl-assoc key metadata
                   :test (lambda (a b)
                           (equal (beads-show--key-string a)
                                  (beads-show--key-string b)))))))

(defun beads-show--duration-label (minutes)
  "Format MINUTES as a short human duration (\"4 mins\", \"2.5 hours\")."
  (cond
   ((< minutes 60) (format "%d min%s" minutes (if (= minutes 1) "" "s")))
   ((< minutes 1440) (format "%.1f hours" (/ minutes 60.0)))
   (t (format "%.1f days" (/ minutes 1440.0)))))

(defun beads-show--relative-time-label (iso &optional future-p)
  "Return a relative-time label for ISO timestamp string ISO.
FUTURE-P non-nil renders time until (\"in 4 mins\"); otherwise time
since (\"5 mins ago\", \"just now\").  Returns nil when ISO is nil
or unparseable."
  (let ((secs (when iso
                (condition-case nil
                    (round (- (float-time (date-to-time iso))
                              (float-time (current-time))))
                  (error nil)))))
    (when secs
      (let* ((abs (abs secs))
             (minutes (round (/ abs 60.0))))
        (cond
         ((< abs 60) (if (and future-p (>= secs 0)) "imminent" "just now"))
         ((and future-p (>= secs 0))
          (format "in %s" (beads-show--duration-label minutes)))
         (future-p
          (format "expired %s ago" (beads-show--duration-label minutes)))
         (t (format "%s ago" (beads-show--duration-label minutes))))))))

(defun beads-show--insert-lease-section (lease-expires-at heartbeat-at
                                         lease-granted-node)
  "Insert the LEASE section.
LEASE-EXPIRES-AT, HEARTBEAT-AT and LEASE-GRANTED-NODE come from the
ISSUE's lease fields; when none is set (the common case for plain
issues) the section is skipped entirely."
  (beads-show--insert-section-with "Lease"
    (lambda ()
      (when (or lease-expires-at heartbeat-at lease-granted-node)
        (when lease-expires-at
          (insert "  Expires: ")
          (insert (beads-show--format-date lease-expires-at))
          (let* ((rel (beads-show--relative-time-label lease-expires-at t))
                 (expired (and rel (string-prefix-p "expired" rel))))
            (when rel
              (insert (propertize (format " (%s)" rel)
                                  'face (if expired 'warning 'shadow)))))
          (insert "\n"))
        (when heartbeat-at
          (insert "  Heartbeat: ")
          (insert (beads-show--format-date heartbeat-at))
          (let ((rel (beads-show--relative-time-label heartbeat-at)))
            (when rel
              (insert (propertize (format " (%s)" rel) 'face 'shadow))))
          (insert "\n"))
        (when lease-granted-node
          (insert "  Granted by: ")
          (insert lease-granted-node)
          (insert "\n"))))))

(defun beads-show--agent-session-state (active issue-outcome)
  "Return the display state symbol for an agent session.
ACTIVE is the result of `beads-agent--session-active-p'.
ISSUE-OUTCOME is the value from `beads-agent--get-issue-outcome' for
the issue; it may be a bare symbol (`finished'/`failed') or a
`(TYPE-NAME . OUTCOME-SYM)' cons cell.

Returns one of:
  - nil          for active sessions (mapped to `running' by the
                 display helper),
  - `finished'   when the issue carries a `finished' outcome,
  - `failed'     when the issue carries a `failed' outcome,
  - `stopped'    for inactive sessions with no recorded outcome.

Known limitation: today an issue carries a single issue-level
outcome, so if a previous session finished and a second session
is now stopped, both lines render with the `finished' state
instead of the second one as `stopped'.  Resolving per-session
state requires the agent backend to store outcomes per-session;
deferred until that change lands.

Note: this PR does NOT regress previous behaviour.  Before the
outcome-mark feature, the column showed no outcome glyphs at all
— stopped sessions were shown without an outcome anyway — so the
ambiguity is at worst neutral relative to the pre-PR baseline."
  (let ((outcome-sym (cond
                      ((symbolp issue-outcome) issue-outcome)
                      ((consp issue-outcome) (cdr issue-outcome)))))
    (cond
     (active nil)
     ((eq outcome-sym 'finished) 'finished)
     ((eq outcome-sym 'failed) 'failed)
     (t 'stopped))))

(defun beads-show--insert-agent-session-line (session issue-outcome)
  "Insert one Agent Sessions row for SESSION.
ISSUE-OUTCOME is the issue-level outcome value (see
`beads-show--agent-session-state')."
  (let* ((backend (or (beads-agent-session-backend-name session)
                      "unknown"))
         (started (beads-agent-session-started-at session))
         (active (beads-agent--session-active-p session))
         (state (beads-show--agent-session-state active issue-outcome))
         (icon (beads-agent-display-format-session session state t))
         (status-str (if active
                         (propertize "active" 'face 'success)
                       (propertize "stopped" 'face 'shadow))))
    (let ((start (point)))
      (insert (format "  %s %s: %s [%s]"
                      icon
                      (propertize backend 'face 'font-lock-constant-face)
                      (beads-show--format-date started)
                      status-str))
      ;; A text-property button (not an overlay button) so
      ;; `get-text-property' sees `beads-session' when RET dispatches.
      (make-text-button start (point)
                        'beads-session session
                        'action (lambda (&rest _)
                                  (beads-show-attach-session-at-point))
                        'follow-link t
                        'help-echo "RET attach · j jump to the session")
      (insert "\n"))))

(defun beads-show-attach-session-at-point ()
  "Attach to or jump to the agent session on the current line.
Uses `beads-terminal-attach' when the terminal subsystem provides it;
otherwise pops to the session's live buffer (the closest attach
available without the terminal work item)."
  (interactive)
  (let ((session (get-text-property (point) 'beads-session)))
    (unless session
      (user-error "No agent session at point"))
    (cond
     ((fboundp 'beads-terminal-attach)
      (beads-terminal-attach session))
     ((and (fboundp 'beads-agent--get-backend)
           (fboundp 'beads-agent-backend-get-buffer))
      (let* ((backend (beads-agent--get-backend (oref session backend-name)))
             (buffer (and backend
                          (beads-agent-backend-get-buffer backend session))))
        (if (buffer-live-p buffer)
            (pop-to-buffer buffer)
          (user-error "Session %s has no live buffer" (oref session id)))))
     (t (user-error "Agent attach is not available")))))

(defun beads-show--insert-agent-section (issue-id)
  "Insert agent sessions section for ISSUE-ID if sessions exist."
  (when (and (fboundp 'beads-agent--get-sessions-for-issue)
             (fboundp 'beads-agent--session-active-p))
    (let ((sessions (beads-agent--get-sessions-for-issue issue-id)))
      (when sessions
        (let ((issue-outcome (when (fboundp 'beads-agent--get-issue-outcome)
                               (beads-agent--get-issue-outcome issue-id))))
          (insert beads-show-section-separator)
          (insert (propertize "Agent Sessions" 'face 'beads-show-header-face))
          (insert "\n")
          (insert (propertize (make-string 14 ?─) 'face 'beads-show-header-face))
          (insert "\n\n")
          (dolist (session sessions)
            (beads-show--insert-agent-session-line session issue-outcome))
          (insert "\n"))))))

(defun beads-show--get-sub-issues (epic-id)
  "Fetch sub-issues for EPIC-ID.
Returns a list of beads-tree-node objects with depth=1, or nil."
  (condition-case nil
      (let ((items (beads-execute 'beads-command-dep-tree
                    :issue-id epic-id
                    :reverse t
                    :max-depth 1)))
        ;; Filter to only include direct children (depth = 1)
        (seq-filter (lambda (item)
                      (= (oref item depth) 1))
                    items))
    (error nil)))

(defun beads-show--format-sub-issue-status (status)
  "Return formatted STATUS string with face, like completion annotations."
  (propertize (upcase status)
              'face (pcase status
                      ("open" 'success)
                      ("in_progress" 'warning)
                      ("blocked" 'error)
                      ("closed" 'shadow)
                      (_ 'default))))

(defun beads-show--truncate-title (title max-len)
  "Truncate TITLE to MAX-LEN characters with ellipsis if needed."
  (if (and title (> (length title) max-len))
      (concat (substring title 0 (- max-len 3)) "...")
    (or title "Untitled")))

(defun beads-show--format-progress-bar (completed total &optional width)
  "Format a visual progress bar for COMPLETED out of TOTAL items.
WIDTH defaults to 20 characters.  Returns a string like [████░░░░░░] 5/10."
  (let* ((w (or width 20))
         (pct (if (zerop total) 0 (/ (* 100.0 completed) total)))
         (filled (round (* w (/ pct 100.0))))
         (empty (- w filled))
         (bar (concat (make-string filled ?█) (make-string empty ?░))))
    (concat
     (propertize "[" 'face 'shadow)
     (propertize bar 'face (if (= completed total) 'success 'warning))
     (propertize "]" 'face 'shadow)
     " "
     (propertize (format "%d/%d" completed total)
                 'face 'beads-show-sub-issue-progress-face))))

(defun beads-show--insert-sub-issues-section (epic-id)
  "Insert sub-issues section for EPIC-ID if it has children.
Shows direct child issues in CLI-style format with progress bar:
  ↳ ○ ID: Title ● P#"
  (when-let* ((sub-issues (beads-show--get-sub-issues epic-id)))
    (let* ((total (length sub-issues))
           (closed (seq-count (lambda (item)
                                (equal (oref item status) "closed"))
                              sub-issues))
           ;; Group by status for organized display
           (by-status (seq-group-by (lambda (item)
                                      (oref item status))
                                    sub-issues))
           (status-order '("in_progress" "open" "blocked" "closed")))
      (insert beads-show-section-separator)
      (insert (propertize "CHILDREN" 'face 'beads-show-header-face))
      (insert "  ")
      ;; Visual progress bar
      (insert (beads-show--format-progress-bar closed total 15))
      (insert "\n\n")
      ;; Display sub-issues grouped by status - CLI style
      (dolist (status status-order)
        (when-let* ((issues (alist-get status by-status nil nil #'equal)))
          (dolist (issue issues)
            (let* ((id (oref issue id))
                   (title (oref issue title))
                   (issue-status (oref issue status))
                   (priority (or (oref issue priority) 2))
                   (issue-type (or (oref issue issue-type) "task"))
                   (icon (beads-show--status-icon issue-status))
                   (icon-face (pcase issue-status
                                ("open" 'beads-show-status-open-face)
                                ("in_progress" 'beads-show-status-in-progress-face)
                                ("blocked" 'beads-show-status-blocked-face)
                                ("closed" 'beads-show-status-closed-face)
                                (_ 'default))))
              ;; CLI-style format: ↳ ○ ID: Title ● P#
              (insert "  ")
              (insert (propertize "↳" 'face 'beads-show-dependency-arrow-face))
              (insert " ")
              (insert (propertize icon 'face icon-face))
              (insert " ")
              ;; Insert ID as button
              (let ((id-start (point)))
                (insert id)
                (make-button id-start (point)
                             'issue-id id
                             'action #'beads-show--button-action
                             'follow-link t
                             'help-echo (format "Show %s" id)
                             'face 'link))
              (insert ": ")
              ;; Type badge for non-task types
              (unless (string= issue-type "task")
                (insert (propertize (format "(%s) " (upcase issue-type))
                                    'face 'beads-show-label-tag-face)))
              ;; Title (truncated)
              (insert (beads-show--truncate-title title 45))
              ;; Priority badge
              (insert " ")
              (let ((priority-face (pcase priority
                                     (0 'beads-show-priority-critical-face)
                                     (1 'beads-show-priority-high-face)
                                     (2 'beads-show-priority-medium-face)
                                     (_ 'beads-show-priority-low-face))))
                (insert (propertize (format "● P%d" priority)
                                    'face priority-face)))
              (insert "\n"))))))))

(defun beads-show--fontify-markdown (start end)
  "Apply basic markdown fontification between START and END."
  (save-excursion
    (goto-char start)
    ;; Headings (## Header)
    (while (re-search-forward "^\\(#+\\)\\s-+\\(.+\\)$" end t)
      (let ((_level (length (match-string 1)))
            (heading-start (match-beginning 2))
            (heading-end (match-end 2)))
        (put-text-property heading-start heading-end
                          'face 'beads-show-heading-face)))

    ;; Inline code (`code`)
    (goto-char start)
    (while (re-search-forward "`\\([^`\n]+\\)`" end t)
      (put-text-property (match-beginning 1) (match-end 1)
                        'face 'beads-show-code-face))

    ;; Bold (**text** or __text__)
    (goto-char start)
    (while (re-search-forward "\\(?:\\*\\*\\|__\\)\\([^*_\n]+\\)\\(?:\\*\\*\\|__\\)"
                             end t)
      (put-text-property (match-beginning 1) (match-end 1)
                        'face 'bold))

    ;; Italic (*text* or _text_)
    (goto-char start)
    (while (re-search-forward "\\(?:[^*]\\|^\\)\\(\\*\\([^*\n]+\\)\\*\\)" end t)
      (put-text-property (match-beginning 2) (match-end 2)
                        'face 'italic))

    ;; Lists (- item or * item)
    (goto-char start)
    (while (re-search-forward "^\\s-*\\([-*+]\\)\\s-+" end t)
      (put-text-property (match-beginning 1) (match-end 1)
                        'face 'font-lock-builtin-face))))

(defvar-local beads-show--derived-prefixes nil
  "Issue id prefixes derived from the shown bead, or nil.
Used when `beads-issue-id-prefixes' is nil: the shown bead's prefix
and those of its dependency ids, so ordinary hyphenated words
\(\"bright-lights\", \"build-basic\") are not taken for bead ids.")

(defun beads-show--id-prefix (id)
  "Return the prefix of issue ID (everything before its last hyphen)."
  (when (and (stringp id) (string-match "\\`\\(.+\\)-[^-]+\\'" id))
    (match-string 1 id)))

(defun beads-show--issue-prefixes (issue)
  "Return the id prefixes of ISSUE and of the ids it references."
  (let (ids)
    (push (oref issue id) ids)
    (dolist (obj (append (oref issue dependencies) (oref issue dependents)))
      (dolist (slot '(id issue-id depends-on-id))
        (when (and (eieio-object-p obj)
                   (slot-exists-p obj slot) (slot-boundp obj slot))
          (push (eieio-oref obj slot) ids))))
    (delete-dups (delq nil (mapcar #'beads-show--id-prefix ids)))))

(defun beads-show--prefixes ()
  "Return the id prefixes this show buffer recognises (nil means any)."
  (or beads-issue-id-prefixes beads-show--derived-prefixes))

(defun beads-show--buttonize-references (start end)
  "Make issue references clickable between START and END.
Ids are found with `beads-issue-id-search-forward' (PREFIX-HASH[.CHILD],
base-36 hash: bs-lc1lb, bd-a1b2.1, beads.el-7bea), honouring the
buffer's `beads-issue-id-prefixes'."
  (save-excursion
    (goto-char start)
    (while (beads-issue-id-search-forward end nil (beads-show--prefixes))
      (let ((issue-id (match-string 1)))
        (make-button (match-beginning 1) (match-end 1)
                    'issue-id issue-id
                    'action #'beads-show--button-action
                    'follow-link t
                    'help-echo (format "Jump to %s" issue-id)
                    'face 'link)))))

(defun beads-show--button-action (button)
  "Action for clicking on an issue reference BUTTON."
  (let ((issue-id (button-get button 'issue-id)))
    (beads-show issue-id)))

(defun beads-show--extract-issue-at-point ()
  "Extract issue reference at point.
Returns the issue ID or nil if none found: a button's `issue-id'
first, else an id on the current line overlapping point
\(`beads-issue-id-at-point')."
  (beads-issue-id-at-point (beads-show--prefixes)))

;;; Outline Navigation

(defun beads-show--section-level ()
  "Return the outline level of the section at point.
Returns:
  0 - Title section (first two lines: id: title + status line)
  1 - Major section (UPPERCASE header like DEPENDS ON, DESCRIPTION)
  2+ - Markdown heading (## = 2, ### = 3, etc.)
  nil - Not at a heading"
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Check if we're on line 1 or 2 (title header)
     ;; Line 1: id: title, Line 2: ○ Status  Priority  Type
     ((and (< (line-number-at-pos) 3)
           (or
            ;; Line 1: id: title (starts with word chars followed by colon)
            (looking-at "^[a-zA-Z0-9_.-]+: ")
            ;; Line 2: starts with status icon (○, ◐, ⛔, ✓)
            (looking-at "^[○◐⛔✓] ")))
      0)
     ;; Check if we're on a major section heading (UPPERCASE letters/spaces)
     ;; Examples: DEPENDS ON, DESCRIPTION, CHILDREN, BLOCKS
     ((looking-at "^[A-Z][A-Z ]+$")
      1)
     ;; Check if we're on a markdown heading (##+ )
     ((looking-at "^\\(#+\\)\\s-+")
      (length (match-string 1)))
     ;; Not at a heading
     (t nil))))

(defun beads-show-outline-next ()
  "Move to next heading at any level."
  (interactive)
  (let ((start-pos (point))
        (start-level (beads-show--section-level))
        (found nil))
    ;; Skip current heading entirely
    ;; For title section (level 0), skip past title, status, and blank line
    (if (and start-level (= start-level 0))
        (progn
          ;; Skip to line 4 (past title, status, blank line)
          (goto-char (point-min))
          (forward-line 3))
      ;; For other headings, just skip current line
      (forward-line 1))
    ;; Search for next heading
    (while (and (not found) (not (eobp)))
      (let ((level (beads-show--section-level)))
        (when (and level (> level 0))
          (setq found t)))
      (unless found
        (forward-line 1)))
    (if found
        (recenter-top-bottom 0)
      (goto-char start-pos)
      (message "No next heading"))))

(defun beads-show-outline-previous ()
  "Move to previous heading at any level."
  (interactive)
  (let ((start-pos (point))
        (found nil))
    ;; Move back at least one line to start search
    (beginning-of-line)
    (forward-line -1)
    ;; Search for previous heading
    (while (and (not found) (not (bobp)))
      (let ((level (beads-show--section-level)))
        (when level
          (setq found t)))
      (unless found
        (forward-line -1)))
    ;; If we found the title section (level 0), go to line 1
    (when (and found (= (beads-show--section-level) 0))
      (goto-char (point-min)))
    (if found
        (recenter-top-bottom 0)
      (goto-char start-pos)
      (message "No previous heading"))))

(defun beads-show-outline-next-same-level ()
  "Move to next heading at the same level."
  (interactive)
  (let ((current-level (beads-show--section-level))
        (start-pos (point))
        (found nil))
    (unless current-level
      (user-error "Not at a heading"))
    ;; Skip current heading entirely (including underline if present)
    (forward-line 1)
    (when (looking-at "^[═─]+$")
      (forward-line 1))
    ;; Search for next same-level heading
    (while (and (not found) (not (eobp)))
      (let ((level (beads-show--section-level)))
        (cond
         ((and (eq level current-level) (not (looking-at "^[═─]+$")))
          (setq found t))
         ((and level (< level current-level) (not (looking-at "^[═─]+$")))
          ;; Hit a higher-level heading, stop searching
          (setq found 'stop))
         (t
          (forward-line 1)))))
    (if (eq found t)
        (recenter-top-bottom 0)
      (goto-char start-pos)
      (message "No next heading at same level"))))

(defun beads-show-outline-previous-same-level ()
  "Move to previous heading at the same level."
  (interactive)
  (let ((current-level (beads-show--section-level))
        (start-pos (point))
        (found nil))
    (unless current-level
      (user-error "Not at a heading"))
    ;; Move back at least one line
    (beginning-of-line)
    (forward-line -1)
    ;; If on underline, skip past it
    (when (looking-at "^[═─]+$")
      (forward-line -1))
    ;; Search backwards
    (while (and (not found) (not (bobp)))
      (let ((level (beads-show--section-level)))
        (cond
         ((and (eq level current-level) (not (looking-at "^[═─]+$")))
          (setq found t))
         ((and level (< level current-level) (not (looking-at "^[═─]+$")))
          ;; Hit a higher-level heading, stop searching
          (setq found 'stop))
         (t
          (forward-line -1)))))
    (if (eq found t)
        (recenter-top-bottom 0)
      (goto-char start-pos)
      (message "No previous heading at same level"))))

(defun beads-show-outline-up ()
  "Move to parent heading (next higher level)."
  (interactive)
  (let ((current-level (beads-show--section-level))
        (start-pos (point))
        (found nil))
    (unless current-level
      (user-error "Not at a heading"))
    (when (zerop current-level)
      (user-error "Already at top level"))
    ;; Move back at least one line
    (beginning-of-line)
    (forward-line -1)
    ;; If on underline, skip past it
    (when (looking-at "^[═─]+$")
      (forward-line -1))
    ;; Search backwards for parent
    (while (and (not found) (not (bobp)))
      (let ((level (beads-show--section-level)))
        (when (and level (< level current-level) (not (looking-at "^[═─]+$")))
          (setq found t)))
      (unless found
        (forward-line -1)))
    (if found
        (recenter-top-bottom 0)
      (goto-char start-pos)
      (message "No parent heading"))))

;;; Buffer Rendering

(defun beads-show--format-title-line (id title status priority issue-type
                                      &optional owner)
  "Format the two-line issue header.
ID is the issue ID, TITLE is the issue title, STATUS is the status string,
PRIORITY is the priority level (0-4), ISSUE-TYPE is the type (task, etc),
and OWNER is the issue creator (`created-by'; bd 1.3.x labels this
field `Created by:', reserving `owner' for the separate CV-attribution
field that the text view never renders).

Returns a two-line string:
  Line 1: id: title
  Line 2: ○ Open · P1 · Epic · <creator>"
  (let* ((icon (beads-show--status-icon status))
         (icon-face (pcase status
                      ("open" 'beads-show-status-open-face)
                      ("in_progress" 'beads-show-status-in-progress-face)
                      ("blocked" 'beads-show-status-blocked-face)
                      ("closed" 'beads-show-status-closed-face)
                      (_ 'default)))
         (status-display (pcase status
                           ("open" "Open")
                           ("in_progress" "In Progress")
                           ("blocked" "Blocked")
                           ("closed" "Closed")
                           (_ (or status "Unknown"))))
         (priority-str (when priority (format "P%d" priority)))
         (type-str (when issue-type
                     (capitalize issue-type)))
         ;; Build metadata parts for second line
         (meta-parts (delq nil
                           (list
                            (propertize (concat icon " " status-display)
                                        'face icon-face)
                            (when priority-str
                              (propertize priority-str 'face icon-face))
                            (when type-str
                              (propertize type-str
                                          'face 'beads-show-label-tag-face))
                            (when owner
                              (propertize owner 'face 'shadow))))))
    (concat
     ;; Line 1: id: title
     (propertize id 'face 'font-lock-constant-face)
     ": "
     (propertize (or title "Untitled") 'face '(:inherit bold :height 1.3))
     "\n"
     ;; Line 2: metadata
     (string-join meta-parts "  "))))

(defun beads-show--insert-dependency-line (dep-id title status priority arrow)
  "Insert a dependency/dependent line with ARROW prefix.
DEP-ID is the issue ID, TITLE is the issue title, STATUS and PRIORITY
are used for display.  ARROW is either \"→\" for dependencies or \"↳\" for
children.

If DEP-ID is nil or empty, the line is not inserted."
  ;; Validate inputs - skip if no valid dep-id
  (when (and dep-id (not (string-empty-p dep-id)))
    (insert "  ")
    (insert (propertize arrow 'face 'beads-show-dependency-arrow-face))
    (insert " ")
    ;; Status icon
    (let ((icon (beads-show--status-icon (or status "unknown")))
          (icon-face (pcase status
                       ("open" 'beads-show-status-open-face)
                       ("in_progress" 'beads-show-status-in-progress-face)
                       ("blocked" 'beads-show-status-blocked-face)
                       ("closed" 'beads-show-status-closed-face)
                       (_ 'default))))
      (insert (propertize icon 'face icon-face)))
    (insert " ")
    ;; Issue ID as button
    (let ((id-start (point)))
      (insert dep-id)
      (make-button id-start (point)
                   'issue-id dep-id
                   'action #'beads-show--button-action
                   'follow-link t
                   'help-echo (format "Show %s" dep-id)
                   'face 'link))
    ;; Title
    (when (and title (not (string-empty-p title)))
      (insert ": ")
      (insert (if beads-show-dependency-title-max-length
                  (beads-show--truncate-title
                   title beads-show-dependency-title-max-length)
                title)))
    ;; Priority badge with appropriate face
    (when priority
      (insert " ")
      (let ((priority-face (pcase priority
                             (0 'beads-show-priority-critical-face)
                             (1 'beads-show-priority-high-face)
                             (2 'beads-show-priority-medium-face)
                             (_ 'beads-show-priority-low-face))))
        (insert (propertize (format "● P%d" priority) 'face priority-face))))
    (insert "\n")))

(defun beads-show--insert-blocker-line (dep-id title status priority issue-type)
  "Insert a line for an issue blocked by the current issue.
DEP-ID is the issue ID, TITLE is the issue title, STATUS, PRIORITY,
and ISSUE-TYPE are used for display.  Uses ← arrow to indicate reverse
relationship (this issue blocks that one).

Format matches CLI: ← ○ ID: (TYPE) Title ● P#"
  (when (and dep-id (not (string-empty-p dep-id)))
    (insert "  ")
    (insert (propertize "←" 'face 'beads-show-dependency-arrow-face))
    (insert " ")
    ;; Status icon
    (let ((icon (beads-show--status-icon (or status "unknown")))
          (icon-face (pcase status
                       ("open" 'beads-show-status-open-face)
                       ("in_progress" 'beads-show-status-in-progress-face)
                       ("blocked" 'beads-show-status-blocked-face)
                       ("closed" 'beads-show-status-closed-face)
                       (_ 'default))))
      (insert (propertize icon 'face icon-face)))
    (insert " ")
    ;; Issue ID as button
    (let ((id-start (point)))
      (insert dep-id)
      (make-button id-start (point)
                   'issue-id dep-id
                   'action #'beads-show--button-action
                   'follow-link t
                   'help-echo (format "Show %s" dep-id)
                   'face 'link))
    (insert ": ")
    ;; Type badge if available
    (when issue-type
      (insert (propertize (format "(%s) " (upcase issue-type))
                          'face 'beads-show-label-tag-face)))
    ;; Title
    (when (and title (not (string-empty-p title)))
      (insert (if beads-show-dependency-title-max-length
                  (beads-show--truncate-title
                   title beads-show-dependency-title-max-length)
                title)))
    ;; Priority badge
    (when priority
      (insert " ")
      (let ((priority-face (pcase priority
                             (0 'beads-show-priority-critical-face)
                             (1 'beads-show-priority-high-face)
                             (2 'beads-show-priority-medium-face)
                             (_ 'beads-show-priority-low-face))))
        (insert (propertize (format "● P%d" priority) 'face priority-face))))
    (insert "\n")))

(defun beads-show--insert-dependencies-section (dependencies)
  "Insert the DEPENDS ON section for blocking DEPENDENCIES.
Uses dependency info from bd show --json output directly,
avoiding N+1 queries.  The dependency objects from bd show include
full issue details (title, status, priority).  The section is
skipped when there are no blocking dependencies."
  (beads-show--insert-section-with "Depends On"
    (lambda ()
      ;; Filter for blocking dependencies (blocks and parent-child types)
      (dolist (dep (seq-filter
                    (lambda (dep)
                      (let ((type (oref dep type)))
                        (or (string= type "blocks")
                            (string= type "parent-child"))))
                    dependencies))
        ;; Use dependency info directly from bd show --json
        ;; which includes full issue details via IssueWithDependencyMetadata
        (let ((dep-id (oref dep depends-on-id))
              (title (oref dep title))
              (status (oref dep status))
              (priority (oref dep priority)))
          (beads-show--insert-dependency-line
           dep-id title (or status "unknown") priority "→"))))))

(defun beads-show--insert-blocks-section (dependents)
  "Insert BLOCKS section showing issues blocked by this one.
DEPENDENTS is a list of beads-dependency objects for issues that
depend on the current issue (i.e., issues this one blocks).  The
section is skipped when there are no blockers."
  (beads-show--insert-section-with "Blocks"
    (lambda ()
      ;; Filter for blocking relationships (blocks and parent-child types)
      ;; These are issues that DEPEND ON the current issue
      (dolist (dep (seq-filter
                    (lambda (dep)
                      (let ((type (oref dep type)))
                        (or (string= type "blocks")
                            (string= type "parent-child"))))
                    dependents))
        ;; For dependents, the dependent issue's ID was mapped to depends-on-id
        ;; by beads-dependency-from-json (it uses 'id' from JSON for this)
        (let ((dep-id (oref dep depends-on-id))
              (title (oref dep title))
              (status (oref dep status))
              (priority (oref dep priority))
              (issue-type (oref dep issue-type)))
          (beads-show--insert-blocker-line
           dep-id title status priority issue-type))))))

(defun beads-show--insert-tracks-section (dependencies)
  "Insert the TRACKS section for tracking DEPENDENCIES.
DEPENDENCIES is the issue's dependency list; deps whose type is
\"tracks\" are links this issue tracks forward (rendered with the →
arrow).  Empty means the whole section is skipped."
  (beads-show--insert-section-with "Tracks"
    (lambda ()
      (dolist (dep (seq-filter
                    (lambda (dep) (equal (oref dep type) "tracks"))
                    dependencies))
        (beads-show--insert-dependency-line
         (oref dep depends-on-id)
         (oref dep title)
         (or (oref dep status) "unknown")
         (oref dep priority)
         "→")))))

(defun beads-show--insert-tracked-by-section (dependents)
  "Insert the TRACKED BY section for reverse tracking links.
DEPENDENTS is the issue's dependents list; dependents whose edge
type is \"tracks\" are beads that track this one (rendered with the
← arrow).  Empty means the whole section is skipped."
  (beads-show--insert-section-with "Tracked By"
    (lambda ()
      (dolist (dep (seq-filter
                    (lambda (dep) (equal (oref dep type) "tracks"))
                    dependents))
        (beads-show--insert-blocker-line
         (oref dep depends-on-id)
         (oref dep title)
         (oref dep status)
         (oref dep priority)
         (oref dep issue-type))))))

(defun beads-show--insert-comment (comment)
  "Insert one COMMENT thread entry (author, date, indented body)."
  (let ((author (oref comment author))
        (date (oref comment created-at))
        (text (or (oref comment text) "")))
    (insert "  ")
    (insert (propertize (or author "unknown")
                        'face 'font-lock-constant-face))
    (insert (propertize (format "  %s" (beads-show--format-date date))
                        'face 'shadow))
    (insert "\n")
    (dolist (line (split-string text "\n"))
      (insert "    ")
      (let ((start (point)))
        (insert line)
        (insert "\n")
        (beads-show--fontify-markdown start (point))
        (beads-show--buttonize-references start (point))))
    (insert "\n")))

(defun beads-show--insert-comments-section (comments &optional count omitted)
  "Insert the COMMENTS section for the issue's comment threads.
COMMENTS is a list of `beads-comment' objects; COUNT is the issue's
comment_count; OMITTED is the comments-omitted flag (comment
bodies were not fetched).  When comments are omitted but COUNT is
positive, a dim note is shown instead of silently hiding the
thread; with no comments at all the section is skipped entirely."
  (beads-show--insert-section-with "Comments"
    (lambda ()
      (cond
       ((and comments (not (seq-empty-p comments)))
        (dolist (comment comments)
          (beads-show--insert-comment comment)))
       (omitted
        (insert "  ")
        (insert (propertize (format "(%s comments omitted)"
                                    (or count "?"))
                            'face 'beads-show-none-face))
        (insert "\n"))))))

;;; Detail Layout (identity block, breadcrumb, action bar)

(defvar-local beads-show--origin nil
  "Origin of the current detail buffer as a (LABEL . BUFFER) cons.
Recorded by `beads-show' when it is called from another beads view,
i.e. a list, dashboard, status, or another detail buffer.  Drives
the breadcrumb and `beads-show-goto-origin'.")

(defun beads-show--origin-label (buffer)
  "Return a short label for the originating BUFFER, or nil.
Returns nil when BUFFER is not one of the beads views, so callers
can skip the breadcrumb for an arbitrary caller."
  (with-current-buffer buffer
    (cond
     ((derived-mode-p 'beads-list-mode) "list")
     ((derived-mode-p 'beads-dashboard-mode) "dashboard")
     ((derived-mode-p 'beads-show-mode)
      (if beads-show--issue-id
          (format "detail %s" beads-show--issue-id)
        "detail"))
     (t nil))))

(defun beads-show--format-db-label ()
  "Return a `STORE · DATABASE' label for the current buffer, or nil.
Returns nil for a remote store (opening and rendering a remote detail
view performs no host I/O), and when the project is unknown.  The
local database probe is best-effort and never signals."
  (when (and beads-show--proj-name
             (not (file-remote-p (or beads-show--project-dir ""))))
    (let ((db (ignore-errors (beads--get-database-path))))
      (if db
          (format "%s · %s" beads-show--proj-name db)
        beads-show--proj-name))))

(defun beads-show--insert-store-line ()
  "Insert the `Store' identity line when a store label is available."
  (when-let* ((label (beads-show--format-db-label)))
    (insert "  ")
    (insert (propertize "Store" 'face 'beads-show-label-face))
    (insert (propertize "  " 'face 'shadow))
    (insert (propertize label 'face 'beads-show-value-face))
    (insert "\n")))

(defun beads-show--insert-breadcrumb ()
  "Insert the breadcrumb line back to the originating view, if any."
  (when (and beads-show--origin (buffer-live-p (cdr beads-show--origin)))
    (let ((start (point))
          (label (car beads-show--origin)))
      (insert "  ")
      (insert (propertize "↩ " 'face 'shadow))
      (insert (propertize (format "Back to %s" label) 'face 'link))
      (make-button start (point)
                   'action (lambda (&rest _) (beads-show-goto-origin))
                   'follow-link t
                   'help-echo "Return to the originating view")
      (insert "\n"))))

(defun beads-show-goto-origin ()
  "Pop back to the view that opened this detail buffer.
Signals `user-error' when no live origin was recorded."
  (interactive)
  (if (and beads-show--origin (buffer-live-p (cdr beads-show--origin)))
      (pop-to-buffer (cdr beads-show--origin))
    (user-error "No originating view recorded")))

(defconst beads-show--action-bar-builtins
  '((?d "close" beads-actions-close)
    (?C "claim" beads-actions-claim)
    (?s "status" beads-actions-set-status)
    (?# "priority" beads-actions-set-priority)
    (?e "edit" beads-show-edit-field)
    (?a "agent" beads-agent-prefix-map)
    (?S "sling" beads-sling-for-issue)
    (?c "comment" beads-show-compose-comment)
    (?w "copy id" beads-show-copy-id)
    (?? "dispatch" beads-dispatch))
  "Built-in (KEY LABEL COMMAND) entries for the detail action bar.
Entries whose command is not available (`beads-sling-for-issue' ships
with the standalone sling work item) are dropped at render time.")

(defun beads-show--action-bar-entries ()
  "Return the (KEY . LABEL) entries for the detail action bar.
Starts from `beads-show--action-bar-builtins' (dropping commands that
are not yet defined) and appends `beads-actions-provider-actions' for
the `:show' context, labelling provider entries by their command
name."
  (append
   (cl-loop for (key label cmd) in beads-show--action-bar-builtins
            ;; Include `fboundp' so generic commands such as
            ;; `beads-sling-dispatch' (a `cl-defgeneric', not a plain
            ;; command) are advertised once the sling work item ships.
            when (or (commandp cmd) (keymapp cmd) (fboundp cmd))
            collect (cons (key-description (string key)) label))
   (mapcar (lambda (entry)
             (cons (car entry)
                   (format "%s" (cdr entry))))
           (beads-actions-provider-actions :show))))

(defun beads-show--insert-action-bar ()
  "Insert the detail action bar at the bottom of the buffer."
  (insert "\n")
  (insert (propertize (make-string 60 ?─) 'face 'shadow))
  (insert "\n")
  (let ((first t))
    (dolist (entry (beads-show--action-bar-entries))
      (unless first
        (insert (propertize " · " 'face 'shadow)))
      (insert (propertize (format " %s " (car entry)) 'face 'bold))
      (insert (propertize (cdr entry) 'face 'shadow))
      (setq first nil)))
  (insert "\n"))

(defun beads-show--render-issue (issue)
  "Render ISSUE data into current buffer.
ISSUE must be a `beads-issue' EIEIO object.
Section order matches the terminal `bd show' layout: header (with
close/outcome lines on closed beads) → body sections → METADATA →
LABELS → LEASE → dependency sections → COMMENTS.  Empty sections
are skipped entirely — no header and no placeholder — so the show
buffer only shows sections that have data."
  (let ((inhibit-read-only t)
        (id (oref issue id))
        (title (oref issue title))
        (status (oref issue status))
        (priority (oref issue priority))
        (type (oref issue issue-type))
        (created (oref issue created-at))
        (started (oref issue started-at))
        (updated (oref issue updated-at))
        (closed (oref issue closed-at))
        (assignee (oref issue assignee))
        (owner (oref issue created-by))
        (external-ref (oref issue external-ref))
        (close-reason (oref issue close-reason))
        (metadata (oref issue metadata))
        (labels (oref issue labels))
        (lease-expires-at (oref issue lease-expires-at))
        (heartbeat-at (oref issue heartbeat-at))
        (lease-granted-node (oref issue lease-granted-node))
        (dependencies (oref issue dependencies))
        (dependents (oref issue dependents))
        (comments (oref issue comments))
        (comment-count (oref issue comment-count))
        (comments-omitted (oref issue comments-omitted))
        (description (oref issue description))
        (acceptance (oref issue acceptance-criteria))
        (design (oref issue design))
        (notes (oref issue notes)))

    (erase-buffer)
    (setq beads-show--derived-prefixes (beads-show--issue-prefixes issue))

    ;; Two-line header:
    ;; bde-go3g: beads.el: Magit-like Emacs interface for Beads
    ;; ○ Open  P1  Epic  Roman Scherer
    (insert (beads-show--format-title-line id title status priority type owner))
    (beads-show--insert-live-chip)
    (insert "\n")
    ;; Identity block: a rule, the navigation hints, the store, and the
    ;; breadcrumb back to the originating view (mockup §5a).
    (insert (propertize (make-string 78 ?─) 'face 'shadow))
    (insert "\n")
    (insert (propertize
             (concat "  " (beads-help-hint
                           "RET follow" "c comment" "d close" "C claim"
                           "g refresh" "q bury"))
             'face 'shadow))
    (insert "\n")
    (beads-show--insert-store-line)
    (beads-show--insert-breadcrumb)
    (insert "\n")

    ;; Created/Started/Updated line - use short dates with help-echo for full
    ;; timestamp
    (insert (propertize "Created: " 'face 'shadow))
    (insert (beads-show--format-date created t))
    (when (and started (not (string-empty-p started)))
      (insert (propertize "  Started: " 'face 'shadow))
      (insert (beads-show--format-date started t)))
    (insert (propertize "  Updated: " 'face 'shadow))
    (insert (beads-show--format-date updated t))
    (when (and closed (not (string-empty-p closed)))
      (insert (propertize "  Closed: " 'face 'shadow))
      (insert (beads-show--format-date closed t)))
    (insert "\n")

    ;; Assignee if set
    (when assignee
      (beads-show--insert-header "Assignee" assignee))

    ;; External ref if set
    (when external-ref
      (beads-show--insert-header "External Ref" external-ref))

    ;; Close reason/outcome header lines on closed beads.
    ;; The outcome comes from the metadata map (gc.outcome); the close
    ;; reason gets its own section like the terminal render.
    (when (equal status "closed")
      (let ((outcome (beads-show--metadata-value metadata "gc.outcome")))
        (when outcome
          (beads-show--insert-header "Outcome" outcome)))
      (beads-show--insert-section "Close Reason" close-reason))

    ;; Body sections (empty ones are skipped entirely)
    (beads-show--insert-section "Description" description)
    (beads-show--insert-section "Design" design)
    (beads-show--insert-section "Acceptance Criteria" acceptance)
    (beads-show--insert-section "Notes" notes)

    ;; Live ACTIVITY journal (WI-LIVE-14).  Hidden when the buffer has
    ;; no activity, exactly like every other empty section.
    (beads-show--insert-activity-section)

    ;; Metadata map, labels, lease
    (beads-show--insert-metadata-section metadata)
    (beads-show--insert-labels labels)
    (beads-show--insert-lease-section lease-expires-at heartbeat-at
                                     lease-granted-node)

    ;; === Section order matches CLI ===
    ;; 1. DEPENDS ON - what this issue depends on
    (beads-show--insert-dependencies-section dependencies)

    ;; 2. CHILDREN - sub-issues for epics (with progress bar); only fetched
    ;;    for epics, so the section is epic-only like the terminal render
    (when (equal type "epic")
      (beads-show--insert-sub-issues-section id))

    ;; 3. BLOCKS - issues blocked by this one
    (beads-show--insert-blocks-section dependents)

    ;; 4. TRACKS / TRACKED BY - tracking links in both directions
    (beads-show--insert-tracks-section dependencies)
    (beads-show--insert-tracked-by-section dependents)

    ;; 5. COMMENTS - full comment threads (requires --include-comments data)
    (beads-show--insert-comments-section comments comment-count
                                         comments-omitted)

    ;; Agent sessions (if any)
    (beads-show--insert-agent-section id)

    ;; Action bar, built from the live commands plus extension providers.
    (beads-show--insert-action-bar)

    ;; Enable URL linkification
    (goto-address-mode 1)

    (beads-show--stamp-things)
    (goto-char (point-min))))

(defun beads-show--stamp-things ()
  "Mark the section headings and buttons of this buffer as things.
TAB/S-TAB move between them and SPC on a heading folds its section
\(`beads-thing', dashboard-v3 §5.4)."
  (let ((inhibit-read-only t)
        (case-fold-search nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[A-Z][A-Z ]+$" nil t)
        (put-text-property (match-beginning 0) (match-end 0) 'beads-thing
                           (list :kind 'section
                                 :toggle #'beads-show-toggle-section)))
      (goto-char (point-min))
      (let (button)
        (while (setq button (next-button (point)))
          (put-text-property (button-start button) (button-end button)
                             'beads-thing (list :kind 'button))
          (goto-char (button-end button)))))
    (beads-show--stamp-anchors)))

(defun beads-show--stamp-anchors ()
  "Stamp every line with its `beads-show-anchor' section identity.
The value is (SECTION-TITLE . LINE-OFFSET), so a refresh can return to
the same relative line of the same section after an earlier section
grew or shrank.  Stamped once per render; `beads-show--cursor-id' then
reads it in O(1)."
  (let ((inhibit-read-only t)
        (section nil)
        (offset 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (eq (beads-thing-kind (beads-thing-at (line-beginning-position)))
                  'section)
          (setq section (string-trim (buffer-substring-no-properties
                                      (line-beginning-position)
                                      (line-end-position)))
                offset 0))
        (when section
          (put-text-property (line-beginning-position) (line-end-position)
                             'beads-show-anchor (cons section offset)))
        (setq offset (1+ offset))
        (forward-line 1)))))

(defun beads-show--cursor-id ()
  "Return the `beads-show-anchor' identity of the line at point, or nil.
The anchor is the enclosing section's heading plus the line's offset
within it (stamped by `beads-show--stamp-anchors'), so a refresh that
inserts or removes lines in an earlier section puts point back on the
same relative line instead of an unrelated one.  Lines before the first
section heading carry no anchor and fall back to the line index."
  (get-text-property (line-beginning-position) 'beads-show-anchor))

(defun beads-show-toggle-section ()
  "Fold or unfold the section whose heading is on the current line."
  (interactive)
  (require 'outline)
  ;; Headings are UPPERCASE: without this, outline's `looking-at' would
  ;; take every capitalised body line for a heading.
  (let ((case-fold-search nil))
    (save-excursion
      (forward-line 0)
      (if (outline-invisible-p (line-end-position))
          (outline-show-subtree)
        (outline-hide-subtree)))))

;;; Commands

;;;###autoload
(cl-defun beads-show (issue-id &key directory)
  "Show detailed view of issue with ISSUE-ID.
Creates or switches to a buffer showing the full issue details.
Buffer is named *beads-show[PROJECT]/ISSUE-ID TITLE* and is keyed
by (project-dir, issue-id) pair - each issue gets its own buffer.

Commands are executed in the caller's directory context, ensuring
correct project detection (important for git worktrees).

With DIRECTORY non-nil, act on the bead store at DIRECTORY: it becomes
the buffer's `default-directory' and `beads-store-directory', so bd is
run there with --directory / -C (host-local) for this lookup and for
every later refresh and action in the buffer, instead of relying on
bd's cwd resolution (which a shared Dolt server can misroute).
DIRECTORY may be a TRAMP name; a host-local path given while
`default-directory' is remote is taken on that host
\(`beads-store-resolve').  Without DIRECTORY, a call from a
store-scoped buffer inherits its store."
  (interactive
   (list (beads-completion-read-issue "Show issue: " nil t nil
                                      'beads--issue-id-history)))
  ;; Capture caller's directory for command execution context
  (let* ((caller-buffer (current-buffer))
         (store (or (beads-store-resolve directory) beads-store-directory))
         (caller-dir (or store default-directory))
         (default-directory caller-dir)
         (project-dir (if store
                          (beads-store-project-root store)
                        (or (beads--project-root) default-directory)))
         ;; Get or create buffer keyed by (project-dir, issue-id)
         (buffer (beads-show--get-or-create-buffer issue-id nil project-dir)))
    (with-current-buffer buffer
      (setq default-directory caller-dir)
      (unless (derived-mode-p 'beads-show-mode)
        (beads-show-mode))
      ;; After the mode call: `kill-all-local-variables' would drop it.
      (setq-local beads-store-directory store)
      ;; Update directory-aware state
      (setq beads-show--issue-id issue-id
            beads-show--project-dir project-dir
            beads-show--branch (beads-show--branch-for project-dir)
            beads-show--proj-name (beads--project-name-for-root project-dir))
      ;; Record the originating beads view for the breadcrumb (nil when
      ;; the caller is not a beads view, e.g. minibuffer completion).
      (setq-local beads-show--origin
                  (when (and (not (eq caller-buffer buffer))
                             (buffer-live-p caller-buffer)
                             (beads-show--origin-label caller-buffer))
                    (cons (beads-show--origin-label caller-buffer)
                          caller-buffer)))
      ;; Worktree sessions are a local concept, and registering one
      ;; walks git over TRAMP for a remote store.
      (unless (file-remote-p project-dir)
        (beads-show--register-with-session))
      ;; Subscribe before the first fetch so records that land during
      ;; the load are not lost; a no-op without the live layer.
      (beads-show--live-attach)
      ;; The buffer needs the full rendering data: --long
      ;; --include-comments --include-dependents (JSON-only flags;
      ;; plain `bd show --json' omits the extended metadata, comment
      ;; bodies, and dependents[] the sections render from).
      (beads-show--load buffer issue-id))
    (beads-buffer-display-detail buffer 'beads-show-mode)))

;;;###autoload
(defun beads-show-at-point ()
  "Show issue detail for issue reference at point.
Extracts the issue ID from text at point and calls `beads-show'."
  (interactive)
  (if-let* ((issue-id (beads-show--extract-issue-at-point)))
      (beads-show issue-id)
    (user-error "No issue reference found at point")))

(defun beads-show-copy-id ()
  "Copy the current issue ID to the kill ring."
  (interactive)
  (if beads-show--issue-id
      (progn
        (kill-new beads-show--issue-id)
        (message "Copied issue ID: %s" beads-show--issue-id))
    (user-error "No issue ID in current buffer")))

;;;###autoload
(defun beads-refresh-show ()
  "Refresh the current show buffer from bd CLI.
Runs in the buffer's store (see `beads-show--load'): asynchronously
for a remote store."
  (interactive)
  (unless (derived-mode-p 'beads-show-mode)
    (user-error "Not in a beads-show buffer"))
  (unless beads-show--issue-id
    (user-error "No issue ID associated with this buffer"))
  (let ((cursor (beads-cursor-capture #'beads-show--cursor-id))
        (id beads-show--issue-id))
    (beads-show--load
     (current-buffer) id
     :after (lambda ()
              ;; A changed field above moves every section below it; put
              ;; point back on the same section line instead of an
              ;; absolute position.
              (beads-cursor-restore cursor #'beads-show--cursor-id)
              (message "Refreshed %s" id))
     :on-error (lambda (err)
                 (message "Failed to refresh: %s"
                          (beads-command-error-message err))))))

(defun beads-show-next-section ()
  "Move to the next section in the show buffer."
  (interactive)
  ;; Match UPPERCASE section headers (DEPENDS ON, DESCRIPTION, etc.)
  (let ((section-regexp "^[A-Z][A-Z ]+$"))
    (forward-line 1)  ; Move past current line to find next
    (if (re-search-forward section-regexp nil t)
        (progn
          (beginning-of-line)
          (recenter-top-bottom 0))
      (message "No next section")
      nil)))

(defun beads-show-previous-section ()
  "Move to the previous section in the show buffer."
  (interactive)
  ;; Match UPPERCASE section headers (DEPENDS ON, DESCRIPTION, etc.)
  (let ((section-regexp "^[A-Z][A-Z ]+$"))
    (beginning-of-line)
    (if (re-search-backward section-regexp nil t)
        (progn
          (beginning-of-line)
          (recenter-top-bottom 0))
      (message "No previous section")
      nil)))

(defun beads-show-forward-paragraph ()
  "Move forward by one paragraph."
  (interactive)
  (forward-paragraph 1))

(defun beads-show-backward-paragraph ()
  "Move backward by one paragraph."
  (interactive)
  (backward-paragraph 1))

(defun beads-show-mark-paragraph ()
  "Mark the current paragraph.
Set mark at beginning of paragraph, move point to end, and activate region."
  (interactive)
  (mark-paragraph)
  (activate-mark)
  (message "Paragraph marked"))

;;; Block Navigation

(defun beads-show--at-block-boundary ()
  "Return the type of block at point, or nil if not at a block boundary.
Block types:
  `fenced-code' - ``` or ~~~ fence
  `list' - list item (-, *, +, or numbered)
  `blockquote' - line starting with >
  `indented-code' - line with 4+ spaces
  `blank' - blank line (block separator)"
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Blank line
     ((looking-at "^[[:space:]]*$")
      'blank)
     ;; Fenced code block
     ((looking-at "^\\(?:```\\|~~~\\)")
      'fenced-code)
     ;; List items
     ((looking-at "^[[:space:]]*\\(?:[-*+]\\|[0-9]+\\.\\)[[:space:]]")
      'list)
     ;; Blockquote
     ((looking-at "^[[:space:]]*>")
      'blockquote)
     ;; Indented code (4+ spaces)
     ((looking-at "^    \\|^\t")
      'indented-code)
     ;; Not at a block boundary
     (t nil))))

(defun beads-show--skip-blank-lines-forward ()
  "Skip forward over blank lines.  Return t if moved, nil otherwise."
  (let ((start (point)))
    (while (and (not (eobp))
                (looking-at "^[[:space:]]*$"))
      (forward-line 1))
    (not (eq start (point)))))

(defun beads-show--skip-blank-lines-backward ()
  "Skip backward over blank lines.  Return t if moved, nil otherwise."
  (let ((start (point)))
    (while (and (not (bobp))
                (save-excursion
                  (forward-line -1)
                  (looking-at "^[[:space:]]*$")))
      (forward-line -1))
    (not (eq start (point)))))

(defun beads-show--in-fenced-code-block ()
  "Return t if point is inside a fenced code block."
  (save-excursion
    (let ((fence-count 0))
      (goto-char (point-min))
      (while (< (point) (point))
        (when (looking-at "^\\(?:```\\|~~~\\)")
          (setq fence-count (1+ fence-count)))
        (forward-line 1))
      ;; Odd fence count means we're inside a block
      (cl-oddp fence-count))))

(defun beads-show-forward-block ()
  "Move forward to the next block boundary.
Blocks include fenced code, lists, blockquotes, and indented code."
  (interactive)
  (let ((start-pos (point))
        (moved nil))
    (beginning-of-line)

    ;; Skip current block if we're at the start of one
    (let ((block-type (beads-show--at-block-boundary)))
      (when block-type
        (cond
         ;; Fenced code block - skip to closing fence
         ((eq block-type 'fenced-code)
          (let ((fence-marker (buffer-substring-no-properties
                              (point) (+ (point) 3))))
            (forward-line 1)
            (while (and (not (eobp))
                       (not (looking-at (concat "^" (regexp-quote fence-marker)))))
              (forward-line 1))
            (when (not (eobp))
              (forward-line 1))
            (setq moved t)))

         ;; List - skip consecutive list items
         ((eq block-type 'list)
          (while (and (not (eobp))
                     (or (looking-at "^[[:space:]]*\\(?:[-*+]\\|[0-9]+\\.\\)[[:space:]]")
                         (looking-at "^[[:space:]]*$")
                         ;; Continuation lines (indented)
                         (and (not (looking-at "^[[:space:]]*$"))
                              (looking-at "^[[:space:]]+"))))
            (forward-line 1))
          (setq moved t))

         ;; Blockquote - skip consecutive quoted lines
         ((eq block-type 'blockquote)
          (while (and (not (eobp))
                     (looking-at "^[[:space:]]*>"))
            (forward-line 1))
          (setq moved t))

         ;; Indented code - skip consecutive indented lines
         ((eq block-type 'indented-code)
          (while (and (not (eobp))
                     (or (looking-at "^    \\|^\t")
                         (looking-at "^[[:space:]]*$")))
            (forward-line 1))
          (setq moved t))

         ;; Blank line - skip consecutive blanks
         ((eq block-type 'blank)
          (beads-show--skip-blank-lines-forward)
          (setq moved t)))))

    ;; If we didn't move yet, skip to next block
    (unless moved
      ;; Skip current paragraph/text
      (while (and (not (eobp))
                 (not (beads-show--at-block-boundary)))
        (forward-line 1))
      ;; Skip blank lines
      (beads-show--skip-blank-lines-forward))

    (if (not (eq (point) start-pos))
        (progn
          (beginning-of-line)
          (recenter-top-bottom 0))
      (goto-char start-pos)
      (message "No next block"))))

(defun beads-show-backward-block ()
  "Move backward to the previous block boundary.
Blocks include fenced code, lists, blockquotes, and indented code."
  (interactive)
  (let ((start-pos (point))
        (moved nil))

    ;; Move back at least one line
    (forward-line -1)

    ;; Skip blank lines
    (while (and (not (bobp))
               (looking-at "^[[:space:]]*$"))
      (forward-line -1))

    (when (not (bobp))
      ;; Find the start of the current block
      (let ((block-type (beads-show--at-block-boundary)))
        (cond
         ;; Fenced code - find opening fence
         ((eq block-type 'fenced-code)
          ;; Move to closing fence
          (while (and (not (bobp))
                     (not (looking-at "^\\(?:```\\|~~~\\)")))
            (forward-line -1))
          ;; Now find opening fence
          (when (looking-at "^\\(?:```\\|~~~\\)")
            (let ((fence-marker (buffer-substring-no-properties
                                (point) (+ (point) 3))))
              (forward-line -1)
              (while (and (not (bobp))
                         (not (looking-at (concat "^" (regexp-quote fence-marker)))))
                (forward-line -1))))
          (setq moved t))

         ;; List - find start of list
         ((eq block-type 'list)
          (while (and (not (bobp))
                     (or (looking-at "^[[:space:]]*\\(?:[-*+]\\|[0-9]+\\.\\)[[:space:]]")
                         (looking-at "^[[:space:]]*$")
                         (and (not (looking-at "^[[:space:]]*$"))
                              (looking-at "^[[:space:]]+"))))
            (forward-line -1))
          ;; Move forward one line if we went too far
          (unless (bobp)
            (forward-line 1))
          (setq moved t))

         ;; Blockquote - find start
         ((eq block-type 'blockquote)
          (while (and (not (bobp))
                     (looking-at "^[[:space:]]*>"))
            (forward-line -1))
          (unless (bobp)
            (forward-line 1))
          (setq moved t))

         ;; Indented code - find start
         ((eq block-type 'indented-code)
          (while (and (not (bobp))
                     (or (looking-at "^    \\|^\t")
                         (looking-at "^[[:space:]]*$")))
            (forward-line -1))
          (unless (bobp)
            (forward-line 1))
          (setq moved t))

         ;; Regular text - scan backward to find a block
         (t
          (while (and (not (bobp))
                     (not (beads-show--at-block-boundary)))
            (forward-line -1))
          (when (beads-show--at-block-boundary)
            (setq moved t))))))

    (if moved
        (progn
          (beginning-of-line)
          (recenter-top-bottom 0))
      (goto-char start-pos)
      (message "No previous block"))))

(defun beads-show-beginning-of-section ()
  "Move to beginning of current section.
If already at section header, stay there."
  (interactive)
  (let ((current-level (beads-show--section-level)))
    (if current-level
        ;; Already at a heading, we're at the beginning
        (beginning-of-line)
      ;; Not at a heading, find the current section's beginning
      (let ((start-pos (point))
            (found nil))
        (beginning-of-line)
        (while (and (not found) (not (bobp)))
          (when (beads-show--section-level)
            ;; Make sure we're on the heading line, not underline
            (when (looking-at "^[═─]+$")
              (forward-line -1))
            (setq found t))
          (unless found
            (forward-line -1)))
        (if found
            (beginning-of-line)
          (goto-char start-pos)
          (message "No section found"))))))

(defun beads-show-end-of-section ()
  "Move to end of current section (before next section or EOF)."
  (interactive)
  (let ((current-level (beads-show--section-level)))
    (if current-level
        ;; At a heading, move past underline if present then find next section
        (progn
          (forward-line 1)
          (when (looking-at "^[═─]+$")
            (forward-line 1))
          (let ((target-level current-level)
                (found-next nil))
            (while (and (not found-next) (not (eobp)))
              (let ((level (beads-show--section-level)))
                (when (and level (<= level target-level)
                          (not (looking-at "^[═─]+$")))
                  (setq found-next t)))
              (unless found-next
                (forward-line 1)))
            (when found-next
              (forward-line -1))
            (end-of-line)))
      ;; Not at a heading, move to end of current section
      (beads-show-beginning-of-section)
      (beads-show-end-of-section))))

(defun beads-show-mark-section ()
  "Mark the current section.
Set mark at beginning of section, move point to end, and activate region."
  (interactive)
  (let ((_start-pos (point)))
    ;; Move to beginning of section
    (beads-show-beginning-of-section)
    (let ((begin (point)))
      ;; Set mark at beginning and activate it
      (push-mark begin t t)
      ;; Move to end
      (beads-show-end-of-section)
      ;; Ensure mark is activated (important for batch mode)
      (activate-mark)
      (message "Section marked"))))

(defun beads-show-follow-reference ()
  "Follow the thing at point.
On an agent session row, attach to that session (mockup §5a);
otherwise follow the issue reference at point or on the current line."
  (interactive)
  (cond
   ((get-text-property (point) 'beads-session)
    (beads-show-attach-session-at-point))
   ((beads-show--extract-issue-at-point)
    (beads-show (beads-show--extract-issue-at-point)))
   (t (message "No issue reference at point"))))

(defun beads-show-follow-reference-other-window ()
  "Follow issue reference at point in other window."
  (interactive)
  (if-let* ((issue-id (beads-show--extract-issue-at-point)))
      (let ((buffer (beads-show--get-or-create-buffer issue-id)))
        (beads-show-update-buffer issue-id buffer)
        (beads-buffer-display-other-window buffer))
    (message "No issue reference at point")))

(defun beads-show-next-reference ()
  "Jump to next issue reference in buffer."
  (interactive)
  (let ((_start-pos (point))
        (found nil))
    (save-excursion
      ;; Move past current reference if we're on one
      (when (beads-show--extract-issue-at-point)
        (let ((case-fold-search nil))
          (re-search-forward beads-issue-id-regexp nil t)))
      ;; Search for next reference
      (when (beads-issue-id-search-forward nil nil (beads-show--prefixes))
        (setq found (match-beginning 1))))
    (if found
        (goto-char found)
      (message "No next reference"))))

(defun beads-show-previous-reference ()
  "Jump to previous issue reference in buffer."
  (interactive)
  (let ((_start-pos (point))
        (found nil))
    (save-excursion
      ;; Move before current reference if we're on one
      (when (beads-show--extract-issue-at-point)
        (goto-char (line-beginning-position)))
      ;; Search for previous reference
      (when (beads-issue-id-search-backward nil nil (beads-show--prefixes))
        (setq found (match-beginning 1))))
    (if found
        (goto-char found)
      (message "No previous reference"))))

(defun beads-show-next-button ()
  "Jump to next clickable element (button) in buffer."
  (interactive)
  (let ((next-button (next-button (point))))
    (if next-button
        (goto-char (button-start next-button))
      ;; Wrap around to beginning
      (let ((first-button (next-button (point-min))))
        (if first-button
            (progn
              (goto-char (button-start first-button))
              (message "Wrapped to first button"))
          (message "No buttons in buffer"))))))

(defun beads-show-previous-button ()
  "Jump to previous clickable element (button) in buffer."
  (interactive)
  (let ((prev-button (previous-button (point))))
    (if prev-button
        (goto-char (button-start prev-button))
      ;; Wrap around to end
      (let ((last-button (previous-button (point-max))))
        (if last-button
            (progn
              (goto-char (button-start last-button))
              (message "Wrapped to last button"))
          (message "No buttons in buffer"))))))

;;; Field Editing

(defun beads-show--edit-field-multiline (field-name current-value callback)
  "Edit FIELD-NAME in a multiline buffer.
CURRENT-VALUE is the initial text, CALLBACK is called with result."
  (let* ((buffer-name (format "*beads-edit-%s*" (downcase field-name)))
         (buffer (generate-new-buffer buffer-name))
         (parent-buffer (current-buffer))
         (_parent-issue-id beads-show--issue-id))
    (switch-to-buffer buffer)
    (when current-value
      (insert current-value))
    ;; Use markdown-mode if available, otherwise text-mode
    (if (fboundp 'markdown-mode)
        (markdown-mode)
      (text-mode))
    ;; Enable visual-line-mode for better editing
    (visual-line-mode 1)
    (setq header-line-format
          (format "Edit %s: C-c C-c to save, C-c C-k to cancel"
                  field-name))
    ;; Set up keybindings
    (let ((finish-func (lambda ()
                        (interactive)
                        (let ((text (buffer-substring-no-properties
                                   (point-min) (point-max))))
                          (kill-buffer)
                          (switch-to-buffer parent-buffer)
                          (funcall callback text)
                          (message "%s saved" field-name))))
          (cancel-func (lambda ()
                        (interactive)
                        (kill-buffer)
                        (switch-to-buffer parent-buffer)
                        (message "%s edit cancelled" field-name))))
      (local-set-key (kbd "C-c C-c") finish-func)
      (local-set-key (kbd "C-c C-k") cancel-func))
    (message "Edit %s. C-c C-c to save, C-c C-k to cancel." field-name)))

(defun beads-show--update-field (field-name field-flag new-value)
  "Update FIELD-NAME using FIELD-FLAG with NEW-VALUE via bd update."
  (unless beads-show--issue-id
    (user-error "No issue ID in current buffer"))
  (condition-case err
      (progn
        ;; Map field-flag to command class slot
        (let* ((slot-keyword
                (pcase field-flag
                  ("--title" :title)
                  ("--description" :description)
                  ("--status" :status)
                  ("--priority" :priority)
                  ("--assignee" :assignee)
                  ("--acceptance" :acceptance)
                  ("--design" :design)
                  ("--notes" :notes)
                  ("--external-ref" :external-ref)
                  (_ (error "Unknown field flag: %s" field-flag))))
               (cmd (apply #'beads-command-update
                           :issue-ids (list beads-show--issue-id)
                           slot-keyword new-value
                           nil)))
          (beads-command-execute cmd)
          ;; Invalidate completion cache since issue data changed
          (beads-completion-invalidate-cache))
        ;; Refetch and refresh the display to get latest data
        (beads-refresh-show)
        (message "%s updated" field-name))
    (error
     (message "Failed to update %s: %s"
              field-name (error-message-string err)))))

;;;###autoload
(defun beads-show-edit-field ()
  "Edit a field of the current issue.
Prompts for field to edit and opens an editing buffer."
  (interactive)
  (unless (derived-mode-p 'beads-show-mode)
    (user-error "Not in a beads-show buffer"))
  (unless beads-show--issue-id
    (user-error "No issue ID associated with this buffer"))
  (unless beads-show--issue-data
    (user-error "No issue data available"))

  (let* ((fields '(("Title" . title)
                  ("Description" . description)
                  ("Acceptance Criteria" . acceptance-criteria)
                  ("Design" . design)
                  ("Notes" . notes)))
         (field-name (completing-read "Edit field: "
                                     (mapcar #'car fields)
                                     nil t))
         (field-key (cdr (assoc field-name fields)))
         (current-value (pcase field-key
                         ('title (oref beads-show--issue-data title))
                         ('description (oref beads-show--issue-data description))
                         ('acceptance-criteria (oref beads-show--issue-data acceptance-criteria))
                         ('design (oref beads-show--issue-data design))
                         ('notes (oref beads-show--issue-data notes))))
         (is-title (eq field-key 'title)))

    (if is-title
        ;; Title is single-line
        (let ((new-value (read-string (format "%s: " field-name)
                                      current-value)))
          (beads-show--update-field field-name "--title" new-value))
      ;; Other fields are multiline
      (beads-show--edit-field-multiline
       field-name
       current-value
       (lambda (new-value)
         (let ((flag (pcase field-key
                      ('description "--description")
                      ('acceptance-criteria "--acceptance")
                      ('design "--design")
                      ('notes "--notes"))))
           (beads-show--update-field field-name flag new-value)))))))

;;; Pattern 3: Compose buffer integration

(defun beads-show-compose-edit ()
  "Edit the description of the current issue in a compose buffer."
  (interactive)
  (unless (derived-mode-p 'beads-show-mode)
    (user-error "Not in a beads-show buffer"))
  (unless beads-show--issue-id
    (user-error "No issue ID associated with this buffer"))
  (require 'beads-compose)
  (let ((desc (when beads-show--issue-data
                (oref beads-show--issue-data description))))
    (beads-compose-edit beads-show--issue-id desc)))

(defun beads-show-compose-comment ()
  "Add a comment to the current issue in a compose buffer."
  (interactive)
  (unless (derived-mode-p 'beads-show-mode)
    (user-error "Not in a beads-show buffer"))
  (unless beads-show--issue-id
    (user-error "No issue ID associated with this buffer"))
  (require 'beads-compose)
  (beads-compose-comment beads-show--issue-id))

;;; Quick Actions Transient

(require 'transient)

(beads-define-prefix beads-show-actions ()
  "Quick actions for current issue."
  :transient-suffix 'transient--do-stay
  ["Issue Actions"
   ["Status"
    ("s" "Set status" beads-actions-set-status)
    ("#" "Set priority" beads-actions-set-priority)
    ("c" "Close" beads-actions-close)
    ("C" "Claim" beads-actions-claim)
    ("o" "Reopen" beads-actions-reopen)]
   ["Navigate"
    ("d" "Dependencies" beads-show-goto-depends)
    ("B" "Blocks" beads-show-goto-blocks)
    ("P" "Parent" beads-show-goto-parent)
    ("D" "Children" beads-show-goto-children)]
   ["Edit"
    ("e" "Edit field" beads-show-edit-field)
    ("n" "Add note" beads-show-add-note)
    ("L" "Add label" beads-show-add-label)]
   ["Other"
    ("g" "Refresh" beads-refresh-show :transient t)
    ("w" "Copy ID" beads-show-copy-id)
    ("q" "Quit" transient-quit-one)]])

(defun beads-show-set-status (status)
  "Set current issue STATUS."
  (interactive
   (list (completing-read "Status: "
                          '("open" "in_progress" "blocked" "closed")
                          nil t)))
  (when beads-show--issue-id
    (beads-show--update-field "Status" "--status" status)))

(defun beads-show-set-status-open ()
  "Set current issue status to open."
  (interactive)
  (beads-show-set-status "open"))

(defun beads-show-set-status-in-progress ()
  "Set current issue status to in_progress."
  (interactive)
  (beads-show-set-status "in_progress"))

(defun beads-show-set-status-blocked ()
  "Set current issue status to blocked."
  (interactive)
  (beads-show-set-status "blocked"))

(defun beads-show-set-status-closed ()
  "Close current issue."
  (interactive)
  (when beads-show--issue-id
    (let ((reason (read-string "Close reason: ")))
      (condition-case err
          (progn
            (beads-execute 'beads-command-close :issue-ids (list beads-show--issue-id)
                                  :reason reason)
            (beads-completion-invalidate-cache)
            (beads-refresh-show)
            (message "Issue closed"))
        (error
         (message "Failed to close: %s" (error-message-string err)))))))

(defun beads-show-add-note ()
  "Add a note to current issue."
  (interactive)
  (when beads-show--issue-id
    (let* ((current (when beads-show--issue-data
                      (oref beads-show--issue-data notes)))
           (new-note (read-string "Add note: "))
           (updated (if current
                        (concat current "\n\n" new-note)
                      new-note)))
      (beads-show--update-field "Notes" "--notes" updated))))

(defun beads-show-add-label ()
  "Add a label to current issue."
  (interactive)
  (when beads-show--issue-id
    (let ((label (read-string "Label: ")))
      (condition-case err
          (progn
            (beads-execute 'beads-command-label-add :issue-ids (list beads-show--issue-id)
                                      :label label)
            (beads-refresh-show)
            (message "Label added: %s" label))
        (error
         (message "Failed to add label: %s" (error-message-string err)))))))

(defun beads-show-goto-depends ()
  "Go to first dependency of current issue."
  (interactive)
  (goto-char (point-min))
  (if (re-search-forward "^DEPENDS ON$" nil t)
      (forward-line 2)
    (message "No dependencies section")))

(defun beads-show-goto-blocks ()
  "Go to BLOCKS section of current issue."
  (interactive)
  (goto-char (point-min))
  (if (re-search-forward "^BLOCKS$" nil t)
      (forward-line 2)
    (message "No blocks section")))

(defun beads-show-goto-parent ()
  "Go to parent issue."
  (interactive)
  (when beads-show--issue-data
    (let ((deps (oref beads-show--issue-data dependencies)))
      (when-let* ((parent (seq-find
                           (lambda (d) (string= (oref d type) "parent-child"))
                           deps)))
        (beads-show (oref parent depends-on-id))))))

(defun beads-show-goto-children ()
  "Go to CHILDREN section of current issue."
  (interactive)
  (goto-char (point-min))
  (if (re-search-forward "^CHILDREN" nil t)
      (forward-line 2)
    (message "No children section")))

;;; Footer

(provide 'beads-command-show)
;;; beads-command-show.el ends here
