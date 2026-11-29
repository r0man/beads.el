;;; beads-dashboard-sections.el --- Async sections for beads-dashboard -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Per-section UI primitives for `beads-dashboard'.  Provides the
;; `beads-dashboard--section' helper component (dispatches
;; loading/empty/error/ready states inside a `vui-error-boundary') and
;; the loader/render functions wired up by the dashboard root.  All
;; loaders go through `beads-command-execute-async' so the global
;; concurrency policy applies uniformly.

;;; Code:

(require 'eieio)
(require 'vui)
(require 'beads-agent-display)
(require 'beads-command)
(require 'beads-section)
(require 'beads-types)

;; Forward declaration: defined in `beads-dashboard.el', which requires
;; this file (the dependency cannot be reversed).  Called from
;; `beads-dashboard--more-line' on click.
(declare-function beads-dashboard--bump-extra "beads-dashboard"
                  (key delta-or-symbol))

;; Verified `--json' command classes consumed by the dashboard.
(require 'beads-command-blocked)
(require 'beads-command-epic)
(require 'beads-command-federation)
(require 'beads-command-list)
(require 'beads-command-misc)
(require 'beads-command-ready)
(require 'beads-command-stale)
(require 'beads-command-status)

;;; Customisation

(defcustom beads-dashboard-section-limit 5
  "Maximum number of issues rendered per dashboard section.

When a section has more issues than this limit, only the first N are
rendered and a `… and M more' line is appended.  Set to nil to render
every issue (the section header always shows the full count).

Applies to: Stale, Orphans, In Flight, Ready, Blocked, Recently
Closed, and the Epic Progress list."
  :type '(choice (integer :tag "Limit")
                 (const :tag "Unlimited" nil))
  :group 'beads)

(defcustom beads-dashboard-section-batch 10
  "Rows added to a section per `beads-dashboard-load-more' invocation.
Also the step used by `beads-dashboard-load-less'.  Must be at least 1
— values of 0 or below make load-more a no-op and load-less immediately
floor every section."
  :type '(integer :validate
                  (lambda (widget)
                    (when (< (widget-value widget) 1)
                      (widget-put widget :error "Must be at least 1")
                      widget)))
  :group 'beads)

;;; Effective Limit Resolution

(defun beads-dashboard--effective-display-limit (extra-for-section)
  "Return the visible row count for a section, or nil for unlimited.
EXTRA-FOR-SECTION is nil (no override), a non-negative integer
\(additional rows on top of `beads-dashboard-section-limit'), or the
symbol `all' (unlimited).  Returns nil when the base limit is itself
nil or when EXTRA-FOR-SECTION is `all'."
  (cond
   ((eq extra-for-section 'all) nil)
   ((null beads-dashboard-section-limit) nil)
   (t (+ beads-dashboard-section-limit (or extra-for-section 0)))))

(defun beads-dashboard--effective-fetch-limit (extra-for-section)
  "Return the CLI `--limit' value for a section, or nil for CLI default.
Returns:
  nil  — when EXTRA-FOR-SECTION is nil; the loader passes no --limit
         so the bd CLI default applies (e.g. `bd ready' → 100, `bd
         stale' → 50).  This preserves the dashboard's headline counts
         at rest and keeps the `… and N more' affordance live without
         a heavier upfront fetch.
  0    — for any non-nil EXTRA-FOR-SECTION (integer or the `all'
         sentinel); bd CLIs interpret 0 as unlimited.  Once the user
         has invoked `+'/`-'/`*' on a section, they have asked the
         dashboard to grow beyond the CLI cap, so we fetch the full
         dataset and let `beads-dashboard--limited-vstack' do the
         truncation locally.  This makes the header count monotonic
         under `+' (it reveals the true total instead of dropping
         when the new fetch-limit is below the CLI default) and is
         the only honest way to render the misleading-(100) Ready
         section."
  (when extra-for-section 0))

;;; Section Providers

(defvar beads-dashboard-section-providers nil
  "Hook of functions contributing extra sections to the dashboard.
Each function is called with no arguments and returns a list of
`beads-section-spec' objects (see `beads-section.el'); their loaders
run when the dashboard mounts and their renderers receive the loaded
data.  Providers run on every dashboard render, so they must be
side-effect-free.  An empty hook (the standalone default) adds no
sections.

Downstream use: Gas City appends a city/rig pulse section.")

(defun beads-dashboard--provider-specs ()
  "Return the deduped, ordered sections from the provider hook.
Consults `beads-dashboard-section-providers', flattens the returned
lists, drops entries that are not `beads-section-spec' objects, and
dedupes by `key' (first provider wins).  The empty hook returns nil."
  (let ((seen (make-hash-table :test #'eq))
        (specs nil))
    (dolist (provider beads-dashboard-section-providers)
      (dolist (spec (funcall provider))
        (when (and (eieio-object-p spec)
                   (object-of-class-p spec 'beads-section-spec))
          (let ((key (oref spec key)))
            (unless (gethash key seen)
              (puthash key t seen)
              (push spec specs))))))
    (nreverse specs)))

(defun beads-dashboard--registry-provider-specs ()
  "Return the full ordered list of dashboard section specs.
Combines the downstream `beads-dashboard-section-providers' hook
\(first wins) with the dashboard-flagged specs registered in the shared
`beads-section' registry, deduped by key.  The registry is how the
`recent-changes' section reaches the dashboard so a downstream package
such as gascity can reuse it without adding a parallel dashboard.  The
empty hook and empty registry return nil (the standalone no-op)."
  (let ((seen (make-hash-table :test #'eq))
        (specs nil))
    (dolist (spec (beads-dashboard--provider-specs))
      (puthash (oref spec key) t seen)
      (push spec specs))
    (dolist (spec (beads-section-registered))
      (when (and (oref spec dashboard)
                 (not (gethash (oref spec key) seen)))
        (puthash (oref spec key) t seen)
        (push spec specs)))
    (nreverse specs)))

(defun beads-dashboard--provider-load (spec)
  "Return a dashboard `:load' thunk for section SPEC.
SPEC's loader is called with no arguments.  When it returns a function
it is the dashboard `(resolve reject)' async loader and is invoked
with the section's resolve/reject callbacks; when it returns data
instead, that data is resolved immediately.  This keeps the historical
data-returning provider contract working while letting a registered
dashboard section load asynchronously (so a remote store's render
never does synchronous I/O)."
  (lambda (resolve reject)
    (condition-case err
        (let ((result (funcall (oref spec loader))))
          (if (functionp result)
              (funcall result resolve reject)
            (funcall resolve result)))
      (error (funcall reject err)))))

;;; Helper Component

(defun beads-dashboard--toggle-glyph (collapsed)
  "Return the section toggle glyph for COLLAPSED state."
  (if collapsed
      beads-section-glyph-collapsed
    beads-section-glyph-expanded))

(defun beads-dashboard--section-header (title icon collapsed count on-toggle
                                              &optional section-key)
  "Return a vui vnode for a section header.
TITLE is the section name.  ICON is an optional decorative prefix.
COLLAPSED governs the chevron glyph.  COUNT, when non-nil, is shown
as a parenthesized count.  ON-TOGGLE is invoked on click.

SECTION-KEY, when non-nil, is stamped onto the rendered header label as
a `beads-dashboard-section-key' text property so the +/-/* commands and
the section-at-point walk can resolve the enclosing section even when
point is on the header itself, on a blank line inside the section, or
on the empty-state placeholder (none of which carry per-row keys)."
  (let* ((glyph (beads-dashboard--toggle-glyph collapsed))
         (head  (concat glyph
                        (if icon (concat " " icon) "")
                        " " title
                        (if count (format " (%d)" count) "")))
         (head  (if section-key
                    (propertize head 'beads-dashboard-section-key section-key)
                  head))
         ;; A foldable thing: SPC pushes the header button.
         (head  (beads-thing-propertize head '(:kind section))))
    (vui-button head
      :no-decoration t
      :face 'bold
      :help-echo nil
      :on-click (or on-toggle (lambda () (ignore))))))

(defun beads-dashboard--maybe-stamp (str section-key)
  "Return STR with `beads-dashboard-section-key' SECTION-KEY when non-nil.
Used by placeholder lines (loading / empty / error) so that +/-/* can
resolve their enclosing section even before any issue rows render."
  (if section-key
      (propertize str 'beads-dashboard-section-key section-key)
    str))

(defun beads-dashboard--error-line (err &optional section-key)
  "Return a vnode rendering ERR as a single dimmed error line.
SECTION-KEY, when non-nil, is stamped onto the line."
  (vui-text (beads-dashboard--maybe-stamp
             (format "  Error: %s"
                     (cond
                      ((stringp err) err)
                      ((and (listp err) (stringp (car err))) (car err))
                      (t (format "%S" err))))
             section-key)
            :face 'error))

(defun beads-dashboard--loading-line (&optional section-key)
  "Return a vnode for the loading skeleton.
Renders a single dimmed line so the section reserves space and the
buffer does not reflow when data arrives.  SECTION-KEY, when non-nil,
is stamped onto the line."
  (vui-text (beads-dashboard--maybe-stamp "  Loading…" section-key)
            :face 'shadow))

(defun beads-dashboard--empty-line (&optional message section-key)
  "Return a vnode for an empty state with optional MESSAGE.
SECTION-KEY, when non-nil, is stamped onto the line so +/-/* can find
the enclosing section even when no issue rows have been rendered."
  (vui-text (beads-dashboard--maybe-stamp
             (concat "  " (or message "Nothing to show."))
             section-key)
            :face 'shadow))

(defun beads-dashboard--data-empty-p (data)
  "Return non-nil when DATA represents an empty list or vector payload."
  (or (null data)
      (and (sequencep data) (zerop (length data)))))

(vui-defcomponent beads-dashboard--section
    (title async-key load render-ready render-empty render-error
           collapsed on-toggle icon force-render hide-count section-key)
  "Async dashboard section dispatching loading/empty/error/ready states.

PROPS:
  :title        Section heading text.
  :section-key  Symbolic key (e.g. \\='ready, \\='blocked) stamped on every
                rendered line as a `beads-dashboard-section-key' text
                property so per-section commands
                (`beads-dashboard-load-more', `-load-less', `-load-all',
                `beads-dashboard-toggle-section') can find the
                enclosing section regardless of point.
  :async-key    Key passed to `vui-use-async'.  Bump to invalidate.
                Must include the per-section effective fetch-limit so
                pressing `+' actually re-runs the loader rather than
                re-using a stale smaller payload.
  :load         Loader (lambda (resolve reject) ...) for `vui-use-async'.
  :render-ready (lambda (data)) returning a vnode for the populated state.
  :render-empty (lambda (section-key)) returning a vnode when data is empty.
                The section-key is passed so the empty-state line can
                stamp `beads-dashboard-section-key' on itself, letting
                +/-/* find this section even with no rows.
  :render-error (lambda (err))  returning a vnode for the error state.
  :collapsed    Non-nil to render only the header.
  :on-toggle    Click callback for the header chevron.
  :icon         Optional icon string shown before the title.
  :force-render When non-nil, render-ready is called even for empty data
                (used by the stats strip where 0 is a meaningful value).
  :hide-count   When non-nil, suppress the (N) count in the header
                (use for non-list data like the stats alist, and for
                collapsed sections whose count would just be 0).

The loader is invoked through `vui-use-async' and is expected to call
RESOLVE with the parsed payload or REJECT with an error condition.
The whole component is wrapped in `vui-error-boundary' so a render-time
failure in one section never blanks the dashboard."
  :render
  (vui-error-boundary
   :id (list 'beads-dashboard-section async-key)
   :fallback
   (lambda (err)
     (vui-vstack
       (beads-dashboard--section-header
        title icon collapsed nil on-toggle section-key)
       (unless collapsed
         (beads-dashboard--error-line
          (if (consp err) (cadr err) (format "%S" err))
          section-key))))
   :children
   (list
    (let* ((async (vui-use-async async-key load))
           (status (plist-get async :status))
           (data   (plist-get async :data))
           (err    (plist-get async :error))
           ;; Stale-while-revalidate: when the loader is `pending and
           ;; the section was rendered successfully before, keep the
           ;; previous payload on screen so the dashboard does not
           ;; flicker on agent state changes (see bde-xpbt).  The
           ;; cache lives in the dashboard buffer; nil outside it
           ;; (e.g. in `vui-mount-component' unit tests).
           (cache (and (boundp 'beads-dashboard--last-good-data)
                       beads-dashboard--last-good-data))
           (cached-data (and cache (gethash section-key cache 'absent)))
           (has-cache (not (eq cached-data 'absent)))
           ;; Effective payload: prefer fresh `ready' data; otherwise
           ;; fall back to the cached payload during `pending'.  We
           ;; intentionally do NOT mask errors with stale data — a
           ;; failed refresh should surface as an error line.
           (effective-data
            (cond ((eq status 'ready) data)
                  ((and (eq status 'pending) has-cache) cached-data)
                  (t nil)))
           (effective-status
            (cond ((eq status 'ready) 'ready)
                  ((and (eq status 'pending) has-cache) 'ready)
                  (t status)))
           ;; A folded section still loads, so its header keeps the
           ;; count (§6.1).
           (count  (cond
                    (hide-count nil)
                    ((eq effective-status 'ready)
                     (cond ((listp effective-data) (length effective-data))
                           ((vectorp effective-data) (length effective-data))
                           (t nil)))
                    (t nil))))
      ;; Persist successful fetches so the next refresh has something
      ;; to render during its pending tick.
      (when (and cache (eq status 'ready))
        (puthash section-key data cache))
      (vui-vstack
        (beads-dashboard--section-header
         title icon collapsed count on-toggle section-key)
        (unless collapsed
          (pcase effective-status
            ('pending (beads-dashboard--loading-line section-key))
            ('error
             (if render-error
                 (funcall render-error err)
               (beads-dashboard--error-line err section-key)))
            ('ready
             (cond
              ((and (not force-render)
                    (beads-dashboard--data-empty-p effective-data))
               (if render-empty
                   (funcall render-empty section-key)
                 (beads-dashboard--empty-line nil section-key)))
              (t (if render-ready
                     (funcall render-ready effective-data)
                   (vui-text
                    (beads-dashboard--maybe-stamp
                     (format "  %S" effective-data) section-key)
                    :face 'shadow))))))))))))

;;; Section Spec Helpers

(defun beads-dashboard--make-loader (cmd cache-key &optional db-path)
  "Return a `vui-use-async' loader thunk to run CMD asynchronously.
CMD is a `beads-command' instance.  CACHE-KEY is forwarded to
`beads-command-execute-async' for single-flight coalescing.

DB-PATH, when non-nil, is stamped onto CMD's `:db' slot so the bd
subprocess targets that bead store instead of falling back to
`$BEADS_DIR' or cwd.  Without it every rig's dashboard renders the
`$BEADS_DIR' store in any agent shell, since `--db' is the only
discovery input that overrides `$BEADS_DIR' (see bde-jwxv).  DB-PATH is
also folded into CACHE-KEY so that two dashboards scoped to different
stores cannot coalesce onto a single in-flight request and serve each
other's data."
  (when db-path
    (oset cmd db db-path))
  (let ((cache-key (if db-path (cons db-path cache-key) cache-key)))
    (lambda (resolve reject)
      (condition-case spawn-err
          (beads-command-execute-async
           cmd resolve reject
           :queue 'auto
           :cache-key cache-key
           :timeout beads-command-async-timeout)
        (error (funcall reject (error-message-string spawn-err)))))))

(defun beads-dashboard--more-line (section-key hidden)
  "Return a clickable `… and N more' button for SECTION-KEY, or nil.
Returns nil when HIDDEN is nil or zero so callers can unconditionally
append the result.  Clicking the line invokes the same load-more
action that `+' triggers; the section is identified by SECTION-KEY
stored as a text property on the button label."
  (when (and hidden (> hidden 0))
    (let ((label (propertize
                  (format "  … and %d more (+)" hidden)
                  'face 'shadow
                  'beads-dashboard-section-key section-key
                  ;; A thing (§5.4): TAB stops here, SPC shows more
                  ;; rows in place, like `+' and a click.
                  'beads-thing
                  (list :kind 'more
                        :toggle (lambda ()
                                  (beads-dashboard--bump-extra
                                   section-key
                                   beads-dashboard-section-batch))))))
      (beads-section--plain-button
       label
       ;; Lexical binding (declared at top of file) captures
       ;; SECTION-KEY directly — no `let' alias needed.
       (lambda ()
         (beads-dashboard--bump-extra
          section-key beads-dashboard-section-batch))))))

(defun beads-dashboard--limited-vstack (items render-fn
                                              &optional extra-rows
                                              section-key
                                              extra-leading-rows)
  "Render ITEMS via RENDER-FN respecting display limit + EXTRA-ROWS.
EXTRA-ROWS is nil, a non-negative integer (additional rows on top of
`beads-dashboard-section-limit'), or the symbol `all' (unlimited).
SECTION-KEY is stamped on the trailing `… and N more' button so a
click on it routes to the right section.
EXTRA-LEADING-ROWS, when non-nil, is a function called with the visible
items that returns a list of vnodes used in place of the per-item
mapcar — useful for grouped layouts that interleave header rows.
Per-item RENDER-FN is invoked as (funcall RENDER-FN ITEM SECTION-KEY)
so callers can stamp the section-key onto each row."
  (let* ((limit  (beads-dashboard--effective-display-limit extra-rows))
         (total  (length items))
         (visible (if (and limit (> total limit))
                      (seq-take items limit)
                    items))
         (rows (if extra-leading-rows
                   (funcall extra-leading-rows visible)
                 (mapcar (lambda (it) (funcall render-fn it section-key))
                         visible)))
         (more (beads-dashboard--more-line
                section-key
                (and limit (- total (length visible))))))
    (apply #'vui-vstack
           (append rows (when more (list more))))))

(defun beads-dashboard--unparsed-row (item &optional section-key)
  "Return a degraded vnode for a non-`beads-issue' ITEM.
Defensive fallback for `beads-dashboard--render-issue-list': a section
loader can hand back raw alists when its command lacks a `:result' type
\(the orphans-section crash, bde-4kgt).  Rather than let `oref' abort the
entire dashboard reconcile, render a single dimmed line naming the
offending element so the rest of the refresh survives.  SECTION-KEY,
when non-nil, is stamped so +/-/* still resolve the enclosing section."
  (let* ((ident (or (ignore-errors
                      (and (consp item)
                           (or (alist-get 'id item)
                               (alist-get 'issue_id item)
                               (alist-get 'title item))))
                    item))
         (text (format "%s" ident))
         (label (if (> (length text) 60)
                    (concat (substring text 0 57) "…")
                  text)))
    (vui-text (beads-dashboard--maybe-stamp
               (format "  ⚠ unparsed entry: %s" label)
               section-key)
              :face 'warning)))

(defun beads-dashboard--render-issue-list (issues &optional section-key extra-rows)
  "Return a vstack of issue line vnodes, one per ISSUES element.
Truncated to the section's effective display limit (computed from
`beads-dashboard-section-limit' plus EXTRA-ROWS), with a trailing
`… and N more' button when more rows are available.  Each row carries
SECTION-KEY as a `beads-dashboard-section-key' text property so the
load-more commands can resolve the enclosing section in O(1).

Each row also gets a trailing agent badge group built via
`beads-agent-display-format-issue-agents', so the dashboard shows
the same role icons as the issue list whenever an issue has a
focused agent session or a recent finished/failed outcome.

Elements that are not `beads-issue' instances degrade to
`beads-dashboard--unparsed-row' instead of signalling, so one section
fed raw data cannot abort the whole reconcile (bde-4kgt)."
  (beads-dashboard--limited-vstack
   issues
   (lambda (issue sk)
     ;; `cl-typep' (not `beads-issue-p') so beads-issue SUBCLASSES —
     ;; beads-orphan-issue, beads-blocked-issue — pass; the auto-generated
     ;; `beads-issue-p' only matches the exact class.  Total + safe on raw
     ;; alists, which fall through to the degraded row.
     (if (cl-typep issue 'beads-issue)
         (let* ((id (oref issue id))
                (agents (and id (beads-agent-display-format-issue-agents id))))
           (beads-section--issue-line-vnode
            issue
            (when sk (list 'beads-dashboard-section-key sk))
            agents))
       (beads-dashboard--unparsed-row issue sk)))
   extra-rows section-key))

(defun beads-dashboard--issue-not-blocker-p (issue)
  "Return non-nil when ISSUE is not actively blocked.
Filters statuses that the existing `beads-section' code excludes from
the blocked list (e.g., \"hooked\" / \"in_progress\")."
  (let ((status (oref issue status)))
    (not (member status (list "hooked" beads-status-in-progress)))))


;;; Stats Strip

(defun beads-dashboard--merge-ready-count (status ready &optional ready-ok)
  "Return a copy of STATUS with `ready_issues' set to READY's length.
STATUS is the `bd status --json' payload; READY the `bd ready --json'
payload.  READY-OK non-nil means the ready read succeeded (even when
READY is empty, which JSON decodes to nil).  When READY-OK is nil or
STATUS is not a list, STATUS is returned unchanged.  Pure: STATUS is
never mutated."
  (if (and ready-ok (listp status))
      (let ((copy (copy-tree status)))
        (let ((summary (alist-get 'summary copy)))
          (when (listp summary)
            (setf (alist-get 'ready_issues summary) (length ready))))
        copy)
    status))

(defun beads-dashboard--stats-loader (db-path)
  "Return a `vui-use-async' loader for the board's Stats section.
DB-PATH scopes the commands to a bead store (see
`beads-dashboard--make-loader').  The loader runs `bd status --json'
for the summary and `bd ready --json' for the Ready count, so the
Stats strip's Ready count agrees with the Ready section's list: the
two commands disagree on their own."
  (let ((status-cmd (beads-command-status :json t))
        (ready-cmd (beads-command-ready :json t)))
    (when db-path
      (oset status-cmd db db-path)
      (oset ready-cmd db db-path))
    (let ((status-key (if db-path (cons db-path '(stats)) '(stats)))
          (ready-key (if db-path (cons db-path '(stats-ready)) '(stats-ready))))
      (lambda (resolve reject)
        (let ((pending 2) (status nil) (ready nil) (ready-ok nil) (errors nil))
          (cl-labels ((settle ()
                        (when (zerop (setq pending (1- pending)))
                          (if (null status)
                              (funcall reject (or (car errors) "stats read failed"))
                            (funcall resolve
                                     (beads-dashboard--merge-ready-count
                                      status ready ready-ok))))))
            (condition-case err
                (beads-command-execute-async
                 status-cmd
                 (lambda (payload) (setq status payload) (settle))
                 (lambda (e) (push e errors) (settle))
                 :queue 'auto :cache-key status-key
                 :timeout beads-command-async-timeout)
              (error (push (error-message-string err) errors) (settle)))
            (condition-case err
                (beads-command-execute-async
                 ready-cmd
                 (lambda (payload) (setq ready payload ready-ok t) (settle))
                 (lambda (e) (push e errors) (settle))
                 :queue 'auto :cache-key ready-key
                 :timeout beads-command-async-timeout)
              (error (push (error-message-string err) errors) (settle)))))))))

(defun beads-dashboard--stats-button (label count filter-type face)
  "Return a clickable stats button.
LABEL is the visible text, COUNT the number it reports, FILTER-TYPE
the `beads-stats--open-filtered-list' selector to run on click, and
FACE its face."
  (vui-button label
    :face face
    :on-click (lambda () (beads-stats--open-filtered-list filter-type count))))

(defun beads-dashboard-render-stats (data)
  "Render the status section from DATA, the parsed `bd status' JSON.
DATA is an alist with a `summary' subobject and an optional
`recent_activity' subobject.  The counters are clickable and open the
matching filtered issue list, so this section — not a separate
command — is the single front door for the project snapshot.
Deferred is only shown when non-zero: most projects do not defer
work, and a permanent `Deferred 0' would just clutter the strip."
  (let* ((summary (cond
                   ((listp data) (alist-get 'summary data))
                   (t nil)))
         (activity (and (listp data) (alist-get 'recent_activity data)))
         (open     (or (alist-get 'open_issues summary) 0))
         (ready    (or (alist-get 'ready_issues summary) 0))
         (inprog   (or (alist-get 'in_progress_issues summary) 0))
         (blocked  (or (alist-get 'blocked_issues summary) 0))
         (deferred (or (alist-get 'deferred_issues summary) 0))
         (closed   (or (alist-get 'closed_issues summary) 0)))
    (vui-vstack
     :spacing 0
     (apply
      #'vui-hstack
      :spacing 2
      (delq
       nil
       (list
        (beads-dashboard--stats-button
         (format "Open %d" open) open 'open 'font-lock-keyword-face)
        (beads-dashboard--stats-button
         (format "Ready %d" ready) ready 'ready 'success)
        (beads-dashboard--stats-button
         (format "In-progress %d" inprog) inprog 'in-progress
         'font-lock-function-name-face)
        (beads-dashboard--stats-button
         (format "Blocked %d" blocked) blocked 'blocked 'warning)
        (when (> deferred 0)
          (beads-dashboard--stats-button
           (format "Deferred %d" deferred) deferred 'deferred
           'font-lock-comment-face))
        (beads-dashboard--stats-button
         (format "Closed %d" closed) closed 'closed 'shadow))))
     (when activity
       (vui-text
        (format (concat "Last %sh: %d commits · %d changes · "
                        "%d created · %d closed · %d reopened")
                (or (alist-get 'hours_tracked activity) 24)
                (or (alist-get 'commit_count activity) 0)
                (or (alist-get 'total_changes activity) 0)
                (or (alist-get 'issues_created activity) 0)
                (or (alist-get 'issues_closed activity) 0)
                (or (alist-get 'issues_reopened activity) 0))
        :face 'shadow)))))

;;; Attention: Stale and Orphans

(defun beads-dashboard--stale-loader (db-path &optional fetch-limit)
  "Return a loader for `bd stale --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
FETCH-LIMIT, when non-nil, is forwarded as `--limit' (0 = unlimited)."
  (beads-dashboard--make-loader
   (if fetch-limit
       (beads-command-stale :limit fetch-limit :json t)
     (beads-command-stale :json t))
   '(stale) db-path))

(defun beads-dashboard--orphans-loader (db-path)
  "Return a loader for `bd orphans --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
`bd orphans' has no `--limit'; truncation happens locally."
  (beads-dashboard--make-loader
   (beads-command-orphans :json t) '(orphans) db-path))

;;; In Flight

(defun beads-dashboard--in-flight-loader (db-path &optional fetch-limit)
  "Return a loader for in-progress issues.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
FETCH-LIMIT, when non-nil, is forwarded as `--limit' to `bd list'."
  (beads-dashboard--make-loader
   (if fetch-limit
       (beads-command-list :status beads-status-in-progress
                           :limit fetch-limit :json t)
     (beads-command-list :status beads-status-in-progress :json t))
   '(list in_progress) db-path))

(defun beads-dashboard-render-in-flight (issues &optional section-key extra-rows)
  "Render the In Flight section from ISSUES as a flat issue list.
SECTION-KEY is stamped on rows; EXTRA-ROWS controls the visible count."
  (beads-dashboard--render-issue-list issues section-key extra-rows))

;;; Ready

(defun beads-dashboard--ready-loader (db-path &optional fetch-limit)
  "Return a loader for `bd ready --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
FETCH-LIMIT, when non-nil, is forwarded as `--limit'.  Without this
`bd ready' defaults to --limit 100, which makes the section header's
\(N) count cap out at 100 even when more ready issues exist."
  (beads-dashboard--make-loader
   (if fetch-limit
       (beads-command-ready :limit fetch-limit :json t)
     (beads-command-ready :json t))
   '(ready) db-path))

(defun beads-dashboard-render-ready (issues &optional section-key extra-rows)
  "Render the Ready section from ISSUES, sorted by priority.
SECTION-KEY is stamped on rows; EXTRA-ROWS controls the visible count."
  (beads-dashboard--render-issue-list
   (seq-sort-by (lambda (i) (or (oref i priority) 99)) #'< issues)
   section-key extra-rows))

;;; Blocked

(defun beads-dashboard--blocked-loader (db-path)
  "Return a loader for `bd blocked --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
`bd blocked' has no `--limit'; truncation happens locally."
  (beads-dashboard--make-loader
   (beads-command-blocked :json t) '(blocked) db-path))

(defun beads-dashboard-render-blocked (issues &optional section-key extra-rows)
  "Render the Blocked section from ISSUES, filtering active work.
SECTION-KEY is stamped on rows; EXTRA-ROWS controls the visible count."
  (beads-dashboard--render-issue-list
   (seq-filter #'beads-dashboard--issue-not-blocker-p issues)
   section-key extra-rows))

;;; Recently Closed

(defun beads-dashboard--closed-loader (db-path &optional fetch-limit)
  "Return a loader for recently closed issues.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader').
`bd list --sort closed' already returns most-recent first.  FETCH-LIMIT,
when non-nil, is forwarded as `--limit'; otherwise a sensible default
\(25) is used so we never over-fetch closed history."
  (beads-dashboard--make-loader
   (beads-command-list :status beads-status-closed
                       :sort "closed"
                       :limit (or fetch-limit
                                  beads-dashboard-section-limit
                                  25)
                       :json t)
   '(list closed) db-path))

(defun beads-dashboard-render-closed (issues &optional section-key extra-rows)
  "Render the Recently Closed section from ISSUES.
The CLI already sorted by closed-at descending; we just trim to the
effective display limit and append a `… and N more' button when
truncated.  SECTION-KEY and EXTRA-ROWS thread through the standard
issue-list path."
  (beads-dashboard--render-issue-list issues section-key extra-rows))

;;; Epic Progress

(defun beads-dashboard--epic-loader (db-path)
  "Return a loader for `bd epic status --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader')."
  (beads-dashboard--make-loader
   (beads-command-epic-status :json t) '(epic-status) db-path))

(defun beads-dashboard-render-epic (data &optional section-key extra-rows)
  "Render the Epic Progress section from DATA.
DATA is a list of `beads-epic-status' instances; each carries an
`epic' slot (a `beads-issue') plus completion counters.  SECTION-KEY
is stamped on rows so load-more commands work here too; EXTRA-ROWS
controls the visible count."
  (cond
   ((null data)
    (beads-dashboard--empty-line "No epics open." section-key))
   ((listp data)
    (beads-dashboard--limited-vstack
     data
     (lambda (status sk) (beads-dashboard--epic-status-line-vnode status sk))
     extra-rows section-key))
   (t (vui-text (format "  %S" data) :face 'shadow))))

(defun beads-dashboard--epic-status-line-vnode (status &optional section-key)
  "Render one `beads-epic-status' STATUS as a clickable button line.
Includes the epic id, completion percentage, and title.  Carries the
`beads-section' text-property contract via `beads-section--propertize'
so RET/c/b/eldoc still work; SECTION-KEY, when non-nil, is stamped as
a `beads-dashboard-section-key' text property so the load-more
commands can resolve the enclosing section."
  (let* ((epic (and (slot-boundp status 'epic) (oref status epic)))
         (total (and (slot-boundp status 'total-children)
                     (oref status total-children)))
         (closed (and (slot-boundp status 'closed-children)
                      (oref status closed-children)))
         (pct (cond
               ((not (and (numberp total) (numberp closed) (> total 0))) 0)
               (t (round (* 100.0 (/ (float closed) total))))))
         (id (and epic (oref epic id)))
         (title (and epic (oref epic title))))
    (cond
     ((not epic) (vui-text "  (malformed epic-status entry)" :face 'shadow))
     (t
      (beads-section--plain-button
       (beads-section--propertize
        (format "  %-14s %3d%%  %d/%d  %s"
                (or id "?") pct (or closed 0) (or total 0)
                (or title ""))
        (beads-issue-section :issue epic)
        (when section-key
          (list 'beads-dashboard-section-key section-key)))
       (let ((eid id))
         (lambda () (beads-show eid))))))))

;;; Recent Changes (registry-provided baseline)

(defun beads-dashboard--recent-changes-loader ()
  "Return the dashboard async `:load' thunk for `recent-changes'.
Baseline over the existing `bd list' loader: the most recently
updated issues across every status, newest first, capped like the
other sections.  The command runs through
`beads-command-execute-async' (via `beads-dashboard--make-loader'), so
the global concurrency policy applies and a remote store never does
synchronous I/O at render time.  This is the reusable baseline the
registered `recent-changes' section starts from; a live/event-backed
loader can replace it by re-registering the same key."
  (beads-dashboard--make-loader
   (beads-command-list :all t
                       :sort "updated"
                       :limit (or beads-dashboard-section-limit 25)
                       :json t)
   '(list recent-changes)))

(defun beads-dashboard-render-recent-changes (issues &optional section-key extra-rows)
  "Render the registered `recent-changes' section from ISSUES.
SECTION-KEY defaults to `recent-changes' and EXTRA-ROWS is threaded
through so the rows keep the standard issue-row contract, the section
limit, and the trailing `… and N more' affordance.  Reuses the
existing issue-list renderer rather than a parallel dashboard."
  (beads-dashboard--render-issue-list
   (or issues '())
   (or section-key 'recent-changes)
   extra-rows))

(beads-section-register-dashboard
 'recent-changes "Recent changes"
 #'beads-dashboard--recent-changes-loader
 #'beads-dashboard-render-recent-changes)

;;; Federation

(defun beads-dashboard--federation-loader (db-path)
  "Return a loader for `bd federation status --json'.
DB-PATH scopes the command to a bead store (see
`beads-dashboard--make-loader')."
  (beads-dashboard--make-loader
   (beads-command-federation-status :json t) '(federation-status) db-path))

(defun beads-dashboard-render-federation (data)
  "Render the Federation section from DATA."
  (cond
   ((null data)
    ;; The federation renderer does not receive SECTION-KEY (federation
    ;; has no +/-/* load-more — `bd federation' has no --limit), so we
    ;; hardcode `federation' here to keep the empty-line stamped.  All
    ;; other sections thread the key through their renderer; if
    ;; federation ever grows load-more, swap this for a parameter.
    (beads-dashboard--empty-line "No federation peers." 'federation))
   ((listp data)
    (apply #'vui-vstack
           (mapcar
            (lambda (entry)
              (vui-text
               (format "  %s" (if (listp entry) (prin1-to-string entry) entry))))
            (if (listp (car-safe data)) data (list data)))))
   (t (vui-text (format "  %S" data) :face 'shadow))))

(provide 'beads-dashboard-sections)
;;; beads-dashboard-sections.el ends here
