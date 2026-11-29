;;; beads-dashboard.el --- Magit-idiomatic dashboard for beads -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `beads-dashboard' is a Magit-idiomatic project pulse buffer for the
;; beads issue tracker.  Sections (defined in
;; `beads-dashboard-sections.el') load asynchronously and are wrapped
;; in `vui-error-boundary' so a per-section failure never blanks the
;; dashboard.  See `beads-dashboard-mode-map' for the keymap.
;;
;; Live journal integration (WI-LIVE-11): when `beads-live' is loaded,
;; a dashboard attaches to its store's `bd events' stream on mount and
;; detaches on kill.  A debounced live batch re-renders the buffer in
;; place (a `:live-seq' bump, never a `:generation' bump, so no section
;; is re-fetched) and stamps a `◈' changed marker plus the
;; `beads-event-changed' face on rows touched within
;; `beads-live-change-window'.  The header and mode line carry the
;; `live'/`poll'/`partial' status chip; the 30s idle timer is retained
;; only as the poll/reconcile fallback.  Remote stores are not
;; auto-attached here because the capability probe would touch the
;; host at mount time (the render-guard contract); they fall back to
;; the existing timer until the remote live path is validated.

;;; Code:

(require 'eieio)
(require 'cl-lib)
(require 'vui)
(require 'beads-buffer)
(require 'beads-section)
(require 'beads-command)
(require 'beads-prefix)
(require 'beads-command-dep)
(require 'beads-dashboard-sections)
(require 'beads-agent-keys)

(declare-function beads-actions-claim "beads-actions")
(declare-function beads-show "beads-command-show")
(declare-function beads--get-database-path "beads-util")
(declare-function beads--project-root "beads-util")
(declare-function transient--prefix "transient")

;; Live journal integration (WI-LIVE-11).  `beads-live.el' is optional
;; at compile and load time so the dashboard stays standalone; every
;; call below is guarded by `fboundp'.
(declare-function beads-live-attach "beads-live"
                  (&optional buffer &rest args))
(declare-function beads-live-subscribe "beads-live" (fn &optional buffer))
(declare-function beads-live-header-string "beads-live" (&optional dir))
(declare-function beads-live-events-journal-enabled-p "beads-live"
                  (dir &optional refresh))
(declare-function beads-event-record-p "beads-types" (object))

;;; Variables

(defvar beads-dashboard--buffer-name "*beads-dashboard*"
  "Default buffer name when no project root is discoverable.")

(defcustom beads-dashboard-auto-refresh-interval 30
  "Seconds of Emacs idle time between auto-refresh ticks.
Auto-refresh is OFF by default and toggled with `r' in the dashboard."
  :type 'number
  :group 'beads)

(defcustom beads-dashboard-live-auto-attach t
  "Whether opening a dashboard attaches to its store's live journal.
When non-nil and `beads-live' is available, a local dashboard attaches
on mount and detaches on kill so journal records update it in place.
Remote stores are never auto-attached here: the synchronous capability
probe would touch the host at mount time, which the remote render guard
forbids.  Bind to nil in batch/tests that must not start a stream."
  :type 'boolean
  :group 'beads)

(defcustom beads-dashboard-default-collapsed
  '((federation . t))
  "Alist mapping section keys to t when they should default-collapsed.
Sections collapsed by default do not fetch their data until expanded.
Defaults expand every actionable section so the project pulse is
visible at a glance; only Federation (server-mode only) starts
collapsed because most projects do not use it."
  :type '(alist :key-type symbol :value-type boolean)
  :group 'beads)

(defcustom beads-dashboard-city nil
  "Name of the owning city to show in the dashboard header, or nil.
When nil, a dashboard opened for a Gas City store falls back to the
basename of the GC_CITY environment variable; otherwise the header
falls back to the resolved store path.  A caller can also scope a
board explicitly with the `:city' keyword of `beads-dashboard' (the
seam a city/rig integration uses to disambiguate two same-named rigs)."
  :type '(choice (const :tag "Resolve automatically" nil) string)
  :group 'beads)

(defvar beads-dashboard--visibility-cache nil
  "Session-scoped alist mapping project root -> collapsed alist.
Restored on buffer init so collapse state survives close-and-reopen.")

(defvar beads-dashboard--extra-cache nil
  "Session-scoped alist mapping project root -> extra-rows alist.
Each project's entry maps SECTION-KEY -> non-negative integer or the
symbol `all'.  Restored on buffer init so per-section `+'/`-'/`*'
overrides persist across `g' (soft refresh) and across
close-and-reopen.  `C-u g' (hard refresh) clears the project's entry.")

(defvar-local beads-dashboard--live-changed nil
  "Buffer-local hash-table mapping issue id -> changed-expiry float-time.
Populated from the store's `bd events' subscription while the
dashboard is attached, and consulted by
`beads-dashboard--apply-live-marks' to stamp the changed-row marker.")

(defvar-local beads-dashboard--live-subscription nil
  "Handle from `beads-live-subscribe' for this dashboard, or nil.
Killing the buffer unsubscribes through `beads-live-detach'.")

(defvar-local beads-dashboard--last-good-data nil
  "Buffer-local hash table mapping SECTION-KEY -> last good payload.
Powers stale-while-revalidate rendering: during a soft refresh the
section keeps the previously-fetched payload on screen until the new
fetch lands, avoiding a full `Loading…' flicker on agent state
changes.  Cleared by `beads-dashboard-hard-refresh' so the user can
force the loading skeleton back on demand.")

;;; Project Identity

(defun beads-dashboard--project-root ()
  "Return the canonical project root or nil.
Thin wrapper over `beads--project-root'; see it and
`beads-project-root-markers' for the detection details."
  (beads--project-root))

(defvar-local beads-dashboard--root nil
  "The project root this dashboard was opened for, resolved once at open.
Fold state, row overrides and refreshes key on it, so toggling a
section never walks the tree again (a synchronous TRAMP walk for a
remote store, dashboard-v3 §8.3 R2).")

(defvar-local beads-dashboard--city nil
  "Buffer-local owning city name for this dashboard, or nil.
Set at open from the `:city' keyword, `beads-dashboard-city' or the
GC_CITY environment variable, so the header can name the city without
resolving it on every vui reconcile.")

(defun beads-dashboard--current-root ()
  "Return this dashboard's root: the one cached at open, else resolved."
  (or beads-dashboard--root (beads-dashboard--project-root)))

(defun beads-dashboard--buffer-name-for (root)
  "Return the dashboard buffer name for project ROOT.
A remote ROOT is qualified with its TRAMP prefix
\(e.g. \"*beads-dashboard</ssh:user@example.com:|rig>*\") so a local
and a remote project with the same basename get distinct dashboards
instead of `get-buffer-create' silently reusing one for the other."
  (if root
      (let ((remote (file-remote-p root))
            (name (file-name-nondirectory (directory-file-name root))))
        (if remote
            (format "*beads-dashboard<%s|%s>*" remote name)
          (format "*beads-dashboard<%s>*" name)))
    beads-dashboard--buffer-name))

(defun beads-dashboard--load-visibility (root)
  "Return cached collapse alist for ROOT, falling back to defaults."
  (or (cdr (assoc root beads-dashboard--visibility-cache))
      (copy-alist beads-dashboard-default-collapsed)))

(defun beads-dashboard--save-visibility (root collapsed)
  "Persist COLLAPSED alist for project ROOT in the session cache."
  (when root
    (setf (alist-get root beads-dashboard--visibility-cache nil nil #'equal)
          collapsed)))

(defun beads-dashboard--load-extra (root)
  "Return cached extra-rows alist for ROOT, or nil for a fresh session."
  (cdr (assoc root beads-dashboard--extra-cache)))

(defun beads-dashboard--save-extra (root extra)
  "Persist EXTRA alist for project ROOT in the session cache.
Passing nil for EXTRA clears the entry — used by `C-u g' to reset
per-section load-more state."
  (when root
    (if extra
        (setf (alist-get root beads-dashboard--extra-cache nil nil #'equal)
              extra)
      (setf beads-dashboard--extra-cache
            (assoc-delete-all root beads-dashboard--extra-cache)))))

;;; Header / Modeline

(defun beads-dashboard--format-relative-time (epoch)
  "Format EPOCH (a `float-time' result) as a short relative timestamp."
  (when epoch
    (let* ((delta (- (float-time) epoch))
           (delta (max 0 (round delta))))
      (cond
       ((< delta 60) (format "%ds ago" delta))
       ((< delta 3600) (format "%dm ago" (/ delta 60)))
       (t (format "%dh ago" (/ delta 3600)))))))

(defun beads-dashboard--update-mode-line (buffer last-refresh policy
                                                 &optional auto-refresh
                                                 live-chip)
  "Refresh the modeline for BUFFER from LAST-REFRESH and POLICY.
AUTO-REFRESH is the current auto-refresh state — when non-nil the
strip ends with `· auto:on' so the user has a visible cue that the
idle timer is armed.  Omitted when auto-refresh is off to keep the
strip short on the common path.  LIVE-CHIP, when non-nil, is the
`beads-live-header-string' fragment appended so the live/poll/partial
state is visible from any window showing the dashboard."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((rel (or (beads-dashboard--format-relative-time last-refresh)
                      "never"))
             (backend (or (plist-get policy :backend) 'unknown))
             (mc (or (plist-get policy :max-concurrent)
                     (beads-command--policy-max-concurrent))))
        (setq mode-line-misc-info
              (list (format " · refreshed %s · dolt:%s · cap:%s%s%s"
                            rel backend mc
                            (if auto-refresh " · auto:on" "")
                            (if live-chip (format " · %s" live-chip) "")))))
      (force-mode-line-update))))

(defun beads-dashboard--city-from-root (root)
  "Return the city name owning ROOT, or nil.
ROOT is a city directory when it carries a `city.toml'; return its
basename.  A rig store inside a city walks up to the nearest ancestor
with a `city.toml'.  Remote or unreadable roots answer nil."
  (when (and (stringp root) (not (file-remote-p root)))
    (let ((dir (file-name-as-directory (expand-file-name root)))
          (found nil)
          (depth 0))
      (while (and (not found) (< depth 12))
        (if (file-exists-p (expand-file-name "city.toml" dir))
            (setq found dir)
          (let ((parent (file-name-directory (directory-file-name dir))))
            (if (or (null parent) (equal parent dir))
                (setq depth 12)
              (setq dir parent)
              (setq depth (1+ depth))))))
      (when found
        (file-name-nondirectory (directory-file-name found))))))

(defun beads-dashboard--resolve-city (&optional city root)
  "Return the owning city name to label a dashboard, or nil.
CITY (from `beads-dashboard's `:city' keyword) wins; then the city
that owns ROOT (a `city.toml' walk); then the `beads-dashboard-city'
defcustom; then the basename of the ambient GC_CITY environment
variable.  ROOT is the board's resolved project root, so a board
opened in another city's tree is not mislabeled with the ambient
`GC_CITY'.  Nil when no city is known, in which case the header falls
back to the resolved store path."
  (or (and (stringp city) (not (string-empty-p city)) city)
      (and root (beads-dashboard--city-from-root root))
      (and (stringp beads-dashboard-city)
           (not (string-empty-p beads-dashboard-city))
           beads-dashboard-city)
      (when-let* ((env (getenv "GC_CITY")))
        (let ((name (file-name-nondirectory (directory-file-name env))))
          (unless (string-empty-p name) name)))))

(defun beads-dashboard--header-vnode (root db)
  "Return the dashboard header vnode for project ROOT and DB path.
The owning city (when known) is shown in parentheses after the rig
name so a board is unambiguous across cities with a same-named rig;
without a city the resolved store path (DB) is shown instead.  A live
journal chip (from `beads-live-header-string') is appended when
`beads-live' is loaded and a stream covers ROOT."
  (let ((project-name (if root
                          (file-name-nondirectory (directory-file-name root))
                        "unknown"))
        (scope (or beads-dashboard--city
                   (beads-dashboard--resolve-city nil root))))
    (vui-hstack :spacing 0
      (vui-text "Beads-Dashboard" :face 'bold)
      (vui-text " — " :face 'shadow)
      (vui-text project-name :face 'font-lock-constant-face)
      (when-let* ((label (or scope db)))
        (vui-text (format " (%s)" label) :face 'shadow))
      (when-let* ((chip (beads-dashboard--live-chip)))
        (vui-text "  " :face 'shadow)
        (vui-text chip :face 'beads-events-status)))))

(defun beads-dashboard--footer-vnode ()
  "Return the dashboard footer vnode (key hints)."
  (vui-text
   (concat
    "KEYS: "
    (beads-help-hint
     "TAB/S-TAB next/prev" "SPC fold" "N/P section" "M-0..M-4 depth"
     "+/-/* rows" "g refresh" "c claim" "b blocker" "a agent"
     "RET visit" "q quit"))
   :face 'shadow))

(defun beads-dashboard--no-project-vnode ()
  "Return a one-line vnode shown when no beads project is discoverable.
The dashboard's per-section loaders all run `bd' from
`default-directory'; without a project root every loader fails with
the same `No such file or directory' message, so we short-circuit
and render this hint instead (see bde-w9xa)."
  (vui-vstack
    :spacing 1
    (vui-text "  No beads project found here." :face 'warning)
    (vui-text
     "  Run `M-x beads-init' in this directory, or visit a project that has a .beads/ folder."
     :face 'shadow)))

;;; Section Builder

(defun beads-dashboard--section (key title loader render-ready
                                     collapsed-alist generation
                                     buffer
                                     &rest plist)
  "Return a `beads-dashboard--section' vui-component vnode.
KEY is the symbolic section key (`stats', `in-flight', etc.) used as
the vnode `:key' for vui reconciliation, in `collapsed-alist' lookups,
and as part of the `:async-key' (combined with GENERATION so refresh
invalidates the cache).  TITLE is the heading.  LOADER is a function
of `(resolve reject)'.  RENDER-READY is called with the parsed data.
COLLAPSED-ALIST is the root component's collapse state.  BUFFER is
the dashboard buffer captured for the toggle callback.  PLIST
forwards `:icon', `:render-empty', `:render-error', `:force-render',
`:hide-count', `:extra-rows' (the latter is mixed into the
:async-key so pressing `+'/`-'/`*' invalidates the cached payload and
re-runs the loader with the new fetch limit), and `:db-path' (the
store this section's data came from — also mixed into the :async-key
so a buffer remounted for a different store, which can happen because
the buffer name keys only on the project-root basename, does not serve
the previous store's cached payload — see bde-jwxv)."
  (let ((collapsed (cdr (assq key collapsed-alist)))
        (extra-rows (plist-get plist :extra-rows))
        (db-path (plist-get plist :db-path)))
    (vui-component 'beads-dashboard--section
      :key key
      :title title
      :section-key key
      :icon (plist-get plist :icon)
      ;; EXTRA-ROWS is included in the async-key so a `+' press
      ;; (which raises the CLI fetch limit) invalidates the cache and
      ;; pulls the additional rows from bd.  DB-PATH is included so a
      ;; buffer remounted for a different store re-runs the loader
      ;; rather than serving the previous store's cached payload.
      ;; Folding never re-reads: the loader runs whether or not the
      ;; section is folded, and the key leaves `collapsed' out, so
      ;; unfolding shows the payload already loaded (§5.4).
      :async-key (list key generation db-path extra-rows)
      :load loader
      :render-ready render-ready
      :render-empty (plist-get plist :render-empty)
      :render-error (plist-get plist :render-error)
      :force-render (plist-get plist :force-render)
      :hide-count (plist-get plist :hide-count)
      :collapsed collapsed
      :on-toggle (beads-dashboard--make-toggle key buffer))))

(defun beads-dashboard--make-toggle (key buffer)
  "Return a click callback to toggle section KEY on BUFFER."
  (lambda ()
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((collapsed (beads-dashboard--root-state :collapsed))
               (now (cdr (assq key collapsed)))
               (next (cons (cons key (not now))
                           (assq-delete-all key collapsed))))
          (vui-set-state :collapsed next)
          (beads-dashboard--save-visibility
           (beads-dashboard--current-root) next))))))

(defun beads-dashboard--provider-vnodes (collapsed generation buffer db-path)
  "Return dashboard section vnodes for provider and registered sections.
Provider sections come from `beads-dashboard--provider-specs' (the
downstream hook) and registered dashboard sections from the shared
`beads-section' registry; both are collected by
`beads-dashboard--registry-provider-specs'.  COLLAPSED, GENERATION and
BUFFER are threaded to each section exactly as the built-in sections
receive them; DB-PATH scopes the async-key.  Each spec's loader is
wrapped by `beads-dashboard--provider-load' so a data-returning
provider resolves immediately while a registered async loader (the
`recent-changes' baseline) runs through `beads-command-execute-async'.
The empty hook and empty registry return nil, leaving the built-in
dashboard unchanged (standalone)."
  (mapcar (lambda (spec)
            (beads-dashboard--section
             (oref spec key) (oref spec title)
             (beads-dashboard--provider-load spec)
             (oref spec renderer)
             collapsed generation buffer
             :db-path db-path))
          (beads-dashboard--registry-provider-specs)))

;;; Root Component

(vui-defcomponent beads-dashboard--root
    (project-root db-path)
  "Root vui component for the beads dashboard.
PROJECT-ROOT keys the visibility cache and labels the header.
DB-PATH is resolved once at mount and threaded through so the
header does not stat the filesystem on every reconcile.
Sections receive collapse state as a prop because per-component
`:state' does not survive `vui-mount' reliably."
  :state ((collapsed (beads-dashboard--load-visibility project-root))
          (extra     (beads-dashboard--load-extra project-root))
          (auto-refresh nil)
          (last-refresh (float-time))
          (live-seq 0)
          (generation 0))
  :render
  (let ((buffer (current-buffer)))
    (vui-use-effect (auto-refresh)
      (when auto-refresh
        (let ((timer (run-with-idle-timer
                      beads-dashboard-auto-refresh-interval t
                      #'beads-dashboard--idle-refresh buffer)))
          (lambda () (when (timerp timer) (cancel-timer timer))))))
    (vui-use-effect (last-refresh auto-refresh live-seq)
      (beads-dashboard--update-mode-line
       buffer last-refresh beads-command--policy auto-refresh
       (beads-dashboard--live-chip))
      nil)
    (if (null project-root)
        ;; Short-circuit when invoked outside a beads project: render
        ;; one helpful message instead of fanning out N section loaders
        ;; that all fail with the same `No such file or directory'.
        ;; See bde-w9xa.
        (vui-vstack
          :spacing 1
          (beads-dashboard--header-vnode project-root db-path)
          (beads-dashboard--no-project-vnode)
          (beads-dashboard--footer-vnode))
    (vui-vstack
      :spacing 1
      (beads-dashboard--header-vnode project-root db-path)
      (beads-dashboard--section
       'stats "Stats"
       (beads-dashboard--stats-loader db-path)
       #'beads-dashboard-render-stats
       collapsed generation buffer
       :db-path db-path
       :icon "📊"
       :force-render t
       ;; Stats data is an alist, not a list of issues — `length' is meaningless.
       :hide-count t)
      ;; Recently Closed sits right under Stats so the first thing the
      ;; user sees is the project's most recent forward motion — a
      ;; daily feedback signal.  In-progress / Ready / Blocked /
      ;; Epic Progress follow as actionable work; hygiene buckets
      ;; (Stale, Orphans, Federation) sink to the bottom.
      (let ((rx (cdr (assq 'closed extra))))
        (beads-dashboard--section
         'closed "Recently Closed"
         (beads-dashboard--closed-loader
          db-path (beads-dashboard--effective-fetch-limit rx))
         (lambda (data) (beads-dashboard-render-closed data 'closed rx))
         collapsed generation buffer
         :db-path db-path
         :icon "📦"
         :extra-rows rx
         :render-empty
         (lambda (sk) (beads-dashboard--empty-line "Nothing closed yet." sk))))
      (let ((rx (cdr (assq 'in-flight extra))))
        (beads-dashboard--section
         'in-flight "In progress"
         (beads-dashboard--in-flight-loader
          db-path (beads-dashboard--effective-fetch-limit rx))
         (lambda (data) (beads-dashboard-render-in-flight data 'in-flight rx))
         collapsed generation buffer
         :db-path db-path
         :icon "🚧"
         :extra-rows rx
         :render-empty
         (lambda (sk) (beads-dashboard--empty-line "No work claimed." sk))))
      (let ((rx (cdr (assq 'ready extra))))
        (beads-dashboard--section
         'ready "Ready"
         (beads-dashboard--ready-loader
          db-path (beads-dashboard--effective-fetch-limit rx))
         (lambda (data) (beads-dashboard-render-ready data 'ready rx))
         collapsed generation buffer
         :db-path db-path
         :icon "✅"
         :extra-rows rx
         :render-empty
         (lambda (sk) (beads-dashboard--empty-line "Nothing ready." sk))))
      (let ((rx (cdr (assq 'blocked extra))))
        (beads-dashboard--section
         'blocked "Blocked"
         (beads-dashboard--blocked-loader db-path)
         (lambda (data) (beads-dashboard-render-blocked data 'blocked rx))
         collapsed generation buffer
         :db-path db-path
         :icon "🔒"
         :extra-rows rx))
      (let ((rx (cdr (assq 'epics extra))))
        (beads-dashboard--section
         'epics "Epic Progress"
         (beads-dashboard--epic-loader db-path)
         (lambda (data) (beads-dashboard-render-epic data 'epics rx))
         collapsed generation buffer
         :db-path db-path
         :icon "🎯"
         :extra-rows rx))
      (let ((rx (cdr (assq 'stale extra))))
        (beads-dashboard--section
         'stale "Stale open"
         (beads-dashboard--stale-loader
          db-path (beads-dashboard--effective-fetch-limit rx))
         (lambda (data)
           (beads-dashboard--render-issue-list (or data '()) 'stale rx))
         collapsed generation buffer
         :db-path db-path
         :icon "💤"
         :extra-rows rx))
      (let ((rx (cdr (assq 'orphans extra))))
        (beads-dashboard--section
         'orphans "Orphaned dependencies"
         (beads-dashboard--orphans-loader db-path)
         (lambda (data)
           (beads-dashboard--render-issue-list (or data '()) 'orphans rx))
         collapsed generation buffer
         :db-path db-path
         :icon "🩹"
         :extra-rows rx))
      (when (eq (plist-get beads-command--policy :backend) 'server)
        (beads-dashboard--section
         'federation "Federation"
         (beads-dashboard--federation-loader db-path)
         #'beads-dashboard-render-federation
         collapsed generation buffer
         :db-path db-path
         :icon "🌐"))
      (when-let* ((provider-vnodes
                   (beads-dashboard--provider-vnodes
                    collapsed generation buffer db-path)))
        (apply #'vui-vstack provider-vnodes))
      (beads-dashboard--footer-vnode)))))

;;; Refresh / Idle

(defun beads-dashboard--root-state (key)
  "Return the value of KEY in the dashboard root vui state, or nil."
  (and (beads-buffer-vui-root)
       (plist-get (vui-instance-state (beads-buffer-vui-root)) key)))

(defun beads-dashboard--bump (key value)
  "Apply VALUE to the root state slot KEY in the current buffer.
Skips the rerender when VALUE equals the current slot — guards against
no-op writes from idle ticks and back-to-back refreshes."
  (when (beads-buffer-vui-root)
    (let ((state (vui-instance-state (beads-buffer-vui-root))))
      (unless (equal (plist-get state key) value)
        (setf (vui-instance-state (beads-buffer-vui-root))
              (plist-put state key value))
        (vui--rerender-instance (beads-buffer-vui-root))))))

(defun beads-dashboard-refresh ()
  "Refresh stale dashboard sections by bumping the generation counter."
  (interactive)
  (when (eq major-mode 'beads-dashboard-mode)
    (beads-dashboard--bump :generation
                           (1+ (or (beads-dashboard--root-state :generation) 0)))
    (beads-dashboard--bump :last-refresh (float-time))
    (message "Beads-Dashboard refreshed.")))

(defun beads-dashboard-hard-refresh ()
  "Hard refresh: invalidate cache, re-probe policy, reset extras, re-fetch.
Resetting the per-section `+'/`-'/`*' overrides matches the semantics
of `C-u g' as a \"fresh dashboard\" gesture; soft `g'
\(`beads-dashboard-refresh') leaves them untouched.

The `derived-mode-p' guard exists so calling this from outside a
dashboard buffer (e.g. an `after-change-functions' hook or
`global-set-key' binding) still clears the single-flight cache and
re-probes the policy without raising on the missing root state."
  (interactive)
  (clrhash beads-command--single-flight)
  (when (derived-mode-p 'beads-dashboard-mode)
    (let ((root (beads-dashboard--current-root)))
      (beads-dashboard--save-extra root nil)
      (beads-dashboard--bump :extra nil))
    ;; Hard refresh = drop the stale-while-revalidate cache too so the
    ;; user sees the `Loading…' skeleton on demand.  Soft `g' keeps
    ;; the cache populated.
    (when (hash-table-p beads-dashboard--last-good-data)
      (clrhash beads-dashboard--last-good-data)))
  (beads-command--policy-probe
   (lambda (_p)
     (beads-dashboard-refresh))))

(defun beads-dashboard-toggle-auto-refresh ()
  "Toggle 30s idle auto-refresh for the current dashboard buffer."
  (interactive)
  (when (eq major-mode 'beads-dashboard-mode)
    (let ((cur (beads-dashboard--root-state :auto-refresh)))
      (beads-dashboard--bump :auto-refresh (not cur))
      (message "Beads-Dashboard auto-refresh: %s" (if cur "off" "on")))))

(defun beads-dashboard--idle-refresh (buffer)
  "Idle callback that refreshes BUFFER without preempting transients.
A `live' journal stream already updates the buffer in place, so the
timer is skipped in that state; it remains the poll/reconcile fallback
for a journal-off store (or one with no stream at all)."
  (when (and (buffer-live-p buffer)
             (not (bound-and-true-p transient--prefix)))
    (with-current-buffer buffer
      (when (and (eq major-mode 'beads-dashboard-mode)
                 (not (eq (plist-get (and (fboundp 'beads-live-status)
                                          (beads-live-status))
                                     :state)
                          'live)))
        (beads-dashboard-refresh)))))

;;; Live Journal Integration (WI-LIVE-11)

(defun beads-dashboard--live-window ()
  "Return the changed-row retention window in seconds.
Prefers the `beads-live-change-window' option and falls back to 30 so
the dashboard byte-compiles and tests before WI-LIVE-02 lands."
  (if (and (boundp 'beads-live-change-window)
           (numberp beads-live-change-window))
      beads-live-change-window
    30))

(defun beads-dashboard--live-remote-p ()
  "Return non-nil when this dashboard's store is remote.
Remote stores are not auto-attached: the synchronous capability probe
would touch the host at mount time (remote render-guard contract)."
  (let ((dir (or (and (bound-and-true-p beads-store-directory)
                      (stringp beads-store-directory)
                      (not (string-empty-p beads-store-directory))
                      beads-store-directory)
                 default-directory)))
    (and (stringp dir) (file-remote-p dir))))

(defun beads-dashboard--live-record (record)
  "Mark RECORD's issue as changed for `beads-live-change-window' seconds.
Runs as a `beads-live-subscribe' callback with the dashboard buffer
current, so it updates only that buffer's changed-id table."
  (when-let* ((tbl beads-dashboard--live-changed)
              (id (and (fboundp 'beads-event-record-p)
                       (beads-event-record-p record)
                       (condition-case nil
                           (oref record issue-id)
                         (error nil)))))
    (puthash id (+ (float-time) (beads-dashboard--live-window)) tbl)))

(defun beads-dashboard--live-changed-ids ()
  "Return the non-expired changed issue ids for this buffer.
Expired entries are pruned from the table as a side effect."
  (let ((now (float-time))
        (tbl beads-dashboard--live-changed)
        ids)
    (when (hash-table-p tbl)
      (maphash (lambda (id expiry)
                 (if (< expiry now)
                     (remhash id tbl)
                   (push id ids)))
               tbl))
    ids))

(defun beads-dashboard--live-chip ()
  "Return the live/poll status chip for this dashboard, or nil.
Pure and redisplay-safe; nil when `beads-live' is not loaded or no
stream covers the store."
  (when (fboundp 'beads-live-header-string)
    (condition-case nil
        (beads-live-header-string (beads-dashboard--current-root))
      (error nil))))

(defun beads-dashboard--apply-live-marks ()
  "Stamp the changed marker and face on rows changed within the window.
Idempotent: a row already marked is not re-marked.  Confined to the
current dashboard buffer and run after each in-place live rerender."
  (when (and beads-dashboard--live-changed
             (hash-table-p beads-dashboard--live-changed)
             (> (hash-table-count beads-dashboard--live-changed) 0))
    (let ((ids (beads-dashboard--live-changed-ids)))
      (when ids
        (let ((inhibit-read-only t))
          (with-silent-modifications
            (save-excursion
              (goto-char (point-min))
              (while (not (eobp))
                (let ((id (beads-dashboard--issue-id-at-line)))
                  (when (and id (member id ids))
                    (let ((beg (line-beginning-position))
                          (end (line-end-position)))
                      (add-face-text-property beg end 'beads-event-changed t)
                      (goto-char beg)
                      (unless (looking-at-p "◈")
                        (insert "◈ ")))))
                (forward-line 1)))))))))

(defun beads-dashboard--live-refresh ()
  "Re-render this dashboard in place after a debounced live batch.
Bumps the `:live-seq' state (never `:generation', so no section is
re-fetched) and re-stamps the changed-row markers."
  (when (derived-mode-p 'beads-dashboard-mode)
    (beads-dashboard--bump :live-seq
                           (1+ (or (beads-dashboard--root-state :live-seq) 0)))
    (beads-dashboard--apply-live-marks)))

(defun beads-dashboard--live-setup (buffer)
  "Attach BUFFER to its store's live journal and mark changed rows.
A no-op when `beads-live' is not loaded, when
`beads-dashboard-live-auto-attach' is nil, or for a remote store (the
capability probe would touch the host at mount time).  Subscribes once
per buffer so re-opening an attached dashboard does not duplicate the
subscription."
  (with-current-buffer buffer
    (unless (hash-table-p beads-dashboard--live-changed)
      (setq-local beads-dashboard--live-changed (make-hash-table :test 'equal)))
    (when (and beads-dashboard-live-auto-attach
               (not (beads-dashboard--live-remote-p))
               (fboundp 'beads-live-attach))
      (beads-live-attach buffer :kinds '(dashboard)
                         :refresh #'beads-dashboard--live-refresh)
      (when (and (fboundp 'beads-live-subscribe)
                 (not beads-dashboard--live-subscription))
        (setq-local beads-dashboard--live-subscription
                    (beads-live-subscribe #'beads-dashboard--live-record
                                          buffer))))))

;;; Section Toggle / Visibility Depth

(defconst beads-dashboard--header-glyph-re
  (regexp-opt (list beads-section-glyph-expanded
                    beads-section-glyph-collapsed))
  "Regexp matching the leading glyph on a section header line.")

(defun beads-dashboard--find-section-header (&optional pos)
  "Find the section header (widget) for the section containing POS.
POS defaults to point.  Returns a marker pointing at the header
button, or nil when none can be located."
  (save-excursion
    (when pos (goto-char pos))
    ;; Walk backwards line-by-line until the line starts with a
    ;; section glyph.  Stop if we wander past the buffer top.
    (forward-line 0)
    (let ((found nil))
      (while (and (not found) (not (bobp)))
        (if (looking-at beads-dashboard--header-glyph-re)
            (setq found (point-marker))
          (forward-line -1)))
      ;; Edge case: bobp with the very first line being a header.
      (when (and (not found) (looking-at beads-dashboard--header-glyph-re))
        (setq found (point-marker)))
      found)))

(defun beads-dashboard-toggle-section ()
  "Toggle the section enclosing point (Magit-style).

Walks backwards until a section header line (one starting with the
chevron glyph) is found, then activates the header widget on that
line, which fires its on-click handler and flips the root collapse
state for the section."
  (interactive)
  (let ((header (beads-dashboard--find-section-header)))
    (cond
     (header
      (let ((widget (save-excursion
                      (goto-char header)
                      ;; Walk forward on the same line to land on the
                      ;; header button (the glyph itself is just text).
                      (let ((eol (line-end-position))
                            (w nil))
                        (while (and (not w) (< (point) eol))
                          (setq w (widget-at (point)))
                          (unless w (forward-char 1)))
                        w))))
        (when widget
          (widget-apply widget :action))))
     ((widget-at (point))
      (widget-apply (widget-at (point)) :action)))))

;;; Navigation (Magit-idiomatic: n/p, M-n/M-p)

(defun beads-dashboard--header-line-p ()
  "Return non-nil when the current line begins with a section glyph."
  (save-excursion
    (forward-line 0)
    (looking-at beads-dashboard--header-glyph-re)))

(defun beads-dashboard--issue-line-p ()
  "Return non-nil when the current line carries a `beads-section' property.
The property is stamped on every issue/epic-status line by
`beads-section--issue-line-vnode' (and the dashboard's epic helper)."
  (save-excursion
    (forward-line 0)
    (let ((eol (line-end-position))
          (found nil))
      (while (and (not found) (< (point) eol))
        (when (get-text-property (point) 'beads-section)
          (setq found t))
        (forward-char 1))
      found)))

(defun beads-dashboard--selectable-line-p ()
  "Return non-nil when the current line is a section header or an issue line."
  (or (beads-dashboard--header-line-p)
      (beads-dashboard--issue-line-p)))

(defun beads-dashboard--move-to-line (predicate direction)
  "Move point to the start of the next line satisfying PREDICATE.
DIRECTION is +1 to move forward, -1 to move backward.  Stops at the
target line, leaving point on the first non-glyph character so RET
visit and SPC fold land on the widget.  Returns t when a line was
found, nil when point did not move."
  (let ((origin (point))
        (found nil))
    (forward-line direction)
    (while (and (not (if (> direction 0) (eobp) (bobp)))
                (not (funcall predicate)))
      (forward-line direction))
    (when (funcall predicate)
      (setq found t)
      (forward-line 0)
      ;; Skip past the leading chevron + space so widget-at works
      ;; immediately on the visible header text.
      (when (looking-at beads-dashboard--header-glyph-re)
        (skip-chars-forward
         (concat beads-section-glyph-expanded
                 beads-section-glyph-collapsed " ")))
      ;; For issue lines, jump to the first widget character on the line.
      (when (and (beads-dashboard--issue-line-p) (not (widget-at)))
        (let ((eol (line-end-position)))
          (while (and (not (widget-at)) (< (point) eol))
            (forward-char 1)))))
    (unless found (goto-char origin))
    found))

(defun beads-dashboard-next-item ()
  "Move to the next item — section header or issue line."
  (interactive)
  (or (beads-dashboard--move-to-line
       #'beads-dashboard--selectable-line-p +1)
      (user-error "No next item")))

(defun beads-dashboard-previous-item ()
  "Move to the previous item — section header or issue line."
  (interactive)
  (or (beads-dashboard--move-to-line
       #'beads-dashboard--selectable-line-p -1)
      (user-error "No previous item")))

(defun beads-dashboard-next-section ()
  "Move to the next section header, skipping past issue lines."
  (interactive)
  (or (beads-dashboard--move-to-line
       #'beads-dashboard--header-line-p +1)
      (user-error "No next section")))

(defun beads-dashboard-previous-section ()
  "Move to the previous section header, skipping past issue lines."
  (interactive)
  (or (beads-dashboard--move-to-line
       #'beads-dashboard--header-line-p -1)
      (user-error "No previous section")))

;;; Per-Section Load More

(defun beads-dashboard--section-key-on-line ()
  "Return the first non-nil `beads-dashboard-section-key' on the current line.
Scans from BOL to EOL and returns the first symbolic key it finds.
Returns nil when no row or header on the current line carries the
property — used by `beads-dashboard--section-at-point' as a more
forgiving lookup than reading the property exactly at point."
  (save-excursion
    (forward-line 0)
    (let ((eol (line-end-position))
          (key nil))
      (while (and (not key) (< (point) eol))
        (setq key (get-text-property (point) 'beads-dashboard-section-key))
        (unless key (forward-char 1)))
      key)))

(defun beads-dashboard--section-at-point ()
  "Return the symbolic section key for the section enclosing point.

Lookup is layered so the +/-/* commands work from anywhere in a
section:

  1. The `beads-dashboard-section-key' text property exactly at point
     (fast path — covers landing on a stamped widget).
  2. Any `beads-dashboard-section-key' property elsewhere on the
     current line — covers issue / epic rows where point sits in a
     gap, the empty-state / loading line, and the section header
     itself (the header label is stamped by
     `beads-dashboard--section-header').
  3. The same scan applied to the section header line found by
     walking backwards — covers truly blank lines between sections."
  (or (get-text-property (point) 'beads-dashboard-section-key)
      (beads-dashboard--section-key-on-line)
      (save-excursion
        (when-let* ((header (beads-dashboard--find-section-header)))
          (goto-char header)
          (beads-dashboard--section-key-on-line)))
      (user-error "Not inside a beads-dashboard section")))

(defun beads-dashboard--bump-extra (key delta-or-symbol)
  "Adjust the extra-rows entry for KEY and rerender.
DELTA-OR-SYMBOL is either an integer delta (positive or negative;
applied to the current count, floored at zero, which removes the
entry), the symbol `all' (set to the unlimited sentinel), or the
symbol `reset' (remove the entry entirely)."
  (let* ((extra (or (beads-dashboard--root-state :extra) '()))
         (cur   (cdr (assq key extra)))
         (next-val
          (pcase delta-or-symbol
            ('all 'all)
            ('reset nil)
            ((pred integerp)
             (let* ((base (cond ((eq cur 'all) 0)  ; `*' then `-' starts fresh
                                ((integerp cur) cur)
                                (t 0)))
                    (sum (+ base delta-or-symbol)))
               (if (<= sum 0) nil sum)))
            (_ (error "Beads-dashboard--bump-extra: unsupported %S"
                      delta-or-symbol))))
         (stripped (assq-delete-all key extra))
         (next (if next-val
                   (cons (cons key next-val) stripped)
                 stripped)))
    (beads-dashboard--bump :extra next)
    (beads-dashboard--save-extra
     (beads-dashboard--current-root) next)))

(defun beads-dashboard--issue-id-at-line ()
  "Return the issue id stamped via `beads-section' on the current line, or nil.
Scans the whole line so it catches the id no matter where in the
button label point sits."
  (save-excursion
    (forward-line 0)
    (let ((eol (line-end-position))
          (id nil))
      (while (and (not id) (< (point) eol))
        (when-let* ((sec (get-text-property (point) 'beads-section))
                    (issue (and (object-of-class-p sec 'beads-issue-section)
                                (slot-boundp sec 'issue)
                                (oref sec issue))))
          (setq id (and (slot-boundp issue 'id) (oref issue id))))
        (unless id (forward-char 1)))
      id)))

(defun beads-dashboard--goto-issue-line (issue-id)
  "Move point to the line whose `beads-section' stamp matches ISSUE-ID.
Returns t when found, nil when no such line exists in the buffer.
Leaves point past the leading indentation so the row's widget is
under point."
  (let ((target nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not target) (not (eobp)))
        (when (equal issue-id (beads-dashboard--issue-id-at-line))
          (setq target (point)))
        (unless target (forward-line 1))))
    (when target
      (goto-char target)
      (forward-line 0)
      (skip-chars-forward " ")
      t)))

(defun beads-dashboard--goto-section-header (section-key)
  "Move point to the header line of SECTION-KEY, returning t on success.
Lands past the chevron so the header widget is under point."
  (let ((target nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not target) (not (eobp)))
        (when (and (beads-dashboard--header-line-p)
                   (eq section-key
                       (beads-dashboard--section-key-on-line)))
          (setq target (point)))
        (unless target (forward-line 1))))
    (when target
      (goto-char target)
      (forward-line 0)
      (when (looking-at beads-dashboard--header-glyph-re)
        (skip-chars-forward
         (concat beads-section-glyph-expanded
                 beads-section-glyph-collapsed " ")))
      t)))

(defconst beads-dashboard--more-line-re
  "and [0-9]+ more (\\+)"
  "Regexp matching the distinctive suffix of a `… and N more (+)' row.
Single source of truth for the format produced by
`beads-dashboard--more-line'; update both together if the label
template ever changes.")

(defun beads-dashboard--more-line-text-p ()
  "Return non-nil when the current line's text matches the more-line format."
  (string-match-p beads-dashboard--more-line-re
                  (buffer-substring (line-beginning-position)
                                    (line-end-position))))

(defun beads-dashboard--on-more-line-p ()
  "Return non-nil when the current line is a `… and N more (+)' button.
A more-line is the only row that carries a
`beads-dashboard-section-key' property without a `beads-section'
issue object and whose text matches `beads-dashboard--more-line-re'."
  (save-excursion
    (forward-line 0)
    (and (beads-dashboard--section-key-on-line)
         (not (beads-dashboard--issue-id-at-line))
         (beads-dashboard--more-line-text-p))))

(defun beads-dashboard--goto-more-line (section-key)
  "Move point to the `… and N more' line for SECTION-KEY, returning t on hit."
  (let ((target nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not target) (not (eobp)))
        (when (and (eq section-key
                       (beads-dashboard--section-key-on-line))
                   (not (beads-dashboard--header-line-p))
                   (not (beads-dashboard--issue-id-at-line))
                   (beads-dashboard--more-line-text-p))
          (setq target (point)))
        (unless target (forward-line 1))))
    (when target
      (goto-char target)
      (forward-line 0)
      (skip-chars-forward " ")
      t)))

(defun beads-dashboard--restore-point (section-key issue-id on-more-line)
  "Best-effort re-anchor of point after a +/-/* rerender.

Priority order:
  1. ISSUE-ID line — only when the user was anchored to a specific
     issue/epic row.
  2. The `… and N more' line for SECTION-KEY — only when the user
     was on a more-line before the bump and a more-line still exists
     for that section after the bump (so successive `+' presses can
     be repeated by holding the same point).
  3. The SECTION-KEY header — last resort so the user always lands
     inside the section they acted on, never in a sibling section."
  (cond
   ((and issue-id (beads-dashboard--goto-issue-line issue-id)))
   ((and on-more-line (beads-dashboard--goto-more-line section-key)))
   (t (beads-dashboard--goto-section-header section-key))))

(defun beads-dashboard--with-point-restore (section-key thunk)
  "Capture point context, run THUNK, then re-anchor point inside SECTION-KEY.

The synchronous rerender driven by THUNK transitions the section
through a `Loading…' skeleton (the original issue rows briefly
disappear), so vui's path/index cursor-restore can land on a widget
in a sibling section.  We fight that by capturing the issue-id (or
\"was on more-line\" state) at point first, then re-anchoring after
the synchronous rerender, after a short timer (cached loads), and
after a longer timer (cold fetches).  Each retry is idempotent — if
point is already on the right line, the goto is a no-op.

Latency trade-off: the 0.5s retry covers a typical local `bd' CLI
fetch.  A cold fetch on a slow disk or huge repo (or remote Dolt)
can exceed that window; in that pathological case point may be left
on the loading-skeleton row until the user scrolls.  We do not chain
arbitrarily long retries because (a) it would keep idle CPU work
running long after the user has moved on, and (b) magit's
load-more-style flows have the same trade-off and we mirror it."
  (let ((issue-id (beads-dashboard--issue-id-at-line))
        (on-more-line (beads-dashboard--on-more-line-p))
        (buf (current-buffer)))
    (funcall thunk)
    ;; Synchronous re-anchor: we are still in the dashboard buffer.
    (beads-dashboard--restore-point section-key issue-id on-more-line)
    (cl-labels
        ((retry ()
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (when (derived-mode-p 'beads-dashboard-mode)
                 (beads-dashboard--restore-point
                  section-key issue-id on-more-line))))))
      ;; Cached-load path — async resolves on the next tick.
      (run-with-timer 0.05 nil #'retry)
      ;; Cold-load path — bd CLI typically returns within a second.
      (run-with-timer 0.5 nil #'retry))))

(defun beads-dashboard-load-more ()
  "Show `beads-dashboard-section-batch' more rows for the section at point.
Section is resolved via the `beads-dashboard-section-key' text
property at point or anywhere on the current line, falling back to
the section header.  Point is re-anchored after the rerender so it
stays on the same issue (or on the section header) instead of
jumping to a sibling section.  Persists across `g' refresh; reset by
`C-u g'."
  (interactive)
  (let ((key (beads-dashboard--section-at-point)))
    (beads-dashboard--with-point-restore
     key
     (lambda ()
       (beads-dashboard--bump-extra
        key beads-dashboard-section-batch)))))

(defun beads-dashboard-load-less ()
  "Hide `beads-dashboard-section-batch' rows for the section at point.
Floors at the default limit (clears the section's entry).  Point is
re-anchored after the rerender."
  (interactive)
  (let ((key (beads-dashboard--section-at-point)))
    (beads-dashboard--with-point-restore
     key
     (lambda ()
       (beads-dashboard--bump-extra
        key (- beads-dashboard-section-batch))))))

(defun beads-dashboard-load-all ()
  "Show every available row for the section at point.
Bumps the underlying CLI fetch limit to 0 (unlimited per `bd' CLI
semantics) so the section header shows the true count rather than the
CLI's default cap.  Point is re-anchored after the rerender."
  (interactive)
  (let ((key (beads-dashboard--section-at-point)))
    (beads-dashboard--with-point-restore
     key
     (lambda ()
       (beads-dashboard--bump-extra key 'all)))))

(defun beads-dashboard--set-depth (n)
  "Show only N levels deep, expanding the first N section groups."
  (let* ((order '(stats closed in-flight ready blocked epics stale orphans federation))
         (visible (seq-take order n))
         (next (mapcar
                (lambda (k)
                  (cons k (not (memq k visible))))
                order)))
    (beads-dashboard--bump :collapsed next)
    (beads-dashboard--save-visibility
     (beads-dashboard--current-root) next)))

(defun beads-dashboard-depth-1 ()
  "Show only the top-level sections."
  (interactive) (beads-dashboard--set-depth 1))

(defun beads-dashboard-depth-2 ()
  "Show top two levels of sections."
  (interactive) (beads-dashboard--set-depth 2))

(defun beads-dashboard-depth-3 ()
  "Show top three levels of sections."
  (interactive) (beads-dashboard--set-depth 3))

(defun beads-dashboard-depth-4 ()
  "Show top four levels of sections."
  (interactive) (beads-dashboard--set-depth 4))

(defun beads-dashboard-depth-all ()
  "Expand every section.
The natural inverse of \\[beads-dashboard-depth-1] (`M-1' shows only
the first); since the dashboard has more sections (9) than depth
keys (M-1..M-4 only cover the first 4), this gives the user a
one-shot way to expand everything without unfolding each section by hand."
  (interactive)
  ;; `most-positive-fixnum' is well above any plausible section count
  ;; and avoids hard-coding the order length here.  `seq-take' clamps
  ;; gracefully when N exceeds the list length.
  (beads-dashboard--set-depth most-positive-fixnum))

;;; Mode

(defvar-keymap beads-dashboard-mode-map
  :parent beads-section-mode-map
  "g"   #'beads-dashboard-refresh-dispatch
  "r"   #'beads-dashboard-toggle-auto-refresh
  "c"   #'beads-dashboard-claim-at-point
  "b"   #'beads-dashboard-jump-to-blocker
  "n"   #'beads-dashboard-next-item
  "p"   #'beads-dashboard-previous-item
  "N"   #'beads-dashboard-next-section
  "P"   #'beads-dashboard-previous-section
  "M-n" #'beads-dashboard-next-section
  "M-p" #'beads-dashboard-previous-section
  ;; Bind both `RET' (TTY/C-m) and `<return>' (GUI) so visit fires in
  ;; both terminal and windowed Emacs.
  "RET"      #'beads-dashboard-visit-at-point
  "<return>" #'beads-dashboard-visit-at-point
  "M-1" #'beads-dashboard-depth-1
  "M-2" #'beads-dashboard-depth-2
  "M-3" #'beads-dashboard-depth-3
  "M-4" #'beads-dashboard-depth-4
  "M-0" #'beads-dashboard-depth-all
  ;; Per-section row-count overrides.  `-' shadows the parent map's
  ;; `negative-argument' inside dashboard mode only — no dashboard
  ;; command takes a numeric prefix, so the binding is unambiguous.
  "+"   #'beads-dashboard-load-more
  "-"   #'beads-dashboard-load-less
  "*"   #'beads-dashboard-load-all
  ;; Share the `a' prefix with list/show modes; the issue at point is
  ;; resolved via the section text-property branch of
  ;; `beads-agent--detect-issue-id'.
  "a"   beads-agent-prefix-map
  "q"   #'quit-window)

;; TAB/S-TAB move by thing, SPC folds, ? dispatches, C-c b is reserved
;; for extensions (dashboard-v3 §5.4, design.md §3.3).  Installed here
;; too, not only inherited: vui binds <tab> in a parent map.
(beads-mode--install-navigation-keys beads-dashboard-mode-map)

(defun beads-dashboard-refresh-dispatch (&optional arg)
  "Refresh the dashboard.  With prefix ARG, do a hard refresh.

`g'      → `beads-dashboard-refresh' (TTL-aware soft refresh)
`C-u g'  → `beads-dashboard-hard-refresh' (clear cache + re-probe policy)"
  (interactive "P")
  (if arg (beads-dashboard-hard-refresh) (beads-dashboard-refresh)))

(define-derived-mode beads-dashboard-mode beads-section-mode "Beads-Dashboard"
  "Major mode for the Magit-idiomatic beads dashboard.

Derived from `beads-section-mode' so the existing `beads-section'
text-property contract is preserved (RET to visit, eldoc, etc.).

Long issue titles are truncated rather than wrapped so each issue
stays on a single row when the buffer is shown in a narrow window
\(e.g. a side-by-side `C-x 3' split).  Toggle per-buffer with
\\[toggle-truncate-lines]; eldoc-on-hover still shows full titles.

\\{beads-dashboard-mode-map}"
  :interactive nil
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'beads-dashboard--revert)
  (setq-local mode-line-misc-info nil)
  (setq-local beads-dashboard--last-good-data
              (make-hash-table :test 'equal)))

(defun beads-dashboard--revert (_ignore _noconfirm)
  "Revert the dashboard buffer (no-prompt revert hook)."
  (beads-dashboard-refresh))

;;; Issue Actions

(defun beads-dashboard-claim-at-point ()
  "Claim the issue at point in the dashboard.

`beads-actions-claim' is a zero-argument interactive command that
discovers the issue via `beads-issue-at-point' (which itself looks
up the `beads-section' text-property contract that our issue lines
honour)."
  (interactive)
  (cond
   ((fboundp 'beads-actions-claim)
    (call-interactively #'beads-actions-claim))
   ((beads-section-issue-id-at-point)
    (message "beads-actions-claim not available; issue at point: %s"
             (beads-section-issue-id-at-point)))
   (t (user-error "No issue at point"))))

(declare-function beads-command-dep-list "beads-command-dep")

(defun beads-dashboard--blocker-of (deps)
  "Return the first blocker from DEPS, a list of `beads-dependency' instances.
A blocker is a non-closed dependency with type=blocks (parent-child
links are structural, not blocking).  Prefers in-progress deps over
plain open ones so the user lands on the active blocker.  Returns nil
when no blocker exists."
  (let* ((blocking (seq-filter
                    (lambda (d)
                      (and (slot-boundp d 'type)
                           (equal (oref d type) beads-dep-blocks)
                           (slot-boundp d 'status)
                           (not (equal (oref d status) beads-status-closed))))
                    deps))
         (in-progress (seq-find
                       (lambda (d)
                         (equal (oref d status) beads-status-in-progress))
                       blocking)))
    (or in-progress (car blocking))))

(defun beads-dashboard-jump-to-blocker ()
  "Jump to the active blocker of the issue at point.

Runs `bd dep list <id> --json' asynchronously, picks the first
non-closed `blocks'-type dependency (preferring in-progress), and
opens it via `beads-show'.  Falls back to visiting the original
issue when no blocker exists.  Errors are reported via `message'."
  (interactive)
  (let ((id (beads-section-issue-id-at-point)))
    (cond
     ((not id) (user-error "No issue at point"))
     (t
      (let ((cmd (beads-command-dep-list :issue-id id :json t)))
        (beads-command-execute-async
         cmd
         (lambda (deps)
           (if-let* ((blocker (beads-dashboard--blocker-of deps)))
               (beads-show (oref blocker depends-on-id))
             (message "No active blocker for %s; visiting issue." id)
             (beads-show id)))
         (lambda (err)
           (message "Could not resolve blocker: %s"
                    (if (consp err) (car err) err))
           (beads-show id))
         :timeout beads-command-async-timeout))))))

(defun beads-dashboard-visit-at-point ()
  "Visit the issue at point, or activate the widget under point.

Issue lines are vui-buttons whose `:on-click' opens the issue via
`beads-show'.  When point lands on whitespace inside a button or on
a section header, fall back to the widget at point so RET still
does something sensible."
  (interactive)
  (cond
   ((beads-section-issue-id-at-point)
    (beads-show (beads-section-issue-id-at-point)))
   ((widget-at (point))
    (widget-apply (widget-at (point)) :action))
   (t (user-error "No issue or button at point"))))

;;; Agent State Hook Integration

;; Defined in `beads-agent-backend.el'.  Forward-declared so the
;; dashboard byte-compiles without pulling in the agent subsystem.
(defvar beads-agent-state-change-hook)

(defun beads-dashboard--on-agent-state-change (_action _session)
  "Refresh every live dashboard buffer after an agent state change.
ACTION and SESSION are provided by `beads-agent-state-change-hook'.
Called when an agent is started, stopped, finished, or failed so the
In-progress section (and any agent-badge group on issue rows) reflects
the new state without the user having to press \\[beads-dashboard-refresh]."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (with-current-buffer buffer
                 (derived-mode-p 'beads-dashboard-mode)))
      (with-current-buffer buffer
        (condition-case nil
            (beads-dashboard-refresh)
          (error nil))))))

(add-hook 'beads-agent-state-change-hook
          #'beads-dashboard--on-agent-state-change t)

;;; Entry Point

;;;###autoload
(cl-defun beads-dashboard (&key directory city)
  "Open or refresh the Magit-idiomatic beads dashboard for this project.

With DIRECTORY non-nil, scope the board to the bead store at DIRECTORY
instead of resolving from `default-directory'.  This is the explicit
replacement for binding `default-directory' around a `beads-dashboard'
call; the project root and database path are both resolved relative to
DIRECTORY, and the buffer's bd calls run with --directory
\(`beads-store-directory').  Existing zero-argument callers are
unaffected.

With CITY non-nil, name that owning city in the header (see
`beads-dashboard-city'); this is the seam a city/rig integration uses
to disambiguate two cities that carry a same-named rig.

Without DIRECTORY, a call from the menu of `project-switch-project'
opens the board of the chosen project, not of the current buffer."
  (interactive)
  (let* ((store (beads-store-resolve directory))
         (default-directory (or store
                                (beads-prefix-invocation-directory)))
         ;; A remote explicit store is its own root: no VC/marker
         ;; walk, which is synchronous TRAMP I/O (§12 B3).
         (root (if (and store (file-remote-p store))
                   store
                 (beads-dashboard--project-root)))
         (buf-name (beads-dashboard--buffer-name-for root))
         (buf (get-buffer-create buf-name))
         ;; The db path is display metadata and a directory scan; a
         ;; remote store's bd finds its database from --directory.
         (db (unless (file-remote-p default-directory)
               (ignore-errors (beads--get-database-path)))))
    (with-current-buffer buf
      (unless (eq major-mode 'beads-dashboard-mode)
        (beads-dashboard-mode))
      ;; Scope every bd call of the board (loaders, refreshes, actions)
      ;; to the explicit store, see `beads-store-directory'.
      ;; A remote board without an explicit store is scoped to the
      ;; root it resolved: bd gets --directory instead of the database
      ;; path, which is not looked up remotely (a directory scan).
      (setq-local beads-store-directory
                  (or store (and root (file-remote-p root) root)))
      (setq-local beads-dashboard--root root)
      (setq-local beads-dashboard--city
                  (or city (beads-dashboard--resolve-city nil root))))
    ;; Probe the policy lazily (cached after first run).
    (unless beads-command--policy
      (beads-command--policy-probe (lambda (_p) (ignore))))
    (with-current-buffer buf
      (vui-mount
       (vui-component 'beads-dashboard--root
                      :project-root root
                      :db-path db)
       (buffer-name)))
    ;; Attach to the store's live journal after mount, so `◈' changed
    ;; rows and the header chip have a root instance to update.
    (beads-dashboard--live-setup buf)
    (pop-to-buffer buf)))

;;;###autoload
(defun beads ()
  "Open the beads board.

The primary entry point of beads.el: opens the full board
\(`beads-dashboard').  Press `?' inside the buffer for the
`beads-dispatch' menu."
  (interactive)
  (funcall #'beads-dashboard))

;;;###autoload
(defun beads-dashboard-status (&optional directory)
  "Open the beads board with point on its Stats section.

`bd status' is rendered as the board's Stats section, so this is the
single front door for the project snapshot; the standalone
`beads-stats' buffer is retired.  DIRECTORY scopes the board exactly
like `beads-dashboard'."
  (interactive)
  (beads-dashboard :directory directory)
  (when (eq major-mode 'beads-dashboard-mode)
    (beads-dashboard--goto-section-header 'stats)))

(provide 'beads-dashboard)
;;; beads-dashboard.el ends here
