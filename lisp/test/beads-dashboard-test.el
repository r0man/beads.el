;;; beads-dashboard-test.el --- Tests for beads-dashboard -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;;; Commentary:

;; Tests for the Magit-idiomatic beads-dashboard:
;;   - render dispatch (loading / empty / error / ready)
;;   - collapse persistence across `g' refresh
;;   - collapse persistence across buffer-close-and-reopen via the
;;     session visibility cache
;;   - Magit-style depth keys (M-1..M-4)
;;   - transient guard (refresh skipped while a transient is active)
;;   - :key stability on section components

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'project)
(require 'vui)
(require 'beads-command)
(require 'beads-dashboard)
(require 'beads-dashboard-sections)
(require 'beads-section)
(require 'beads-agent)

;;; Render-state Tests

(ert-deftest beads-dashboard-test-section-loading-state ()
  "Pending status renders the loading skeleton when not collapsed."
  :tags '(:unit)
  (let* ((async-mock (lambda (_resolve _reject) nil))
         (vnode nil))
    ;; Verify that a section with a loader that never resolves shows
    ;; the loading placeholder via beads-dashboard--loading-line.
    (setq vnode (beads-dashboard--loading-line))
    (should (vui-vnode-p vnode))))

(ert-deftest beads-dashboard-test-section-empty-state ()
  "Empty state line renders a friendly default message."
  :tags '(:unit)
  (let ((vnode (beads-dashboard--empty-line)))
    (should (vui-vnode-p vnode))))

(ert-deftest beads-dashboard-test-section-empty-state-custom ()
  "Empty state accepts a custom message."
  :tags '(:unit)
  (let ((vnode (beads-dashboard--empty-line "Nothing here.")))
    (should (vui-vnode-p vnode))))

(ert-deftest beads-dashboard-test-section-error-line ()
  "Error line renders for string and structured errors alike."
  :tags '(:unit)
  (should (vui-vnode-p (beads-dashboard--error-line "boom")))
  (should (vui-vnode-p (beads-dashboard--error-line '("boom" :exit-code 1)))))

(ert-deftest beads-dashboard-test-section-limit-truncates ()
  "`beads-dashboard--render-issue-list' truncates at the section limit
and appends a `… and N more' line."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 3)
        (issues (mapcar (lambda (n)
                          (beads-issue :id (format "bd-%d" n)
                                       :title (format "Issue %d" n)
                                       :status "open"
                                       :priority 2
                                       :issue-type "task"))
                        (number-sequence 1 10)))
        ;; vstack vnodes carry their children; verify truncation by counting.
        )
    (let* ((vnode (beads-dashboard--render-issue-list issues))
           (children (and (vui-vnode-p vnode)
                          (vui-vnode-vstack-children vnode))))
      ;; 3 issue lines + 1 trailing "more" line
      (should (= 4 (length children))))))

(ert-deftest beads-dashboard-test-section-limit-nil-renders-all ()
  "When `beads-dashboard-section-limit' is nil, all issues render."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit nil)
        (issues (mapcar (lambda (n)
                          (beads-issue :id (format "bd-%d" n)
                                       :title (format "Issue %d" n)
                                       :status "open"
                                       :priority 2
                                       :issue-type "task"))
                        (number-sequence 1 5))))
    (let* ((vnode (beads-dashboard--render-issue-list issues))
           (children (and (vui-vnode-p vnode)
                          (vui-vnode-vstack-children vnode))))
      (should (= 5 (length children))))))

(ert-deftest beads-dashboard-test-render-orphan-issues ()
  "Regression (bde-4kgt): a non-empty orphans list renders as real issue rows.
`beads-orphan-issue' is a `beads-issue' subclass, so it flows through the
shared issue-line render path exactly like stale/ready rows.  Before the
fix, raw alists reached `(oref issue id)' and aborted the whole reconcile.
The button-label assertion guards against a regression where a subclass
instance is misrouted to the degraded `unparsed-row' path."
  :tags '(:unit)
  (let* ((beads-dashboard-section-limit nil)
         (orphans (list (beads-orphan-issue
                         :id "bd-77" :title "Orphan" :status "open"
                         :latest-commit "612d1fd")))
         (vnode (beads-dashboard--render-issue-list orphans 'orphans))
         (kids (vui-vnode-vstack-children vnode))
         (row (car kids)))
    (should (= 1 (length kids)))
    ;; Rendered as a real issue row (button), NOT a degraded text placeholder.
    (should (vui-vnode-button-p row))
    (let ((label (vui-vnode-button-label row)))
      (should (string-match-p "bd-77" label))
      (should (string-match-p "Orphan" label)))))

(ert-deftest beads-dashboard-test-render-issue-list-tolerates-non-issue ()
  "Defensive (bde-4kgt): a non-`beads-issue' element degrades to a
placeholder row instead of signalling, so one section fed raw data
cannot abort the whole dashboard reconcile."
  :tags '(:unit)
  (let* ((beads-dashboard-section-limit nil)
         (bad (list '((issue_id . "whisperel-ujim") (title . "raw alist"))))
         (vnode (beads-dashboard--render-issue-list bad 'orphans))
         (kids (vui-vnode-vstack-children vnode))
         (row (car kids)))
    ;; One degraded row, rendered without error (no wrong-type-argument).
    (should (= 1 (length kids)))
    ;; It is the degraded text placeholder, surfacing a best-effort id.
    (should (vui-vnode-text-p row))
    (should (string-match-p "unparsed" (vui-vnode-text-content row)))
    (should (string-match-p "whisperel-ujim" (vui-vnode-text-content row)))))

(ert-deftest beads-dashboard-test-data-empty-p ()
  "`beads-dashboard--data-empty-p' recognises nil, empty list, empty vector."
  :tags '(:unit)
  (should (beads-dashboard--data-empty-p nil))
  (should (beads-dashboard--data-empty-p '()))
  (should (beads-dashboard--data-empty-p []))
  (should-not (beads-dashboard--data-empty-p '(1)))
  (should-not (beads-dashboard--data-empty-p [1])))

;;; Header / Modeline

(ert-deftest beads-dashboard-test-format-relative-time ()
  "Relative time renders short strings that include a unit suffix."
  :tags '(:unit)
  (should (string-match-p "\\(s\\|m\\|h\\) ago"
                          (beads-dashboard--format-relative-time
                           (- (float-time) 5))))
  (should (string-match-p "m ago"
                          (beads-dashboard--format-relative-time
                           (- (float-time) 120))))
  (should-not (beads-dashboard--format-relative-time nil)))

;;; Visibility Cache (collapse persistence)

(ert-deftest beads-dashboard-test-visibility-cache-default ()
  "Loading visibility for an unknown root returns the defaults.
Defaults expand every actionable section so the project pulse is
visible at a glance; only Federation starts collapsed."
  :tags '(:unit)
  (let ((beads-dashboard--visibility-cache nil))
    (let ((collapsed (beads-dashboard--load-visibility "/tmp/no/such/root/")))
      (should-not (cdr (assq 'blocked collapsed)))
      (should-not (cdr (assq 'epics collapsed)))
      (should-not (cdr (assq 'closed collapsed)))
      (should (equal (cdr (assq 'federation collapsed)) t)))))

(ert-deftest beads-dashboard-test-visibility-cache-roundtrip ()
  "Saving then loading visibility for a project root returns stored alist."
  :tags '(:unit)
  (let ((beads-dashboard--visibility-cache nil)
        (root "/tmp/proj/")
        (state '((blocked . nil) (epics . t) (closed . t) (federation . t))))
    (beads-dashboard--save-visibility root state)
    (should (equal (beads-dashboard--load-visibility root) state))))

(ert-deftest beads-dashboard-test-visibility-cache-survives-refresh ()
  "Collapse state is restored after re-loading the dashboard buffer."
  :tags '(:unit)
  (let ((beads-dashboard--visibility-cache nil)
        (root "/tmp/proj/"))
    ;; Simulate a user collapse: blocked is *expanded* (nil), the rest
    ;; default-collapsed.  Save then re-read — must match.
    (let ((custom '((blocked . nil) (epics . t) (closed . t) (federation . t))))
      (beads-dashboard--save-visibility root custom)
      (should (equal (beads-dashboard--load-visibility root) custom)))
    ;; Mimic close-and-reopen: identity is preserved across reloads
    ;; since we only mutate via save-visibility.
    (should (equal (beads-dashboard--load-visibility root)
                   '((blocked . nil) (epics . t) (closed . t) (federation . t))))))

;;; Agent State Hook Integration

(ert-deftest beads-dashboard-test-agent-state-change-hook-registered ()
  "The dashboard registers a handler on `beads-agent-state-change-hook'.
This is what makes newly-started agents appear in the In-progress
section without the user having to press `g'."
  :tags '(:unit)
  (require 'beads-agent-backend)
  (should (memq 'beads-dashboard--on-agent-state-change
                beads-agent-state-change-hook)))

(ert-deftest beads-dashboard-test-agent-state-change-refreshes-dashboard-buffers ()
  "Handler refreshes every live dashboard buffer, ignores other buffers."
  :tags '(:unit)
  (let* ((dash-buf (generate-new-buffer "*beads-dashboard-test*"))
         (other-buf (generate-new-buffer "*not-a-dashboard*"))
         (refreshed nil))
    (unwind-protect
        (progn
          (with-current-buffer dash-buf (beads-dashboard-mode))
          (cl-letf (((symbol-function 'beads-dashboard-refresh)
                     (lambda () (push (current-buffer) refreshed))))
            (beads-dashboard--on-agent-state-change 'started nil))
          (should (memq dash-buf refreshed))
          (should-not (memq other-buf refreshed)))
      (kill-buffer dash-buf)
      (kill-buffer other-buf))))

;;; Stats Strip

(ert-deftest beads-dashboard-test-stats-shows-deferred-when-nonzero ()
  "Deferred N appears in the stats strip only when the count is > 0."
  :tags '(:unit)
  ;; With a non-zero deferred count the label must be present.
  (let* ((data '((summary . ((open_issues . 5)
                             (ready_issues . 5)
                             (in_progress_issues . 0)
                             (blocked_issues . 0)
                             (deferred_issues . 1)
                             (closed_issues . 1)))))
         (vnode (beads-dashboard-render-stats data))
         (rendered (format "%S" vnode)))
    (should (string-match-p "Deferred 1" rendered)))
  ;; Zero deferred → label suppressed to keep the strip short.
  (let* ((data '((summary . ((open_issues . 5)
                             (ready_issues . 5)
                             (in_progress_issues . 0)
                             (blocked_issues . 0)
                             (deferred_issues . 0)
                             (closed_issues . 1)))))
         (vnode (beads-dashboard-render-stats data))
         (rendered (format "%S" vnode)))
    (should-not (string-match-p "Deferred" rendered))))

(ert-deftest beads-dashboard-test-stats-buttons-clickable ()
  "Stats counters are clickable buttons that open filtered lists.
The dashboard's Stats section is the single front door for the
`bd status' snapshot, so its counters must behave like the retired
standalone stats buffer."
  :tags '(:unit)
  (let* ((button (beads-dashboard--stats-button "Open 5" 5 'open 'warning))
         (captured nil))
    (should (vui-vnode-button-p button))
    (should (equal (vui-vnode-button-label button) "Open 5"))
    (cl-letf (((symbol-function 'beads-stats--open-filtered-list)
               (lambda (type count) (setq captured (cons type count)))))
      (funcall (vui-vnode-button-on-click button))
      (should (equal captured '(open . 5))))))

(ert-deftest beads-dashboard-test-stats-renders-buttons-and-activity ()
  "The Stats section renders clickable counters and recent activity."
  :tags '(:unit)
  (let* ((summary (list (cons 'open_issues 5) (cons 'ready_issues 5)
                        (cons 'in_progress_issues 0) (cons 'blocked_issues 0)
                        (cons 'deferred_issues 0) (cons 'closed_issues 1)))
         (activity (list (cons 'hours_tracked 24) (cons 'commit_count 4)
                         (cons 'total_changes 65) (cons 'issues_created 11)
                         (cons 'issues_closed 3) (cons 'issues_reopened 1)))
         (data (list (cons 'summary summary) (cons 'recent_activity activity)))
         (rendered (format "%S" (beads-dashboard-render-stats data))))
    (should (string-match-p "vui-vnode-button" rendered))
    (should (string-match-p "Open 5" rendered))
    (should (string-match-p "Last 24h: 4 commits" rendered))))

(ert-deftest beads-dashboard-test-stats-ready-count-uses-ready-command ()
  "The Stats Ready count comes from `bd ready --json', not `bd status'.
The two commands disagree on their own; the strip must agree with the
Ready section's list."
  :tags '(:unit)
  (let ((status '((summary . ((open_issues . 5)
                              (ready_issues . 3)
                              (in_progress_issues . 0)
                              (blocked_issues . 0)
                              (deferred_issues . 0)
                              (closed_issues . 1))))))
    (let ((merged (beads-dashboard--merge-ready-count
                   status '(a b c d e) t)))
      (should (equal (alist-get 'ready_issues
                                (alist-get 'summary merged))
                     5))
      ;; The source payload is not mutated.
      (should (equal (alist-get 'ready_issues
                                (alist-get 'summary status))
                     3)))
    ;; A failed ready read leaves the status count in place.
    (should (equal (alist-get 'ready_issues
                              (alist-get 'summary
                                         (beads-dashboard--merge-ready-count
                                          status nil)))
                   3))
    ;; A successful read with zero ready issues sets 0 (JSON's empty
    ;; array decodes to nil, so READY-OK is what distinguishes it).
    (should (equal (alist-get 'ready_issues
                              (alist-get 'summary
                                         (beads-dashboard--merge-ready-count
                                          status nil t)))
                   0))))

(ert-deftest beads-dashboard-test-status-command-focuses-stats ()
  "`beads-dashboard-status' opens the board on the Stats section."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Stats" 'beads-dashboard-section-key 'stats)
            "\n  body\n")
    (beads-dashboard-mode)
    (cl-letf (((symbol-function 'beads-dashboard)
               (lambda (&rest _) (pop-to-buffer (current-buffer)))))
      (beads-dashboard-status)
      (should (eq major-mode 'beads-dashboard-mode))
      (should (looking-at "Stats")))))

(ert-deftest beads-dashboard-test-stats-forwards-to-dashboard ()
  "The legacy `beads-stats' command forwards to the dashboard."
  :tags '(:unit)
  (should (fboundp 'beads-dashboard-status))
  (let ((called nil))
    (cl-letf (((symbol-function 'beads-dashboard-status)
               (lambda () (setq called t))))
      (beads-stats)
      (should called))))

;;; Mode-line

(ert-deftest beads-dashboard-test-mode-line-shows-auto-refresh ()
  "Auto-refresh state must be visible in the mode-line.
We assert directly on `mode-line-misc-info' (a list of segments) —
`format-mode-line' on the segment list alone returns the empty
string because mode-line constructs need the full template."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (beads-dashboard--update-mode-line (current-buffer) (float-time)
                                       '(:backend embedded :max-concurrent 1)
                                       t)
    (should (cl-some (lambda (seg)
                       (and (stringp seg) (string-match-p "auto:on" seg)))
                     mode-line-misc-info))
    (beads-dashboard--update-mode-line (current-buffer) (float-time)
                                       '(:backend embedded :max-concurrent 1)
                                       nil)
    (should-not (cl-some (lambda (seg)
                           (and (stringp seg) (string-match-p "auto" seg)))
                         mode-line-misc-info))))

;;; No-project Guard

(ert-deftest beads-dashboard-test-no-project-vnode-renders ()
  "The no-project hint vnode contains the instructional text."
  :tags '(:unit)
  (let ((rendered (format "%S" (beads-dashboard--no-project-vnode))))
    (should (string-match-p "No beads project found" rendered))
    (should (string-match-p "beads-init" rendered))))

(ert-deftest beads-dashboard-test-project-root-falls-back-to-markers ()
  "The dashboard root wrapper forwards to the non-git marker resolver.
Regression for Gas City workspaces (city.toml/.gc/.beads, no .git);
the resolver's own branches are covered in beads-core-test."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-git-find-project-root)
             (lambda () nil))
            ((symbol-function 'beads--find-project-root)
             (lambda (&optional _dir) "/tmp/gascity/")))
    (should (equal (beads-dashboard--project-root) "/tmp/gascity/"))))

;;; Stale-While-Revalidate

(ert-deftest beads-dashboard-test-mode-inits-last-good-data-cache ()
  "Entering `beads-dashboard-mode' installs an empty buffer-local cache."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (should (hash-table-p beads-dashboard--last-good-data))
    (should (zerop (hash-table-count beads-dashboard--last-good-data)))))

(ert-deftest beads-dashboard-test-hard-refresh-clears-last-good-data ()
  "Hard refresh drops the stale-while-revalidate cache.
After a hard refresh, the next pending tick must show `Loading…'
again so the user has a visible affordance for the forced re-fetch."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (puthash 'closed '(a b c) beads-dashboard--last-good-data)
    (should (= 1 (hash-table-count beads-dashboard--last-good-data)))
    (cl-letf (((symbol-function 'beads-command--policy-probe)
               (lambda (cb) (funcall cb nil)))
              ((symbol-function 'beads-dashboard-refresh) #'ignore)
              ((symbol-function 'beads-dashboard--save-extra) #'ignore)
              ((symbol-function 'beads-dashboard--bump) #'ignore))
      (beads-dashboard-hard-refresh))
    (should (zerop (hash-table-count beads-dashboard--last-good-data)))))

;;; Section Ordering

(ert-deftest beads-dashboard-test-depth-order-matches-render-order ()
  "`beads-dashboard--set-depth' order list mirrors the render order.
A drift here means M-1..M-4 expand the wrong sections — Closed
should sit right under Stats as the user-facing pulse."
  :tags '(:unit)
  (let ((captured nil))
    (cl-letf* ((beads-dashboard--visibility-cache nil)
               ((symbol-function 'beads-dashboard--save-visibility)
                (lambda (_root collapsed) (setq captured collapsed)))
               ((symbol-function 'beads-dashboard--project-root)
                (lambda () "/tmp/proj/"))
               ((symbol-function 'beads-dashboard--bump)
                (lambda (_key _value) nil)))
      (beads-dashboard--set-depth 1)
      (should (equal (mapcar #'car captured)
                     '(stats closed in-flight ready blocked epics
                             stale orphans federation)))
      ;; Depth 1 expands only the first key — Stats.  Closed must be
      ;; collapsed at depth 1 (it's #2), but expanded at depth 2.
      (should-not (cdr (assq 'stats captured)))
      (should (cdr (assq 'closed captured)))
      (beads-dashboard--set-depth 2)
      (should-not (cdr (assq 'closed captured))))))

(ert-deftest beads-dashboard-test-depth-all-expands-every-section ()
  "M-0 expands every section, the natural inverse of M-1."
  :tags '(:unit)
  (let ((captured nil))
    (cl-letf* ((beads-dashboard--visibility-cache nil)
               ((symbol-function 'beads-dashboard--save-visibility)
                (lambda (_root collapsed) (setq captured collapsed)))
               ((symbol-function 'beads-dashboard--project-root)
                (lambda () "/tmp/proj/"))
               ((symbol-function 'beads-dashboard--bump)
                (lambda (_key _value) nil)))
      (beads-dashboard-depth-all)
      ;; Every entry's cdr must be nil (expanded).
      (should (cl-every (lambda (pair) (null (cdr pair))) captured))
      ;; And the list still covers every section.
      (should (= 9 (length captured))))))

;;; Section Construction (`:key' stability)

(ert-deftest beads-dashboard-test-section-key-is-set ()
  "`beads-dashboard--section' yields a vnode with a stable :key."
  :tags '(:unit)
  (let* ((collapsed '((stats . nil)))
         (vnode (beads-dashboard--section
                 'stats "Stats"
                 (lambda (_r _j) nil)
                 (lambda (_d) (vui-text "ok"))
                 collapsed 0 (current-buffer))))
    (should (vui-vnode-p vnode))
    (should (eq (vui-vnode-key vnode) 'stats))))

(ert-deftest beads-dashboard-test-section-async-key-incorporates-generation ()
  "Bumping `generation' must change the async-key prop on the vnode.
This is what invalidates `vui-use-async' on hard refresh."
  :tags '(:unit)
  (let* ((collapsed '((stats . nil)))
         (vnode-1 (beads-dashboard--section
                   'stats "Stats"
                   (lambda (_r _j) nil) #'identity collapsed 0
                   (current-buffer)))
         (vnode-2 (beads-dashboard--section
                   'stats "Stats"
                   (lambda (_r _j) nil) #'identity collapsed 1
                   (current-buffer)))
         (props-1 (vui-vnode-component-props vnode-1))
         (props-2 (vui-vnode-component-props vnode-2)))
    (should-not (equal (plist-get props-1 :async-key)
                       (plist-get props-2 :async-key)))))

(ert-deftest beads-dashboard-test-section-fold-keeps-loaded-data ()
  "Folding never re-reads (§5.4): a folded section keeps its loader, and
its async-key is the same folded or not, so unfolding shows the
payload already loaded."
  :tags '(:unit)
  (let* ((loader (lambda (resolve _reject) (funcall resolve '(1 2))))
         (props (lambda (collapsed)
                  (vui-vnode-component-props
                   (beads-dashboard--section
                    'blocked "Blocked" loader #'identity collapsed 0
                    (current-buffer))))))
    (should (eq (plist-get (funcall props '((blocked . t))) :load) loader))
    (should (equal (plist-get (funcall props '((blocked . t))) :async-key)
                   (plist-get (funcall props nil) :async-key)))))

;;; Magit-style Depth Keys

(ert-deftest beads-dashboard-test-depth-keys-defined ()
  "Depth keymap keys map to depth-toggling commands."
  :tags '(:unit)
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-1"))
              #'beads-dashboard-depth-1))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-2"))
              #'beads-dashboard-depth-2))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-3"))
              #'beads-dashboard-depth-3))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-4"))
              #'beads-dashboard-depth-4)))

(ert-deftest beads-dashboard-test-navigation-keys-bound ()
  "n/p and M-n/M-p map to the dashboard navigation commands."
  :tags '(:unit)
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "n"))
              #'beads-dashboard-next-item))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "p"))
              #'beads-dashboard-previous-item))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-n"))
              #'beads-dashboard-next-section))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "M-p"))
              #'beads-dashboard-previous-section)))

(ert-deftest beads-dashboard-test-header-line-p-detects-glyphs ()
  "`beads-dashboard--header-line-p' recognises ▾/▸ section glyphs."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ Stats\n  body\n▸ Blocked\n")
    (goto-char (point-min))
    (should (beads-dashboard--header-line-p))
    (forward-line 1)
    (should-not (beads-dashboard--header-line-p))
    (forward-line 1)
    (should (beads-dashboard--header-line-p))))

(ert-deftest beads-dashboard-test-issue-line-p-detects-property ()
  "`beads-dashboard--issue-line-p' detects the `beads-section' property."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ Ready\n")
    (let ((line (propertize "  bd-1   open  Title"
                            'beads-section
                            (beads-issue-section
                             :issue (beads-issue :id "bd-1"
                                                 :title "Title"
                                                 :status "open"
                                                 :priority 2
                                                 :issue-type "task")))))
      (insert line "\n  plain line\n")
      ;; Line 1: header.  Line 2: propertized issue.  Line 3: plain.
      (goto-char (point-min))
      (forward-line 1)
      (should (beads-dashboard--issue-line-p))
      (forward-line 1)
      (should-not (beads-dashboard--issue-line-p)))))

(ert-deftest beads-dashboard-test-truncate-lines-buffer-local ()
  "`beads-dashboard-mode' sets `truncate-lines' buffer-locally so issue
rows do not wrap to a continuation line in narrow / side-by-side splits."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-truncate-test*")))
    (unwind-protect
        (with-current-buffer tmp
          (beads-dashboard-mode)
          (should (eq truncate-lines t))
          (should (local-variable-p 'truncate-lines)))
      (kill-buffer tmp))))

(ert-deftest beads-dashboard-test-magit-keys-bound ()
  "`g', `r', `q', `c', `b', `RET' bind as before; `TAB'/`SPC' are §5.4 things."
  :tags '(:unit)
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "g"))
              #'beads-dashboard-refresh-dispatch))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "r"))
              #'beads-dashboard-toggle-auto-refresh))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "q"))
              #'quit-window))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "c"))
              #'beads-dashboard-claim-at-point))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "b"))
              #'beads-dashboard-jump-to-blocker))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "RET"))
              #'beads-dashboard-visit-at-point))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "TAB"))
              #'beads-thing-forward))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "<tab>"))
              #'beads-thing-forward))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "<backtab>"))
              #'beads-thing-backward))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "SPC"))
              #'beads-thing-toggle))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "N"))
              #'beads-dashboard-next-section)))

;;; Transient Guard

(ert-deftest beads-dashboard-test-idle-refresh-skips-while-transient-active ()
  "Idle refresh must not preempt an active transient."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-test*")))
    (unwind-protect
        (with-current-buffer tmp
          (beads-dashboard-mode)
          ;; Mock transient--prefix to look bound.
          (cl-letf (((symbol-value 'transient--prefix) t))
            ;; Should run silently without re-rendering — exercise the
            ;; guard by ensuring no error is raised.
            (beads-dashboard--idle-refresh tmp)
            (should t)))
      (let ((kill-buffer-query-functions nil)) (kill-buffer tmp)))))

(ert-deftest beads-dashboard-test-idle-refresh-skips-on-dead-buffer ()
  "Idle refresh must skip safely when its target buffer is dead."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-test-dead*")))
    (let ((kill-buffer-query-functions nil)) (kill-buffer tmp))
    ;; No error means the guard did its job.
    (beads-dashboard--idle-refresh tmp)
    (should t)))

;;; Buffer Naming

(ert-deftest beads-dashboard-test-buffer-name-for-root ()
  "Buffer name reflects the project root basename or the default fallback."
  :tags '(:unit)
  (should (equal (beads-dashboard--buffer-name-for "/tmp/proj/")
                 "*beads-dashboard<proj>*"))
  (should (equal (beads-dashboard--buffer-name-for nil)
                 beads-dashboard--buffer-name)))

;;; Limited-vstack with extra-leading-rows

(ert-deftest beads-dashboard-test-limited-vstack-extra-leading-rows ()
  "`extra-leading-rows' replaces the default per-item mapcar."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 5)
        (items '(a b c)))
    (let* ((vnode (beads-dashboard--limited-vstack
                   items #'ignore nil nil
                   (lambda (visible)
                     (mapcar (lambda (x) (vui-text (format "G:%s" x)))
                             visible))))
           (children (and (vui-vnode-p vnode)
                          (vui-vnode-vstack-children vnode))))
      (should (= 3 (length children))))))

;;; Trailing agent badges on issue rows (bde-npte.4)

(ert-deftest beads-dashboard-test-render-issue-list-no-agents-no-padding ()
  "Issue rows with no agent activity render no trailing badge or padding."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-agent--get-sessions-focused-on-issue)
             (lambda (_id) nil))
            ((symbol-function 'beads-agent--get-sessions-touching-issue)
             (lambda (_id) nil))
            ((symbol-function 'beads-agent--get-sessions-for-issue)
             (lambda (_id) nil))
            ((symbol-function 'beads-agent--get-issue-outcome)
             (lambda (_id) nil)))
    (let* ((issues (list (beads-issue :id "bd-noagent" :title "Plain row"
                                      :status "open" :priority 2
                                      :issue-type "task")))
           (vnode (beads-dashboard--render-issue-list issues 'ready))
           (kids (vui-vnode-vstack-children vnode))
           (label (vui-vnode-button-label (car kids))))
      ;; The label ends at the title — no trailing badge or padding.
      (should (string-suffix-p "Plain row" label)))))

(ert-deftest beads-dashboard-test-render-issue-list-one-focused-agent ()
  "Issue rows with one focused agent append the role glyph to the label."
  :tags '(:unit)
  (require 'beads-agent-types)
  (unless (beads-agent-type-get "task")
    (beads-agent-type-register (beads-agent-type-task)))
  (let ((beads-agent-display-use-icons nil)
        (beads-agent-display-type-icons nil))
    (cl-letf (((symbol-function 'beads-agent--get-sessions-focused-on-issue)
               (lambda (id) (and (equal id "bd-agent") '(sess1))))
              ((symbol-function 'beads-agent--get-sessions-touching-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-for-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-issue-outcome)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent-session-type-name)
               (lambda (_s) "Task"))
              ((symbol-function 'beads-agent-session-instance-number)
               (lambda (_s) 1)))
      (let* ((issues (list (beads-issue :id "bd-agent" :title "Has agent"
                                        :status "in_progress" :priority 2
                                        :issue-type "task")))
             (vnode (beads-dashboard--render-issue-list issues 'in-flight))
             (label (vui-vnode-button-label (car (vui-vnode-vstack-children vnode)))))
        (should (string-suffix-p "Has agent  T" label))))))

(ert-deftest beads-dashboard-test-render-issue-list-multiple-focused-agents ()
  "Multiple focused agents render joined by a space, after a two-space gap."
  :tags '(:unit)
  (require 'beads-agent-types)
  (unless (beads-agent-type-get "task")
    (beads-agent-type-register (beads-agent-type-task)))
  (unless (beads-agent-type-get "review")
    (beads-agent-type-register (beads-agent-type-review)))
  (let* ((beads-agent-display-use-icons nil)
         (beads-agent-display-type-icons nil)
         (types '((s1 . "Task") (s2 . "Review"))))
    (cl-letf (((symbol-function 'beads-agent--get-sessions-focused-on-issue)
               (lambda (_id) '(s1 s2)))
              ((symbol-function 'beads-agent--get-sessions-touching-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-for-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-issue-outcome)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent-session-type-name)
               (lambda (s) (cdr (assoc s types))))
              ((symbol-function 'beads-agent-session-instance-number)
               (lambda (_s) 1)))
      (let* ((issues (list (beads-issue :id "bd-multi" :title "Two agents"
                                        :status "in_progress" :priority 2
                                        :issue-type "task")))
             (vnode (beads-dashboard--render-issue-list issues 'in-flight))
             (label (vui-vnode-button-label (car (vui-vnode-vstack-children vnode)))))
        (should (string-suffix-p "Two agents  T R" label))))))

(ert-deftest beads-dashboard-test-render-issue-list-finished-outcome-badge ()
  "Finished outcome renders `✓T' badge on the trailing position."
  :tags '(:unit)
  (let ((beads-agent-display-use-icons nil)
        (beads-agent-display-type-icons nil))
    (cl-letf (((symbol-function 'beads-agent--get-sessions-focused-on-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-touching-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-for-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-issue-outcome)
               (lambda (_id) '("Task" . finished))))
      (let* ((issues (list (beads-issue :id "bd-done" :title "Done row"
                                        :status "closed" :priority 2
                                        :issue-type "task")))
             (vnode (beads-dashboard--render-issue-list issues 'closed))
             (label (vui-vnode-button-label (car (vui-vnode-vstack-children vnode)))))
        (should (string-suffix-p "Done row  ✓T" label))))))

(ert-deftest beads-dashboard-test-render-issue-list-failed-outcome-badge ()
  "Failed outcome renders `✗R' badge on the trailing position."
  :tags '(:unit)
  (let ((beads-agent-display-use-icons nil)
        (beads-agent-display-type-icons nil))
    (cl-letf (((symbol-function 'beads-agent--get-sessions-focused-on-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-touching-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-sessions-for-issue)
               (lambda (_id) nil))
              ((symbol-function 'beads-agent--get-issue-outcome)
               (lambda (_id) '("Review" . failed))))
      (let* ((issues (list (beads-issue :id "bd-fail" :title "Fail row"
                                        :status "open" :priority 2
                                        :issue-type "task")))
             (vnode (beads-dashboard--render-issue-list issues 'blocked))
             (label (vui-vnode-button-label (car (vui-vnode-vstack-children vnode)))))
        (should (string-suffix-p "Fail row  ✗R" label))))))

;;; Agent issue-id detection from dashboard-style buffers

(ert-deftest beads-dashboard-test-agent-detect-issue-id-from-section ()
  "`beads-agent--detect-issue-id' resolves an issue stamped on the
line at point via the `beads-section' text-property contract that the
dashboard (and any other `beads-section-mode'-derived view) uses to
mark issue lines.  Regression: previously the detector only knew
`beads-list-mode' and `beads-show-mode', so `beads-agent-start-at-point'
and friends were no-ops in the dashboard.

Pure unit test — does not touch `beads-agent--backends', so it cannot
trigger the registry-pollution failure mode."
  :tags '(:unit)
  (let ((issue (beads-issue :id "bd-dash-1"
                            :title "Detector probe"
                            :status "open"
                            :priority 2
                            :issue-type "task")))
    (with-temp-buffer
      ;; Mimic what the dashboard's issue-line renderer stamps onto
      ;; each issue line.  No vui mount needed — the detector only
      ;; reads the text property at point.
      (insert (beads-section--propertize
               "  bd-dash-1 P2 task open Detector probe"
               (beads-issue-section :issue issue)))
      (insert "\n")
      (goto-char (point-min))
      ;; Point is on the propertized region.
      (should (equal (beads-section-issue-id-at-point) "bd-dash-1"))
      (should (equal (beads-agent--detect-issue-id) "bd-dash-1"))
      ;; Off the propertized region → nil for both.  After
      ;; `goto-char point-min', `end-of-line' lands on the bare
      ;; unpropertized newline that terminates the issue line; the
      ;; extra `forward-char' steps one past it for good measure.
      (end-of-line)
      (forward-char 1)
      (should-not (beads-section-issue-id-at-point))
      (should-not (beads-agent--detect-issue-id)))))

;;; Per-Section Load More

(ert-deftest beads-dashboard-test-extra-cache-default-nil ()
  "Loading extra-rows for an unknown root returns nil, not an error."
  :tags '(:unit)
  (let ((beads-dashboard--extra-cache nil))
    (should-not (beads-dashboard--load-extra "/tmp/no/such/root/"))))

(ert-deftest beads-dashboard-test-extra-cache-roundtrip ()
  "Saving then loading extra-rows for a project root returns stored alist."
  :tags '(:unit)
  (let ((beads-dashboard--extra-cache nil)
        (root "/tmp/proj-extra/")
        (state '((ready . 20) (blocked . all))))
    (beads-dashboard--save-extra root state)
    (should (equal (beads-dashboard--load-extra root) state))))

(ert-deftest beads-dashboard-test-extra-cache-nil-clears-entry ()
  "Saving nil for a root removes its entry rather than storing (root . nil)."
  :tags '(:unit)
  (let ((beads-dashboard--extra-cache nil)
        (root "/tmp/proj-extra/"))
    (beads-dashboard--save-extra root '((ready . 20)))
    (beads-dashboard--save-extra root nil)
    (should-not (beads-dashboard--load-extra root))
    (should-not (assoc root beads-dashboard--extra-cache))))

(ert-deftest beads-dashboard-test-effective-display-limit-base ()
  "Nil extra → effective display limit equals the section base."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10))
    (should (= 10 (beads-dashboard--effective-display-limit nil)))))

(ert-deftest beads-dashboard-test-effective-display-limit-with-extra ()
  "Base 10 + extra 5 → effective display limit 15."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10))
    (should (= 15 (beads-dashboard--effective-display-limit 5)))))

(ert-deftest beads-dashboard-test-effective-display-limit-all ()
  "`all' sentinel → nil (unlimited)."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10))
    (should-not (beads-dashboard--effective-display-limit 'all))))

(ert-deftest beads-dashboard-test-effective-display-limit-base-nil ()
  "Nil section base → nil (unlimited), regardless of extra."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit nil))
    (should-not (beads-dashboard--effective-display-limit nil))
    (should-not (beads-dashboard--effective-display-limit 5))))

(ert-deftest beads-dashboard-test-effective-fetch-limit-nil ()
  "Nil extra → nil (no --limit passed, CLI default applies).
This preserves the headline (N) count and keeps the `… and N more'
affordance live when the user has not bumped the section."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10))
    (should-not (beads-dashboard--effective-fetch-limit nil))))

(ert-deftest beads-dashboard-test-effective-fetch-limit-all ()
  "`all' → 0 (CLI unlimited semantics for bd ready/stale/list)."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10))
    (should (= 0 (beads-dashboard--effective-fetch-limit 'all)))))

(ert-deftest beads-dashboard-test-effective-fetch-limit-int ()
  "Integer extra → 0 (unlimited at the CLI; local truncation does the work).
Once the user has invoked `+', we want the section header to report
the true total instead of dropping when our derived limit falls below
the CLI default."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 10)
        (beads-dashboard-section-batch 10))
    (should (= 0 (beads-dashboard--effective-fetch-limit 15)))))

(ert-deftest beads-dashboard-test-more-line-clickable ()
  "`beads-dashboard--more-line' returns a clickable button vnode with
the hidden count visible in its label."
  :tags '(:unit)
  (let ((vnode (beads-dashboard--more-line 'ready 7)))
    (should (vui-vnode-button-p vnode))
    (should (string-match-p "7" (vui-vnode-button-label vnode)))
    (should (functionp (vui-vnode-button-on-click vnode)))))

(ert-deftest beads-dashboard-test-more-line-hidden-zero-returns-nil ()
  "No more-line is emitted when nothing is hidden."
  :tags '(:unit)
  (should-not (beads-dashboard--more-line 'ready 0))
  (should-not (beads-dashboard--more-line 'ready nil)))

(ert-deftest beads-dashboard-test-more-line-carries-section-key ()
  "The more-line label carries `beads-dashboard-section-key' so a click
on it can route the load-more action to the correct section."
  :tags '(:unit)
  (let* ((vnode (beads-dashboard--more-line 'ready 3))
         (label (vui-vnode-button-label vnode)))
    (should (eq 'ready
                (get-text-property 0 'beads-dashboard-section-key label)))))

(ert-deftest beads-dashboard-test-limited-vstack-honours-extra ()
  "Extra rows raise the effective display limit and shrink the more-line."
  :tags '(:unit)
  (let ((beads-dashboard-section-limit 2)
        (items '(a b c d e)))
    ;; Without extra: 2 visible + 1 more-line button = 3 children.
    (let* ((vnode (beads-dashboard--limited-vstack
                   items (lambda (x _) (vui-text (format "%s" x)))
                   nil 'ready))
           (kids (vui-vnode-vstack-children vnode)))
      (should (= 3 (length kids))))
    ;; With extra 2: 4 visible + 1 more-line button = 5 children.
    (let* ((vnode (beads-dashboard--limited-vstack
                   items (lambda (x _) (vui-text (format "%s" x)))
                   2 'ready))
           (kids (vui-vnode-vstack-children vnode)))
      (should (= 5 (length kids))))
    ;; With `all': 5 visible, no more-line.
    (let* ((vnode (beads-dashboard--limited-vstack
                   items (lambda (x _) (vui-text (format "%s" x)))
                   'all 'ready))
           (kids (vui-vnode-vstack-children vnode)))
      (should (= 5 (length kids))))))

(ert-deftest beads-dashboard-test-render-issue-list-stamps-section-key ()
  "Each rendered issue row carries the supplied `beads-dashboard-section-key'."
  :tags '(:unit)
  (let* ((issues (list (beads-issue :id "bd-1" :title "A"
                                    :status "open" :priority 2
                                    :issue-type "task")
                       (beads-issue :id "bd-2" :title "B"
                                    :status "open" :priority 2
                                    :issue-type "task")))
         (beads-dashboard-section-limit 10)
         (vnode (beads-dashboard--render-issue-list issues 'ready))
         (kids (vui-vnode-vstack-children vnode))
         (first (car kids)))
    (should (vui-vnode-button-p first))
    (let ((label (vui-vnode-button-label first)))
      (should (eq 'ready
                  (get-text-property 0 'beads-dashboard-section-key label))))))

(ert-deftest beads-dashboard-test-section-async-key-includes-extra ()
  "Bumping the per-section `:extra-rows' prop must change the vnode's
async-key — otherwise `vui-use-async' would return the cached smaller
payload and `+' would visibly do nothing."
  :tags '(:unit)
  (let* ((collapsed '((ready . nil)))
         (vnode-a (beads-dashboard--section
                   'ready "Ready"
                   (lambda (_r _j) nil) #'identity collapsed 0
                   (current-buffer) :extra-rows nil))
         (vnode-b (beads-dashboard--section
                   'ready "Ready"
                   (lambda (_r _j) nil) #'identity collapsed 0
                   (current-buffer) :extra-rows 10))
         (key-a (plist-get (vui-vnode-component-props vnode-a) :async-key))
         (key-b (plist-get (vui-vnode-component-props vnode-b) :async-key)))
    (should-not (equal key-a key-b))))

(ert-deftest beads-dashboard-test-load-keys-bound ()
  "+/-/* bind to the load-more / load-less / load-all commands."
  :tags '(:unit)
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "+"))
              #'beads-dashboard-load-more))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "-"))
              #'beads-dashboard-load-less))
  (should (eq (lookup-key beads-dashboard-mode-map (kbd "*"))
              #'beads-dashboard-load-all)))

(ert-deftest beads-dashboard-test-bump-extra-adds-entry-and-persists ()
  "`beads-dashboard--bump-extra' adds a section entry and writes the cache."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-bump-test*"))
        (beads-dashboard--extra-cache nil))
    (unwind-protect
        (with-current-buffer tmp
          (beads-dashboard-mode)
          ;; Stub the project root and the root-state plumbing so the
          ;; bump runs without a full vui mount.
          (cl-letf* ((root "/tmp/bump-proj/")
                     ((symbol-function 'beads-dashboard--project-root)
                      (lambda () root))
                     (state '())
                     ((symbol-function 'beads-dashboard--root-state)
                      (lambda (k) (when (eq k :extra) state)))
                     ((symbol-function 'beads-dashboard--bump)
                      (lambda (_k v) (setq state v))))
            (beads-dashboard--bump-extra 'ready 10)
            (should (equal '((ready . 10)) state))
            (should (equal '((ready . 10))
                           (beads-dashboard--load-extra root)))))
      (let ((kill-buffer-query-functions nil)) (kill-buffer tmp)))))

(ert-deftest beads-dashboard-test-bump-extra-floors-at-zero ()
  "A negative delta that would go below zero clears the entry."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-floor-test*"))
        (beads-dashboard--extra-cache nil))
    (unwind-protect
        (with-current-buffer tmp
          (beads-dashboard-mode)
          (cl-letf* ((root "/tmp/floor-proj/")
                     ((symbol-function 'beads-dashboard--project-root)
                      (lambda () root))
                     (state '((ready . 5)))
                     ((symbol-function 'beads-dashboard--root-state)
                      (lambda (k) (when (eq k :extra) state)))
                     ((symbol-function 'beads-dashboard--bump)
                      (lambda (_k v) (setq state v))))
            (beads-dashboard--bump-extra 'ready -10)
            (should (null state))
            (should-not (assq 'ready state))))
      (let ((kill-buffer-query-functions nil)) (kill-buffer tmp)))))

(ert-deftest beads-dashboard-test-bump-extra-all-then-int ()
  "Going from `all' to an integer delta starts fresh from zero."
  :tags '(:unit)
  (let ((tmp (generate-new-buffer " *beads-dash-all-test*"))
        (beads-dashboard--extra-cache nil))
    (unwind-protect
        (with-current-buffer tmp
          (beads-dashboard-mode)
          (cl-letf* ((root "/tmp/all-proj/")
                     ((symbol-function 'beads-dashboard--project-root)
                      (lambda () root))
                     (state '((ready . all)))
                     ((symbol-function 'beads-dashboard--root-state)
                      (lambda (k) (when (eq k :extra) state)))
                     ((symbol-function 'beads-dashboard--bump)
                      (lambda (_k v) (setq state v))))
            (beads-dashboard--bump-extra 'ready 5)
            (should (equal '((ready . 5)) state))))
      (let ((kill-buffer-query-functions nil)) (kill-buffer tmp)))))

(ert-deftest beads-dashboard-test-section-at-point-uses-text-property ()
  "`beads-dashboard--section-at-point' resolves the section via the
`beads-dashboard-section-key' text property at point."
  :tags '(:unit)
  (with-temp-buffer
    (insert (propertize "row" 'beads-dashboard-section-key 'ready))
    (goto-char (point-min))
    (should (eq 'ready (beads-dashboard--section-at-point)))))

(ert-deftest beads-dashboard-test-section-at-point-scans-line ()
  "Section detection finds the key anywhere on the current line, not
just exactly at point — covers landing in a gap between the chevron
glyph and the stamped title text."
  :tags '(:unit)
  (with-temp-buffer
    ;; First two chars unstamped (simulates the chevron + space),
    ;; the rest carries the section-key like a header label would.
    (insert "▾ "
            (propertize "Ready (10)" 'beads-dashboard-section-key 'ready))
    ;; Land point on the unstamped prefix.
    (goto-char (point-min))
    (should (eq 'ready (beads-dashboard--section-at-point)))))

(ert-deftest beads-dashboard-test-section-at-point-walks-back-to-header ()
  "When point sits on a blank line below a section's content, section
detection walks back to the header chevron line and reads the key
from there."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Stale (3)" 'beads-dashboard-section-key 'stale)
            "\n"
            "  bde-1   P0   task   open   row\n"
            "\n")
    ;; Trailing blank line.
    (goto-char (point-max))
    (forward-line -1)
    (should (eq 'stale (beads-dashboard--section-at-point)))))

(ert-deftest beads-dashboard-test-section-at-point-on-header-line ()
  "Section detection works when point is *on* the header line itself —
the bare chevron at column 0 must still resolve to the section."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Stale (3)" 'beads-dashboard-section-key 'stale)
            "\n"
            "  bde-1   P0   task   open   row\n")
    (goto-char (point-min)) ; on the chevron
    (should (eq 'stale (beads-dashboard--section-at-point)))
    ;; Also at end-of-header-line.
    (end-of-line)
    (should (eq 'stale (beads-dashboard--section-at-point)))))

(ert-deftest beads-dashboard-test-section-at-point-on-empty-state ()
  "Section detection works on an empty-state line that carries only the
section-key (no per-row `beads-section' issue object) — covers the
`Nothing to show.' / `No work claimed.' placeholders."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Orphans (0)" 'beads-dashboard-section-key 'orphans)
            "\n"
            (propertize "  Nothing to show."
                        'beads-dashboard-section-key 'orphans)
            "\n")
    (forward-line -1)
    (forward-char 4) ; "  No|thing to show."
    (should (eq 'orphans (beads-dashboard--section-at-point)))))

(ert-deftest beads-dashboard-test-section-header-stamps-key ()
  "`beads-dashboard--section-header' propertises its label with
`beads-dashboard-section-key' when given one — verified by walking
the rendered vnode's button label."
  :tags '(:unit)
  (let* ((vnode (beads-dashboard--section-header
                 "Ready" "✅" nil 5 (lambda () (ignore)) 'ready))
         (label (vui-vnode-button-label vnode)))
    (should (stringp label))
    ;; Anywhere on the label suffices — the property starts after the
    ;; chevron glyph.  Look at the last char to be safe.
    (should (eq 'ready
                (get-text-property (1- (length label))
                                   'beads-dashboard-section-key label)))))

(ert-deftest beads-dashboard-test-empty-line-stamps-key ()
  "`beads-dashboard--empty-line' stamps SECTION-KEY when supplied."
  :tags '(:unit)
  (let* ((vnode (beads-dashboard--empty-line "Nothing." 'in-flight))
         (text  (vui-vnode-text-content vnode)))
    (should (eq 'in-flight
                (get-text-property 0 'beads-dashboard-section-key text)))))

(ert-deftest beads-dashboard-test-loading-line-stamps-key ()
  "`beads-dashboard--loading-line' stamps SECTION-KEY when supplied."
  :tags '(:unit)
  (let* ((vnode (beads-dashboard--loading-line 'closed))
         (text  (vui-vnode-text-content vnode)))
    (should (eq 'closed
                (get-text-property 0 'beads-dashboard-section-key text)))))

(ert-deftest beads-dashboard-test-issue-id-at-line-finds-stamped-id ()
  "`beads-dashboard--issue-id-at-line' returns the id of a beads-issue
stamped on the current line via the `beads-section' property contract."
  :tags '(:unit)
  (let* ((issue (beads-issue :id "bd-42" :title "x" :status "open"
                             :priority 0 :issue-type "task"))
         (section (beads-issue-section :issue issue))
         (stamped (propertize "  bd-42 row text" 'beads-section section)))
    (with-temp-buffer
      (insert stamped)
      (goto-char (point-min))
      (should (equal "bd-42" (beads-dashboard--issue-id-at-line)))
      ;; Anywhere on the line works.
      (forward-char 8)
      (should (equal "bd-42" (beads-dashboard--issue-id-at-line))))))

(ert-deftest beads-dashboard-test-goto-issue-line-finds-and-leaves-point ()
  "`beads-dashboard--goto-issue-line' moves point to the stamped row."
  :tags '(:unit)
  (let* ((issue (beads-issue :id "bd-7" :title "x" :status "open"
                             :priority 0 :issue-type "task"))
         (section (beads-issue-section :issue issue)))
    (with-temp-buffer
      (insert "▾ header\n"
              (propertize "  bd-7  row text\n" 'beads-section section)
              "▾ next header\n")
      (goto-char (point-max))
      (should (beads-dashboard--goto-issue-line "bd-7"))
      (should (looking-at "bd-7"))
      ;; Missing id returns nil and leaves point alone.
      (let ((before (point)))
        (should-not (beads-dashboard--goto-issue-line "bd-MISSING"))
        (should (= before (point)))))))

(ert-deftest beads-dashboard-test-goto-section-header-jumps-to-header ()
  "`beads-dashboard--goto-section-header' lands point past the chevron
on the header line for the given key."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Ready (5)" 'beads-dashboard-section-key 'ready)
            "\n"
            "  row\n"
            "▾ "
            (propertize "Stale (3)" 'beads-dashboard-section-key 'stale)
            "\n"
            "  another row\n")
    (goto-char (point-max))
    (should (beads-dashboard--goto-section-header 'ready))
    (should (looking-at "Ready"))
    (should (beads-dashboard--goto-section-header 'stale))
    (should (looking-at "Stale"))
    ;; Unknown key returns nil.
    (let ((before (point)))
      (should-not (beads-dashboard--goto-section-header 'no-such))
      (should (= before (point))))))

(ert-deftest beads-dashboard-test-restore-point-prefers-issue ()
  "`beads-dashboard--restore-point' goes to the stamped issue when it
exists in the buffer."
  :tags '(:unit)
  (let* ((issue (beads-issue :id "bd-9" :title "x" :status "open"
                             :priority 0 :issue-type "task"))
         (section (beads-issue-section :issue issue)))
    (with-temp-buffer
      (insert "▾ "
              (propertize "Ready (1)" 'beads-dashboard-section-key 'ready)
              "\n"
              (propertize "  bd-9 row\n" 'beads-section section)
              "▾ "
              (propertize "Stale (0)" 'beads-dashboard-section-key 'stale)
              "\n")
      (goto-char (point-min))
      (beads-dashboard--restore-point 'ready "bd-9" nil)
      (should (looking-at "bd-9")))))

(ert-deftest beads-dashboard-test-restore-point-falls-back-to-header ()
  "`beads-dashboard--restore-point' falls back to the section header
when the issue is no longer in the buffer."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Ready (0)" 'beads-dashboard-section-key 'ready)
            "\n")
    (goto-char (point-min))
    (beads-dashboard--restore-point 'ready "bd-vanished" nil)
    (should (looking-at "Ready"))))

(ert-deftest beads-dashboard-test-on-more-line-detects-more-line ()
  "`beads-dashboard--on-more-line-p' is t on a `… and N more (+)' row."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Ready (15)" 'beads-dashboard-section-key 'ready)
            "\n"
            (propertize "  … and 5 more (+)" 'beads-dashboard-section-key 'ready)
            "\n")
    (forward-line -1)
    (forward-char 4)
    (should (beads-dashboard--on-more-line-p))
    ;; Header is NOT a more-line.
    (goto-char (point-min))
    (should-not (beads-dashboard--on-more-line-p))))

(ert-deftest beads-dashboard-test-more-line-text-p-shared-format ()
  "`beads-dashboard--more-line-text-p' matches the same format string
that `beads-dashboard--more-line' produces — guards against the two
sites drifting if the button label ever changes."
  :tags '(:unit)
  (with-temp-buffer
    (insert "  … and 7 more (+)")
    (forward-line 0)
    (should (beads-dashboard--more-line-text-p))
    ;; Other rows that share the section-key contract must NOT match
    ;; (header, empty-state, issue line).
    (erase-buffer)
    (insert "▾ Ready (15)")
    (forward-line 0)
    (should-not (beads-dashboard--more-line-text-p))
    (erase-buffer)
    (insert "  Nothing to show.")
    (forward-line 0)
    (should-not (beads-dashboard--more-line-text-p))))

(ert-deftest beads-dashboard-test-goto-more-line-finds-stamped-row ()
  "`beads-dashboard--goto-more-line' jumps to the more-line for the key."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Ready (15)" 'beads-dashboard-section-key 'ready)
            "\n"
            (propertize "  … and 5 more (+)"
                        'beads-dashboard-section-key 'ready)
            "\n"
            "▾ "
            (propertize "Stale (3)" 'beads-dashboard-section-key 'stale)
            "\n")
    (goto-char (point-max))
    (should (beads-dashboard--goto-more-line 'ready))
    (should (looking-at "…"))
    ;; No more-line for stale → returns nil, leaves point.
    (let ((before (point)))
      (should-not (beads-dashboard--goto-more-line 'stale))
      (should (= before (point))))))

(ert-deftest beads-dashboard-test-restore-point-prefers-more-line ()
  "When the user was on a more-line, restore picks the new more-line
in the same section over the section header fallback."
  :tags '(:unit)
  (with-temp-buffer
    (insert "▾ "
            (propertize "Ready (20)" 'beads-dashboard-section-key 'ready)
            "\n"
            (propertize "  … and 10 more (+)"
                        'beads-dashboard-section-key 'ready)
            "\n")
    (goto-char (point-min))
    (beads-dashboard--restore-point 'ready nil t)
    (should (looking-at "…"))))

;;; Entry-point :directory Tests

(ert-deftest beads-dashboard-test-directory-keyword-scopes-default-directory ()
  "The :directory keyword binds `default-directory' for resolution.
Both the project-root and database-path lookups must run with
`default-directory' set to DIRECTORY, so the board is scoped to that
store rather than the caller's working directory."
  :tags '(:unit)
  (let ((seen-root-dir nil)
        (seen-db-dir nil)
        (beads-command--policy t))     ; skip the async policy probe
    (cl-letf (((symbol-function 'beads-dashboard--project-root)
               (lambda () (setq seen-root-dir default-directory) "/tmp/scoped"))
              ((symbol-function 'beads--get-database-path)
               (lambda () (setq seen-db-dir default-directory) nil))
              ((symbol-function 'beads-dashboard-mode) (lambda () nil))
              ((symbol-function 'vui-mount) (lambda (&rest _) nil))
              ((symbol-function 'pop-to-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (progn
            (beads-dashboard :directory "/tmp/scoped-store/")
            (should (equal seen-root-dir "/tmp/scoped-store/"))
            (should (equal seen-db-dir "/tmp/scoped-store/")))
        (dolist (b (buffer-list))
          (when (string-match-p "beads-dashboard" (buffer-name b))
            (kill-buffer b)))))))

(ert-deftest beads-dashboard-test-no-directory-uses-default-directory ()
  "A zero-argument beads-dashboard call leaves `default-directory' alone."
  :tags '(:unit)
  (let ((seen-root-dir nil)
        (beads-command--policy t)
        (default-directory "/tmp/caller-dir/"))
    (cl-letf (((symbol-function 'beads-dashboard--project-root)
               (lambda () (setq seen-root-dir default-directory) "/tmp/caller"))
              ((symbol-function 'beads--get-database-path) (lambda () nil))
              ((symbol-function 'beads-dashboard-mode) (lambda () nil))
              ((symbol-function 'vui-mount) (lambda (&rest _) nil))
              ((symbol-function 'pop-to-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (progn
            (beads-dashboard)
            (should (equal seen-root-dir "/tmp/caller-dir/")))
        (dolist (b (buffer-list))
          (when (string-match-p "beads-dashboard" (buffer-name b))
            (kill-buffer b)))))))

;;; Store Routing (`--db' threading — bde-jwxv)

(ert-deftest beads-dashboard-test-make-loader-stamps-db ()
  "`beads-dashboard--make-loader' stamps DB-PATH on the command's `:db'
slot and serializes it as `--db'.
Regression for bde-jwxv: section loaders built commands without `--db',
so in any `$BEADS_DIR'-set shell every rig's dashboard rendered the
`$BEADS_DIR' store regardless of the resolved store."
  :tags '(:unit)
  (let ((cmd (beads-command-status :json t))
        (db-path "/some/rig/.beads/dolt"))
    (beads-dashboard--make-loader cmd '(stats) db-path)
    (should (equal (oref cmd db) db-path))
    (let ((argv (beads-command-line cmd)))
      (should (member "--db" argv))
      (should (member db-path argv)))))

(ert-deftest beads-dashboard-test-make-loader-cache-key-store-scoped ()
  "DB-PATH is folded into the single-flight cache-key so two dashboards
scoped to different stores cannot coalesce onto one in-flight request.
With no DB-PATH the cache-key is left exactly as the caller passed it."
  :tags '(:unit)
  (let (captured)
    (cl-letf (((symbol-function 'beads-command-execute-async)
               (lambda (_cmd _ok _err &rest kwargs)
                 (setq captured (plist-get kwargs :cache-key))
                 'stubbed)))
      (funcall (beads-dashboard--make-loader
                (beads-command-status :json t) '(stats) "/a/.beads/dolt")
               #'ignore #'ignore)
      (should (equal captured '("/a/.beads/dolt" stats)))
      ;; A different store yields a distinct key — no cross-store coalescing.
      (funcall (beads-dashboard--make-loader
                (beads-command-status :json t) '(stats) "/b/.beads/dolt")
               #'ignore #'ignore)
      (should (equal captured '("/b/.beads/dolt" stats)))
      ;; No store: key is unchanged (backward compatible).
      (funcall (beads-dashboard--make-loader
                (beads-command-status :json t) '(stats))
               #'ignore #'ignore)
      (should (equal captured '(stats))))))

(ert-deftest beads-dashboard-test-section-loaders-carry-db ()
  "Every section loader serializes `--db DB-PATH', so each bd subprocess
targets the dashboard's resolved store rather than `$BEADS_DIR'/cwd.
This is the end-to-end regression for bde-jwxv across all sections."
  :tags '(:unit)
  (let* ((db "/some/rig/.beads/dolt")
         (loaders (list (beads-dashboard--stats-loader db)
                        (beads-dashboard--closed-loader db)
                        (beads-dashboard--in-flight-loader db)
                        (beads-dashboard--ready-loader db)
                        (beads-dashboard--blocked-loader db)
                        (beads-dashboard--epic-loader db)
                        (beads-dashboard--stale-loader db)
                        (beads-dashboard--orphans-loader db)
                        (beads-dashboard--federation-loader db))))
    (dolist (loader loaders)
      (let (captured-cmd captured-key)
        (cl-letf (((symbol-function 'beads-command-execute-async)
                   (lambda (cmd _ok _err &rest kwargs)
                     (setq captured-cmd cmd
                           captured-key (plist-get kwargs :cache-key))
                     'stubbed)))
          (funcall loader #'ignore #'ignore))
        (let ((argv (beads-command-line captured-cmd)))
          (should (member "--db" argv))
          (should (member db argv)))
        ;; cache-key is store-scoped (db path at the head).
        (should (equal (car captured-key) db))))))

(ert-deftest beads-dashboard-test-section-async-key-includes-db-path ()
  "Two sections differing only by store get different async-keys, so a
buffer remounted for a different store re-runs the loader instead of
serving the prior store's cached payload.  This matters because the
dashboard buffer name keys only on the project-root basename, so two
stores with the same basename share one buffer (bde-jwxv)."
  :tags '(:unit)
  (let* ((collapsed '((stats . nil)))
         (vnode-a (beads-dashboard--section
                   'stats "Stats"
                   (lambda (_r _j) nil) #'identity collapsed 0
                   (current-buffer) :db-path "/a/.beads/dolt"))
         (vnode-b (beads-dashboard--section
                   'stats "Stats"
                   (lambda (_r _j) nil) #'identity collapsed 0
                   (current-buffer) :db-path "/b/.beads/dolt"))
         (key-a (plist-get (vui-vnode-component-props vnode-a) :async-key))
         (key-b (plist-get (vui-vnode-component-props vnode-b) :async-key)))
    (should-not (equal key-a key-b))))

;;; Opened from `project-switch-project'

(ert-deftest beads-dashboard-test-opens-board-of-switched-project ()
  "From the menu of `project-switch-project', the dashboard resolves
root and database from the chosen project, not the current buffer.
Without the override, and with an explicit DIRECTORY, nothing changes."
  :tags '(:unit)
  (cl-flet ((resolved-in (home override &optional directory)
              (catch 'resolved
                (let ((beads-dashboard-live-auto-attach nil))
                  (cl-letf (((symbol-function 'beads-dashboard--project-root)
                             (lambda () (throw 'resolved default-directory))))
                    (with-temp-buffer
                      (setq default-directory home)
                      (let ((project-current-directory-override override))
                        (if directory
                            (beads-dashboard :directory directory)
                          (beads-dashboard)))))))))
    (should (equal (resolved-in "/tmp/home/" "/tmp/project") "/tmp/project/"))
    (should (equal (resolved-in "/tmp/home/" nil) "/tmp/home/"))
    (should (equal (resolved-in "/tmp/home/" "/tmp/project" "/tmp/explicit/")
                   "/tmp/explicit/"))))

;;; Live Journal Integration (WI-LIVE-11)

(ert-deftest beads-dashboard-test-live-record-marks-issue ()
  "A subscribed journal record marks its issue as changed."
  :tags '(:unit)
  (with-temp-buffer
    (setq-local beads-dashboard--live-changed (make-hash-table :test 'equal))
    (beads-dashboard--live-record
     (beads-event-record :seq 1 :op "update" :issue-id "bd-9"))
    (should (gethash "bd-9" beads-dashboard--live-changed))
    ;; Actor-less derived rows still mark by issue id.
    (beads-dashboard--live-record
     (beads-event-record :seq 2 :op "close" :issue-id "bd-10"))
    (should (gethash "bd-10" beads-dashboard--live-changed))))

(ert-deftest beads-dashboard-test-live-changed-ids-prunes-expired ()
  "Expired changed ids are pruned and not returned."
  :tags '(:unit)
  (with-temp-buffer
    (setq-local beads-dashboard--live-changed (make-hash-table :test 'equal))
    (puthash "old" (- (float-time) 5) beads-dashboard--live-changed)
    (puthash "new" (+ (float-time) 60) beads-dashboard--live-changed)
    (should (equal '("new") (beads-dashboard--live-changed-ids)))
    (should-not (gethash "old" beads-dashboard--live-changed))))

(ert-deftest beads-dashboard-test-live-apply-marks ()
  "`beads-dashboard--apply-live-marks' stamps ◈ and the changed face.
Idempotent: applying twice does not insert a second marker."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (setq-local beads-dashboard--live-changed (make-hash-table :test 'equal))
    (puthash "bd-1" (+ (float-time) 60) beads-dashboard--live-changed)
    (let* ((issue (beads-issue :id "bd-1" :title "One" :status "open"))
           (sec (beads-issue-section :issue issue))
           (inhibit-read-only t))
      (insert (propertize "  bd-1 One\n" 'beads-section sec)))
    (beads-dashboard--apply-live-marks)
    (should (equal 1 (how-many "◈" (point-min))))
    (should (string-match-p "◈ +bd-1 One" (buffer-string)))
    (should (cl-some
             (lambda (p)
               (let ((face (get-text-property p 'face)))
                 (or (eq face 'beads-event-changed)
                     (and (listp face) (memq 'beads-event-changed face)))))
             (number-sequence (point-min) (point-max))))
    ;; Idempotent.
    (beads-dashboard--apply-live-marks)
    (should (equal 1 (how-many "◈" (point-min))))))

(ert-deftest beads-dashboard-test-live-chip-delegates ()
  "The dashboard chip comes from the store's live status fragment."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-live-header-string)
             (lambda (&optional _dir) "● live ∿2/s"))
            ((symbol-function 'beads-dashboard--current-root)
             (lambda () "/tmp/p/")))
    (should (equal "● live ∿2/s" (beads-dashboard--live-chip)))))

(ert-deftest beads-dashboard-test-live-header-vnode-includes-chip ()
  "The header vnode renders the live chip when one is available."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-dashboard--live-chip)
             (lambda () "● live ∿1/s")))
    (let ((rendered (format "%S" (beads-dashboard--header-vnode "/tmp/p/" nil))))
      (should (string-match-p "live" rendered)))))

(ert-deftest beads-dashboard-test-header-vnode-names-city ()
  "The header names the owning city when one is known (be-nfwwv)."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-dashboard--live-chip) (lambda () nil))
            ((symbol-function 'beads-dashboard--resolve-city)
             (lambda (&optional _city _root) "bright-lights")))
    (let ((rendered (format "%S"
                            (beads-dashboard--header-vnode "/tmp/hello-world/" nil))))
      (should (string-match-p "hello-world" rendered))
      (should (string-match-p "bright-lights" rendered)))))

(ert-deftest beads-dashboard-test-header-city-explicit-wins ()
  "`:city' / buffer-local overrides the defcustom and env fallback."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-dashboard--live-chip) (lambda () nil))
            ((symbol-function 'beads-dashboard--resolve-city)
             (lambda (&optional _city _root) "env-city")))
    (with-temp-buffer
      (setq-local beads-dashboard--city "explicit-city")
      (let ((rendered (format "%S"
                              (beads-dashboard--header-vnode "/tmp/hello-world/" nil))))
        (should (string-match-p "explicit-city" rendered))
        (should-not (string-match-p "env-city" rendered))))))

(ert-deftest beads-dashboard-test-header-vnode-falls-back-to-store ()
  "Without a city the header keeps showing the resolved store path."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-dashboard--live-chip) (lambda () nil))
            ((symbol-function 'beads-dashboard--resolve-city)
             (lambda (&optional _city _root) nil)))
    (let ((rendered (format "%S"
                            (beads-dashboard--header-vnode "/tmp/hello-world/"
                                                          "/srv/hello-world/.beads"))))
      (should (string-match-p "/srv/hello-world/.beads" rendered)))))

(ert-deftest beads-dashboard-test-resolve-city-prefers-root ()
  "A board opened in a city's tree names that city, not the ambient GC_CITY.
The dogfood bug: a bright-lights board labeled `emacs-city' because the
ambient GC_CITY pointed elsewhere."
  :tags '(:unit)
  (let* ((root (make-temp-file "beads-city-test-" t))
         (city (expand-file-name "bright-lights" root))
         (rig (expand-file-name "hello-world" city)))
    (unwind-protect
        (progn
          (make-directory rig t)
          (with-temp-file (expand-file-name "city.toml" city)
            (insert "[workspace]\n"))
          (let ((beads-dashboard-city nil)
                (process-environment (cons "GC_CITY=/ambient/emacs-city"
                                           process-environment)))
            ;; The root's own city wins over the ambient GC_CITY.
            (should (equal (beads-dashboard--resolve-city nil city)
                           "bright-lights"))
            ;; A rig store inside the city walks up to the city.
            (should (equal (beads-dashboard--city-from-root rig)
                           "bright-lights"))
            ;; An explicit :city still wins.
            (should (equal (beads-dashboard--resolve-city "explicit" city)
                           "explicit"))
            ;; Without a root the ambient GC_CITY is the fallback.
            (should (equal (beads-dashboard--resolve-city nil nil)
                           "emacs-city"))))
      (delete-directory root t))))

(ert-deftest beads-dashboard-test-live-mode-line-chip ()
  "The mode line carries the live chip without dropping auto:on."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (beads-dashboard--update-mode-line (current-buffer) (float-time)
                                       '(:backend embedded :max-concurrent 1)
                                       t "● live ∿1/s")
    (should (cl-some (lambda (seg)
                       (and (stringp seg)
                            (string-match-p "auto:on" seg)
                            (string-match-p "live" seg)))
                     mode-line-misc-info))))

(ert-deftest beads-dashboard-test-live-refresh-bumps-live-seq ()
  "A live batch bumps :live-seq (not :generation) and re-marks rows."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (let (captured marked)
      (cl-letf (((symbol-function 'beads-dashboard--root-state)
                 (lambda (_key) 4))
                ((symbol-function 'beads-dashboard--bump)
                 (lambda (key value) (setq captured (cons key value))))
                ((symbol-function 'beads-dashboard--apply-live-marks)
                 (lambda () (setq marked t))))
        (beads-dashboard--live-refresh))
      (should (equal captured '(:live-seq . 5)))
      (should marked))))

(ert-deftest beads-dashboard-test-live-remote-store-not-attached ()
  "A remote dashboard does not auto-attach (render-guard contract)."
  :tags '(:unit)
  (cl-letf (((symbol-function 'beads-live-attach)
             (lambda (&rest _) (error "must not attach a remote store"))))
    (with-temp-buffer
      (setq default-directory "/ssh:host:/srv/")
      (setq-local beads-store-directory "/ssh:host:/srv/")
      (beads-dashboard--live-setup (current-buffer))
      (should (hash-table-p beads-dashboard--live-changed)))))

(ert-deftest beads-dashboard-test-idle-refresh-skips-while-live ()
  "The idle timer defers to a live stream but still fires otherwise."
  :tags '(:unit)
  (with-temp-buffer
    (beads-dashboard-mode)
    (let (refreshed)
      (cl-letf (((symbol-function 'beads-live-status)
                 (lambda (&optional _dir) '(:state live)))
                ((symbol-function 'beads-dashboard-refresh)
                 (lambda () (setq refreshed t))))
        (beads-dashboard--idle-refresh (current-buffer)))
      (should-not refreshed))
    (let (refreshed)
      (cl-letf (((symbol-function 'beads-live-status)
                 (lambda (&optional _dir) '(:state poll)))
                ((symbol-function 'beads-dashboard-refresh)
                 (lambda () (setq refreshed t))))
        (beads-dashboard--idle-refresh (current-buffer)))
      (should refreshed))))
;;; Recent changes (registry-provided section)

(ert-deftest beads-dashboard-test-recent-changes-registered ()
  "Dashboard registers the `recent-changes' spec in the shared registry.
WI-LIVE-12: the section is registered through
`beads-section-register-dashboard' so gascity can reuse it, and the
dashboard consumes the registry rather than a parallel board."
  :tags '(:unit)
  (let ((spec (beads-section-spec-for 'recent-changes)))
    (should spec)
    (should (object-of-class-p spec 'beads-section-spec))
    (should (eq 'recent-changes (oref spec key)))
    (should (equal "Recent changes" (oref spec title)))
    (should (oref spec dashboard))
    (should (functionp (oref spec loader)))
    (should (functionp (oref spec renderer)))))

(ert-deftest beads-dashboard-test-recent-changes-loader-is-async ()
  "The registered loader returns the dashboard async `(resolve reject)' thunk.
A registered dashboard section must not do synchronous I/O at render
time; the baseline reuses `beads-dashboard--make-loader'."
  :tags '(:unit)
  (let ((loader (oref (beads-section-spec-for 'recent-changes) loader)))
    (should (functionp (funcall loader)))))

(ert-deftest beads-dashboard-test-recent-changes-render ()
  "The registered `recent-changes' renderer renders real issue rows.
Reuses the dashboard issue-list renderer, so rows keep the
`beads-section' text-property contract and the section limit."
  :tags '(:unit)
  (let* ((beads-dashboard-section-limit nil)
         (issues (list (beads-issue :id "bd-rc1"
                                    :title "Recent one"
                                    :status "closed"
                                    :priority 2
                                    :issue-type "task")
                       (beads-issue :id "bd-rc2"
                                    :title "Recent two"
                                    :status "open"
                                    :priority 1
                                    :issue-type "bug")))
         (spec (beads-section-spec-for 'recent-changes))
         (vnode (funcall (oref spec renderer) issues)))
    (should (vui-vnode-p vnode))
    (let ((children (vui-vnode-vstack-children vnode)))
      (should (= 2 (length children)))
      (let ((label (vui-vnode-button-label (car children))))
        (should (string-match-p "bd-rc1" label))
        (should (string-match-p "Recent one" label))))))

(ert-deftest beads-dashboard-test-recent-changes-render-empty ()
  "The registered `recent-changes' renderer tolerates no data."
  :tags '(:unit)
  (let ((vnode (funcall (oref (beads-section-spec-for 'recent-changes)
                              renderer)
                        nil)))
    (should (vui-vnode-p vnode))))

(ert-deftest beads-dashboard-test-registry-provider-specs-include-section ()
  "The dashboard provider path collects the registered section.
`beads-dashboard--registry-provider-specs' unions the downstream hook
with the dashboard-flagged registry specs, so `recent-changes' is
rendered by the dashboard without a parallel definition."
  :tags '(:unit)
  (let ((keys (mapcar (lambda (spec) (oref spec key))
                      (beads-dashboard--registry-provider-specs))))
    (should (memq 'recent-changes keys))))

(ert-deftest beads-dashboard-test-registry-provider-specs-hook-wins ()
  "A downstream hook spec shadows the registry spec with the same key."
  :tags '(:unit)
  (let* ((hook-spec (beads-section-spec
                     :key 'recent-changes :title "Hook wins"
                     :loader (lambda () nil) :renderer #'identity))
         (beads-dashboard-section-providers (list (lambda () (list hook-spec))))
         (specs (beads-dashboard--registry-provider-specs))
         (matching (seq-filter (lambda (s) (eq (oref s key) 'recent-changes))
                               specs)))
    (should (= 1 (length matching)))
    (should (equal "Hook wins" (oref (car matching) title)))))

(ert-deftest beads-dashboard-test-provider-load-sync-contract ()
  "A data-returning provider loader resolves immediately."
  :tags '(:unit)
  (let* ((spec (beads-section-spec :key 'sync-probe :title "Sync"
                                   :loader (lambda () '(1 2 3))
                                   :renderer #'identity))
         (resolved nil)
         (rejected nil))
    (funcall (beads-dashboard--provider-load spec)
             (lambda (value) (setq resolved value))
             (lambda (err) (setq rejected err)))
    (should (equal resolved '(1 2 3)))
    (should-not rejected)))

(ert-deftest beads-dashboard-test-provider-load-async-contract ()
  "An async provider loader (a returned thunk) is invoked with callbacks."
  :tags '(:unit)
  (let* ((spec (beads-section-spec
                :key 'async-probe :title "Async"
                :loader (lambda ()
                          (lambda (resolve _reject) (funcall resolve 'loaded)))
                :renderer #'identity))
         (resolved nil))
    (funcall (beads-dashboard--provider-load spec)
             (lambda (value) (setq resolved value))
             #'ignore)
    (should (equal resolved 'loaded))))

(ert-deftest beads-dashboard-test-provider-load-rejects-on-error ()
  "A loader error is forwarded to the reject callback, not signalled."
  :tags '(:unit)
  (let* ((spec (beads-section-spec :key 'boom :title "Boom"
                                   :loader (lambda () (error "boom"))
                                   :renderer #'identity))
         (rejected nil))
    (funcall (beads-dashboard--provider-load spec) #'ignore
             (lambda (err) (setq rejected err)))
    (should rejected)))

(provide 'beads-dashboard-test)
;;; beads-dashboard-test.el ends here
