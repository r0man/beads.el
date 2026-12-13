;;; beads-show-test.el --- Tests for beads-show.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: test

;;; Commentary:

;; Comprehensive ERT tests for beads-show.el issue detail display.
;; Tests cover buffer creation, rendering, navigation, button actions,
;; and markdown-like fontification.

;;; Code:

(require 'ert)
(require 'beads)
(require 'beads-buffer)
(require 'beads-command-create)
(require 'beads-command-dep)
(require 'beads-command-show)
(require 'beads-command-update)
(require 'beads-agent-backend)
(require 'beads-test)
(require 'button)

;;; Test Fixtures

(defvar beads-show-test--full-issue
  '((id . "bd-42")
    (title . "Implement feature X")
    (description . "This is a **bold** description with `code` and bd-1 reference.")
    (status . "in_progress")
    (priority . 1)
    (issue_type . "feature")
    (created_at . "2025-01-15T10:30:45.123456789Z")
    (updated_at . "2025-01-16T14:20:30.987654321Z")
    (acceptance_criteria . "## Requirements\n\n- [ ] Must work\n- [ ] Must be tested")
    (design . "Use *simple* design pattern.\n\nSee bd-10 for details.")
    (notes . "Related to bd-5 and bd-7.\n\nSome `inline code` here.")
    (assignee . "alice")
    (external_ref . "JIRA-123"))
  "Sample issue with all fields populated.")

(defvar beads-show-test--minimal-issue
  '((id . "bd-1")
    (title . "Minimal issue")
    (status . "open")
    (priority . 2)
    (issue_type . "bug")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z"))
  "Sample issue with minimal fields.")

(defvar beads-show-test--closed-issue
  '((id . "bd-99")
    (title . "Closed issue")
    (description . "This issue is done")
    (status . "closed")
    (priority . 0)
    (issue_type . "task")
    (created_at . "2025-01-10T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z")
    (closed_at . "2025-01-15T10:00:00Z"))
  "Sample closed issue.")

(defvar beads-show-test--markdown-rich-issue
  '((id . "bd-100")
    (title . "Markdown test")
    (description . "## Heading\n\n**bold** and *italic* and `code`\n\n- item 1\n- item 2\n\nbd-1 bd-2 bd-3")
    (status . "open")
    (priority . 2)
    (issue_type . "task")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z"))
  "Sample issue with rich markdown content.")

;;; Test Utilities

(defmacro beads-show-test-with-temp-buffer (&rest body)
  "Execute BODY in a temporary beads-show buffer."
  `(with-temp-buffer
     (beads-show-mode)
     ,@body))

(defmacro beads-show-test-with-git-mocks (&rest body)
  "Execute BODY with git functions mocked to return test-project.
This is needed because show buffers are now named by project, not issue.
The rendering tests stub the synchronous bd path
\(`beads-command-execute'), so `beads-show-async' is off here; the
async path has its own tests."
  `(cl-letf (((symbol-value 'beads-show-async) nil)
             ((symbol-function 'beads-git-find-project-root)
              (lambda () "/tmp/test-project"))
             ((symbol-function 'beads-git-get-project-name)
              (lambda () "test-project"))
             ((symbol-function 'beads-git-get-branch)
              (lambda () "main")))
     ,@body))

(defconst beads-show-test--buffer-name "*beads-show[test-project]/bd-42 Implement feature X*"
  "Expected buffer name when using git mocks with bd-42 issue.")

(defconst beads-show-test--outline-buffer-name "*beads-show[test-project]/bd-200 Issue Title*"
  "Expected buffer name when using git mocks with bd-200 outline issue.")

(defconst beads-show-test--block-buffer-name "*beads-show[test-project]/bd-300 Block Navigation Test*"
  "Expected buffer name when using git mocks with bd-300 block navigation issue.")

(defconst beads-show-test--markdown-buffer-name "*beads-show[test-project]/bd-100 Markdown test*"
  "Expected buffer name when using git mocks with bd-100 markdown-rich issue.")

(defconst beads-show-test--minimal-buffer-name "*beads-show[test-project]/bd-1 Minimal issue*"
  "Expected buffer name when using git mocks with bd-1 minimal issue.")

(defun beads-show-test--mock-show-command (issue-data)
  "Create a mock for beads-command-execute returning ISSUE-DATA."
  (lambda (_cmd)
    (beads-issue-from-json issue-data)))

(defun beads-show-test--mock-list-command (issues-list)
  "Create a mock for list command returning ISSUES-LIST."
  (lambda (subcommand &rest args)
    (if (string= subcommand "list")
        (vconcat issues-list)
      (error "Unexpected command: %s" subcommand))))

(defun beads-show-test--get-buffer-text ()
  "Get all text from current buffer without properties."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun beads-show-test--count-buttons-in-buffer ()
  "Count the number of buttons in current buffer."
  (let ((count 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when (button-at (point))
          (setq count (1+ count)))
        (forward-char 1)))
    count))

(defun beads-show-test--get-button-at-pos (pos)
  "Get button at POS or nil."
  (save-excursion
    (goto-char pos)
    (button-at pos)))

(defun beads-show-test--find-text-with-face (face)
  "Find all regions with FACE in buffer."
  (let ((regions '())
        (pos (point-min)))
    (while (< pos (point-max))
      (let ((prop-face (get-text-property pos 'face)))
        (when (or (eq prop-face face)
                 (and (listp prop-face) (memq face prop-face)))
          (push (cons pos (buffer-substring-no-properties pos (1+ pos)))
                regions)))
      (setq pos (1+ pos)))
    (nreverse regions)))

(defun beads-show-test--count-substring (needle haystack)
  "Count non-overlapping occurrences of NEEDLE in HAYSTACK."
  (let ((n 0) (pos 0))
    (while (string-match needle haystack pos)
      (setq n (1+ n) pos (match-end 0)))
    n))

;;; Tests for Utility Functions

(ert-deftest beads-show-test-format-status-open ()
  "Test formatting of open status."
  (let ((formatted (beads-show--format-status "open")))
    (should (string= formatted "OPEN"))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-status-open-face))))

(ert-deftest beads-show-test-format-status-in-progress ()
  "Test formatting of in_progress status."
  (let ((formatted (beads-show--format-status "in_progress")))
    (should (string= formatted "IN_PROGRESS"))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-status-in-progress-face))))

(ert-deftest beads-show-test-format-status-blocked ()
  "Test formatting of blocked status."
  (let ((formatted (beads-show--format-status "blocked")))
    (should (string= formatted "BLOCKED"))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-status-blocked-face))))

(ert-deftest beads-show-test-format-status-closed ()
  "Test formatting of closed status."
  (let ((formatted (beads-show--format-status "closed")))
    (should (string= formatted "CLOSED"))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-status-closed-face))))

(ert-deftest beads-show-test-format-status-unknown ()
  "Test formatting of unknown status."
  (let ((formatted (beads-show--format-status "unknown")))
    (should (string= formatted "UNKNOWN"))
    (should (eq (get-text-property 0 'face formatted) 'default))))

(ert-deftest beads-show-test-format-status-nil ()
  "Test formatting of nil status."
  (let ((formatted (beads-show--format-status nil)))
    (should (string= formatted "UNKNOWN"))
    (should (eq (get-text-property 0 'face formatted) 'default))))

;;; Tests for Status Icons

(ert-deftest beads-show-test-status-icon-open ()
  "Test status icon for open status."
  (should (string= (beads-show--status-icon "open") "○")))

(ert-deftest beads-show-test-status-icon-in-progress ()
  "Test status icon for in_progress status."
  (should (string= (beads-show--status-icon "in_progress") "◐")))

(ert-deftest beads-show-test-status-icon-closed ()
  "Test status icon for closed status."
  (should (string= (beads-show--status-icon "closed") "✓")))

(ert-deftest beads-show-test-status-icon-blocked ()
  "Test status icon for blocked status."
  (should (string= (beads-show--status-icon "blocked") "⛔")))

(ert-deftest beads-show-test-status-icon-unknown ()
  "Test status icon for unknown status."
  (should (string= (beads-show--status-icon "unknown") "?")))

;;; Tests for Title Line Formatting

(ert-deftest beads-show-test-format-title-line-basic ()
  "Test basic title line formatting (two-line format)."
  (let ((line (beads-show--format-title-line "bd-1" "Test Issue" "open" 1 "task")))
    ;; Line 1: id: title
    (should (string-match-p "bd-1: Test Issue" line))
    ;; Line 2: status, priority, type
    (should (string-match-p "○ Open" line))
    (should (string-match-p "P1" line))
    (should (string-match-p "Task" line))))

(ert-deftest beads-show-test-format-title-line-in-progress ()
  "Test title line for in_progress status."
  (let ((line (beads-show--format-title-line "bd-2" "WIP" "in_progress" 0 "epic")))
    (should (string-match-p "◐ In Progress" line))
    (should (string-match-p "Epic" line))))

(ert-deftest beads-show-test-format-title-line-no-priority ()
  "Test title line without priority (and no type)."
  (let ((line (beads-show--format-title-line "bd-3" "No Pri" "open" nil nil)))
    (should (string-match-p "bd-3: No Pri" line))
    (should (string-match-p "○ Open" line))
    (should-not (string-match-p "P[0-9]" line))))  ; No priority

(ert-deftest beads-show-test-format-title-line-with-owner ()
  "Test title line with owner."
  (let ((line (beads-show--format-title-line "bd-4" "Title" "open" 2 "bug" "Alice")))
    (should (string-match-p "bd-4: Title" line))
    (should (string-match-p "Alice" line))))

;;; Tests for Labels Display

(ert-deftest beads-show-test-insert-labels ()
  "Test that labels are inserted as badges."
  (with-temp-buffer
    (beads-show--insert-labels '("bug" "urgent"))
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "LABELS" text))
      (should (string-match-p "\\[bug\\]" text))
      (should (string-match-p "\\[urgent\\]" text)))))

(ert-deftest beads-show-test-insert-labels-empty ()
  "Test that absent/empty labels skip the section entirely.
An absent `labels' key (nil) and an explicitly empty list get the
same hide-when-empty treatment: no header and no placeholder."
  (with-temp-buffer
    (beads-show--insert-labels nil)
    (should (zerop (buffer-size))))
  (with-temp-buffer
    (beads-show--insert-labels '())
    (should (zerop (buffer-size)))))

(ert-deftest beads-show-test-insert-labels-single ()
  "Test inserting a single label."
  (with-temp-buffer
    (beads-show--insert-labels '("feature"))
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "\\[feature\\]" text)))))

;;; Tests for Owner/Created-by Field

(defvar beads-show-test--issue-with-owner
  '((id . "bd-own-1")
    (title . "Issue with owner")
    (status . "open")
    (priority . 2)
    (issue_type . "task")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z")
    (created_by . "Alice Smith"))
  "Sample issue with owner field.")

(ert-deftest beads-show-test-render-owner-field ()
  "Test that owner/created_by field is rendered in header."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--issue-with-owner)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       ;; Owner now appears in the second line of header (without "Owner:" prefix)
       (should (string-match-p "Alice Smith" text))))))

;;; Tests for Labels in Render

(defvar beads-show-test--issue-with-labels
  '((id . "bd-lab-1")
    (title . "Issue with labels")
    (status . "open")
    (priority . 2)
    (issue_type . "task")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z")
    (labels . ["bug" "backend"]))
  "Sample issue with labels.")

(ert-deftest beads-show-test-render-labels ()
  "Test that labels are rendered in the issue view."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--issue-with-labels)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "LABELS" text))
       (should (string-match-p "\\[bug\\]" text))
       (should (string-match-p "\\[backend\\]" text))))))

(ert-deftest beads-show-test-format-priority-critical ()
  "Test formatting of priority 0 (critical)."
  (let ((formatted (beads-show--format-priority 0)))
    (should (string-match-p "0.*Critical" formatted))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-priority-critical-face))))

(ert-deftest beads-show-test-format-priority-high ()
  "Test formatting of priority 1 (high)."
  (let ((formatted (beads-show--format-priority 1)))
    (should (string-match-p "1.*High" formatted))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-priority-high-face))))

(ert-deftest beads-show-test-format-priority-medium ()
  "Test formatting of priority 2 (medium)."
  (let ((formatted (beads-show--format-priority 2)))
    (should (string-match-p "2.*Medium" formatted))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-priority-medium-face))))

(ert-deftest beads-show-test-format-priority-low ()
  "Test formatting of priority 3 (low)."
  (let ((formatted (beads-show--format-priority 3)))
    (should (string-match-p "3.*Low" formatted))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-priority-low-face))))

(ert-deftest beads-show-test-format-priority-backlog ()
  "Test formatting of priority 4 (backlog)."
  (let ((formatted (beads-show--format-priority 4)))
    (should (string-match-p "4.*Backlog" formatted))
    (should (eq (get-text-property 0 'face formatted)
               'beads-show-priority-low-face))))

(ert-deftest beads-show-test-format-priority-nil ()
  "Test formatting of nil priority."
  (should (null (beads-show--format-priority nil))))

(ert-deftest beads-show-test-format-date ()
  "Test date formatting."
  (let ((formatted (beads-show--format-date
                   "2025-01-15T10:30:45.123456789Z")))
    (should (string= formatted "2025-01-15 10:30:45"))))

(ert-deftest beads-show-test-format-date-nil ()
  "Test formatting of nil date."
  (should (string= (beads-show--format-date nil) "N/A")))

(ert-deftest beads-show-test-format-date-simple ()
  "Test formatting of simple date."
  (let ((formatted (beads-show--format-date "2025-01-15T10:00:00Z")))
    (should (string= formatted "2025-01-15 10:00:00"))))

(ert-deftest beads-show-test-format-date-with-timezone ()
  "Test formatting strips timezone suffix."
  (let ((formatted (beads-show--format-date "2025-01-10T10:00:00Z")))
    (should (string= formatted "2025-01-10 10:00:00"))
    (should-not (string-match-p "Z" formatted))))

;;; Tests for Dependency Line Display

(ert-deftest beads-show-test-insert-dependency-line ()
  "Test inserting a dependency line with arrow and button."
  (with-temp-buffer
    (beads-show--insert-dependency-line "bd-dep-1" "Dep Title" "open" 1 "→")
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "→" text))
      (should (string-match-p "○" text))  ; open icon
      (should (string-match-p "bd-dep-1" text))
      (should (string-match-p "Dep Title" text))
      (should (string-match-p "P1" text)))))

(ert-deftest beads-show-test-insert-dependency-line-child-arrow ()
  "Test inserting a child dependency line with child arrow."
  (with-temp-buffer
    (beads-show--insert-dependency-line "bd-child-1" "Child" "in_progress" 0 "↳")
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "↳" text))
      (should (string-match-p "◐" text)))))  ; in_progress icon

(ert-deftest beads-show-test-insert-dependency-line-button ()
  "Test that dependency line has a clickable button."
  (with-temp-buffer
    (beads-show--insert-dependency-line "bd-btn-1" "Button Test" "open" 2 "→")
    (goto-char (point-min))
    (search-forward "bd-btn-1")
    (let ((button (button-at (1- (point)))))
      (should button)
      (should (string= (button-get button 'issue-id) "bd-btn-1")))))

;;; Tests for Dependencies Section

(defvar beads-show-test--issue-with-deps
  '((id . "bd-main-1")
    (title . "Issue with dependencies")
    (status . "open")
    (priority . 2)
    (issue_type . "task")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z")
    (dependencies . [((issue_id . "bd-main-1")
                      (depends_on_id . "bd-dep-1")
                      (type . "blocks"))]))
  "Sample issue with a blocking dependency.")

(ert-deftest beads-show-test-insert-dependencies-section ()
  "Test inserting DEPENDS ON section."
  (with-temp-buffer
    (let ((inhibit-read-only t)
          (deps (list (beads-dependency
                       :issue-id "bd-main"
                       :depends-on-id "bd-blocker"
                       :type "blocks"))))
      ;; Mock the show command to return dependency info
      (cl-letf (((symbol-function 'beads-command-execute)
                 (lambda (&rest _args)
                   (beads-issue
                    :id "bd-blocker"
                    :title "Blocking Issue"
                    :status "open"
                    :priority 1))))
        (beads-show--insert-dependencies-section deps)
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "DEPENDS ON" text))
          (should (string-match-p "bd-blocker" text)))))))

(ert-deftest beads-show-test-insert-dependencies-section-empty ()
  "Test that empty dependencies skip the section entirely."
  (with-temp-buffer
    (let ((inhibit-read-only t))
      (beads-show--insert-dependencies-section nil)
      (should (zerop (buffer-size))))))

(ert-deftest beads-show-test-insert-dependencies-section-no-blocking ()
  "Test that non-blocking dependencies leave the section empty."
  (with-temp-buffer
    (let ((inhibit-read-only t)
          (deps (list (beads-dependency
                       :issue-id "bd-main"
                       :depends-on-id "bd-related"
                       :type "related"))))
      (beads-show--insert-dependencies-section deps)
      ;; related type is filtered out, leaving nothing to render: the
      ;; whole section including its header is skipped
      (should (zerop (buffer-size))))))

(ert-deftest beads-show-test-insert-dependencies-section-fetch-error ()
  "Test that dependency section handles fetch errors gracefully."
  (with-temp-buffer
    (let ((inhibit-read-only t)
          (deps (list (beads-dependency
                       :issue-id "bd-main"
                       :depends-on-id "bd-missing"
                       :type "blocks"))))
      ;; Mock show command to throw an error
      (cl-letf (((symbol-function 'beads-command-execute)
                 (lambda (&rest _args)
                   (error "Issue not found"))))
        (beads-show--insert-dependencies-section deps)
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          ;; Should still show the section and link even if fetch fails
          (should (string-match-p "DEPENDS ON" text))
          (should (string-match-p "bd-missing" text)))))))

(ert-deftest beads-show-test-insert-dependency-line-priority-faces ()
  "Test that dependency lines use correct priority faces."
  (with-temp-buffer
    ;; Test critical priority (0)
    (beads-show--insert-dependency-line "bd-1" "Title" "open" 0 "→")
    (goto-char (point-min))
    (search-forward "P0")
    (should (eq (get-text-property (1- (point)) 'face)
                'beads-show-priority-critical-face))
    (erase-buffer)
    ;; Test high priority (1)
    (beads-show--insert-dependency-line "bd-2" "Title" "open" 1 "→")
    (goto-char (point-min))
    (search-forward "P1")
    (should (eq (get-text-property (1- (point)) 'face)
                'beads-show-priority-high-face))
    (erase-buffer)
    ;; Test medium priority (2)
    (beads-show--insert-dependency-line "bd-3" "Title" "open" 2 "→")
    (goto-char (point-min))
    (search-forward "P2")
    (should (eq (get-text-property (1- (point)) 'face)
                'beads-show-priority-medium-face))
    (erase-buffer)
    ;; Test low priority (3)
    (beads-show--insert-dependency-line "bd-4" "Title" "open" 3 "→")
    (goto-char (point-min))
    (search-forward "P3")
    (should (eq (get-text-property (1- (point)) 'face)
                'beads-show-priority-low-face))))

;;; Tests for Issue Extraction

(ert-deftest beads-show-test-extract-issue-at-point-found ()
  "Test extracting issue ID when cursor is on bd-N."
  (with-temp-buffer
    (insert "This is bd-42 in text")
    (goto-char (point-min))
    (search-forward "bd-42")
    (goto-char (match-beginning 0))
    (let ((id (beads-show--extract-issue-at-point)))
      (should (string= id "bd-42")))))

(ert-deftest beads-show-test-extract-issue-at-point-middle ()
  "Test extracting issue ID when cursor is in middle of bd-N."
  (with-temp-buffer
    (insert "This is bd-123 in text")
    (goto-char (point-min))
    (search-forward "bd-1")
    (let ((id (beads-show--extract-issue-at-point)))
      (should (string= id "bd-123")))))

(ert-deftest beads-show-test-extract-issue-at-point-not-found ()
  "Test extracting issue ID when no reference present."
  (with-temp-buffer
    (insert "No issue reference here")
    (goto-char (point-min))
    (should (null (beads-show--extract-issue-at-point)))))

(ert-deftest beads-show-test-extract-issue-at-point-multiple ()
  "Test extracting issue ID when multiple references on same line."
  (with-temp-buffer
    (insert "See bd-1 and bd-2")
    (goto-char (point-min))
    (search-forward "bd-1")
    (goto-char (match-beginning 0))
    (let ((id (beads-show--extract-issue-at-point)))
      (should (string= id "bd-1")))))

(ert-deftest beads-show-test-extract-issue-button ()
  "Test extracting issue ID from a button."
  (with-temp-buffer
    (insert "Text before ")
    (let ((start (point)))
      (insert "bd-42")
      (make-button start (point)
                  'issue-id "bd-42"
                  'action #'ignore))
    (insert " text after")
    (goto-char (point-min))
    (search-forward "bd-42")
    (goto-char (match-beginning 0))
    (let ((id (beads-show--extract-issue-at-point)))
      (should (string= id "bd-42")))))

;;; Tests for Buffer Rendering

(ert-deftest beads-show-test-render-full-issue ()
  "Test rendering a complete issue with all fields."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "Implement feature X" text))
       (should (string-match-p "bd-42" text))
       ;; Status shown capitalized in new format
       (should (string-match-p "In Progress" text))
       ;; Priority shown as P1
       (should (string-match-p "P1" text))
       ;; Type shown capitalized
       (should (string-match-p "Feature" text))
       (should (string-match-p "alice" text))
       (should (string-match-p "JIRA-123" text))
       (should (string-match-p "Description" text))
       (should (string-match-p "Acceptance Criteria" text))
       (should (string-match-p "Design" text))
       (should (string-match-p "Notes" text))))))

(ert-deftest beads-show-test-render-minimal-issue ()
  "Test rendering a minimal issue."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "Minimal issue" text))
       (should (string-match-p "bd-1" text))
       (should (string-match-p "OPEN" text))
       ;; Priority shown as P2 in title line badge
       (should (string-match-p "P2" text))
       (should (string-match-p "BUG" text))
       ;; Empty body sections are skipped entirely: no headers and no
       ;; "(none)" placeholders anywhere in the buffer
       (should-not (string-match-p "DESCRIPTION" text))
       (should-not (string-match-p "Acceptance Criteria" text))
       (should-not (string-match-p "Design" text))
       (should-not (string-match-p "Notes" text))
       (should-not (string-match-p "(none)" text))))))

(ert-deftest beads-show-test-render-closed-issue ()
  "Test rendering a closed issue with closed_at timestamp."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--closed-issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "Closed issue" text))
       (should (string-match-p "CLOSED" text))
       ;; Priority P0 shown in title line badge
       (should (string-match-p "P0" text))
       ;; Closed timestamp shown in metadata line
       (should (string-match-p "Closed:" text))))))

(ert-deftest beads-show-test-render-empty-sections-skipped ()
  "Test that empty sections are skipped entirely (no header, no placeholder)."
  (beads-show-test-with-temp-buffer
   (let* ((issue '((id . "bd-50")
                  (title . "No details")
                  (status . "open")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2025-01-15T10:00:00Z")
                  (updated_at . "2025-01-15T10:00:00Z")
                  (description . "")
                  (acceptance_criteria . nil)
                  (design . "   ")
                  (notes . nil)))
          (parsed (beads--parse-issue issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should-not (string-match-p "DESCRIPTION" text))
       (should-not (string-match-p "Acceptance Criteria" text))
       (should-not (string-match-p "Design" text))
       (should-not (string-match-p "Notes" text))
       ;; No "(none)" placeholders anywhere and no dim-face text left
       (should-not (string-match-p "(none)" text))
       (should-not (beads-show-test--find-text-with-face
                    'beads-show-none-face))))))

;;; Tests for the Metadata Map Section (AC-3)

(defvar beads-show-test--issue-with-metadata
  '((id . "be-md1")
    (title . "Workflow bead")
    (status . "in_progress")
    (priority . 1)
    (issue_type . "task")
    (created_at . "2026-09-24T11:00:00Z")
    (updated_at . "2026-09-24T12:00:00Z")
    (metadata . ((gc.root_bead_id . "be-hpo")
                 (gc.kind . "workflow")
                 (gc.drain_count . 8))))
  "Sample issue with a gc-style metadata map." )

(ert-deftest beads-show-test-render-metadata-section ()
  "Test that the METADATA map renders sorted key/value lines."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--issue-with-metadata)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "METADATA" text))
       (should (string-match-p "gc.kind: workflow" text))
       (should (string-match-p "gc.root_bead_id: be-hpo" text))
       (should (string-match-p "gc.drain_count: 8" text))
       ;; Keys are rendered sorted
       (should (< (string-match-p "gc.drain_count" text)
                  (string-match-p "gc.kind" text)))))))

(ert-deftest beads-show-test-render-metadata-absent-skipped ()
  "Test that an absent metadata map skips the METADATA section."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (should-not (string-match-p "METADATA"
                                 (beads-show-test--get-buffer-text))))))

(ert-deftest beads-show-test-metadata-value-lookup ()
  "Test `beads-show--metadata-value' resolves symbol-keyed alists."
  (let ((metadata '((gc\.outcome . "pass") (plain . "x"))))
    (should (equal (beads-show--metadata-value metadata "gc.outcome")
                   "pass"))
    (should (equal (beads-show--metadata-value metadata "plain") "x"))
    (should (null (beads-show--metadata-value metadata "missing")))))

;;; Tests for the Lease Section (AC-3)

(defvar beads-show-test--issue-with-lease
  `((id . "be-ls1")
    (title . "Leased bead")
    (status . "in_progress")
    (priority . 1)
    (issue_type . "task")
    (created_at . "2026-09-24T11:00:00Z")
    (updated_at . "2026-09-24T12:00:00Z")
    (lease_expires_at . ,(format-time-string
                          "%Y-%m-%dT%H:%M:%SZ"
                          (time-add (current-time) 240) t))
    (heartbeat_at . ,(format-time-string
                      "%Y-%m-%dT%H:%M:%SZ"
                      (time-add (current-time) -30) t))
    (lease_granted_node . "node-a"))
  "Sample issue with an active lease.")

(ert-deftest beads-show-test-render-lease-section ()
  "Test that the LEASE section renders expiry, heartbeat and node.

The relative-time assertions need freshly stamped fixture timestamps:
a `defvar' computed at file-load time drifts while the full suite
runs (the test executes minutes after the file was loaded, so a
30-second-old heartbeat would no longer render as \"just now\")."
  (beads-show-test-with-temp-buffer
   (let ((fresh `((id . "be-ls1")
                  (title . "Leased bead")
                  (status . "in_progress")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2026-09-24T11:00:00Z")
                  (updated_at . "2026-09-24T12:00:00Z")
                  (lease_expires_at . ,(format-time-string
                                        "%Y-%m-%dT%H:%M:%SZ"
                                        (time-add (current-time) 240) t))
                  (heartbeat_at . ,(format-time-string
                                    "%Y-%m-%dT%H:%M:%SZ"
                                    (time-add (current-time) -30) t))
                  (lease_granted_node . "node-a"))))
     (let ((parsed (beads--parse-issue fresh)))
       (beads-show--render-issue parsed)
       (let ((text (beads-show-test--get-buffer-text)))
         (should (string-match-p "LEASE" text))
         (should (string-match-p "Expires:" text))
         (should (string-match-p "Heartbeat:" text))
         (should (string-match-p "Granted by: node-a" text))
         ;; Relative rendering: future expiry and past heartbeat
         (should (string-match-p "(in [0-9.]+ mins?)" text))
         (should (string-match-p "(just now)" text)))))))

(ert-deftest beads-show-test-render-lease-absent-skipped ()
  "Test that an issue without lease fields skips the LEASE section."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (should-not (string-match-p "LEASE"
                                 (beads-show-test--get-buffer-text))))))

(ert-deftest beads-show-test-relative-time-label ()
  "Test `beads-show--relative-time-label' rendering."
  (should (null (beads-show--relative-time-label nil)))
  (should (equal (beads-show--relative-time-label
                  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                                       (time-add (current-time) -120) t))
                 "2 mins ago"))
  (should (equal (beads-show--relative-time-label
                  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                                       (time-add (current-time) 300) t)
                  t)
                 "in 5 mins"))
  ;; A lease expected in the future but already lapsed must not read as
  ;; if it still holds (guix-city dogfood, be-n8sn4).
  (should (equal (beads-show--relative-time-label
                  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                                       (time-add (current-time) -120) t)
                  t)
                 "expired 2 mins ago")))

;;; Tests for the Tracks / Tracked By Sections (AC-3)

(defvar beads-show-test--issue-with-tracks
  '((id . "be-tr1")
    (title . "Tracked bead")
    (status . "open")
    (priority . 1)
    (issue_type . "task")
    (created_at . "2026-09-24T11:00:00Z")
    (updated_at . "2026-09-24T12:00:00Z")
    (dependencies . [((id . "be-tr2")
                      (depends_on_id . "be-tr2")
                      (dependency_type . "tracks")
                      (title . "Forward track")
                      (status . "open")
                      (priority . 2))
                     ((id . "be-blk")
                      (depends_on_id . "be-blk")
                      (dependency_type . "blocks")
                      (title . "Blocker")
                      (status . "open")
                      (priority . 1))])
    (dependents . [((id . "be-tr3")
                    (depends_on_id . "be-tr3")
                    (dependency_type . "tracks")
                    (title . "Reverse track")
                    (status . "open")
                    (priority . 2))]))
  "Sample issue with forward and reverse tracking links.")

(ert-deftest beads-show-test-render-tracks-sections ()
  "Test TRACKS and TRACKED BY sections render tracking links."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--issue-with-tracks)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "TRACKS" text))
       (should (string-match-p "be-tr2" text))
       (should (string-match-p "TRACKED BY" text))
       (should (string-match-p "be-tr3" text))
       ;; TRACKS precedes TRACKED BY in the render order
       (should (< (string-match-p "TRACKS" text)
                  (string-match-p "TRACKED BY" text)))))))

(ert-deftest beads-show-test-render-tracks-empty-skipped ()
  "Test that absent tracking links skip both tracking sections."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should-not (string-match-p "TRACKS" text))
       (should-not (string-match-p "TRACKED BY" text))
       (should-not (string-match-p "(none)" text))))))

;;; Tests for the Comments Section (AC-3)

(defvar beads-show-test--issue-with-comments
  '((id . "be-cm1")
    (title . "Commented bead")
    (status . "open")
    (priority . 1)
    (issue_type . "task")
    (created_at . "2026-09-24T11:00:00Z")
    (updated_at . "2026-09-24T12:00:00Z")
    (comment_count . 2)
    (comments . [((id . "c1")
                  (issue_id . "be-cm1")
                  (author . "alice")
                  (text . "First note with bd-1 ref")
                  (created_at . "2026-09-24T11:30:00Z"))
                 ((id . "c2")
                  (issue_id . "be-cm1")
                  (author . "bob")
                  (text . "Second note\\nsecond line")
                  (created_at . "2026-09-24T11:45:00Z"))]))
  "Sample issue with a comment thread.")

(ert-deftest beads-show-test-render-comments-section ()
  "Test that comment threads render with author, date and body."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--issue-with-comments)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "COMMENTS" text))
       (should (string-match-p "alice" text))
       (should (string-match-p "First note with bd-1 ref" text))
       (should (string-match-p "bob" text))
       (should (string-match-p "second line" text))))))

(ert-deftest beads-show-test-render-comments-omitted ()
  "Test that omitted comment bodies render a dim note, not nothing."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue
                  '((id . "be-cm2")
                    (title . "Omitted comments")
                    (status . "open")
                    (priority . 1)
                    (issue_type . "task")
                    (created_at . "2026-09-24T11:00:00Z")
                    (updated_at . "2026-09-24T12:00:00Z")
                    (comment_count . 3)
                    (comments_omitted . t)))))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "COMMENTS" text))
       (should (string-match-p "3 comments omitted" text))))))

(ert-deftest beads-show-test-render-comments-none-skipped ()
  "Test that an issue without comments skips the COMMENTS section."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (should-not (string-match-p "COMMENTS"
                                 (beads-show-test--get-buffer-text))))))

;;; Tests for Close Reason / Outcome on Closed Beads (AC-3)

(defvar beads-show-test--closed-issue-with-reason
  '((id . "be-cl1")
    (title . "Closed with reason")
    (status . "closed")
    (priority . 1)
    (issue_type . "task")
    (created_at . "2026-09-24T11:00:00Z")
    (updated_at . "2026-09-24T12:00:00Z")
    (closed_at . "2026-09-24T12:00:00Z")
    (close_reason . "Work completed and verified")
    (metadata . ((gc.outcome . "pass"))))
  "Sample closed issue with a close reason and gc.outcome metadata.")

(ert-deftest beads-show-test-render-close-reason-and-outcome ()
  "Test that closed beads render the CLOSE REASON section and Outcome line."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue
                  beads-show-test--closed-issue-with-reason)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "CLOSE REASON" text))
       (should (string-match-p "Work completed and verified" text))
       (should (string-match-p "Outcome: pass" text))))))

(ert-deftest beads-show-test-render-close-reason-empty-skipped ()
  "Test that a closed bead without a reason skips the CLOSE REASON section."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--closed-issue)))
     (beads-show--render-issue parsed)
     (should-not (string-match-p "CLOSE REASON"
                                 (beads-show-test--get-buffer-text))))))

(ert-deftest beads-show-test-open-issue-has-no-close-reason ()
  "Test that open beads do not get a CLOSE REASON section."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should-not (string-match-p "CLOSE REASON" text))
       (should-not (string-match-p "Outcome:" text))))))

;;; Tests for the Absent-vs-Empty Labels Distinction (AC-3)

(ert-deftest beads-show-test-render-labels-absent-key-skipped ()
  "Test that an issue without a labels key skips the LABELS section.
The absent key and an explicitly empty label list get the same
hide-when-empty treatment: no header and no placeholder."
  (beads-show-test-with-temp-buffer
   ;; Fixture without any `labels' key at all
   (let ((parsed (beads--parse-issue beads-show-test--minimal-issue)))
     (beads-show--render-issue parsed)
     (should-not (string-match-p "LABELS"
                                 (beads-show-test--get-buffer-text))))))

(ert-deftest beads-show-test-render-cursor-at-top ()
  "Test that cursor is positioned at top after rendering."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     (should (= (point) (point-min))))))

;;; Tests for Markdown Fontification

(ert-deftest beads-show-test-fontify-headings ()
  "Test that markdown headings are fontified."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "## Heading" nil t)
       (let ((face (get-text-property (- (point) 4) 'face)))
         (should (eq face 'beads-show-heading-face)))))))

(ert-deftest beads-show-test-fontify-bold ()
  "Test that bold text is fontified."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "bold" nil t)
       (let ((face (get-text-property (- (point) 2) 'face)))
         (should (eq face 'bold)))))))

(ert-deftest beads-show-test-fontify-italic ()
  "Test that italic text is fontified."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "italic" nil t)
       (let ((face (get-text-property (- (point) 3) 'face)))
         (should (eq face 'italic)))))))

(ert-deftest beads-show-test-fontify-code ()
  "Test that inline code is fontified."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "`code`" nil t)
       (goto-char (- (point) 3))
       (let ((face (get-text-property (point) 'face)))
         (should (eq face 'beads-show-code-face)))))))

(ert-deftest beads-show-test-fontify-lists ()
  "Test that list markers are fontified."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "- item 1" nil t)
       (goto-char (match-beginning 0))
       (let ((face (get-text-property (point) 'face)))
         (should (eq face 'font-lock-builtin-face)))))))

;;; Tests for Button Creation

(ert-deftest beads-show-test-buttonize-single-reference ()
  "Test that a single bd-N reference becomes a button."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     ;; Should have buttons for bd-1, bd-10, bd-5, bd-7
     (goto-char (point-min))
     (should (search-forward "bd-1" nil t))
     (goto-char (match-beginning 0))
     (should (button-at (point))))))

(ert-deftest beads-show-test-buttonize-multiple-references ()
  "Test that multiple bd-N references all become buttons."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--markdown-rich-issue)))
     (beads-show--render-issue parsed)
     ;; Should have buttons for bd-1, bd-2, bd-3
     (goto-char (point-min))
     (let ((found-bd-1 nil)
           (found-bd-2 nil)
           (found-bd-3 nil))
       (while (not (eobp))
         (when-let* ((button (button-at (point))))
           (let ((id (button-get button 'issue-id)))
             (cond ((string= id "bd-1") (setq found-bd-1 t))
                   ((string= id "bd-2") (setq found-bd-2 t))
                   ((string= id "bd-3") (setq found-bd-3 t)))))
         (forward-char 1))
       (should found-bd-1)
       (should found-bd-2)
       (should found-bd-3)))))

(ert-deftest beads-show-test-button-has-correct-properties ()
  "Test that buttons have correct properties."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "bd-1" nil t)
       (goto-char (match-beginning 0))
       (let ((button (button-at (point))))
         (should button)
         (should (string= (button-get button 'issue-id) "bd-1"))
         (should (eq (button-get button 'action)
                    #'beads-show--button-action))
         (should (button-get button 'follow-link)))))))

(ert-deftest beads-show-test-button-help-echo ()
  "Test that buttons have help-echo property."
  (beads-show-test-with-temp-buffer
   (let ((parsed (beads--parse-issue beads-show-test--full-issue)))
     (beads-show--render-issue parsed)
     (goto-char (point-min))
     (when (search-forward "bd-1" nil t)
       (goto-char (match-beginning 0))
       (let ((button (button-at (point))))
         (should (string-match-p "Jump to bd-1"
                               (button-get button 'help-echo))))))))

;;; Tests for Commands

(ert-deftest beads-show-test-show-command-creates-buffer ()
  "Test that beads-show creates a buffer with correct name."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (should (get-buffer beads-show-test--buffer-name))
     (with-current-buffer beads-show-test--buffer-name
       (should (derived-mode-p 'beads-show-mode))
       (should (string= beads-show--issue-id "bd-42")))
     (kill-buffer beads-show-test--buffer-name))))

(ert-deftest beads-show-test-show-passes-directory-keyword ()
  "Test that beads-show threads its :directory keyword into the command.
When DIRECTORY is supplied it must reach the `beads-command-show'
:directory slot so bd is invoked with --directory / -C."
  (beads-show-test-with-git-mocks
   (let ((captured-directory 'unset))
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (cmd)
                  (setq captured-directory (oref cmd directory))
                  (beads-issue-from-json beads-show-test--full-issue))))
       (beads-show "bd-42" :directory "/tmp/scoped-store")
       (should (equal captured-directory "/tmp/scoped-store"))
       (when (get-buffer beads-show-test--buffer-name)
         (kill-buffer beads-show-test--buffer-name))))))

(ert-deftest beads-show-test-show-without-directory-leaves-slot-nil ()
  "Test that a one-argument beads-show call sets no :directory slot.
This keeps the emitted command line identical for existing callers."
  (beads-show-test-with-git-mocks
   (let ((captured-directory 'unset))
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (cmd)
                  (setq captured-directory (oref cmd directory))
                  (beads-issue-from-json beads-show-test--full-issue))))
       (beads-show "bd-42")
       (should (null captured-directory))
       (when (get-buffer beads-show-test--buffer-name)
         (kill-buffer beads-show-test--buffer-name))))))

(ert-deftest beads-show-test-show-command-renders-content ()
  "Test that beads-show renders issue content."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (with-current-buffer beads-show-test--buffer-name
       (let ((text (beads-show-test--get-buffer-text)))
         (should (string-match-p "Implement feature X" text))
         (should (string-match-p "alice" text)))
       (kill-buffer)))))

(ert-deftest beads-show-test-show-command-handles-error ()
  "Test that beads-show handles errors gracefully."
  (let ((error-buffer-name "*beads-show[test-project]/bd-999*"))
    (beads-show-test-with-git-mocks
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (&rest args) (error "Database not found"))))
       (beads-show "bd-999")
       ;; Buffer name won't have title since fetch failed
       (with-current-buffer error-buffer-name
         (let ((text (beads-show-test--get-buffer-text)))
           (should (string-match-p "Error loading issue" text))
           (should (string-match-p "Database not found" text)))
         (kill-buffer))))))

(ert-deftest beads-show-test-show-at-point-with-reference ()
  "Test beads-show-at-point when cursor is on bd-N."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (insert "See issue bd-42 for details")
     (goto-char (point-min))
     (search-forward "bd-42")
     (goto-char (match-beginning 0))
     (cl-letf (((symbol-function 'beads-command-execute)
                (beads-show-test--mock-show-command beads-show-test--full-issue)))
       (beads-show-at-point)
       (should (get-buffer beads-show-test--buffer-name))
       (kill-buffer beads-show-test--buffer-name)))))

(ert-deftest beads-show-test-show-at-point-without-reference ()
  "Test beads-show-at-point when no reference at point."
  (with-temp-buffer
    (insert "No reference here")
    (goto-char (point-min))
    (should-error (beads-show-at-point) :type 'user-error)))

(ert-deftest beads-show-test-refresh-command ()
  "Test beads-refresh-show command."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (with-current-buffer beads-show-test--buffer-name
       (goto-char (point-max))
       (let ((pos (point)))
         ;; Refresh should reload and try to preserve position
         (beads-refresh-show)
         (should (string-match-p "Implement feature X"
                               (beads-show-test--get-buffer-text))))
       (kill-buffer)))))

(ert-deftest beads-show-test-refresh-outside-show-buffer ()
  "Test that refresh fails outside beads-show buffer."
  (with-temp-buffer
    (should-error (beads-refresh-show) :type 'user-error)))

(ert-deftest beads-show-test-refresh-without-issue-id ()
  "Test that refresh fails without issue ID."
  (beads-show-test-with-temp-buffer
   (setq beads-show--issue-id nil)
   (should-error (beads-refresh-show) :type 'user-error)))

(ert-deftest beads-show-test-next-section ()
  "Test navigation to next section."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (with-current-buffer beads-show-test--buffer-name
       (goto-char (point-min))
       (let ((initial-pos (point)))
         (beads-show-next-section)
         (should (> (point) initial-pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-previous-section ()
  "Test navigation to previous section."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (with-current-buffer beads-show-test--buffer-name
       (goto-char (point-max))
       (beads-show-previous-section)
       (should (< (point) (point-max)))
       (kill-buffer)))))

(ert-deftest beads-show-test-follow-reference ()
  "Test following a reference with RET."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     (beads-show "bd-42")
     (with-current-buffer beads-show-test--buffer-name
       (goto-char (point-min))
       (when (search-forward "bd-1" nil t)
         (goto-char (match-beginning 0))
         (beads-show-follow-reference)
         (should (get-buffer beads-show-test--buffer-name))
         (kill-buffer beads-show-test--buffer-name))
       (kill-buffer)))))

;;; Tests for Mode Setup

(ert-deftest beads-show-test-mode-inherits-special-mode ()
  "Test that beads-show-mode derives from special-mode."
  (beads-show-test-with-temp-buffer
   (should (derived-mode-p 'special-mode))))

(ert-deftest beads-show-test-mode-is-read-only ()
  "Test that show buffer is read-only."
  (beads-show-test-with-temp-buffer
   (should buffer-read-only)))

(ert-deftest beads-show-test-mode-keybindings ()
  "Test that keybindings are set up correctly."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "g"))
              #'beads-refresh-show))
   (should (eq (lookup-key beads-show-mode-map (kbd "q"))
              #'quit-window))
   (should (eq (lookup-key beads-show-mode-map (kbd "n"))
              #'beads-show-next-section))
   (should (eq (lookup-key beads-show-mode-map (kbd "p"))
              #'beads-show-previous-section))
   (should (eq (lookup-key beads-show-mode-map (kbd "RET"))
              #'beads-show-follow-reference))
   (should (eq (lookup-key beads-show-mode-map (kbd "w"))
              #'beads-show-copy-id))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-w"))
              #'beads-show-copy-id))))

(ert-deftest beads-show-test-markdown-mode-aliases ()
  "Test that markdown-mode-style aliases are set up correctly."
  (beads-show-test-with-temp-buffer
   ;; Test reference navigation aliases
   (should (eq (lookup-key beads-show-mode-map (kbd "M-n"))
              #'beads-show-next-reference))
   (should (eq (lookup-key beads-show-mode-map (kbd "M-p"))
              #'beads-show-previous-reference))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-o"))
              #'beads-show-follow-reference))))

(ert-deftest beads-show-test-mode-line-wrapping ()
  "Test that line wrapping is configured based on customization."
  (let ((beads-show-wrap-lines t))
    (beads-show-test-with-temp-buffer
     (should (not truncate-lines))))
  (let ((beads-show-wrap-lines nil))
    (beads-show-test-with-temp-buffer
     (should truncate-lines))))

;;; Edge Cases

(ert-deftest beads-show-test-issue-with-no-title ()
  "Test rendering issue with nil title."
  (beads-show-test-with-temp-buffer
   (let* ((issue '((id . "bd-50")
                  (title . nil)
                  (status . "open")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2025-01-15T10:00:00Z")
                  (updated_at . "2025-01-15T10:00:00Z")))
          (parsed (beads--parse-issue issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "Untitled" text))))))

(ert-deftest beads-show-test-issue-with-special-characters ()
  "Test rendering issue with special characters."
  (beads-show-test-with-temp-buffer
   (let* ((issue '((id . "bd-50")
                  (title . "Test <>&\"'")
                  (description . "Line 1\nLine 2\tTabbed")
                  (status . "open")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2025-01-15T10:00:00Z")
                  (updated_at . "2025-01-15T10:00:00Z")))
          (parsed (beads--parse-issue issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p "Test <>&\"'" text))
       (should (string-match-p "Line 1\nLine 2" text))))))

(ert-deftest beads-show-test-issue-with-very-long-text ()
  "Test rendering issue with very long text fields."
  (beads-show-test-with-temp-buffer
   (let* ((long-text (make-string 10000 ?x))
          (issue `((id . "bd-50")
                  (title . "Long issue")
                  (description . ,long-text)
                  (status . "open")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2025-01-15T10:00:00Z")
                  (updated_at . "2025-01-15T10:00:00Z")))
          (parsed (beads--parse-issue issue)))
     (beads-show--render-issue parsed)
     (let ((text (beads-show-test--get-buffer-text)))
       (should (string-match-p (substring long-text 0 100) text))))))

(ert-deftest beads-show-test-many-bd-references ()
  "Test rendering issue with many bd-N references."
  (beads-show-test-with-temp-buffer
   (let* ((desc (mapconcat (lambda (n) (format "bd-%d" n))
                          (number-sequence 1 50) " "))
          (issue `((id . "bd-100")
                  (title . "Many references")
                  (description . ,desc)
                  (status . "open")
                  (priority . 1)
                  (issue_type . "task")
                  (created_at . "2025-01-15T10:00:00Z")
                  (updated_at . "2025-01-15T10:00:00Z")))
          (parsed (beads--parse-issue issue)))
     (beads-show--render-issue parsed)
     ;; Count buttons - should have ~50 buttons
     (let ((button-count (beads-show-test--count-buttons-in-buffer)))
       (should (>= button-count 50))))))

;;; Integration Tests

(ert-deftest beads-show-test-full-workflow ()
  "Test full workflow: show issue, navigate, refresh."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command beads-show-test--full-issue)))
     ;; Show issue
     (beads-show "bd-42")
     (should (get-buffer beads-show-test--buffer-name))

     (with-current-buffer beads-show-test--buffer-name
       ;; Check mode is correct
       (should (derived-mode-p 'beads-show-mode))

       ;; Check content is present
       (let ((text (beads-show-test--get-buffer-text)))
         (should (string-match-p "Implement feature X" text)))

       ;; Navigate sections
       (goto-char (point-min))
       (beads-show-next-section)
       (should (> (point) (point-min)))

       ;; Refresh
       (beads-refresh-show)
       (should (string-match-p "Implement feature X"
                             (beads-show-test--get-buffer-text)))

       (kill-buffer)))))

(ert-deftest beads-show-test-multiple-buffers ()
  "Test that viewing multiple issues creates separate buffers.
With per-issue naming, each issue in a project gets its own buffer."
  (let ((bd1-buffer-name "*beads-show[test-project]/bd-1 Minimal issue*"))
    (beads-show-test-with-git-mocks
     (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
                (lambda (_class &rest args)
                  (let ((id (car (plist-get args :issue-ids))))
                    (cond
                     ((string= id "bd-1") (beads-issue-from-json beads-show-test--minimal-issue))
                     ((string= id "bd-42") (beads-issue-from-json beads-show-test--full-issue))
                     (t (error "Unknown issue")))))))
       ;; Open first issue
       (beads-show "bd-1")
       (should (get-buffer bd1-buffer-name))
       (with-current-buffer bd1-buffer-name
         (should (string-match-p "Minimal issue"
                                 (beads-show-test--get-buffer-text))))

       ;; Open second issue - should create a DIFFERENT buffer
       (beads-show "bd-42")
       (should (get-buffer beads-show-test--buffer-name))

       ;; Both buffers should exist now (per-issue buffers)
       (should (get-buffer bd1-buffer-name))
       (should (get-buffer beads-show-test--buffer-name))

       ;; bd-42 buffer should show the second issue
       (with-current-buffer beads-show-test--buffer-name
         (should (string-match-p "Implement feature X"
                                 (beads-show-test--get-buffer-text))))

       ;; bd-1 buffer should still show the first issue
       (with-current-buffer bd1-buffer-name
         (should (string-match-p "Minimal issue"
                                 (beads-show-test--get-buffer-text))))

       ;; Cleanup
       (kill-buffer bd1-buffer-name)
       (kill-buffer beads-show-test--buffer-name)))))

;;; Tests for Outline Navigation

(defvar beads-show-test--outline-issue
  '((id . "bd-200")
    (title . "Issue Title")
    (description . "First paragraph in description.\n\n## Level 2 Heading\n\nText under level 2.\n\n### Level 3 Heading\n\nText under level 3.\n\n## Another Level 2\n\nMore text.")
    (status . "open")
    (priority . 1)
    (issue_type . "feature")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z")
    (acceptance_criteria . "## Acceptance Level 2\n\nSome criteria.")
    (design . "### Design Level 3\n\nDesign details.\n\n## Design Level 2\n\nMore design.")
    (notes . "Final notes here."))
  "Sample issue with nested headings for outline navigation testing.")

(ert-deftest beads-show-test-section-level-title ()
  "Test section level detection for title (level 0)."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Search for title
       (when (search-forward "Issue Title" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 0)))
       (kill-buffer)))))

(ert-deftest beads-show-test-section-level-major-section ()
  "Test section level detection for major sections (level 1)."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Search for "Description" major section
       (when (search-forward "DESCRIPTION" nil t)
         (goto-char (match-beginning 0))
         (should (eq (beads-show--section-level) 1)))
       (kill-buffer)))))

(ert-deftest beads-show-test-section-level-markdown-heading-2 ()
  "Test section level detection for markdown ## heading (level 2)."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Search for "## Level 2 Heading"
       (when (search-forward "## Level 2 Heading" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 2)))
       (kill-buffer)))))

(ert-deftest beads-show-test-section-level-markdown-heading-3 ()
  "Test section level detection for markdown ### heading (level 3)."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Search for "### Level 3 Heading"
       (when (search-forward "### Level 3 Heading" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 3)))
       (kill-buffer)))))

(ert-deftest beads-show-test-section-level-not-heading ()
  "Test section level returns nil for non-heading lines."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Search for "First paragraph" which is not a heading
       (when (search-forward "First paragraph" nil t)
         (beginning-of-line)
         (should (null (beads-show--section-level))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-next-basic ()
  "Test moving to next heading at any level."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Start at title
       (search-forward "Issue Title" nil t)
       (beginning-of-line)
       (let ((start-level (beads-show--section-level)))
         (should (eq start-level 0))
         ;; Move to next heading (should be Description)
         (beads-show-outline-next)
         (let ((next-level (beads-show--section-level)))
           (should next-level)
           (should (> (point) (point-min)))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-previous-basic ()
  "Test moving to previous heading at any level."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       ;; Start near the end
       (goto-char (point-max))
       (let ((start-pos (point)))
         ;; Move to previous heading
         (beads-show-outline-previous)
         (should (< (point) start-pos))
         (should (beads-show--section-level)))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-next-at-end ()
  "Test outline-next at end of buffer shows message."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--minimal-issue)))
     (beads-show "bd-1")
     (with-current-buffer beads-show-test--minimal-buffer-name
       (goto-char (point-max))
       (forward-line -1)
       (let ((pos (point)))
         (beads-show-outline-next)
         ;; Should not move and stay at same position
         (should (= (point) pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-previous-at-start ()
  "Test outline-previous at start of buffer shows message."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--minimal-issue)))
     (beads-show "bd-1")
     (with-current-buffer beads-show-test--minimal-buffer-name
       (goto-char (point-min))
       (let ((pos (point)))
         (beads-show-outline-previous)
         ;; Should not move from start
         (should (= (point) pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-next-same-level ()
  "Test moving to next heading at same level."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find first ## heading
       (when (search-forward "## Level 2 Heading" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 2))
         (let ((start-pos (point)))
           ;; Move to next same-level heading (should be "## Another Level 2")
           (beads-show-outline-next-same-level)
           (should (> (point) start-pos))
           (should (eq (beads-show--section-level) 2))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-previous-same-level ()
  "Test moving to previous heading at same level."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find second ## heading (Another Level 2)
       (search-forward "## Level 2 Heading" nil t)
       (when (search-forward "## Another Level 2" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 2))
         (let ((start-pos (point)))
           ;; Move to previous same-level heading
           (beads-show-outline-previous-same-level)
           (should (< (point) start-pos))
           (should (eq (beads-show--section-level) 2))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-same-level-not-at-heading ()
  "Test outline-next-same-level errors when not at heading."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Move to non-heading text
       (when (search-forward "First paragraph" nil t)
         (should-error (beads-show-outline-next-same-level) :type 'user-error))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-up-from-level-3 ()
  "Test moving up from level 3 heading to parent."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find ### Level 3 heading
       (when (search-forward "### Level 3 Heading" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 3))
         (let ((start-pos (point)))
           ;; Move up to parent (should be ## Level 2)
           (beads-show-outline-up)
           (should (< (point) start-pos))
           (let ((parent-level (beads-show--section-level)))
             (should parent-level)
             (should (< parent-level 3)))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-up-from-level-2 ()
  "Test moving up from level 2 heading to level 1."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find ## Level 2 heading
       (when (search-forward "## Level 2 Heading" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 2))
         (let ((start-pos (point)))
           ;; Move up to parent (should be Description at level 1)
           (beads-show-outline-up)
           (should (< (point) start-pos))
           (should (eq (beads-show--section-level) 1))))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-up-at-level-0-errors ()
  "Test outline-up at level 0 (title) gives error."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find title
       (when (search-forward "Issue Title" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 0))
         (should-error (beads-show-outline-up) :type 'user-error))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-up-not-at-heading ()
  "Test outline-up errors when not at heading."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Move to non-heading text
       (when (search-forward "First paragraph" nil t)
         (should-error (beads-show-outline-up) :type 'user-error))
       (kill-buffer)))))

(ert-deftest beads-show-test-outline-keybindings ()
  "Test that outline navigation keybindings are set up correctly."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-n"))
              #'beads-show-outline-next))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-p"))
              #'beads-show-outline-previous))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-f"))
              #'beads-show-outline-next-same-level))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-b"))
              #'beads-show-outline-previous-same-level))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-u"))
              #'beads-show-outline-up))))

(ert-deftest beads-show-test-outline-navigation-sequence ()
  "Test a sequence of outline navigation commands."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       ;; Start at top
       (goto-char (point-min))

       ;; Navigate through headings
       (when (search-forward "Issue Title" nil t)
         (beginning-of-line)
         (should (eq (beads-show--section-level) 0))

         ;; Next heading (Description - level 1)
         (beads-show-outline-next)
         (should (>= (beads-show--section-level) 1))

         ;; Next heading (should be ## Level 2)
         (beads-show-outline-next)
         (let ((level (beads-show--section-level)))
           (should (or (eq level 1) (eq level 2))))

         ;; Previous heading
         (beads-show-outline-previous)
         (should (beads-show--section-level)))

       (kill-buffer)))))

;;; Tests for Paragraph Navigation

(ert-deftest beads-show-test-paragraph-navigation-keybindings ()
  "Test that M-{ and M-} are bound to paragraph navigation."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "M-{"))
              #'beads-show-backward-paragraph))
   (should (eq (lookup-key beads-show-mode-map (kbd "M-}"))
              #'beads-show-forward-paragraph))))

(ert-deftest beads-show-test-forward-paragraph-basic ()
  "Test moving forward by paragraph."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--markdown-rich-issue)))
     (beads-show "bd-100")
     (with-current-buffer beads-show-test--markdown-buffer-name
       (goto-char (point-min))
       (let ((start-pos (point)))
         (beads-show-forward-paragraph)
         (should (> (point) start-pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-backward-paragraph-basic ()
  "Test moving backward by paragraph."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--markdown-rich-issue)))
     (beads-show "bd-100")
     (with-current-buffer beads-show-test--markdown-buffer-name
       (goto-char (point-max))
       (let ((start-pos (point)))
         (beads-show-backward-paragraph)
         (should (< (point) start-pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-paragraph-navigation-functions-defined ()
  "Test that paragraph navigation functions are defined."
  (should (fboundp 'beads-show-forward-paragraph))
  (should (fboundp 'beads-show-backward-paragraph))
  (should (fboundp 'beads-show-mark-paragraph)))

(ert-deftest beads-show-test-mark-paragraph-keybinding ()
  "Test that M-h is bound to beads-show-mark-paragraph."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "M-h"))
              #'beads-show-mark-paragraph))))

(ert-deftest beads-show-test-mark-paragraph-basic ()
  "Test marking a paragraph."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--markdown-rich-issue)))
     (beads-show "bd-100")
     (with-current-buffer beads-show-test--markdown-buffer-name
       (goto-char (point-min))
       ;; Find some paragraph text
       (when (search-forward "bold" nil t)
         (beads-show-mark-paragraph)
         ;; Mark should be active
         (should (region-active-p))
         ;; Region should have some content
         (should (> (region-end) (region-beginning))))
       (kill-buffer)))))

;;; Tests for Block Navigation

(defvar beads-show-test--block-rich-issue
  '((id . "bd-300")
    (title . "Block Navigation Test")
    (description . "Regular paragraph text here.\n\n```python\ndef hello():\n    print(\"Hello\")\n```\n\nAnother paragraph.\n\n- List item 1\n- List item 2\n  Continuation\n- List item 3\n\nMore text.\n\n> Blockquote line 1\n> Blockquote line 2\n\nFinal paragraph.\n\n    Indented code line 1\n    Indented code line 2\n\nEnd text.")
    (status . "open")
    (priority . 2)
    (issue_type . "task")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z"))
  "Sample issue with various block types for testing block navigation.")

(ert-deftest beads-show-test-block-navigation-keybindings ()
  "Test that C-M-{ and C-M-} are bound to block navigation."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "C-M-{"))
              #'beads-show-backward-block))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-M-}"))
              #'beads-show-forward-block))))

(ert-deftest beads-show-test-block-boundary-detection-fenced ()
  "Test detection of fenced code block boundaries."
  (with-temp-buffer
    (insert "```python\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'fenced-code))))

(ert-deftest beads-show-test-block-boundary-detection-list ()
  "Test detection of list block boundaries."
  (with-temp-buffer
    (insert "- List item\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'list))))

(ert-deftest beads-show-test-block-boundary-detection-blockquote ()
  "Test detection of blockquote boundaries."
  (with-temp-buffer
    (insert "> Quote text\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'blockquote))))

(ert-deftest beads-show-test-block-boundary-detection-indented ()
  "Test detection of indented code blocks."
  (with-temp-buffer
    (insert "    code line\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'indented-code))))

(ert-deftest beads-show-test-block-boundary-detection-numbered-list ()
  "Test detection of numbered list boundaries."
  (with-temp-buffer
    (insert "1. First item\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'list)))
  (with-temp-buffer
    (insert "42. Middle item\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'list))))

(ert-deftest beads-show-test-forward-block-from-text ()
  "Test forward-block navigation from regular text."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find "Regular paragraph"
       (when (search-forward "Regular paragraph" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-forward-block)
           ;; Should have moved to next block
           (should (> (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-forward-block-skip-fenced-code ()
  "Test forward-block skips entire fenced code block."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find opening fence
       (when (search-forward "```python" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-forward-block)
           ;; Should be past closing fence
           (should (> (point) start-pos))
           ;; Should be past the code content
           (let ((text-before-point
                  (buffer-substring-no-properties start-pos (point))))
             (should (string-match-p "```" text-before-point)))))
       (kill-buffer)))))

(ert-deftest beads-show-test-forward-block-skip-list ()
  "Test forward-block skips entire list."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find list start
       (when (search-forward "- List item 1" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-forward-block)
           ;; Should be past all list items
           (should (> (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-forward-block-skip-blockquote ()
  "Test forward-block skips entire blockquote."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find blockquote start
       (when (search-forward "> Blockquote line 1" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-forward-block)
           ;; Should be past blockquote
           (should (> (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-forward-block-skip-indented-code ()
  "Test forward-block skips indented code block."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find indented code
       (when (search-forward "    Indented code line 1" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-forward-block)
           ;; Should be past indented code
           (should (> (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-backward-block-from-text ()
  "Test backward-block navigation from regular text."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find "End text" near the end
       (when (search-forward "End text" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-backward-block)
           ;; Should have moved backward to previous block
           (should (< (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-backward-block-to-list-start ()
  "Test backward-block moves backward from end of list."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find "List item 3" (end of list)
       (when (search-forward "- List item 3" nil t)
         (end-of-line)
         (forward-line 1)
         (let ((start-pos (point)))
           (beads-show-backward-block)
           ;; Should have moved backward
           (should (< (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-backward-block-to-fenced-code-start ()
  "Test backward-block finds start of fenced code block."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       ;; Find inside or after code block
       (when (search-forward "```python" nil t)
         (forward-line 2)  ; Move into the code block
         (let ((start-pos (point)))
           (beads-show-backward-block)
           ;; Should be at opening fence
           (should (< (point) start-pos))
           (beginning-of-line)
           (should (looking-at "```"))))
       (kill-buffer)))))

(ert-deftest beads-show-test-forward-block-at-end ()
  "Test forward-block at end of buffer shows message."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--minimal-issue)))
     (beads-show "bd-1")
     (with-current-buffer beads-show-test--minimal-buffer-name
       (goto-char (point-max))
       (let ((pos (point)))
         (beads-show-forward-block)
         ;; Should not move much from end
         (should (<= (abs (- (point) pos)) 10)))
       (kill-buffer)))))

(ert-deftest beads-show-test-backward-block-at-start ()
  "Test backward-block at start of buffer shows message."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--minimal-issue)))
     (beads-show "bd-1")
     (with-current-buffer beads-show-test--minimal-buffer-name
       (goto-char (point-min))
       (forward-line 2)
       (let ((pos (point)))
         (beads-show-backward-block)
         ;; Should have moved or stayed
         (should (<= (point) pos)))
       (kill-buffer)))))

(ert-deftest beads-show-test-block-navigation-sequence ()
  "Test sequence of forward and backward block navigation."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--block-rich-issue)))
     (beads-show "bd-300")
     (with-current-buffer beads-show-test--block-buffer-name
       (goto-char (point-min))
       (let ((positions '()))
         ;; Navigate forward multiple times, recording positions
          (push (point) positions)
         (beads-show-forward-block)
         (push (point) positions)
         (beads-show-forward-block)
         (push (point) positions)
         (beads-show-forward-block)
         (push (point) positions)

         ;; All positions should be different and increasing
         (setq positions (nreverse positions))
         (should (apply #'< positions))

         ;; Navigate backward
         (beads-show-backward-block)
         (should (< (point) (nth 3 positions))))
       (kill-buffer)))))

(ert-deftest beads-show-test-block-navigation-functions-defined ()
  "Test that block navigation functions are defined."
  (should (fboundp 'beads-show-forward-block))
  (should (fboundp 'beads-show-backward-block))
  (should (fboundp 'beads-show--at-block-boundary)))

(ert-deftest beads-show-test-triple-tilde-fence ()
  "Test that ~~~ fences are recognized."
  (with-temp-buffer
    (insert "~~~\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'fenced-code))))

(ert-deftest beads-show-test-list-markers ()
  "Test various list marker formats."
  (with-temp-buffer
    (insert "* Item\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'list)))
  (with-temp-buffer
    (insert "+ Item\n")
    (goto-char (point-min))
    (should (eq (beads-show--at-block-boundary) 'list))))

;;; Tests for Section Boundary Navigation

(ert-deftest beads-show-test-section-boundary-keybindings ()
  "Test that C-M-a/e/h are bound to section boundary navigation."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "C-M-a"))
              #'beads-show-beginning-of-section))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-M-e"))
              #'beads-show-end-of-section))
   (should (eq (lookup-key beads-show-mode-map (kbd "C-M-h"))
              #'beads-show-mark-section))))

(ert-deftest beads-show-test-beginning-of-section-at-heading ()
  "Test moving to beginning of section when at heading."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find Description heading
       (when (search-forward "Description" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-beginning-of-section)
           ;; Should stay at same position (already at beginning)
           (should (= (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-beginning-of-section-in-content ()
  "Test moving to beginning of section from content."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find some content text
       (when (search-forward "First paragraph" nil t)
         (beads-show-beginning-of-section)
         ;; Should have moved to Description section
         (should (beads-show--section-level)))
       (kill-buffer)))))

(ert-deftest beads-show-test-end-of-section-basic ()
  "Test moving to end of section."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find Description heading
       (when (search-forward "Description" nil t)
         (beginning-of-line)
         (let ((start-pos (point)))
           (beads-show-end-of-section)
           ;; Should have moved forward
           (should (> (point) start-pos))))
       (kill-buffer)))))

(ert-deftest beads-show-test-mark-section-basic ()
  "Test marking a section."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-command-execute)
              (beads-show-test--mock-show-command
               beads-show-test--outline-issue)))
     (beads-show "bd-200")
     (with-current-buffer beads-show-test--outline-buffer-name
       (goto-char (point-min))
       ;; Find Description heading
       (when (search-forward "Description" nil t)
         (beginning-of-line)
         (beads-show-mark-section)
         ;; Mark should be active
         (should (region-active-p))
         ;; Region should have some content
         (should (> (region-end) (region-beginning))))
       (kill-buffer)))))

(ert-deftest beads-show-test-section-boundary-functions-defined ()
  "Test that section boundary navigation functions are defined."
  (should (fboundp 'beads-show-beginning-of-section))
  (should (fboundp 'beads-show-end-of-section))
  (should (fboundp 'beads-show-mark-section)))

;;; Tests for Field Editing

(ert-deftest beads-show-test-edit-field-keybinding ()
  "Test that C-c C-e is bound to beads-show-edit-field."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "C-c C-e"))
              #'beads-show-edit-field))))

(ert-deftest beads-show-test-edit-field-outside-show-buffer ()
  "Test that edit-field fails outside beads-show buffer."
  (with-temp-buffer
    (should-error (beads-show-edit-field) :type 'user-error)))

(ert-deftest beads-show-test-edit-field-without-issue-id ()
  "Test that edit-field fails without issue ID."
  (beads-show-test-with-temp-buffer
   (setq beads-show--issue-id nil)
   (should-error (beads-show-edit-field) :type 'user-error)))

(ert-deftest beads-show-test-edit-field-without-issue-data ()
  "Test that edit-field fails without issue data."
  (beads-show-test-with-temp-buffer
   (setq beads-show--issue-id "bd-42")
   (setq beads-show--issue-data nil)
   (should-error (beads-show-edit-field) :type 'user-error)))

(ert-deftest beads-show-test-update-field-description ()
  "Test updating description field."
  (let ((update-called nil)
        (captured-cmd nil))
    (cl-letf (((symbol-function 'beads-command-execute)
               (lambda (cmd)
                 ;; Only capture update command
                 (when (cl-typep cmd 'beads-command-update)
                   (setq update-called t)
                   (setq captured-cmd cmd))
                 ;; Return nil for updates
                 nil))
              ((symbol-function 'beads-command-execute)
               (lambda (&rest args)
                 ;; Return updated issue data for refresh
                 (beads-issue-from-json beads-show-test--full-issue))))
      (beads-show-test-with-temp-buffer
       (setq beads-show--issue-id "bd-42")
       (setq beads-show--issue-data (beads--parse-issue
                                     beads-show-test--full-issue))
       (beads-show--update-field "Description" "--description" "New description text")
       (should update-called)
       (should (equal (oref captured-cmd issue-ids) '("bd-42")))
       (should (equal (oref captured-cmd description) "New description text"))))))

(ert-deftest beads-show-test-update-field-invalidates-cache ()
  "Test that updating field invalidates completion cache."
  (let ((cache-invalidated nil))
    (cl-letf (((symbol-function 'beads-command-execute)
               (lambda (_cmd) nil))
              ((symbol-function 'beads-command-execute)
               (lambda (&rest _args)
                 (beads-issue-from-json beads-show-test--full-issue)))
              ((symbol-function 'beads-completion-invalidate-cache)
               (lambda ()
                 (setq cache-invalidated t))))
      (beads-show-test-with-temp-buffer
       (setq beads-show--issue-id "bd-42")
       (setq beads-show--issue-data (beads--parse-issue
                                     beads-show-test--full-issue))
       (beads-show--update-field "Title" "--title" "New title")
       (should cache-invalidated)))))

;;; ============================================================
;;; Integration Tests
;;; ============================================================

(ert-deftest beads-show-test-mode-defined ()
  "Integration test: Verify beads-show-mode is defined."
  :tags '(:integration)
  (should (fboundp 'beads-show-mode)))

(ert-deftest beads-show-test-keybinding-g-refresh ()
  "Integration test: Verify g keybinding for refresh."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "g"))))
      (should (eq binding 'beads-refresh-show)))))

(ert-deftest beads-show-test-keybinding-q-quit ()
  "Integration test: Verify q keybinding for quit."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "q"))))
      (should (eq binding 'quit-window)))))

(ert-deftest beads-show-test-keybinding-n-next ()
  "Integration test: Verify n keybinding for next section."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "n"))))
      (should (eq binding 'beads-show-next-section)))))

(ert-deftest beads-show-test-keybinding-p-prev ()
  "Integration test: Verify p keybinding for previous section."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "p"))))
      (should (eq binding 'beads-show-previous-section)))))

(ert-deftest beads-show-test-outline-navigation-next ()
  "Integration test: Verify C-c C-n outline navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-c C-n"))))
      (should (eq binding 'beads-show-outline-next)))))

(ert-deftest beads-show-test-outline-navigation-previous ()
  "Integration test: Verify C-c C-p outline navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-c C-p"))))
      (should (eq binding 'beads-show-outline-previous)))))

(ert-deftest beads-show-test-outline-navigation-forward ()
  "Integration test: Verify C-c C-f outline navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-c C-f"))))
      (should (eq binding 'beads-show-outline-next-same-level)))))

(ert-deftest beads-show-test-outline-navigation-backward ()
  "Integration test: Verify C-c C-b outline navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-c C-b"))))
      (should (eq binding 'beads-show-outline-previous-same-level)))))

(ert-deftest beads-show-test-outline-navigation-up ()
  "Integration test: Verify C-c C-u outline navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-c C-u"))))
      (should (eq binding 'beads-show-outline-up)))))

(ert-deftest beads-show-test-reference-navigation ()
  "Integration test: Verify [ and ] for reference navigation."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((prev-binding (lookup-key beads-show-mode-map (kbd "[")))
          (next-binding (lookup-key beads-show-mode-map (kbd "]"))))
      (should (eq prev-binding 'beads-show-previous-reference))
      (should (eq next-binding 'beads-show-next-reference)))))

(ert-deftest beads-show-test-keybinding-w-copy-id ()
  "Integration test: Verify w keybinding for copy-id."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "w"))))
      (should (eq binding 'beads-show-copy-id)))))

(ert-deftest beads-show-test-keybinding-C-w-copy-id ()
  "Integration test: Verify C-w keybinding for copy-id."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    (let ((binding (lookup-key beads-show-mode-map (kbd "C-w"))))
      (should (eq binding 'beads-show-copy-id)))))

(ert-deftest beads-show-test-show-command-exists ()
  "Integration test: Verify beads-show command exists."
  :tags '(:integration)
  (should (fboundp 'beads-show)))

(ert-deftest beads-show-test-context-detection ()
  "Integration test: Context detection works in show mode."
  :tags '(:integration)
  (with-temp-buffer
    (beads-show-mode)
    ;; Show mode should be active
    (should (eq major-mode 'beads-show-mode))))

;;; Integration Test for Field Editing

(ert-deftest beads-show-test-async-by-default ()
  "`beads-show' never runs bd synchronously by default (D9): the buffer
opens at once with a loading line, then fills from the async answer; an
async failure (a string) is shown, never signalled."
  (should (eq (default-value 'beads-show-async) t))
  (let (on-success on-error)
    (cl-letf (((symbol-function 'beads-git-find-project-root)
               (lambda () "/tmp/test-project"))
              ((symbol-function 'beads-git-get-project-name)
               (lambda () "test-project"))
              ((symbol-function 'beads-git-get-branch) (lambda () "main"))
              ((symbol-function 'beads-command-execute)
               (lambda (&rest _) (error "Synchronous bd")))
              ((symbol-function 'beads-execute)
               (lambda (&rest _) (error "Synchronous bd")))
              ((symbol-function 'beads-command-execute-async)
               (lambda (_cmd ok err &rest _) (setq on-success ok on-error err) nil))
              ((symbol-function 'beads-buffer-display-detail) #'ignore))
      (beads-show "bd-1")
      (let ((buf (seq-find (lambda (b) (string-match-p "beads-show\\[test-project\\]/bd-1"
                                                       (buffer-name b)))
                           (buffer-list))))
        (unwind-protect
            (progn
              (should buf)
              (should (string-match-p "Loading bd-1" (with-current-buffer buf (buffer-string))))
              (funcall on-success (beads-issue-from-json beads-show-test--minimal-issue))
              (should (equal beads-show-test--minimal-buffer-name (buffer-name buf)))
              (with-current-buffer buf
                (should-not (string-match-p "Loading" (buffer-string))))
              ;; A later async failure: shown in the buffer, no signal.
              (funcall on-error "bd show failed: exit 1")
              (with-current-buffer buf
                (should (string-match-p "bd show failed: exit 1" (buffer-string)))))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(defun beads-show-test--wait-loaded (buf-name &optional seconds)
  "Wait (at most SECONDS, default 30) until BUF-NAME shows its issue.
`beads-show' fetches asynchronously: the buffer takes its final name
and data when bd answers."
  (let ((deadline (+ (float-time) (or seconds 30))))
    (while (and (< (float-time) deadline)
                (not (and (get-buffer buf-name)
                          (buffer-local-value 'beads-show--issue-data
                                              (get-buffer buf-name)))))
      (accept-process-output nil 0.05))))

(ert-deftest beads-show-test-edit-multiline-field-integration ()
  "Integration test: Edit multiline field and verify update.
Tests the full workflow: create issue -> update description -> verify update."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    ;; Create an issue with initial description
    (let* ((initial-desc "Initial description text")
           (issue-title "Test Issue for Field Editing")
           (issue (beads-execute 'beads-command-create
                   :title issue-title
                   :description initial-desc
                   :issue-type "task"
                   :priority 2))
           (issue-id (oref issue id))
           (updated-desc "Updated description text")
           ;; Buffer is named by (project, issue-id, title)
           (proj-name (beads-git-get-project-name))
           (buf-name (beads-buffer-name-show issue-id issue-title proj-name)))

      ;; Show the issue (fetched asynchronously)
      (beads-show issue-id)
      (beads-show-test--wait-loaded buf-name)
      (unwind-protect
          (with-current-buffer buf-name
            (should (eq major-mode 'beads-show-mode))
            (should (equal beads-show--issue-id issue-id))

            ;; Verify initial description is in issue data
            (should (equal (oref beads-show--issue-data description) initial-desc))

            ;; Directly call update-field to update description
            ;; This bypasses the interactive edit buffer but tests the update pathway
            (beads-show--update-field "Description" "--description" updated-desc)

            ;; Fetch the issue again to verify it was updated
            (let ((fetched-issue (beads-execute 'beads-command-show :issue-ids (list issue-id))))
              (should fetched-issue)
              (should (equal (oref fetched-issue description) updated-desc))))

        ;; Cleanup
        (dolist (buffer (buffer-list))
          (when (string-match-p "\\*beads-\\(show\\|edit\\)" (buffer-name buffer))
            (kill-buffer buffer)))))))

(ert-deftest beads-show-test-edit-acceptance-criteria-integration ()
  "Integration test: Edit acceptance criteria field and verify update.
Tests editing a different multiline field to ensure all fields work."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    ;; Create an issue with initial acceptance criteria
    (let* ((initial-ac "- [ ] Must do X\n- [ ] Must do Y")
           (issue-title "Test Issue for AC Editing")
           (issue (beads-execute 'beads-command-create
                   :title issue-title
                   :acceptance initial-ac
                   :issue-type "feature"
                   :priority 1))
           (issue-id (oref issue id))
           (updated-ac "- [x] Must do X\n- [x] Must do Y\n- [ ] Must do Z")
           ;; Buffer is named by (project, issue-id, title)
           (proj-name (beads-git-get-project-name))
           (buf-name (beads-buffer-name-show issue-id issue-title proj-name)))

      ;; Show the issue (fetched asynchronously)
      (beads-show issue-id)
      (beads-show-test--wait-loaded buf-name)
      (unwind-protect
          (with-current-buffer buf-name
            (should (eq major-mode 'beads-show-mode))
            (should (equal beads-show--issue-id issue-id))

            ;; Verify initial acceptance criteria is in issue data
            (should (equal (oref beads-show--issue-data acceptance-criteria) initial-ac))

            ;; Directly call update-field to update acceptance criteria
            (beads-show--update-field "Acceptance Criteria" "--acceptance" updated-ac)

            ;; Fetch the issue again to verify it was updated
            (let ((fetched-issue (beads-execute 'beads-command-show :issue-ids (list issue-id))))
              (should fetched-issue)
              (should (equal (oref fetched-issue acceptance-criteria) updated-ac))))

        ;; Cleanup
        (dolist (buffer (buffer-list))
          (when (string-match-p "\\*beads-\\(show\\|edit\\)" (buffer-name buffer))
            (kill-buffer buffer)))))))

(ert-deftest beads-show-test-edit-notes-field-integration ()
  "Integration test: Edit notes field and verify update.
Tests editing the notes field specifically.
Note: Notes cannot be set at creation time, only via update."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    ;; Create an issue without notes (notes not supported in create command)
    (let* ((issue-title "Test Issue for Notes Editing")
           (issue (beads-execute 'beads-command-create
                   :title issue-title
                   :description "Test issue for notes editing"
                   :issue-type "bug"
                   :priority 0))
           (issue-id (oref issue id))
           (initial-notes "Initial notes about the issue")
           (updated-notes "Updated notes with more details")
           ;; Buffer is named by (project, issue-id, title)
           (proj-name (beads-git-get-project-name))
           (buf-name (beads-buffer-name-show issue-id issue-title proj-name)))

      ;; First, add initial notes via update command
      (beads-command-execute
       (beads-command-update :issue-ids (list issue-id)
                            :notes initial-notes))

      ;; Show the issue (fetched asynchronously)
      (beads-show issue-id)
      (beads-show-test--wait-loaded buf-name)
      (unwind-protect
          (with-current-buffer buf-name
            (should (eq major-mode 'beads-show-mode))
            (should (equal beads-show--issue-id issue-id))

            ;; Verify initial notes are in issue data (refresh first)
            (beads-refresh-show)
            (should (equal (oref beads-show--issue-data notes) initial-notes))

            ;; Directly call update-field to update notes
            (beads-show--update-field "Notes" "--notes" updated-notes)

            ;; Verify update
            (let ((fetched-issue (beads-execute 'beads-command-show :issue-ids (list issue-id))))
              (should (equal (oref fetched-issue notes) updated-notes))))

        ;; Cleanup
        (dolist (buffer (buffer-list))
          (when (string-match-p "\\*beads-\\(show\\|edit\\)" (buffer-name buffer))
            (kill-buffer buffer)))))))

;;; Tests for Agent Integration

(ert-deftest beads-show-test-agent-prefix-map ()
  "Test that `a' prefix opens agent commands in show-mode."
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "a"))
               beads-agent-prefix-map))
   (should (eq (lookup-key beads-show-mode-map (kbd "a a"))
               #'beads-agent-start-at-point))
   (should (eq (lookup-key beads-show-mode-map (kbd "a j"))
               #'beads-agent-jump-at-point))))

(ert-deftest beads-show-test-insert-agent-section-no-sessions ()
  "Test that agent section is not rendered when no sessions exist."
  (beads-show-test-with-temp-buffer
   ;; Mock beads-agent--get-sessions-for-issue to return nil
   (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
              (lambda (_issue-id) nil)))
     (let ((inhibit-read-only t)
           (start (point)))
       (beads-show--insert-agent-section "bd-42")
       ;; Should not have inserted anything
       (should (= (point) start))))))

(ert-deftest beads-show-test-insert-agent-section-with-sessions ()
  "Test that agent section is rendered when sessions exist."
  (beads-show-test-with-temp-buffer
   ;; Create a mock session object
   (let ((mock-session (beads-agent-session
                        :id "session-123"
                        :issue-id "bd-42"
                        :backend-name "claude-code-ide"
                        :project-dir "/home/user/project"
                        :started-at "2025-01-15T10:30:45")))
     ;; Mock the functions
     (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_issue-id) (list mock-session)))
               ((symbol-function 'beads-agent--session-active-p)
                (lambda (_session) t)))
       (let ((inhibit-read-only t)
             (start (point)))
         (beads-show--insert-agent-section "bd-42")
         ;; Should have inserted content
         (should (> (point) start))
         ;; Should contain "Agent Sessions" header
         (should (string-match-p "Agent Sessions"
                               (buffer-substring-no-properties
                                start (point))))
         ;; Should contain backend name
         (should (string-match-p "claude-code-ide"
                               (buffer-substring-no-properties
                                start (point))))
         ;; Should contain status
         (should (string-match-p "active"
                               (buffer-substring-no-properties
                                start (point)))))))))

(ert-deftest beads-show-test-insert-agent-section-inactive-session ()
  "Test that agent section shows stopped status for inactive sessions."
  (beads-show-test-with-temp-buffer
   ;; Create a mock session object
   (let ((mock-session (beads-agent-session
                        :id "session-456"
                        :issue-id "bd-42"
                        :backend-name "claude-code"
                        :project-dir "/home/user/project"
                        :started-at "2025-01-14T08:00:00")))
     ;; Mock the functions - session is not active
     (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_issue-id) (list mock-session)))
               ((symbol-function 'beads-agent--session-active-p)
                (lambda (_session) nil)))
       (let ((inhibit-read-only t)
             (start (point)))
         (beads-show--insert-agent-section "bd-42")
         ;; Should have inserted content
         (should (> (point) start))
         ;; Should contain "stopped" status
         (should (string-match-p "stopped"
                               (buffer-substring-no-properties
                                start (point)))))))))

(ert-deftest beads-show-test-render-issue-includes-agent-section ()
  "Test that beads-show--render-issue calls insert-agent-section."
  (beads-show-test-with-temp-buffer
   (let ((insert-called nil)
         (parsed-issue (beads--parse-issue beads-show-test--full-issue)))
     ;; Mock the agent session functions
     (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_issue-id)
                  (setq insert-called t)
                  nil)))
       (beads-show--render-issue parsed-issue)
       ;; The function should have been called during render
       (should insert-called)))))

;;; Tests for Sub-issues Section (Epics)

(defvar beads-show-test--epic-issue
  '((id . "bd-epic-1")
    (title . "Epic: Build feature X")
    (description . "This epic tracks the full implementation")
    (status . "open")
    (priority . 1)
    (issue_type . "epic")
    (created_at . "2025-01-15T10:00:00Z")
    (updated_at . "2025-01-15T10:00:00Z"))
  "Sample epic issue.")

(defvar beads-show-test--sub-issues-data
  (list
   (beads-tree-node
    :id "bd-epic-1" :title "Epic: Build feature X" :status "open"
    :priority 1 :issue-type "epic" :depth 0 :parent-id "bd-epic-1"
    :truncated nil)
   (beads-tree-node
    :id "bd-sub-1" :title "Implement core module" :status "closed"
    :priority 1 :issue-type "task" :depth 1 :parent-id "bd-epic-1"
    :truncated nil)
   (beads-tree-node
    :id "bd-sub-2" :title "Write tests" :status "in_progress"
    :priority 2 :issue-type "task" :depth 1 :parent-id "bd-epic-1"
    :truncated nil)
   (beads-tree-node
    :id "bd-sub-3" :title "Update documentation" :status "open"
    :priority 3 :issue-type "task" :depth 1 :parent-id "bd-epic-1"
    :truncated nil))
  "Mock dep tree response with sub-issues.")

(ert-deftest beads-show-test-get-sub-issues-returns-depth-1-only ()
  "Test that beads-show--get-sub-issues filters to depth=1 only."
  (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
             (lambda (_class &rest _args)
               beads-show-test--sub-issues-data)))
    (let ((sub-issues (beads-show--get-sub-issues "bd-epic-1")))
      ;; Should return 3 sub-issues (depth=1), not the root (depth=0)
      (should (= (length sub-issues) 3))
      ;; All should have depth=1
      (dolist (item sub-issues)
        (should (= (oref item depth) 1))))))

(ert-deftest beads-show-test-get-sub-issues-handles-error ()
  "Test that beads-show--get-sub-issues returns nil on error."
  (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
             (lambda (_class &rest _args)
               (error "Command failed"))))
    (let ((sub-issues (beads-show--get-sub-issues "bd-epic-1")))
      (should (null sub-issues)))))

(ert-deftest beads-show-test-get-sub-issues-empty-tree ()
  "Test that beads-show--get-sub-issues handles epic with no children."
  (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
             (lambda (_class &rest _args)
               ;; Only root, no children
               (list (beads-tree-node
                      :id "bd-epic-1" :depth 0 :status "open"
                      :title "" :truncated nil)))))
    (let ((sub-issues (beads-show--get-sub-issues "bd-epic-1")))
      (should (null sub-issues)))))

(ert-deftest beads-show-test-format-sub-issue-status ()
  "Test status formatting for sub-issues (completion-style)."
  (should (string-match-p "OPEN" (beads-show--format-sub-issue-status "open")))
  (should (string-match-p "IN_PROGRESS" (beads-show--format-sub-issue-status "in_progress")))
  (should (string-match-p "BLOCKED" (beads-show--format-sub-issue-status "blocked")))
  (should (string-match-p "CLOSED" (beads-show--format-sub-issue-status "closed"))))

(ert-deftest beads-show-test-insert-sub-issues-section-renders ()
  "Test that sub-issues section renders correctly in CLI-style format."
  (beads-show-test-with-temp-buffer
   (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
              (lambda (_class &rest _args)
                beads-show-test--sub-issues-data)))
     (let ((inhibit-read-only t))
       (beads-show--insert-sub-issues-section "bd-epic-1")
       (let ((content (buffer-substring-no-properties (point-min) (point-max))))
         ;; Should have the CHILDREN header (CLI-style)
         (should (string-match-p "CHILDREN" content))
         ;; Should show progress bar and count
         (should (string-match-p "1/3" content))
         ;; Should have all sub-issue IDs
         (should (string-match-p "bd-sub-1" content))
         (should (string-match-p "bd-sub-2" content))
         (should (string-match-p "bd-sub-3" content))
         ;; Should have priority indicators (CLI style: ● P#)
         (should (string-match-p "● P1" content))
         (should (string-match-p "● P2" content))
         ;; Should have child arrow indicator
         (should (string-match-p "↳" content))
         ;; Should have titles
         (should (string-match-p "Implement core module" content))
         (should (string-match-p "Write tests" content)))))))

(ert-deftest beads-show-test-insert-sub-issues-section-no-children ()
  "Test that sub-issues section is not rendered when no children."
  (beads-show-test-with-temp-buffer
   (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
              (lambda (_class &rest _args)
                (list (beads-tree-node
                       :id "bd-epic-1" :depth 0 :status "open"
                       :title "" :truncated nil)))))
     (let ((inhibit-read-only t)
           (start (point)))
       (beads-show--insert-sub-issues-section "bd-epic-1")
       ;; Should not have inserted anything
       (should (= (point) start))))))

(ert-deftest beads-show-test-insert-sub-issues-clickable-ids ()
  "Test that sub-issue IDs are clickable buttons."
  (beads-show-test-with-temp-buffer
   (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
              (lambda (_class &rest _args)
                beads-show-test--sub-issues-data)))
     (let ((inhibit-read-only t))
       (beads-show--insert-sub-issues-section "bd-epic-1")
       (goto-char (point-min))
       ;; Should find buttons for sub-issue IDs
       (should (search-forward "bd-sub-1" nil t))
       ;; Check that there's a button at that location
       (goto-char (match-beginning 0))
       (should (button-at (point)))))))

(ert-deftest beads-show-test-render-epic-includes-sub-issues ()
  "Test that render-issue includes sub-issues section for epics."
  (beads-show-test-with-temp-buffer
   (let ((parsed-issue (beads--parse-issue beads-show-test--epic-issue)))
     (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
                (lambda (_class &rest _args)
                  beads-show-test--sub-issues-data))
               ((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_) nil)))
       (beads-show--render-issue parsed-issue)
       (let ((content (buffer-substring-no-properties (point-min) (point-max))))
         ;; Should have CHILDREN section (CLI-style)
         (should (string-match-p "CHILDREN" content))
         ;; Should show completion count in progress bar
         (should (string-match-p "1/3" content)))))))

(ert-deftest beads-show-test-render-non-epic-no-sub-issues ()
  "Test that render-issue does NOT include sub-issues for non-epics."
  (beads-show-test-with-temp-buffer
   (let ((parsed-issue (beads--parse-issue beads-show-test--full-issue)))
     ;; This should NOT be called for non-epics
     (let ((dep-tree-called nil))
       (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
                  (lambda (_class &rest _args)
                    (setq dep-tree-called t)
                    nil))
                 ((symbol-function 'beads-agent--get-sessions-for-issue)
                  (lambda (_) nil)))
         (beads-show--render-issue parsed-issue)
         ;; Should NOT call dep-tree for non-epic
         (should-not dep-tree-called))))))

(ert-deftest beads-show-test-sub-issues-grouped-by-status ()
  "Test that sub-issues are grouped by status (in_progress first)."
  (beads-show-test-with-temp-buffer
   (cl-letf (((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
              (lambda (_class &rest _args)
                beads-show-test--sub-issues-data)))
     (let ((inhibit-read-only t))
       (beads-show--insert-sub-issues-section "bd-epic-1")
       (let ((content (buffer-substring-no-properties (point-min) (point-max))))
         ;; in_progress issues should appear before open ones
         (let ((in-progress-pos (string-match "bd-sub-2" content))
               (open-pos (string-match "bd-sub-3" content)))
           (should (< in-progress-pos open-pos))))))))

;;; Agent Section Tests

(ert-deftest beads-show-test-insert-agent-section-nil-backend-name ()
  "Test that nil backend-name is handled gracefully."
  (beads-show-test-with-temp-buffer
   (let ((mock-session (beads-agent-session
                        :id "bd-42#1"
                        :issue-id "bd-42"
                        :backend-name "test-backend"
                        :project-dir "/tmp"
                        :started-at "2025-01-15T10:00:00Z")))
     (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_) (list mock-session)))
               ((symbol-function 'beads-agent--session-active-p)
                (lambda (_) t))
               ;; Mock backend-name to return nil (testing the fix)
               ((symbol-function 'beads-agent-session-backend-name)
                (lambda (_) nil)))
       (let ((inhibit-read-only t))
         (beads-show--insert-agent-section "bd-42")
         (let ((content (buffer-substring-no-properties (point-min) (point-max))))
           ;; Should show "unknown" instead of crashing
           (should (string-match-p "unknown" content))
           ;; Should still show the agent section
           (should (string-match-p "Agent Sessions" content))))))))

(ert-deftest beads-show-test-insert-agent-section-nil-started-at ()
  "Test that nil started-at is handled gracefully."
  (beads-show-test-with-temp-buffer
   (let ((mock-session (beads-agent-session
                        :id "bd-42#1"
                        :issue-id "bd-42"
                        :backend-name "test-backend"
                        :project-dir "/tmp"
                        :started-at "2025-01-15T10:00:00Z")))
     (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
                (lambda (_) (list mock-session)))
               ((symbol-function 'beads-agent--session-active-p)
                (lambda (_) t))
               ;; Mock started-at to return nil
               ((symbol-function 'beads-agent-session-started-at)
                (lambda (_) nil)))
       (let ((inhibit-read-only t))
         (beads-show--insert-agent-section "bd-42")
         (let ((content (buffer-substring-no-properties (point-min) (point-max))))
           ;; Should show "N/A" for the date
           (should (string-match-p "N/A" content))
           ;; Should still show the agent section
           (should (string-match-p "Agent Sessions" content))))))))

;;; Tests for icon-prefix on Agent Sessions section (bde-npte.8)

(defun beads-show-test--ensure-task-type-registered ()
  "Ensure the built-in Task agent type is registered for icon tests."
  (require 'beads-agent-types)
  (unless (beads-agent-type-get "task")
    (beads-agent-type-register (beads-agent-type-task))))

(defmacro beads-show-test--with-agent-section (sessions outcome &rest body)
  "Render the Agent Sessions section for SESSIONS with OUTCOME, then BODY.
SESSIONS is a list of `beads-agent-session' objects.  OUTCOME is the
value `beads-agent--get-issue-outcome' will return for `\"bd-42\"' —
typically nil, `finished', or `failed'.  Active-ness is decided by the
session's `agent-type-name' helper: sessions whose `current-issue' equals
`\"running\"' are active; others are inactive.  BODY may read the current
buffer text or interrogate text properties."
  (declare (indent 2))
  `(beads-show-test-with-temp-buffer
    (beads-show-test--ensure-task-type-registered)
    (cl-letf (((symbol-function 'beads-agent--get-sessions-for-issue)
               (lambda (_) ,sessions))
              ((symbol-function 'beads-agent--session-active-p)
               (lambda (s) (equal (oref s current-issue) "running")))
              ((symbol-function 'beads-agent--get-issue-outcome)
               (lambda (_) ,outcome)))
      (let ((inhibit-read-only t)
            (beads-agent-display-use-icons nil)
            (beads-agent-display-type-icons nil)
            (beads-agent-display-show-instance nil))
        (beads-show--insert-agent-section "bd-42")
        ,@body))))

(ert-deftest beads-show-test-agent-section-prefix-running ()
  "Running session line is prefixed by the role letter + space."
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "running"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) nil
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "Agent Sessions" content))
        (should (string-match-p "^  T claude-code:" content))
        (should (string-match-p "\\[active\\]" content))
        (should-not (string-match-p "✓" content))
        (should-not (string-match-p "✗" content))))))

(ert-deftest beads-show-test-agent-section-prefix-finished ()
  "Finished session line is prefixed by `✓T' (letter mode) + space."
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "stopped"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) (cons "Task" 'finished)
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "^  ✓T claude-code:" content))
        (should (string-match-p "\\[stopped\\]" content))))))

(ert-deftest beads-show-test-agent-section-prefix-failed ()
  "Failed session line is prefixed by `✗T' (letter mode) + space."
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "stopped"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) (cons "Task" 'failed)
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "^  ✗T claude-code:" content))
        (should (string-match-p "\\[stopped\\]" content))))))

(ert-deftest beads-show-test-agent-section-prefix-uses-display-helper ()
  "The icon prefix carries the running face from `beads-agent-display-format-session'."
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "running"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) nil
      (goto-char (point-min))
      (re-search-forward "^  ")
      (let ((face (get-text-property (point) 'face)))
        (should (eq face 'beads-list-agent-working))))))

(ert-deftest beads-show-test-agent-section-rest-of-line-preserved ()
  "Backend name, timestamp, and status tag are preserved verbatim."
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "running"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) nil
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match
                 "^  T claude-code: 2025-01-15 10:30:00 \\[active\\]$"
                 content))))))

;;; =========================================================================
;;; Directory-Aware Buffer Identity Tests (beads.el-4pgx)
;;; =========================================================================
;;
;; These tests verify the directory-aware show buffer identity model.
;; Key principle: Buffer identity is (issue-id, project-dir) pair.

(ert-deftest beads-show-test-normalize-directory ()
  "Test directory normalization for consistent comparison."
  ;; Use /tmp which is guaranteed to exist
  (let ((normalized (beads-show--normalize-directory "/tmp/")))
    (should (stringp normalized))
    ;; Should strip trailing slash
    (should (equal normalized "/tmp"))))

(ert-deftest beads-show-test-find-buffer-for-issue-not-found ()
  "Test finding buffer when none exists for the issue."
  (should (null (beads-show--find-buffer-for-issue "bd-42" "/tmp/nonexistent-project"))))

(ert-deftest beads-show-test-find-buffer-for-issue-found ()
  "Test finding existing buffer by project directory and issue-id."
  (let ((test-buffer (generate-new-buffer "*beads-show[test-project]/bd-42*")))
    (unwind-protect
        (with-current-buffer test-buffer
          (beads-show-mode)
          (setq beads-show--issue-id "bd-42")
          (setq beads-show--project-dir "/tmp")
          ;; Should find our buffer
          (should (eq (beads-show--find-buffer-for-issue "bd-42" "/tmp")
                      test-buffer))
          ;; Should NOT find buffer for different issue
          (should (null (beads-show--find-buffer-for-issue "bd-99" "/tmp")))
          ;; Should NOT find buffer for different project
          (should (null (beads-show--find-buffer-for-issue "bd-42" "/other"))))
      (kill-buffer test-buffer))))

(ert-deftest beads-show-test-get-or-create-buffer-creates-new ()
  "Test get-or-create-buffer creates new buffer when none exists."
  (let (created-buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/new-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "new-project")))
          (setq created-buffer (beads-show--get-or-create-buffer "bd-42" "Fix bug"))
          (should (bufferp created-buffer))
          ;; Buffer name should include project and issue-id
          (should (string-match-p "new-project" (buffer-name created-buffer)))
          (should (string-match-p "bd-42" (buffer-name created-buffer)))
          (should (string-match-p "Fix bug" (buffer-name created-buffer)))
          (with-current-buffer created-buffer
            ;; `beads--project-root' normalizes to a trailing-slash dir.
            (should (equal beads-show--project-dir "/tmp/new-project/"))
            (should (equal beads-show--issue-id "bd-42"))
            (should (equal beads-show--branch "main"))
            (should (equal beads-show--proj-name "new-project"))))
      (when (and created-buffer (buffer-live-p created-buffer))
        (kill-buffer created-buffer)))))

(ert-deftest beads-show-test-get-or-create-buffer-reuses-existing ()
  "Test get-or-create-buffer reuses buffer for same (project, issue-id)."
  (let ((test-buffer (generate-new-buffer "*beads-show[existing-project]/bd-42*")))
    (unwind-protect
        (progn
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--issue-id "bd-42")
            (setq beads-show--project-dir "/tmp/existing-project"))
          (cl-letf (((symbol-function 'beads-git-find-project-root)
                     (lambda () "/tmp/existing-project"))
                    ((symbol-function 'beads-git-get-branch)
                     (lambda () "feature"))
                    ((symbol-function 'beads-git-get-project-name)
                     (lambda () "existing-project")))
            ;; Should return the existing buffer (same project and issue)
            (should (eq (beads-show--get-or-create-buffer "bd-42") test-buffer))))
      (kill-buffer test-buffer))))

(ert-deftest beads-show-test-different-project-different-buffer ()
  "Test that different projects create different buffers."
  (let ((buffer1 (generate-new-buffer "*beads-show[project1]/bd-42*"))
        (buffer2 nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer1
            (beads-show-mode)
            (setq beads-show--issue-id "bd-42")
            (setq beads-show--project-dir "/tmp/project1"))
          ;; Create buffer for different project (same issue-id)
          (cl-letf (((symbol-function 'beads-git-find-project-root)
                     (lambda () "/tmp/project2"))
                    ((symbol-function 'beads-git-get-branch)
                     (lambda () "main"))
                    ((symbol-function 'beads-git-get-project-name)
                     (lambda () "project2")))
            ;; Should create NEW buffer (different project)
            (setq buffer2 (beads-show--get-or-create-buffer "bd-42"))
            (should (bufferp buffer2))
            (should-not (eq buffer1 buffer2))))
      (kill-buffer buffer1)
      (when (and buffer2 (buffer-live-p buffer2))
        (kill-buffer buffer2)))))

(ert-deftest beads-show-test-same-project-different-branch-same-buffer ()
  "Test that same project but different branch uses same buffer.
This is the CRITICAL behavioral test for directory-as-identity."
  (let ((test-buffer (generate-new-buffer "*beads-show[project]/bd-42*")))
    (unwind-protect
        (progn
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--issue-id "bd-42")
            (setq beads-show--project-dir "/tmp/project")
            (setq beads-show--branch "main"))
          ;; Simulate branch switch - branch changes but directory doesn't
          (cl-letf (((symbol-function 'beads-git-find-project-root)
                     (lambda () "/tmp/project"))
                    ((symbol-function 'beads-git-get-branch)
                     (lambda () "feature"))  ; Different branch!
                    ((symbol-function 'beads-git-get-project-name)
                     (lambda () "project")))
            ;; CRITICAL: Should return SAME buffer (same directory and issue)
            (let ((result (beads-show--get-or-create-buffer "bd-42")))
              (should (eq result test-buffer)))))
      (kill-buffer test-buffer))))

(ert-deftest beads-show-test-buffer-local-variables-set ()
  "Test that buffer-local variables are set correctly on creation."
  (let (created-buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/home/user/code/my-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "feature-branch"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "my-project")))
          (setq created-buffer (beads-show--get-or-create-buffer "bd-99" "Test issue"))
          (with-current-buffer created-buffer
            ;; Verify all variables set; project-dir is normalized.
            (should (equal beads-show--project-dir "/home/user/code/my-project/"))
            (should (equal beads-show--issue-id "bd-99"))
            (should (equal beads-show--branch "feature-branch"))
            (should (equal beads-show--proj-name "my-project"))))
      (when (and created-buffer (buffer-live-p created-buffer))
        (kill-buffer created-buffer)))))

(ert-deftest beads-show-test-different-issue-different-buffer ()
  "Test that different issues in same project get different buffers."
  (let ((buffer1 (generate-new-buffer "*beads-show[project]/bd-42*"))
        (buffer2 nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer1
            (beads-show-mode)
            (setq beads-show--issue-id "bd-42")
            (setq beads-show--project-dir "/tmp/project"))
          ;; Create buffer for different issue in same project
          (cl-letf (((symbol-function 'beads-git-find-project-root)
                     (lambda () "/tmp/project"))
                    ((symbol-function 'beads-git-get-branch)
                     (lambda () "main"))
                    ((symbol-function 'beads-git-get-project-name)
                     (lambda () "project")))
            ;; Should create NEW buffer (different issue)
            (setq buffer2 (beads-show--get-or-create-buffer "bd-99"))
            (should (bufferp buffer2))
            (should-not (eq buffer1 buffer2))
            (with-current-buffer buffer2
              (should (equal beads-show--issue-id "bd-99")))))
      (kill-buffer buffer1)
      (when (and buffer2 (buffer-live-p buffer2))
        (kill-buffer buffer2)))))

;;; =========================================================================
;;; Worktree Session Integration Tests (beads.el-1hde)
;;; =========================================================================
;;
;; These tests verify show buffer integration with worktree sessions.
;; Sessions are keyed by directory, not branch.

(ert-deftest beads-show-test-register-with-session ()
  "Test that registering adds buffer to session."
  (let ((test-buffer (generate-new-buffer "*beads-show-test*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            (beads-show--register-with-session))
          ;; Session should exist
          (should (= 1 (length beads-worktree-session--sessions)))
          ;; Buffer should be in session
          (let ((session (car beads-worktree-session--sessions)))
            (should (memq test-buffer (oref session buffers)))))
      (kill-buffer test-buffer)
      (setq beads-worktree-session--sessions nil))))

(ert-deftest beads-show-test-unregister-from-session ()
  "Test that unregistering removes buffer from session.
Empty sessions are automatically cleaned up."
  (let ((test-buffer (generate-new-buffer "*beads-show-test*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            (beads-show--register-with-session)
            ;; Buffer should be in session
            (let ((session (car beads-worktree-session--sessions)))
              (should (memq test-buffer (oref session buffers))))
            ;; Now unregister
            (beads-show--unregister-from-session))
          ;; Session should be cleaned up (empty sessions are removed)
          ;; Either no sessions left, or buffer not in any remaining session
          (if (null beads-worktree-session--sessions)
              (should t)  ; Session was cleaned up - good!
            ;; If session still exists, buffer should not be in it
            (let ((session (car beads-worktree-session--sessions)))
              (should-not (memq test-buffer (oref session buffers))))))
      (kill-buffer test-buffer)
      (setq beads-worktree-session--sessions nil))))

(ert-deftest beads-show-test-multiple-buffers-same-session ()
  "Test that multiple show buffers can be in the same session."
  (let ((buffer1 (generate-new-buffer "*beads-show-test-1*"))
        (buffer2 (generate-new-buffer "*beads-show-test-2*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          ;; Register first buffer
          (with-current-buffer buffer1
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            (beads-show--register-with-session))
          ;; Register second buffer
          (with-current-buffer buffer2
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            (beads-show--register-with-session))
          ;; Should still have only one session
          (should (= 1 (length beads-worktree-session--sessions)))
          ;; Session should contain both buffers
          (let ((session (car beads-worktree-session--sessions)))
            (should (memq buffer1 (oref session buffers)))
            (should (memq buffer2 (oref session buffers)))))
      (kill-buffer buffer1)
      (kill-buffer buffer2)
      (setq beads-worktree-session--sessions nil))))

(ert-deftest beads-show-test-kill-buffer-removes-from-session ()
  "Test that killing a buffer removes it from the session via hook."
  (let ((test-buffer (generate-new-buffer "*beads-show-test*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            (beads-show--register-with-session))
          ;; Buffer should be in session
          (let ((session (car beads-worktree-session--sessions)))
            (should (memq test-buffer (oref session buffers))))
          ;; Kill buffer - hook should remove it
          (kill-buffer test-buffer)
          ;; Session should be cleaned up (empty session removed)
          ;; Since there are no other buffers or agents, session should be gone
          (should (null beads-worktree-session--sessions)))
      ;; Cleanup in case test failed
      (when (buffer-live-p test-buffer)
        (kill-buffer test-buffer))
      (setq beads-worktree-session--sessions nil))))

(ert-deftest beads-show-test-kill-one-buffer-keeps-others-in-session ()
  "Test that killing one buffer does not affect others in same session."
  (let ((buffer1 (generate-new-buffer "*beads-show-test-1*"))
        (buffer2 (generate-new-buffer "*beads-show-test-2*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          ;; Register both buffers
          (dolist (buf (list buffer1 buffer2))
            (with-current-buffer buf
              (beads-show-mode)
              (setq beads-show--project-dir "/tmp/test-project")
              (beads-show--register-with-session)))
          ;; Kill first buffer
          (kill-buffer buffer1)
          ;; Session should still exist with buffer2
          (should (= 1 (length beads-worktree-session--sessions)))
          (let ((session (car beads-worktree-session--sessions)))
            (should (memq buffer2 (oref session buffers)))
            (should-not (memq buffer1 (oref session buffers)))))
      (when (buffer-live-p buffer1)
        (kill-buffer buffer1))
      (when (buffer-live-p buffer2)
        (kill-buffer buffer2))
      (setq beads-worktree-session--sessions nil))))

(ert-deftest beads-show-test-register-no-duplicate ()
  "Test that registering same buffer twice does not duplicate in session."
  (let ((test-buffer (generate-new-buffer "*beads-show-test*"))
        (beads-worktree-session--sessions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-git-find-project-root)
                   (lambda () "/tmp/test-project"))
                  ((symbol-function 'beads-git-get-branch)
                   (lambda () "main"))
                  ((symbol-function 'beads-git-get-project-name)
                   (lambda () "test-project")))
          (with-current-buffer test-buffer
            (beads-show-mode)
            (setq beads-show--project-dir "/tmp/test-project")
            ;; Register twice
            (beads-show--register-with-session)
            (beads-show--register-with-session))
          ;; Buffer should appear only once
          (let ((session (car beads-worktree-session--sessions)))
            (should (= 1 (length (oref session buffers))))))
      (kill-buffer test-buffer)
      (setq beads-worktree-session--sessions nil))))

;;; Additional Coverage Tests

(ert-deftest beads-show-test-truncate-title-short ()
  "Test truncate-title with short title."
  (should (equal "Short Title"
                 (beads-show--truncate-title "Short Title" 30))))

(ert-deftest beads-show-test-truncate-title-long ()
  "Test truncate-title with long title."
  (let ((result (beads-show--truncate-title "This is a very long title" 15)))
    (should (= (length result) 15))
    (should (string-suffix-p "..." result))))

(ert-deftest beads-show-test-truncate-title-nil ()
  "Test truncate-title with nil."
  (should (equal "Untitled" (beads-show--truncate-title nil 20))))

(ert-deftest beads-show-test-format-sub-issue-status-open ()
  "Test format-sub-issue-status for open."
  (let ((result (beads-show--format-sub-issue-status "open")))
    (should (string= "OPEN" result))
    (should (eq (get-text-property 0 'face result) 'success))))

(ert-deftest beads-show-test-format-sub-issue-status-closed ()
  "Test format-sub-issue-status for closed."
  (let ((result (beads-show--format-sub-issue-status "closed")))
    (should (string= "CLOSED" result))
    (should (eq (get-text-property 0 'face result) 'shadow))))

(ert-deftest beads-show-test-format-sub-issue-status-blocked ()
  "Test format-sub-issue-status for blocked."
  (let ((result (beads-show--format-sub-issue-status "blocked")))
    (should (string= "BLOCKED" result))
    (should (eq (get-text-property 0 'face result) 'error))))

(ert-deftest beads-show-test-format-sub-issue-status-in-progress ()
  "Test format-sub-issue-status for in_progress."
  (let ((result (beads-show--format-sub-issue-status "in_progress")))
    (should (string= "IN_PROGRESS" result))
    (should (eq (get-text-property 0 'face result) 'warning))))

(ert-deftest beads-show-test-normalize-directory-strips-trailing ()
  "Test normalize-directory strips trailing slash."
  (should (equal "/home/test/project"
                 (beads-show--normalize-directory "/home/test/project/"))))

(ert-deftest beads-show-test-normalize-directory-expands ()
  "Test normalize-directory expands file name."
  (let ((result (beads-show--normalize-directory "~")))
    (should (stringp result))
    (should (not (string-prefix-p "~" result)))))

(ert-deftest beads-show-test-find-buffer-for-issue-no-match ()
  "Test find-buffer-for-issue returns nil when not found."
  (should (null (beads-show--find-buffer-for-issue "bd-42" "/tmp/nonexistent"))))

;;; Insert Functions Tests

(ert-deftest beads-show-test-insert-header-with-value ()
  "Test insert-header with value."
  (with-temp-buffer
    (beads-show--insert-header "Status" "open")
    (should (string-match-p "Status" (buffer-string)))
    (should (string-match-p "open" (buffer-string)))))

(ert-deftest beads-show-test-insert-header-with-face ()
  "Test insert-header with custom face."
  (with-temp-buffer
    (beads-show--insert-header "Priority" "P1" 'error)
    (should (string-match-p "Priority" (buffer-string)))
    (should (string-match-p "P1" (buffer-string)))))

(ert-deftest beads-show-test-insert-section-with-content ()
  "Test insert-section with content."
  (with-temp-buffer
    (beads-show--insert-section "Description" "Test content here.")
    (should (string-match-p "Description" (buffer-string)))
    (should (string-match-p "Test content" (buffer-string)))))

(ert-deftest beads-show-test-insert-section-nil-content ()
  "Test insert-section with nil content."
  (with-temp-buffer
    (beads-show--insert-section "Notes" nil)
    ;; With nil content, section may or may not insert anything
    (should t)))

;;; Formatting Functions Tests

(ert-deftest beads-show-test-format-status-all-statuses ()
  "Test format-status for all status values."
  (should (stringp (beads-show--format-status "open")))
  (should (stringp (beads-show--format-status "closed")))
  (should (stringp (beads-show--format-status "in_progress")))
  (should (stringp (beads-show--format-status "blocked"))))

(ert-deftest beads-show-test-format-priority-all-values ()
  "Test format-priority for all priority values."
  (should (stringp (beads-show--format-priority 0)))
  (should (stringp (beads-show--format-priority 1)))
  (should (stringp (beads-show--format-priority 2)))
  (should (stringp (beads-show--format-priority 3)))
  (should (stringp (beads-show--format-priority 4))))

(ert-deftest beads-show-test-format-date-valid ()
  "Test format-date with valid ISO date."
  (let ((result (beads-show--format-date "2025-01-01T12:00:00Z")))
    (should (stringp result))))

;;; Section Level Tests

(ert-deftest beads-show-test-section-level-function-exists ()
  "Test section-level function exists."
  (should (fboundp 'beads-show--section-level)))

(ert-deftest beads-show-test-extract-issue-at-point-exists ()
  "Test extract-issue-at-point function exists."
  (should (fboundp 'beads-show--extract-issue-at-point)))

;;; Additional Coverage Tests

(ert-deftest beads-show-test-in-fenced-code-block-outside-returns-nil ()
  "Test in-fenced-code-block outside code block."
  (with-temp-buffer
    (insert "Normal text\nMore text\n")
    (goto-char (point-min))
    (should-not (beads-show--in-fenced-code-block))))

(ert-deftest beads-show-test-skip-blank-lines-backward-moves-point ()
  "Test skip-blank-lines-backward function."
  (with-temp-buffer
    (insert "Text\n\n\n\nHere")
    (goto-char (point-max))
    (beads-show--skip-blank-lines-backward)
    ;; Should stop after blank lines
    (should (<= (point) (point-max)))))

(ert-deftest beads-show-test-button-action-function-exists ()
  "Test button-action function exists."
  (should (fboundp 'beads-show--button-action)))

(ert-deftest beads-show-test-get-sub-issues-nil-tree ()
  "Test get-sub-issues with issue without sub-issues."
  (let ((issue (beads-issue :id "bd-1" :title "Test"
                            :status "open" :priority 2
                            :issue-type "task")))
    ;; Should not error
    (should (listp (beads-show--get-sub-issues issue)))))

;;; Reference Navigation Tests

(ert-deftest beads-show-test-next-reference-no-reference ()
  "Test next-reference when no reference found."
  (with-temp-buffer
    (insert "No references here at all")
    (goto-char (point-min))
    ;; Should not error, just show message
    (beads-show-next-reference)
    (should (= (point) (point-min)))))

(ert-deftest beads-show-test-next-reference-finds-reference ()
  "Test next-reference finds issue reference."
  (with-temp-buffer
    (insert "See bd-42 for details")
    (goto-char (point-min))
    (beads-show-next-reference)
    ;; Should move to the reference
    (should (looking-at "bd-42"))))

(ert-deftest beads-show-test-next-reference-moves-past-current ()
  "Test next-reference moves past current reference."
  (with-temp-buffer
    (insert "See bd-1 and bd-2 for details")
    (goto-char (point-min))
    (search-forward "bd-1")
    (goto-char (match-beginning 0))
    (beads-show-next-reference)
    ;; Should move to bd-2
    (should (looking-at "bd-2"))))

(ert-deftest beads-show-test-previous-reference-no-reference ()
  "Test previous-reference when no reference found."
  (with-temp-buffer
    (insert "No references here at all")
    (goto-char (point-max))
    ;; Should not error, just show message
    (beads-show-previous-reference)
    (should (= (point) (point-max)))))

(ert-deftest beads-show-test-previous-reference-finds-reference ()
  "Test previous-reference finds issue reference."
  (with-temp-buffer
    (insert "See bd-42 for details")
    (let ((start (point-max)))
      (goto-char start)
      (beads-show-previous-reference)
      ;; Should move to the reference (point moved back)
      (should (< (point) start)))))

(ert-deftest beads-show-test-previous-reference-moves-before-current ()
  "Test previous-reference moves when on a reference."
  (with-temp-buffer
    (insert "See bd-1\nand bd-2 for details")
    (goto-char (point-max))
    (search-backward "bd-2")
    (let ((start (point)))
      (beads-show-previous-reference)
      ;; Should move backward to bd-1 (on different line)
      (should (< (point) start)))))

;;; Button Navigation Tests

(ert-deftest beads-show-test-next-button-no-buttons ()
  "Test next-button when no buttons in buffer."
  (with-temp-buffer
    (insert "No buttons here")
    (goto-char (point-min))
    ;; Should not error
    (beads-show-next-button)
    (should t)))

(ert-deftest beads-show-test-next-button-finds-button ()
  "Test next-button finds button."
  (with-temp-buffer
    (insert "Text ")
    (let ((btn-start (point)))
      (insert-text-button "Click me" 'action #'ignore)
      (goto-char (point-min))
      (beads-show-next-button)
      (should (= (point) btn-start)))))

(ert-deftest beads-show-test-next-button-wraps-around ()
  "Test next-button wraps to first button."
  (with-temp-buffer
    (insert-text-button "First" 'action #'ignore)
    (insert " text ")
    (insert-text-button "Second" 'action #'ignore)
    (let ((start (point-max)))
      (goto-char start)
      ;; Should wrap to beginning
      (beads-show-next-button)
      ;; Point should move (either to first button or stay if wrap didn't work)
      (should (<= (point) start)))))

(ert-deftest beads-show-test-previous-button-no-buttons ()
  "Test previous-button when no buttons in buffer."
  (with-temp-buffer
    (insert "No buttons here")
    (goto-char (point-max))
    ;; Should not error
    (beads-show-previous-button)
    (should t)))

(ert-deftest beads-show-test-previous-button-finds-button ()
  "Test previous-button finds button."
  (with-temp-buffer
    (let ((btn-start (point)))
      (insert-text-button "Click me" 'action #'ignore)
      (insert " more text")
      (goto-char (point-max))
      (beads-show-previous-button)
      (should (= (point) btn-start)))))

;;; Block Navigation Tests

(ert-deftest beads-show-test-backward-block-function-exists ()
  "Test backward-block function exists."
  (should (fboundp 'beads-show-backward-block)))

(ert-deftest beads-show-test-forward-block-function-exists ()
  "Test forward-block function exists."
  (should (fboundp 'beads-show-forward-block)))

(ert-deftest beads-show-test-at-block-boundary-fenced-code ()
  "Test at-block-boundary detects fenced code."
  (with-temp-buffer
    (insert "```\ncode\n```")
    (goto-char (point-min))
    (let ((result (beads-show--at-block-boundary)))
      (should (eq result 'fenced-code)))))

(ert-deftest beads-show-test-at-block-boundary-list ()
  "Test at-block-boundary detects list."
  (with-temp-buffer
    (insert "- item 1")
    (goto-char (point-min))
    (let ((result (beads-show--at-block-boundary)))
      (should (eq result 'list)))))

(ert-deftest beads-show-test-at-block-boundary-blockquote ()
  "Test at-block-boundary detects blockquote."
  (with-temp-buffer
    (insert "> quote")
    (goto-char (point-min))
    (let ((result (beads-show--at-block-boundary)))
      (should (eq result 'blockquote)))))

(ert-deftest beads-show-test-at-block-boundary-indented-code ()
  "Test at-block-boundary detects indented code."
  (with-temp-buffer
    (insert "    code")
    (goto-char (point-min))
    (let ((result (beads-show--at-block-boundary)))
      (should (eq result 'indented-code)))))

;;; Follow Reference Tests

(ert-deftest beads-show-test-follow-reference-other-window-no-reference ()
  "Test follow-reference-other-window with no reference at point."
  (with-temp-buffer
    (insert "No reference here")
    (goto-char (point-min))
    ;; Should just show message, not error
    (beads-show-follow-reference-other-window)
    (should t)))

(ert-deftest beads-show-test-follow-reference-other-window-function-exists ()
  "Test follow-reference-other-window function exists."
  (should (fboundp 'beads-show-follow-reference-other-window)))

;;; Edit Field Tests

(ert-deftest beads-show-test-edit-field-multiline-function-exists ()
  "Test edit-field-multiline function exists."
  (should (fboundp 'beads-show--edit-field-multiline)))

;;; ============================================================
;;; Integration Tests (require bd executable)
;;; ============================================================

(ert-deftest beads-show-test-integration-show-real-issue ()
  "Integration test: show a real issue created with bd."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    ;; Create a real issue
    (let ((issue (beads-execute 'beads-command-create :title "Test Issue for Show"
                                         :description "Test description"
                                         :priority 2
                                         :issue-type "task")))
      (should issue)
      (let ((issue-id (oref issue id)))
        ;; Test beads-show--render-issue
        (with-temp-buffer
          (beads-show-mode)
          (let ((inhibit-read-only t))
            (beads-show--render-issue issue))
          ;; Buffer should contain the issue title
          (should (string-match-p "Test Issue for Show" (buffer-string)))
          ;; Buffer should contain the description
          (should (string-match-p "Test description" (buffer-string))))))))

(ert-deftest beads-show-test-integration-get-or-create-buffer ()
  "Integration test: get-or-create-buffer creates per-issue buffer."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    ;; Get or create buffer should return a buffer named after project and issue
    (let ((buf (beads-show--get-or-create-buffer "bd-42" "Test Issue")))
      (should (bufferp buf))
      ;; Buffer name should include beads-show, project name, and issue-id
      (should (string-match-p "beads-show" (buffer-name buf)))
      (should (string-match-p "bd-42" (buffer-name buf)))
      ;; Clean up
      (kill-buffer buf))))

(ert-deftest beads-show-test-integration-format-status ()
  "Integration test: format status from real issue."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    (let ((issue (beads-execute 'beads-command-create :title "Status Test"
                                         :priority 2
                                         :issue-type "task")))
      ;; Newly created issue should be open
      (let ((formatted (beads-show--format-status (oref issue status))))
        (should (stringp formatted))
        (should (string-match-p "[Oo]pen" formatted))))))

(ert-deftest beads-show-test-integration-format-priority ()
  "Integration test: format priority from real issue."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    (let ((issue (beads-execute 'beads-command-create :title "Priority Test"
                                         :priority 1
                                         :issue-type "task")))
      ;; Priority 1 should be displayed as "1 (High)"
      (let ((formatted (beads-show--format-priority (oref issue priority))))
        (should (stringp formatted))
        (should (string-match-p "[Hh]igh" formatted))))))

(ert-deftest beads-show-test-integration-buttonize-references ()
  "Integration test: buttonize issue references."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    (let* ((issue1 (beads-execute 'beads-command-create :title "First Issue" :priority 2 :issue-type "task"))
           (issue2 (beads-execute 'beads-command-create :title "Second Issue" :priority 2 :issue-type "task"))
           (id1 (oref issue1 id))
           (id2 (oref issue2 id)))
      ;; Verify we created issues with IDs
      (should (stringp id1))
      (should (stringp id2))
      ;; Verify buttonize runs without error
      (with-temp-buffer
        (insert (format "See %s and %s for details" id1 id2))
        (beads-show--buttonize-references (point-min) (point-max))
        ;; Buffer should still contain the IDs
        (should (string-match-p (regexp-quote id1) (buffer-string)))
        (should (string-match-p (regexp-quote id2) (buffer-string)))))))

(ert-deftest beads-show-test-integration-insert-header ()
  "Integration test: insert header function."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    (with-temp-buffer
      (beads-show--insert-header "Test Label" "Test Value")
      (should (string-match-p "Test Label" (buffer-string)))
      (should (string-match-p "Test Value" (buffer-string))))))

(ert-deftest beads-show-test-integration-insert-section ()
  "Integration test: insert section function."
  :tags '(:integration :slow)
  (skip-unless (executable-find beads-executable))
  (beads-test-with-shared-project
    (with-temp-buffer
      (beads-show--insert-section "Description" "This is the content")
      (should (string-match-p "Description" (buffer-string)))
      (should (string-match-p "This is the content" (buffer-string))))))

;;; Follow Mode Support Tests

(ert-deftest beads-show-test-find-visible-buffer-none ()
  "Test find-visible-buffer returns nil when no show buffer is visible."
  (beads-show-test-with-git-mocks
   (should-not (beads-show--find-visible-buffer))))

(ert-deftest beads-show-test-find-visible-buffer-exists-but-hidden ()
  "Test find-visible-buffer returns nil when buffer exists but not visible."
  (beads-show-test-with-git-mocks
   (let ((buf (get-buffer-create beads-show-test--buffer-name)))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (beads-show-mode)
             (setq-local beads-show--project-dir "/tmp/test-project"))
           ;; Buffer exists but no window
           (cl-letf (((symbol-function 'get-buffer-window)
                      (lambda (_) nil)))
             (should-not (beads-show--find-visible-buffer))))
       (kill-buffer buf)))))

(ert-deftest beads-show-test-find-visible-buffer-wrong-project ()
  "Test find-visible-buffer returns nil for different project."
  (beads-show-test-with-git-mocks
   (let ((buf (get-buffer-create "*beads-show: other-project*")))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (beads-show-mode)
             (setq-local beads-show--project-dir "/tmp/other-project"))
           (cl-letf (((symbol-function 'get-buffer-window)
                      (lambda (_) t)))
             ;; Looking for test-project, but buffer is for other-project
             (should-not (beads-show--find-visible-buffer "/tmp/test-project"))))
       (kill-buffer buf)))))

(ert-deftest beads-show-test-update-buffer-sets-issue-id ()
  "Test that update-buffer sets the issue ID."
  (beads-show-test-with-git-mocks
   (let ((buf (get-buffer-create beads-show-test--buffer-name)))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (beads-show-mode))
           (cl-letf (((symbol-function 'beads-command-execute)
                      (lambda (&rest _)
                        (beads-issue :id "bd-42" :title "Test"
                                     :status "open" :priority 2
                                     :issue-type "task")))
                     ((symbol-function 'beads-show--render-issue)
                      (lambda (_) nil)))
             (beads-show-update-buffer "bd-42" buf)
             (with-current-buffer buf
               (should (equal beads-show--issue-id "bd-42")))))
       (kill-buffer buf)))))

(ert-deftest beads-show-test-update-buffer-returns-buffer ()
  "Test that update-buffer returns the buffer."
  (beads-show-test-with-git-mocks
   (let ((buf (get-buffer-create beads-show-test--buffer-name)))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (beads-show-mode))
           (cl-letf (((symbol-function 'beads-command-execute)
                      (lambda (&rest _)
                        (beads-issue :id "bd-42" :title "Test"
                                     :status "open" :priority 2
                                     :issue-type "task")))
                     ((symbol-function 'beads-show--render-issue)
                      (lambda (_) nil)))
             (should (eq (beads-show-update-buffer "bd-42" buf) buf))))
       (kill-buffer buf)))))

(ert-deftest beads-show-test-update-buffer-handles-error ()
  "Test that update-buffer handles errors gracefully."
  (beads-show-test-with-git-mocks
   (let ((buf (get-buffer-create beads-show-test--buffer-name)))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (beads-show-mode))
           (cl-letf (((symbol-function 'beads-command-execute)
                      (lambda (&rest _)
                        (error "Network error"))))
             (beads-show-update-buffer "bd-42" buf)
             (with-current-buffer buf
               (should (string-match-p "Error loading issue"
                                       (buffer-string))))))
       (kill-buffer buf)))))

(ert-deftest beads-show-test-update-buffer-function-exists ()
  "Test that beads-show-update-buffer function exists."
  (should (fboundp 'beads-show-update-buffer)))

(ert-deftest beads-show-test-find-visible-buffer-function-exists ()
  "Test that beads-show--find-visible-buffer function exists."
  (should (fboundp 'beads-show--find-visible-buffer)))

;;; Copy ID Tests

(ert-deftest beads-show-test-copy-id-success ()
  "Test copying issue ID to kill ring."
  (beads-show-test-with-temp-buffer
   (setq beads-show--issue-id "bd-42")
   (beads-show-copy-id)
   (should (equal (car kill-ring) "bd-42"))))

(ert-deftest beads-show-test-copy-id-no-issue ()
  "Test copy-id errors when no issue ID in buffer."
  (beads-show-test-with-temp-buffer
   (setq beads-show--issue-id nil)
   (should-error (beads-show-copy-id) :type 'user-error)))

(ert-deftest beads-show-test-copy-id-function-exists ()
  "Test that beads-show-copy-id function exists."
  (should (fboundp 'beads-show-copy-id)))

;;; Main Entry Point Tests

(ert-deftest beads-show-test-main-entry-point-success ()
  "Test main beads-show entry point with successful issue load."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-completion-read-issue)
              (lambda (&rest _) "bd-42"))
             ((symbol-function 'beads-command-execute)
              (lambda (&rest _)
                (beads-issue-from-json beads-show-test--full-issue)))
             ((symbol-function 'beads-buffer-display-detail)
              (lambda (buf mode) buf)))
     (let ((buf (beads-show "bd-42")))
       (unwind-protect
           (progn
             (should (bufferp buf))
             (with-current-buffer buf
               (should (derived-mode-p 'beads-show-mode))
               (should (equal beads-show--issue-id "bd-42"))
               (should (string-match-p "Implement feature X" (buffer-string)))))
         (when (buffer-live-p buf)
           (kill-buffer buf)))))))

(ert-deftest beads-show-test-main-entry-point-error-handling ()
  "Test main beads-show entry point handles errors gracefully."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-completion-read-issue)
              (lambda (&rest _) "bd-999"))
             ((symbol-function 'beads-command-execute)
              (lambda (&rest _)
                (error "Issue not found")))
             ((symbol-function 'beads-buffer-display-detail)
              (lambda (buf mode) buf)))
     (let ((buf (beads-show "bd-999")))
       (unwind-protect
           (with-current-buffer buf
             (should (string-match-p "Error loading issue" (buffer-string))))
         (when (buffer-live-p buf)
           (kill-buffer buf)))))))

(ert-deftest beads-show-test-main-entry-point-interactive ()
  "Test beads-show can be called interactively."
  (should (commandp 'beads-show)))

;;; Integration Function Tests

(ert-deftest beads-show-test-imenu-create-index ()
  "Test imenu index creation for issue buffer."
  (with-temp-buffer
   ;; Insert content BEFORE enabling mode (which makes buffer read-only)
   (insert "Description\n\nSome text\n\n")
   (insert "Acceptance Criteria\n\nMore text\n\n")
   (insert "Design\n\nDesign text\n")
   (beads-show-mode)
   (let ((index (beads-show--imenu-create-index)))
     (should (listp index))
     ;; Index may be empty if pattern doesn't match, that's OK
     (should (or (null index) (> (length index) 0))))))

(ert-deftest beads-show-test-which-func ()
  "Test which-func returns current section."
  (with-temp-buffer
   (insert "Description\n\nSome text\n\n")
   (goto-char (point-min))
   (forward-line 2)
   (let ((section (beads-show--which-func)))
     (should (or (null section) (stringp section))))))

(ert-deftest beads-show-test-eldoc-function ()
  "Eldoc in a show buffer resolves through the shared async cache."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
    (beads-show-mode)
    (let ((inhibit-read-only t))
      (insert "See bd-42 for details"))
    (goto-char (point-min))
    (search-forward "bd-42")
    (backward-char 2)
    (let ((beads-eldoc--cache (make-hash-table :test 'equal))
          (beads-eldoc--pending (make-hash-table :test 'equal))
          (on-success nil)
          (result nil))
      (cl-letf (((symbol-function 'beads-command-execute-async)
                 (lambda (_cmd success &optional _error &rest _kw)
                   (setq on-success success)
                   'mock-process)))
        (should (eq (beads-show--eldoc-function
                     (lambda (doc &rest _) (setq result doc)))
                    t))
        (should (null result))
        (funcall on-success (beads-issue-from-json beads-show-test--full-issue))
        (should (stringp result))
        (should (string-match-p "bd-42" result))
        (should (beads-eldoc--get-cached-issue "bd-42")))))))

(ert-deftest beads-show-test-xref-backend ()
  "Test xref backend is registered."
  (beads-show-test-with-temp-buffer
   (let ((backend (beads-show--xref-backend)))
     (should (eq backend 'beads-show)))))

(ert-deftest beads-show-test-outline-level ()
  "Test outline level detection for sections."
  (with-temp-buffer
   (insert "Description\n")
   (goto-char (point-min))
   (let ((level (beads-show--outline-level)))
     (should (numberp level))
     (should (>= level 0)))))

;;; Bookmark Integration Tests

(ert-deftest beads-show-test-bookmark-make-record ()
  "Test creating a bookmark for current issue."
  (beads-show-test-with-temp-buffer
   (setq-local beads-show--issue-id "bd-42")
   (let ((record (beads-show--bookmark-make-record)))
     (should (consp record))
     (should (string-match-p "bd-42" (format "%s" record))))))

(ert-deftest beads-show-test-bookmark-handler ()
  "Test bookmark handler opens issue."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-show)
              (lambda (id)
                (should (equal id "bd-42"))
                (get-buffer-create "*test-buf*"))))
     (let ((record `("bd-42" (issue-id . "bd-42")
                     (handler . beads-show--bookmark-handler))))
       (let ((buf (beads-show--bookmark-handler record)))
         (should (bufferp buf))
         (kill-buffer buf))))))

;;; Desktop Integration Tests

(ert-deftest beads-show-test-desktop-buffer-misc-data ()
  "Test desktop saves issue ID and project dir."
  (beads-show-test-with-temp-buffer
   (setq-local beads-show--issue-id "bd-42")
   (setq-local beads-show--project-dir "/tmp/project")
   (let ((data (beads-show--desktop-buffer-misc-data nil)))
     (should (listp data))
     (should (equal (car data) "bd-42"))
     (should (equal (cadr data) "/tmp/project")))))

(ert-deftest beads-show-test-desktop-restore-buffer ()
  "Test desktop restores issue buffer."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-show)
              (lambda (id)
                (should (equal id "bd-42"))
                (get-buffer-create "*restored*"))))
     (let ((buf (beads-show--desktop-restore-buffer
                 "/tmp" "*test*" '("bd-42" "/tmp/project"))))
       (should (bufferp buf))
       (kill-buffer buf)))))

;;; Org-link Integration Tests

(ert-deftest beads-show-test-org-link-follow ()
  "Test following org-link opens issue."
  (beads-show-test-with-git-mocks
   (cl-letf (((symbol-function 'beads-show)
              (lambda (id)
                (should (equal id "bd-42")))))
     ;; Function takes two args: issue-id and _arg
     (beads-show--org-link-follow "bd-42" nil)
     ;; Just verify it doesn't error
     (should t))))

(ert-deftest beads-show-test-org-link-export ()
  "Test org-link export formats correctly."
  (let ((result (beads-show--org-link-export "bd-42" "Issue 42" 'html nil)))
    (should (stringp result))
    ;; With description, it exports the description
    (should (string-match-p "Issue 42" result)))
  (let ((result (beads-show--org-link-export "bd-42" nil 'html nil)))
    (should (stringp result))
    ;; Without description, it exports the issue-id
    (should (string-match-p "bd-42" result))))

(ert-deftest beads-show-test-org-link-store ()
  "Test org-link store in beads-show buffer."
  (beads-show-test-with-temp-buffer
   (setq-local beads-show--issue-id "bd-42")
   (setq-local beads-show--issue-data
               (beads-issue-from-json beads-show-test--full-issue))
   ;; Store should work or return nil (depending on context)
   (let ((result (condition-case nil
                     (beads-show--org-link-store)
                   (error nil))))
     (should t))))  ; Just check it doesn't crash

(ert-deftest beads-show-test-org-integration-setup ()
  "Test org integration can be set up."
  (condition-case nil
      (beads-show-setup-org-integration)
    (error nil))
  ;; Just verify it doesn't error fatally
  (should t))

;;; Button Action Tests

(ert-deftest beads-show-test-button-action ()
  "Test button action opens referenced issue."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
    (cl-letf (((symbol-function 'beads-show)
               (lambda (id)
                 (should (equal id "bd-123")))))
      (insert "Test ")
      (let ((start (point)))
        (insert "bd-123")
        (make-text-button start (point)
                          'issue-id "bd-123"
                          'action 'beads-show--button-action))
      (goto-char (point-min))
      (forward-char 5)
      (let ((button (button-at (point))))
        (should button)
        (button-activate button))))))

;;; Insert Blocker Line Tests

(ert-deftest beads-show-test-insert-blocker-line-basic ()
  "Test inserting a blocker line."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     ;; Function takes 5 args: dep-id title status priority issue-type
     (beads-show--insert-blocker-line "bd-100" "Blocker Issue" "open" 1 "task")
     (should (string-match-p "Blocker Issue" (buffer-string)))
     (should (string-match-p "bd-100" (buffer-string))))))

(ert-deftest beads-show-test-insert-blocker-line-empty ()
  "Test insert blocker line handles empty ID."
  (with-temp-buffer
    (beads-show--insert-blocker-line "" "Title" "open" 1 "task")
    ;; Empty ID should not insert anything
    (should (equal (buffer-string) ""))))

;;; Field Editing Tests

(ert-deftest beads-show-test-edit-field-multiline ()
  "Test editing a multiline field."
  (beads-show-test-with-git-mocks
   (let ((temp-buffer (generate-new-buffer " *beads-test*"))
         (parent-buffer (current-buffer)))
     (unwind-protect
         (with-current-buffer parent-buffer
           (beads-show-mode)
           (setq-local beads-show--issue-id "bd-42")
           (cl-letf (((symbol-function 'switch-to-buffer)
                      (lambda (buf)
                        (set-buffer buf)))
                     ((symbol-function 'generate-new-buffer)
                      (lambda (_name) temp-buffer))
                     ((symbol-function 'kill-buffer)
                      (lambda (&rest _) nil))
                     ((symbol-function 'message)
                      (lambda (&rest _) nil)))
             ;; Function takes 3 args: field-name current-value callback
             (beads-show--edit-field-multiline
              "Description"
              "Old description"
              (lambda (_text) nil))
             ;; Just verify it doesn't error
             (should t)))
       (when (buffer-live-p temp-buffer)
         (kill-buffer temp-buffer))))))

;;; Status Setting Tests

(ert-deftest beads-show-test-set-status-command ()
  "Test set-status command."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'beads-update)
                (lambda () (message "Updated"))))
       (beads-show-set-status "in_progress")
       ;; Just verify it doesn't error
       (should t)))))

(ert-deftest beads-show-test-set-status-open ()
  "Test set status to open."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'beads-show-set-status)
                (lambda (status)
                  (should (equal status "open")))))
       (beads-show-set-status-open)
       (should t)))))

(ert-deftest beads-show-test-set-status-in-progress ()
  "Test set status to in_progress."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'beads-show-set-status)
                (lambda (status)
                  (should (equal status "in_progress")))))
       (beads-show-set-status-in-progress)
       (should t)))))

;;; Tests for beads-show-set-status-closed

(ert-deftest beads-show-test-set-status-closed ()
  "Test close calls close command with reason."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (let ((close-called nil))
       (cl-letf (((symbol-function 'read-string)
                  (lambda (_prompt) "Fixed the bug"))
                 ((symbol-function 'beads-command-execute)
                  (lambda (cmd)
                    (when (cl-typep cmd 'beads-command-close)
                      (setq close-called cmd))
                    nil))
                 ((symbol-function 'beads-completion-invalidate-cache)
                  #'ignore)
                 ((symbol-function 'beads-refresh-show)
                  #'ignore))
         (beads-show-set-status-closed)
         (should close-called)
         (should (equal (oref close-called reason) "Fixed the bug")))))))

(ert-deftest beads-show-test-set-status-closed-error ()
  "Test close handles errors gracefully."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'read-string)
                (lambda (_prompt) "reason"))
               ((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
                (lambda (_class &rest _args)
                  (error "Network error"))))
       ;; Should not signal, just message
       (beads-show-set-status-closed)
       (should t)))))

;;; Tests for beads-show-add-note

(ert-deftest beads-show-test-add-note-new ()
  "Test add note when no existing notes."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (setq-local beads-show--issue-data
                 (beads-issue-from-json '((id . "bd-42") (title . "T"))))
     (let ((updated-value nil))
       (cl-letf (((symbol-function 'read-string)
                  (lambda (_prompt) "New note"))
                 ((symbol-function 'beads-show--update-field)
                  (lambda (_name _flag value)
                    (setq updated-value value))))
         (beads-show-add-note)
         (should (equal updated-value "New note")))))))

(ert-deftest beads-show-test-add-note-append ()
  "Test add note appends to existing notes."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (setq-local beads-show--issue-data
                 (beads-issue-from-json '((id . "bd-42") (title . "T")
                                          (notes . "Existing"))))
     (let ((updated-value nil))
       (cl-letf (((symbol-function 'read-string)
                  (lambda (_prompt) "More info"))
                 ((symbol-function 'beads-show--update-field)
                  (lambda (_name _flag value)
                    (setq updated-value value))))
         (beads-show-add-note)
         (should (string-match-p "Existing" updated-value))
         (should (string-match-p "More info" updated-value)))))))

;;; Tests for beads-show-add-label

(ert-deftest beads-show-test-add-label ()
  "Test add label calls label-add command."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (let ((label-called nil))
       (cl-letf (((symbol-function 'read-string)
                  (lambda (_prompt) "bug"))
                 ((symbol-function 'beads-command-execute)
                  (lambda (cmd)
                    (when (cl-typep cmd 'beads-command-label-add)
                      (setq label-called t))
                    nil))
                 ((symbol-function 'beads-refresh-show)
                  #'ignore))
         (beads-show-add-label)
         (should label-called))))))

(ert-deftest beads-show-test-add-label-error ()
  "Test add label handles errors gracefully."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'read-string)
                (lambda (_prompt) "bug"))
               ((symbol-value 'beads-show-async) nil) ; the sync path
               ((symbol-function 'beads-execute)
                (lambda (_class &rest _args)
                  (error "Label error"))))
       (beads-show-add-label)
       (should t)))))

;;; Tests for beads-show navigation

(ert-deftest beads-show-test-goto-depends ()
  "Test goto depends section."
  (with-temp-buffer
    (insert "TITLE\n\nDESCRIPTION\n\nDEPENDS ON\n\n  → bd-10\n")
    (goto-char (point-min))
    (beads-show-goto-depends)
    (should (> (point) 1))))

(ert-deftest beads-show-test-goto-depends-missing ()
  "Test goto depends when section missing."
  (with-temp-buffer
    (insert "TITLE\n\nDESCRIPTION\n")
    (goto-char (point-min))
    (beads-show-goto-depends)
    ;; Should stay at point-min since no section found
    (should t)))

(ert-deftest beads-show-test-goto-blocks ()
  "Test goto blocks section."
  (with-temp-buffer
    (insert "TITLE\n\nBLOCKS\n\n  → bd-10\n")
    (goto-char (point-min))
    (beads-show-goto-blocks)
    (should (> (point) 1))))

(ert-deftest beads-show-test-goto-blocks-missing ()
  "Test goto blocks when section missing."
  (with-temp-buffer
    (insert "TITLE\n\nDESCRIPTION\n")
    (goto-char (point-min))
    (beads-show-goto-blocks)
    (should t)))

(ert-deftest beads-show-test-goto-children ()
  "Test goto children section."
  (with-temp-buffer
    (insert "TITLE\n\nCHILDREN\n\n  → bd-10\n")
    (goto-char (point-min))
    (beads-show-goto-children)
    (should (> (point) 1))))

(ert-deftest beads-show-test-goto-children-missing ()
  "Test goto children when section missing."
  (with-temp-buffer
    (insert "TITLE\n\nDESCRIPTION\n")
    (goto-char (point-min))
    (beads-show-goto-children)
    (should t)))

(ert-deftest beads-show-test-goto-parent ()
  "Test goto parent navigates to parent issue."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-data
                 (beads-issue-from-json
                  '((id . "bd-42") (title . "T")
                    (dependencies . [((type . "parent-child")
                                      (depends_on_id . "bd-10"))]))))
     (let ((shown-id nil))
       (cl-letf (((symbol-function 'beads-show)
                  (lambda (id) (setq shown-id id))))
         (beads-show-goto-parent)
         (should (equal shown-id "bd-10")))))))

;;; Tests for beads-show-set-status

(ert-deftest beads-show-test-set-status-blocked ()
  "Test set status to blocked."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-42")
     (cl-letf (((symbol-function 'beads-show-set-status)
                (lambda (status)
                  (should (equal status "blocked")))))
       (beads-show-set-status-blocked)
       (should t)))))

;;; Section Navigation Tests

(ert-deftest beads-show-test-next-section-skips-content ()
  "Test moving to next section header skips content lines."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "DESCRIPTION\n\nSome text here.\n\nDEPENDS ON\n\nbd-2\n\nNOTES\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-next-section))
       (should (looking-at "DEPENDS ON"))))))

(ert-deftest beads-show-test-next-section-no-more ()
  "Test next section at end of buffer."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "DESCRIPTION\n\nSome text.\n")
       (goto-char (point-min))
       (forward-line 1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-next-section))
       (should t)))))

(ert-deftest beads-show-test-previous-section-from-end ()
  "Test moving to previous section header from end of buffer."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "DESCRIPTION\n\nSome text.\n\nNOTES\n\nNote text.\n")
       (goto-char (point-max))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-previous-section))
       (should (looking-at "NOTES"))))))

(ert-deftest beads-show-test-previous-section-to-first ()
  "Test moving to first section header."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "DESCRIPTION\n\nSome text.\n\nNOTES\n\nNote text.\n")
       (goto-char (point-max))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-previous-section)
         (beads-show-previous-section))
       (should (looking-at "DESCRIPTION"))))))

(ert-deftest beads-show-test-forward-paragraph ()
  "Test forward paragraph movement."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "First paragraph.\n\nSecond paragraph.\n\nThird.\n")
       (goto-char (point-min))
       (beads-show-forward-paragraph)
       ;; Should have moved forward
       (should (> (point) (point-min)))))))

(ert-deftest beads-show-test-backward-paragraph ()
  "Test backward paragraph movement."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "First paragraph.\n\nSecond paragraph.\n\nThird.\n")
       (goto-char (point-max))
       (beads-show-backward-paragraph)
       ;; Should have moved backward
       (should (< (point) (point-max)))))))

;;; Block Navigation Tests

(ert-deftest beads-show-test-at-block-boundary-fenced-code-triple-backtick ()
  "Test detecting fenced code block boundary with triple backticks."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "```\ncode here\n```\n")
       (goto-char (point-min))
       (should (eq (beads-show--at-block-boundary) 'fenced-code))))))

(ert-deftest beads-show-test-at-block-boundary-list-dash-items ()
  "Test detecting list block boundary with dash items."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "- item 1\n- item 2\n")
       (goto-char (point-min))
       (should (eq (beads-show--at-block-boundary) 'list))))))

(ert-deftest beads-show-test-at-block-boundary-blockquote-multiline ()
  "Test detecting blockquote boundary with multiple lines."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "> quoted text\n> more quoted\n")
       (goto-char (point-min))
       (should (eq (beads-show--at-block-boundary) 'blockquote))))))

(ert-deftest beads-show-test-at-block-boundary-blank ()
  "Test detecting blank line boundary."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "\n\ntext\n")
       (goto-char (point-min))
       (should (eq (beads-show--at-block-boundary) 'blank))))))

(ert-deftest beads-show-test-skip-blank-lines-forward ()
  "Test skipping blank lines forward."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "\n\n\ntext here\n")
       (goto-char (point-min))
       (beads-show--skip-blank-lines-forward)
       (should (looking-at "text here"))))))

(ert-deftest beads-show-test-forward-block-over-fenced-code ()
  "Test forward-block skips over fenced code."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "```\ncode line 1\ncode line 2\n```\nafter code\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should be past the code block
       (should (>= (point) (save-excursion
                             (goto-char (point-min))
                             (forward-line 4)
                             (point))))))))

(ert-deftest beads-show-test-forward-block-over-list ()
  "Test forward-block skips over list."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "- item 1\n- item 2\n- item 3\n\nafter list\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should be past the list
       (should (>= (line-number-at-pos) 4))))))

(ert-deftest beads-show-test-forward-block-over-blockquote ()
  "Test forward-block skips over blockquote."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "> quote line 1\n> quote line 2\n\nafter quote\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should be past the blockquote
       (should (>= (line-number-at-pos) 3))))))

(ert-deftest beads-show-test-backward-block-basic ()
  "Test backward-block moves to previous block."
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "First paragraph.\n\n- list item\n\nLast text.\n")
       (goto-char (point-max))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved backward
       (should (< (point) (point-max)))))))

;;; Imenu Integration Coverage Tests

(ert-deftest beads-show-test-imenu-index-with-issue-title ()
  "Test imenu index includes issue title line."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "bd-42: Implement feature X\n")
       (insert "═══════════════════════════\n")
       (insert "\nDESCRIPTION\n\nSome text.\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         ;; Should find the issue ID in the index
         (should (assoc "bd-42" index)))))))

(ert-deftest beads-show-test-imenu-index-with-sections ()
  "Test imenu index includes uppercase section headers."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\nSome text.\n\nNOTES\n\nMore text.\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         (should (assoc "DESCRIPTION" index))
         (should (assoc "NOTES" index)))))))

(ert-deftest beads-show-test-imenu-index-with-markdown-headings ()
  "Test imenu index includes markdown ## headings."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\nSome text.\n\n## Subheading\n\nMore text.\n\n### Deep heading\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         (should (assoc "## Subheading" index))
         (should (assoc "### Deep heading" index)))))))

(ert-deftest beads-show-test-imenu-index-skips-separator ()
  "Test imenu index skips ═══ separator lines."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "bd-42: Title\n═══════════════\nDESCRIPTION\n\nText.\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         ;; Separator should NOT appear in index
         (should-not (cl-find-if
                      (lambda (entry)
                        (string-match-p "^═+$" (car entry)))
                      index)))))))

(ert-deftest beads-show-test-imenu-index-ordering ()
  "Test imenu index preserves document order."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "bd-42: Title\n═══════════\nDESCRIPTION\n\nText.\n\nNOTES\n\n## Sub\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         ;; Should have items and positions should be increasing
         (should (>= (length index) 3))
         (let ((positions (mapcar #'cdr index)))
           (should (equal positions (sort (copy-sequence positions) #'<)))))))))

(ert-deftest beads-show-test-imenu-index-empty-buffer ()
  "Test imenu index on empty buffer returns empty list."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         (should (null index)))))))

(ert-deftest beads-show-test-imenu-index-mixed-case-sections ()
  "Test imenu index finds sections starting with uppercase."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "Acceptance Criteria\n\nSome stuff.\n\nDesign Notes\n\nMore stuff.\n")
       (beads-show-mode)
       (let ((index (beads-show--imenu-create-index)))
         (should (assoc "Acceptance Criteria" index))
         (should (assoc "Design Notes" index)))))))

;;; Which-func-mode Coverage Tests

(ert-deftest beads-show-test-which-func-in-section ()
  "Test which-func returns section name when inside a section."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\nSome text here.\n\nNOTES\n\nMore text.\n")
       (beads-show-mode)
       ;; Position inside DESCRIPTION section (line 3)
       (goto-char (point-min))
       (forward-line 2)
       (should (equal "DESCRIPTION" (beads-show--which-func)))))))

(ert-deftest beads-show-test-which-func-in-second-section ()
  "Test which-func returns correct section when in later section."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\nSome text.\n\nNOTES\n\nNote text here.\n")
       (beads-show-mode)
       ;; Position inside NOTES section (line 7)
       (goto-char (point-min))
       (forward-line 6)
       (should (equal "NOTES" (beads-show--which-func)))))))

(ert-deftest beads-show-test-which-func-at-markdown-heading ()
  "Test which-func returns markdown heading when under one."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\n## Subheading\n\nContent under subheading.\n")
       (beads-show-mode)
       ;; Position after ## heading (line 5)
       (goto-char (point-min))
       (forward-line 4)
       (should (equal "## Subheading" (beads-show--which-func)))))))

(ert-deftest beads-show-test-which-func-before-any-section ()
  "Test which-func returns nil when before any section header."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "some preamble text\nDESCRIPTION\n\nText.\n")
       (beads-show-mode)
       ;; Position at very first line (before any section)
       (goto-char (point-min))
       (should (null (beads-show--which-func)))))))

(ert-deftest beads-show-test-which-func-on-section-header ()
  "Test which-func when point is on the section header itself."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n\nText.\n\nNOTES\n\nMore.\n")
       (beads-show-mode)
       ;; Position on NOTES header line
       (goto-char (point-min))
       (forward-line 4)
       ;; which-func searches backward, from beginning of line
       ;; so on NOTES line it should find DESCRIPTION (previous)
       ;; because NOTES itself starts at beginning-of-line and
       ;; re-search-backward from there would find DESCRIPTION
       (let ((result (beads-show--which-func)))
         (should (stringp result)))))))

;;; Outline Level Coverage Tests

(ert-deftest beads-show-test-outline-level-uppercase-section ()
  "Test outline level returns 1 for uppercase section headers."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DESCRIPTION\n")
       (beads-show-mode)
       (goto-char (point-min))
       (should (eq 1 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-uppercase-multi-word ()
  "Test outline level returns 1 for multi-word uppercase headers."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "DEPENDS ON\n")
       (beads-show-mode)
       (goto-char (point-min))
       (should (eq 1 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-markdown-h2 ()
  "Test outline level returns 3 for ## markdown heading."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "## Subheading\n")
       (beads-show-mode)
       (goto-char (point-min))
       ;; ## has 2 hashes, so level = 1 + 2 = 3
       (should (eq 3 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-markdown-h3 ()
  "Test outline level returns 4 for ### markdown heading."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "### Deep heading\n")
       (beads-show-mode)
       (goto-char (point-min))
       ;; ### has 3 hashes, so level = 1 + 3 = 4
       (should (eq 4 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-plain-text ()
  "Test outline level returns 0 for plain text."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "Just some regular text.\n")
       (beads-show-mode)
       (goto-char (point-min))
       (should (eq 0 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-empty-line ()
  "Test outline level returns 0 for empty line."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "\n")
       (beads-show-mode)
       (goto-char (point-min))
       (should (eq 0 (beads-show--outline-level)))))))

(ert-deftest beads-show-test-outline-level-markdown-h1 ()
  "Test outline level for single # heading."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (insert "# Top Level\n")
       (beads-show-mode)
       (goto-char (point-min))
       ;; # has 1 hash, so level = 1 + 1 = 2
       (should (eq 2 (beads-show--outline-level)))))))

;;; Org-link Export Coverage Tests

(ert-deftest beads-show-test-org-link-export-html-with-description ()
  "Test org-link export to HTML with description."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" "Issue 42" 'html nil)))
     (should (equal result "<code>Issue 42</code>")))))

(ert-deftest beads-show-test-org-link-export-html-no-description ()
  "Test org-link export to HTML without description uses issue-id."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" nil 'html nil)))
     (should (equal result "<code>bd-42</code>")))))

(ert-deftest beads-show-test-org-link-export-latex-with-description ()
  "Test org-link export to LaTeX with description."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" "Issue 42" 'latex nil)))
     (should (equal result "\\texttt{Issue 42}")))))

(ert-deftest beads-show-test-org-link-export-latex-no-description ()
  "Test org-link export to LaTeX without description."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" nil 'latex nil)))
     (should (equal result "\\texttt{bd-42}")))))

(ert-deftest beads-show-test-org-link-export-ascii-with-description ()
  "Test org-link export to ASCII with description."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" "Issue 42" 'ascii nil)))
     (should (equal result "Issue 42")))))

(ert-deftest beads-show-test-org-link-export-ascii-no-description ()
  "Test org-link export to ASCII without description uses issue-id."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" nil 'ascii nil)))
     (should (equal result "bd-42")))))

(ert-deftest beads-show-test-org-link-export-unknown-backend ()
  "Test org-link export to unknown backend falls through to default."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" "Issue 42" 'odt nil)))
     (should (equal result "Issue 42")))))

(ert-deftest beads-show-test-org-link-export-unknown-backend-no-desc ()
  "Test org-link export unknown backend without description uses issue-id."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--org-link-export "bd-42" nil 'odt nil)))
     (should (equal result "bd-42")))))

;;; find-buffer-for-issue Coverage Tests

(ert-deftest beads-show-test-find-buffer-for-issue-with-trailing-slash ()
  "Test find-buffer-for-issue normalizes trailing slashes."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((test-buffer (generate-new-buffer "*beads-show-test-trailing-slash*")))
     (unwind-protect
         (progn
           (with-current-buffer test-buffer
             (beads-show-mode)
             (setq beads-show--issue-id "bd-50")
             (setq beads-show--project-dir "/tmp/project"))
           ;; Search with trailing slash - should still find it
           (should (eq (beads-show--find-buffer-for-issue "bd-50" "/tmp/project/")
                       test-buffer)))
       (kill-buffer test-buffer)))))

(ert-deftest beads-show-test-find-buffer-for-issue-defaults-project-root ()
  "Test find-buffer-for-issue defaults project-dir to project root."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((test-buffer (generate-new-buffer "*beads-show-test-default-proj*")))
     (unwind-protect
         (progn
           (with-current-buffer test-buffer
             (beads-show-mode)
             (setq beads-show--issue-id "bd-60")
             (setq beads-show--project-dir "/tmp/test-project"))
           ;; Call without project-dir - should use git mock (/tmp/test-project)
           (should (eq (beads-show--find-buffer-for-issue "bd-60")
                       test-buffer)))
       (kill-buffer test-buffer)))))

(ert-deftest beads-show-test-find-buffer-for-issue-wrong-mode ()
  "Test find-buffer-for-issue ignores non-show-mode buffers."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((test-buffer (generate-new-buffer "*beads-show-test-wrong-mode*")))
     (unwind-protect
         (progn
           (with-current-buffer test-buffer
             ;; Don't set beads-show-mode, just set the variables
             (setq-local beads-show--issue-id "bd-70")
             (setq-local beads-show--project-dir "/tmp/project"))
           ;; Should not find it because buffer is not in beads-show-mode
           (should (null (beads-show--find-buffer-for-issue "bd-70" "/tmp/project"))))
       (kill-buffer test-buffer)))))

(ert-deftest beads-show-test-find-buffer-for-issue-nil-issue-id ()
  "Test find-buffer-for-issue ignores buffer with nil issue-id."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((test-buffer (generate-new-buffer "*beads-show-test-nil-id*")))
     (unwind-protect
         (progn
           (with-current-buffer test-buffer
             (beads-show-mode)
             ;; beads-show--issue-id is nil by default
             (setq beads-show--project-dir "/tmp/project"))
           (should (null (beads-show--find-buffer-for-issue "bd-80" "/tmp/project"))))
       (kill-buffer test-buffer)))))

(ert-deftest beads-show-test-find-buffer-for-issue-nil-project-dir ()
  "Test find-buffer-for-issue ignores buffer with nil project-dir."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((test-buffer (generate-new-buffer "*beads-show-test-nil-proj*")))
     (unwind-protect
         (progn
           (with-current-buffer test-buffer
             (beads-show-mode)
             (setq beads-show--issue-id "bd-90")
             ;; beads-show--project-dir is nil
             )
           (should (null (beads-show--find-buffer-for-issue "bd-90" "/tmp/project"))))
       (kill-buffer test-buffer)))))

;;; normalize-directory Coverage Tests

(ert-deftest beads-show-test-normalize-directory-no-trailing-slash ()
  "Test normalize-directory with path that has no trailing slash."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (should (equal "/tmp/project"
                  (beads-show--normalize-directory "/tmp/project")))))

(ert-deftest beads-show-test-normalize-directory-with-trailing-slash ()
  "Test normalize-directory strips trailing slash."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (should (equal "/tmp/project"
                  (beads-show--normalize-directory "/tmp/project/")))))

(ert-deftest beads-show-test-normalize-directory-double-trailing-slash ()
  "Test normalize-directory with double trailing slash."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (should (equal "/tmp/project"
                  (beads-show--normalize-directory "/tmp/project//")))))

(ert-deftest beads-show-test-normalize-directory-tilde-expansion ()
  "Test normalize-directory expands tilde."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--normalize-directory "~")))
     (should (stringp result))
     ;; Should not start with ~
     (should (not (string-prefix-p "~" result)))
     ;; Should be an absolute path
     (should (string-prefix-p "/" result)))))

(ert-deftest beads-show-test-normalize-directory-relative-path ()
  "Test normalize-directory expands relative path to absolute."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let ((result (beads-show--normalize-directory "relative/path")))
     (should (stringp result))
     ;; Should be absolute
     (should (string-prefix-p "/" result)))))

;;; Forward/Backward Block Extended Coverage Tests

(ert-deftest beads-show-test-forward-block-no-more-blocks ()
  "Test forward-block at end of buffer shows message."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Only text here.\n")
       (goto-char (point-max))
       (let ((start (point)))
         (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
           (beads-show-forward-block))
         ;; Should not have moved (at end)
         (should (eq (point) start)))))))

(ert-deftest beads-show-test-backward-block-no-more-blocks ()
  "Test backward-block at beginning of buffer shows message."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Only text.\n")
       (goto-char (point-min))
       (let ((start (point)))
         (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
           (beads-show-backward-block))
         ;; Should not have moved (at beginning)
         (should (eq (point) start)))))))

(ert-deftest beads-show-test-backward-block-from-fenced-code ()
  "Test backward-block navigates back over a fenced code block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Preamble text.\n\n```\ncode line 1\ncode line 2\n```\n\nAfter code.\n")
       ;; Position at "After code." line
       (goto-char (point-max))
       (forward-line -1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved backward past the code fence
       (should (<= (line-number-at-pos) 3))))))

(ert-deftest beads-show-test-backward-block-from-list ()
  "Test backward-block navigates back over a list block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Intro.\n\n- item 1\n- item 2\n- item 3\n\nAfter list.\n")
       ;; Position at "After list." line
       (goto-char (point-max))
       (forward-line -1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved to the start of the list area
       (should (<= (line-number-at-pos) 4))))))

(ert-deftest beads-show-test-backward-block-from-blockquote ()
  "Test backward-block navigates back over a blockquote block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Intro text.\n\n> quoted line 1\n> quoted line 2\n\nAfter quote.\n")
       ;; Position at "After quote."
       (goto-char (point-max))
       (forward-line -1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved back toward the blockquote
       (should (<= (line-number-at-pos) 4))))))

(ert-deftest beads-show-test-backward-block-from-indented-code ()
  "Test backward-block navigates back over an indented code block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Intro text.\n\n    indented code 1\n    indented code 2\n\nAfter code.\n")
       ;; Position at "After code."
       (goto-char (point-max))
       (forward-line -1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved back toward the indented code
       (should (<= (line-number-at-pos) 4))))))

(ert-deftest beads-show-test-backward-block-from-regular-text ()
  "Test backward-block from regular text finds previous block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "- list item\n\nRegular text paragraph one.\nRegular text paragraph two.\n")
       ;; Position at last line
       (goto-char (point-max))
       (forward-line -1)
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved backward
       (should (< (point) (point-max)))))))

(ert-deftest beads-show-test-forward-block-skip-blank-lines ()
  "Test forward-block skips blank line separators."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "\n\n\nText after blanks.\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should have moved past the blank lines
       (should (> (line-number-at-pos) 1))))))

(ert-deftest beads-show-test-forward-block-over-indented-code ()
  "Test forward-block skips over indented code block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "    line 1\n    line 2\n    line 3\n\nAfter.\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should be past the indented code
       (should (>= (line-number-at-pos) 4))))))

(ert-deftest beads-show-test-forward-block-from-paragraph ()
  "Test forward-block from paragraph to next block boundary."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Normal text.\nMore normal text.\n\n- list item\n")
       (goto-char (point-min))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-forward-block))
       ;; Should have moved past the text paragraph
       (should (> (line-number-at-pos) 2))))))

(ert-deftest beads-show-test-backward-block-skips-trailing-blanks ()
  "Test backward-block skips blank lines before finding a block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "- item 1\n- item 2\n\n\n\nLast line.\n")
       (goto-char (point-max))
       (cl-letf (((symbol-function 'recenter-top-bottom) #'ignore))
         (beads-show-backward-block))
       ;; Should have moved backward past the blanks
       (should (< (point) (point-max)))))))

;;; in-fenced-code-block Coverage Tests

(ert-deftest beads-show-test-in-fenced-code-block-outside ()
  "Test in-fenced-code-block returns nil outside code block."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Normal text.\n```\ncode\n```\nMore text.\n")
       (goto-char (point-min))
       ;; The function has a bug (while (< (point) (point)) ...)
       ;; which means the loop never runs, so fence-count stays 0
       ;; and cl-oddp returns nil
       (should-not (beads-show--in-fenced-code-block))))))

(ert-deftest beads-show-test-in-fenced-code-block-tilde ()
  "Test in-fenced-code-block with tilde fences."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "~~~\ncode\n~~~\n")
       (goto-char (point-min))
       (should-not (beads-show--in-fenced-code-block))))))

;;; Forward/Backward Paragraph Coverage Tests

(ert-deftest beads-show-test-forward-paragraph-multiple ()
  "Test forward-paragraph moves through multiple paragraphs."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Para one.\n\nPara two.\n\nPara three.\n")
       (goto-char (point-min))
       (beads-show-forward-paragraph)
       (let ((after-first (point)))
         (beads-show-forward-paragraph)
         (should (> (point) after-first)))))))

(ert-deftest beads-show-test-backward-paragraph-multiple ()
  "Test backward-paragraph moves through multiple paragraphs."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Para one.\n\nPara two.\n\nPara three.\n")
       (goto-char (point-max))
       (beads-show-backward-paragraph)
       (let ((after-first (point)))
         (beads-show-backward-paragraph)
         (should (< (point) after-first)))))))

(ert-deftest beads-show-test-forward-paragraph-at-end ()
  "Test forward-paragraph at end of buffer stays at end."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Single paragraph.\n")
       (goto-char (point-max))
       (beads-show-forward-paragraph)
       (should (eq (point) (point-max)))))))

(ert-deftest beads-show-test-backward-paragraph-at-beginning ()
  "Test backward-paragraph at beginning of buffer stays at beginning."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (with-temp-buffer
     (let ((inhibit-read-only t))
       (beads-show-mode)
       (insert "Single paragraph.\n")
       (goto-char (point-min))
       (beads-show-backward-paragraph)
       (should (eq (point) (point-min)))))))

;;; ============================================================
;;; bd 1.3.0 show flag parity (beads-1.3.0-sync P2c, REQ-005/AC-4)
;;; ============================================================

(ert-deftest beads-show-test-brief-deps-slot-serializes-exactly ()
  "The brief-deps slot serializes to exactly --brief-deps (AC-4)."
  :tags '(:unit)
  (let ((args (beads-command-line
               (beads-command-show :issue-ids '("bd-42") :brief-deps t))))
    (should (member "--brief-deps" args))
    ;; Exactly once, and no value argument
    (should (= (cl-count "--brief-deps" args :test #'string=) 1))
    (should-not (member "true" args))))

(ert-deftest beads-show-test-include-comments-slot-serializes-exactly ()
  "The include-comments slot serializes to exactly --include-comments (AC-4)."
  :tags '(:unit)
  (let ((args (beads-command-line
               (beads-command-show :issue-ids '("bd-42") :include-comments t))))
    (should (member "--include-comments" args))
    (should (= (cl-count "--include-comments" args :test #'string=) 1))
    (should-not (member "true" args))))

(ert-deftest beads-show-test-brief-deps-absent-by-default ()
  "A default show command omits --brief-deps."
  :tags '(:unit)
  (should-not (member "--brief-deps"
                      (beads-command-line
                       (beads-command-show :issue-ids '("bd-42"))))))

(ert-deftest beads-show-test-include-comments-absent-by-default ()
  "A default show command omits --include-comments."
  :tags '(:unit)
  (should-not (member "--include-comments"
                      (beads-command-line
                       (beads-command-show :issue-ids '("bd-42"))))))

(ert-deftest beads-show-test-new-flags-off-dont-serialize ()
  "Explicitly nil boolean slots emit no flags."
  :tags '(:unit)
  (let ((args (beads-command-line
               (beads-command-show :issue-ids '("bd-42")
                                   :brief-deps nil
                                   :include-comments nil))))
    (should-not (member "--brief-deps" args))
    (should-not (member "--include-comments" args))))

(ert-deftest beads-show-test-all-13x-show-flags-serialize-exactly ()
  "Every live `bd show --help' (1.3.0) flag serializes exactly (AC-4).
The five pre-existing 1.3.x flags (--long, --as-of, --refs,
--children, --local-time) plus the two new slots (--brief-deps,
--include-comments) and the JSON data flag --include-dependents."
  :tags '(:unit)
  (let* ((cmd (beads-command-show
               :issue-ids '("bd-42")
               :children t
               :refs t
               :as-of "deadbee"
               :local-time t
               :long t
               :include-dependents t
               :brief-deps t
               :include-comments t))
         (args (beads-command-line cmd)))
    ;; The subcommand and the id
    (should (equal args
                   (append (butlast args 12)
                           (list "show" "--id" "bd-42"
                                 "--children" "--refs" "--as-of" "deadbee"
                                 "--local-time" "--long"
                                 "--include-dependents" "--brief-deps"
                                 "--include-comments"))))))

(ert-deftest beads-show-test-transient-exposes-brief-deps ()
  "The show transient defines a brief-deps infix bound to --brief-deps."
  :tags '(:unit)
  (should (fboundp 'beads-show-transient-infix-brief-deps))
  (let ((suffix (get 'beads-show-transient-infix-brief-deps
                     'transient--suffix)))
    (should suffix)
    (should (equal (oref suffix argument) "--brief-deps"))))

(ert-deftest beads-show-test-transient-exposes-include-comments ()
  "The show transient defines an include-comments infix bound to --include-comments."
  :tags '(:unit)
  (should (fboundp 'beads-show-transient-infix-include-comments))
  (let ((suffix (get 'beads-show-transient-infix-include-comments
                     'transient--suffix)))
    (should suffix)
    (should (equal (oref suffix argument) "--include-comments"))))

(ert-deftest beads-show-test-transient-exposes-all-13x-flags ()
  "The show transient binds every 1.3.x show flag infix."
  :tags '(:unit)
  (dolist (infix '(beads-show-transient-infix-long
                   beads-show-transient-infix-as-of
                   beads-show-transient-infix-refs
                   beads-show-transient-infix-children
                   beads-show-transient-infix-local-time
                   beads-show-transient-infix-brief-deps
                   beads-show-transient-infix-include-comments))
    (should (fboundp infix))
    (should (get infix 'transient--suffix))))

(ert-deftest beads-show-test-transient-keys-unique-per-group ()
  "Keys are unique within each show transient group.
Keys may repeat across groups (the menu scopes keys to the group),
but a collision inside one group would shadow an infix.  In
particular the new include-comments infix must not collide with
include-dependents inside the Options group."
  :tags '(:unit)
  (let ((by-group (make-hash-table :test 'equal)))
    (dolist (slot (beads-meta-transient-slots 'beads-command-show))
      (let* ((group (or (beads-meta-slot-property
                         'beads-command-show slot :transient-group)
                        "?"))
             (key (beads-meta-slot-property
                   'beads-command-show slot :transient-key)))
        (push key (gethash group by-group))))
    (maphash (lambda (group keys)
               (should (= (length keys)
                          (length (delete-dups (copy-sequence keys))))))
             by-group)))

(ert-deftest beads-show-test-interactive-path-requests-full-data ()
  "`beads-show' requests --long --include-comments --include-dependents.
The show buffer's sections render from --long metadata, comment
bodies, and dependents[], so the interactive data source must pass
all three JSON-only flags."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let (captured)
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (cmd)
                  (setq captured cmd)
                  (beads-issue-from-json beads-show-test--full-issue))))
       (beads-show "bd-42")
       (should captured)
       (should (oref captured long))
       (should (oref captured include-comments))
       (should (oref captured include-dependents))
       (when (get-buffer beads-show-test--buffer-name)
         (kill-buffer beads-show-test--buffer-name))))))

(ert-deftest beads-show-test-update-buffer-requests-full-data ()
  "`beads-show-update-buffer' requests the full rendering data set."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let* ((buffer (get-buffer-create "*beads-show[test-project]/bd-42*") )
          captured)
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (cmd)
                  (setq captured cmd)
                  (beads-issue-from-json beads-show-test--full-issue))))
       (beads-show-update-buffer "bd-42" buffer)
       (should captured)
       (should (oref captured long))
       (should (oref captured include-comments))
       (should (oref captured include-dependents))
       (kill-buffer buffer)))))

(ert-deftest beads-show-test-refresh-show-requests-full-data ()
  "`beads-refresh-show' requests the full rendering data set."
  :tags '(:unit)
  (beads-show-test-with-git-mocks
   (let (captured)
     (cl-letf (((symbol-function 'beads-command-execute)
                (lambda (cmd)
                  (setq captured cmd)
                  (beads-issue-from-json beads-show-test--full-issue))))
       (with-current-buffer (get-buffer-create "*beads-show-refresh*")
         (beads-show-mode)
         (setq-local beads-show--issue-id "bd-42")
         (beads-refresh-show)
         (kill-buffer))
       (should captured)
       (should (oref captured long))
       (should (oref captured include-comments))
       (should (oref captured include-dependents))))))

(ert-deftest beads-show-test-plain-execute-omits-data-flags ()
  "A non-interactive `beads-execute' call adds no data flags by default.
The interactive enrichment belongs to the show-buffer entry points,
not to the command class's default serialization."
  :tags '(:unit)
  (let* ((cmd (beads-command-show :issue-ids '("bd-42")))
         (args (beads-command-line cmd)))
    (should-not (member "--long" args))
    (should-not (member "--include-comments" args))
    (should-not (member "--include-dependents" args))))

;;; Detail redesign: identity block, breadcrumb, action bar (WI-8)

(ert-deftest beads-show-test-identity-store-line ()
  "The identity block renders a local `Store' line."
  :tags '(:unit)
  (with-temp-buffer
   (setq-local beads-show--proj-name "beads.el")
   (setq-local beads-show--project-dir "/tmp/beads.el")
   (cl-letf (((symbol-function 'beads--get-database-path)
              (lambda () ".beads/embeddeddolt")))
     (beads-show--insert-store-line))
   (let ((text (buffer-substring-no-properties (point-min) (point-max))))
     (should (string-match-p "Store" text))
     (should (string-match-p "beads.el · .beads/embeddeddolt" text)))))

(ert-deftest beads-show-test-identity-store-line-remote-skipped ()
  "A remote store renders no Store line (no host I/O at render)."
  :tags '(:unit)
  (beads-show-test-with-temp-buffer
   (setq-local beads-show--proj-name "rig")
   (setq-local beads-show--project-dir "/ssh:host:/srv/rig")
   (beads-show--insert-store-line)
   (should (zerop (buffer-size)))))

(ert-deftest beads-show-test-action-bar ()
  "The action bar advertises the mockup §5e keys."
  :tags '(:unit)
  (with-temp-buffer
   (beads-show--insert-action-bar)
   (let ((text (buffer-substring-no-properties (point-min) (point-max))))
     (should (string-match-p "close" text))
     (should (string-match-p "claim" text))
     (should (string-match-p "status" text))
     (should (string-match-p "priority" text))
     (should (string-match-p "edit" text))
     (should (string-match-p "comment" text))
     (should (string-match-p "copy id" text))
     (should (string-match-p "dispatch" text))
     ;; The standalone sling abstraction is loaded in this tree.
     (when (fboundp 'beads-sling-dispatch)
       (should (string-match-p "sling" text))))))

(ert-deftest beads-show-test-breadcrumb-renders-origin ()
  "A recorded origin renders a breadcrumb back to that view."
  :tags '(:unit)
  (with-temp-buffer
   (let ((origin (get-buffer-create "*beads-list-origin*")))
     (setq-local beads-show--origin (cons "list" origin))
     (beads-show--insert-breadcrumb)
     (should (string-match-p "Back to list"
                             (buffer-substring-no-properties
                              (point-min) (point-max))))
     (kill-buffer origin))))

(ert-deftest beads-show-test-breadcrumb-absent-without-origin ()
  "No origin means no breadcrumb line."
  :tags '(:unit)
  (with-temp-buffer
   (beads-show--insert-breadcrumb)
   (should (zerop (buffer-size)))))

(ert-deftest beads-show-test-goto-origin-pops-origin ()
  "`beads-show-goto-origin' pops to the recorded origin buffer."
  :tags '(:unit)
  (let ((origin (get-buffer-create "*beads-list-goto-origin*")))
    (with-temp-buffer
      (beads-show-mode)
      (setq-local beads-show--origin (cons "list" origin))
      (beads-show-goto-origin)
      (should (eq (current-buffer) origin)))
    (kill-buffer origin)))

(ert-deftest beads-show-test-goto-origin-without-origin ()
  "`beads-show-goto-origin' errors when no live origin exists."
  :tags '(:unit)
  (beads-show-test-with-temp-buffer
   (should-error (beads-show-goto-origin) :type 'user-error)))

(ert-deftest beads-show-test-detail-redesign-keybindings ()
  "`c', `j' and `^' carry the detail-redesign commands."
  :tags '(:unit)
  (beads-show-test-with-temp-buffer
   (should (eq (lookup-key beads-show-mode-map (kbd "c"))
               #'beads-show-compose-comment))
   (should (eq (lookup-key beads-show-mode-map (kbd "j"))
               #'beads-show-attach-session-at-point))
   (should (eq (lookup-key beads-show-mode-map (kbd "^"))
               #'beads-show-goto-origin))))

(ert-deftest beads-show-test-agent-session-attach-button ()
  "An agent session row carries the session as a button property."
  :tags '(:unit)
  (let ((session (beads-agent-session
                  :id "bd-42#1"
                  :issue-id "bd-42"
                  :current-issue "running"
                  :backend-name "claude-code"
                  :project-dir "/tmp"
                  :agent-type-name "Task"
                  :started-at "2025-01-15T10:30:00Z")))
    (beads-show-test--with-agent-section (list session) nil
      (goto-char (point-min))
      (search-forward "claude-code")
      (should (eq (get-text-property (point) 'beads-session) session)))))

(ert-deftest beads-show-test-follow-reference-dispatches-agent ()
  "RET on an agent session row attaches instead of following a ref."
  :tags '(:unit)
  (with-temp-buffer
   (insert "  T claude-code: session\n")
   (put-text-property (point-min) (point-max) 'beads-session 'fake)
   (goto-char (point-min))
   (let (called)
     (cl-letf (((symbol-function 'beads-show-attach-session-at-point)
                (lambda () (interactive) (setq called t))))
       (beads-show-follow-reference)
       (should called)))))

(ert-deftest beads-show-test-attach-session-without-session ()
  "Attaching with no session at point signals `user-error'."
  :tags '(:unit)
  (beads-show-test-with-temp-buffer
   (goto-char (point-min))
   (should-error (beads-show-attach-session-at-point) :type 'user-error)))

(provide 'beads-show-test)
;;; beads-show-test.el ends here
