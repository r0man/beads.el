;;; beads-completion-test.el --- Tests for beads-completion.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: test

;;; Commentary:

;; ERT tests for beads-completion.el functionality including:
;; - Custom completion style `beads-issue-title'
;; - Title-aware matching
;; - Text property handling on candidates
;; - Annotation and grouping functions
;; - Cache management

;;; Code:

(require 'ert)
(require 'beads)  ; For backward-compatibility aliases
(require 'beads-completion)
(require 'beads-types)
(require 'beads-agent-backend)
(require 'beads-sling)

;; Declare marginalia-annotators as a dynamic variable so tests can let-bind it.
;; marginalia may not be loaded in the test environment, so we declare it here.
(defvar marginalia-annotators)

;;; Test Helpers

(defun beads-completion-test--make-issue (id title status &optional priority type)
  "Create a mock beads-issue object for testing.
ID is the issue ID, TITLE is the issue title, STATUS is the status string,
PRIORITY is the priority (default 2), TYPE is the issue type (default \"task\")."
  (beads-issue :id id
               :title title
               :status status
               :priority (or priority 2)
               :issue-type (or type "task")))

(defun beads-completion-test--make-mock-issues ()
  "Create a list of mock issues for testing."
  (list
   (beads-completion-test--make-issue "bd-abc1" "Fix authentication bug" "open" 1 "bug")
   (beads-completion-test--make-issue "bd-def2" "Add user dashboard" "in_progress" 2 "feature")
   (beads-completion-test--make-issue "bd-ghi3" "Refactor database queries" "blocked" 3 "task")
   (beads-completion-test--make-issue "bd-jkl4" "Update documentation" "closed" 4 "chore")))

;;; Completion Style Tests

(ert-deftest beads-completion-test-style-match-id ()
  "Test that completion style matches on issue ID."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches (beads-completion--issue-style-all "bd-abc" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "bd-abc1" (car matches))))))

(ert-deftest beads-completion-test-style-match-title ()
  "Test that completion style matches on issue title."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches (beads-completion--issue-style-all "authentication" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "bd-abc1" (car matches))))))

(ert-deftest beads-completion-test-style-match-title-partial ()
  "Test that completion style matches partial title."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches (beads-completion--issue-style-all "dashboard" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "bd-def2" (car matches))))))

(ert-deftest beads-completion-test-style-case-insensitive ()
  "Test that completion matching is case-insensitive."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches-lower (beads-completion--issue-style-all "authentication" table nil nil))
           (matches-upper (beads-completion--issue-style-all "AUTHENTICATION" table nil nil))
           (matches-mixed (beads-completion--issue-style-all "Authentication" table nil nil)))
      (should (= 1 (length matches-lower)))
      (should (= 1 (length matches-upper)))
      (should (= 1 (length matches-mixed)))
      (should (string= "bd-abc1" (car matches-lower)))
      (should (string= "bd-abc1" (car matches-upper)))
      (should (string= "bd-abc1" (car matches-mixed))))))

(ert-deftest beads-completion-test-style-match-multiple ()
  "Test that style returns multiple matches when appropriate."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches (beads-completion--issue-style-all "bd-" table nil nil)))
      (should (= 4 (length matches))))))

(ert-deftest beads-completion-test-style-no-match ()
  "Test that style returns empty list when no match."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (matches (beads-completion--issue-style-all "nonexistent" table nil nil)))
      (should (= 0 (length matches))))))

(ert-deftest beads-completion-test-style-try-single-match ()
  "Test try-completion returns the match and its length when only one."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (result (beads-completion--issue-style-try "authentication" table nil nil)))
      (should (equal (cons "bd-abc1" 7) result)))))

(ert-deftest beads-completion-test-style-try-multiple-matches ()
  "Test try-completion returns input and point when multiple matches."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (result (beads-completion--issue-style-try "bd-" table nil nil)))
      (should (equal (cons "bd-" 3) result)))))

(ert-deftest beads-completion-test-style-try-preserves-suffix-after-point ()
  "Test try-completion keeps buffer text that follows point."
  (should (equal (cons "claude!" 6)
                 (beads-completion--style-try-result
                  "cl!" 2 '("claude")))))

(ert-deftest beads-completion-test-issue-style-try-through-completion-machinery ()
  "Test the issue style is accepted by `completion-try-completion'.
A style TRY function must return nil, t, or a (STRING . POS) cons.
Returning a bare string makes TAB signal `wrong-type-argument listp'."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (completion-category-overrides
            (cons '(beads-issue (styles beads-issue-title basic))
                  completion-category-overrides))
           (md (completion-metadata "" table nil)))
      (should (equal (cons "" 0)
                     (completion-try-completion "" table nil 0 md))))))

(ert-deftest beads-completion-test-style-try-exact-match ()
  "Test try-completion returns t for exact unique match."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (result (beads-completion--issue-style-try "bd-abc1" table nil nil)))
      (should (eq t result)))))

(ert-deftest beads-completion-test-style-try-no-match ()
  "Test try-completion returns nil when no match."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (result (beads-completion--issue-style-try "nonexistent" table nil nil)))
      (should (null result)))))

;;; Text Property Tests

(ert-deftest beads-completion-test-candidates-have-properties ()
  "Test that completion candidates have expected text properties."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil)))
      (should (= 4 (length candidates)))
      (dolist (candidate candidates)
        (should (get-text-property 0 'beads-title candidate))
        (should (get-text-property 0 'beads-issue candidate))))))

(ert-deftest beads-completion-test-candidate-title-property ()
  "Test that beads-title property contains the correct title."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil))
           (auth-candidate (seq-find (lambda (c) (string= "bd-abc1" c)) candidates)))
      (should auth-candidate)
      (should (string= "Fix authentication bug"
                       (get-text-property 0 'beads-title auth-candidate))))))

;;; Annotation Function Tests

(ert-deftest beads-completion-test-annotation-format ()
  "Test that annotation returns expected format."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil))
           (open-candidate (seq-find (lambda (c) (string= "bd-abc1" c)) candidates))
           (annotation (beads-completion--issue-annotate open-candidate)))
      (should annotation)
      (should (string-match-p "\\[P1\\]" annotation))
      (should (string-match-p "\\[bug\\]" annotation))
      (should (string-match-p "OPEN" annotation))
      (should (string-match-p "Fix authentication bug" annotation)))))

(ert-deftest beads-completion-test-annotation-truncates-long-titles ()
  "Test that annotation truncates titles longer than 50 characters."
  (let* ((long-title "This is a very long title that exceeds fifty characters significantly")
         (issues (list (beads-completion-test--make-issue "bd-long" long-title "open")))
         (beads-completion--cache (list (beads--get-database-path) (float-time) issues)))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil))
           (annotation (beads-completion--issue-annotate (car candidates))))
      (should annotation)
      (should (string-match-p "\\.\\.\\." annotation))
      (should (< (length annotation) (+ 50 30)))))) ; 50 for title + overhead

(ert-deftest beads-completion-test-annotation-handles-nil-gracefully ()
  "Test that annotation handles invalid input gracefully.
Annotation functions may return nil or empty string for missing data."
  ;; For strings without text properties, returns nil (no annotation)
  (should (null (beads-completion--issue-annotate "nonexistent-id")))
  ;; For nil input, returns empty string due to error handling
  (should (string= "" (beads-completion--issue-annotate nil))))

;;; Group Function Tests

(ert-deftest beads-completion-test-group-by-status ()
  "Test that grouping function groups by status correctly."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil)))
      ;; Find candidates by status
      (let ((open-candidate (seq-find (lambda (c) (string= "bd-abc1" c)) candidates))
            (in-progress-candidate (seq-find (lambda (c) (string= "bd-def2" c)) candidates))
            (blocked-candidate (seq-find (lambda (c) (string= "bd-ghi3" c)) candidates))
            (closed-candidate (seq-find (lambda (c) (string= "bd-jkl4" c)) candidates)))
        (should (string= "Open" (beads-completion--issue-group open-candidate nil)))
        (should (string= "In Progress" (beads-completion--issue-group in-progress-candidate nil)))
        (should (string= "Blocked" (beads-completion--issue-group blocked-candidate nil)))
        (should (string= "Closed" (beads-completion--issue-group closed-candidate nil)))))))

(ert-deftest beads-completion-test-group-transform ()
  "Test that group function returns candidate when transform is non-nil."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (candidates (all-completions "" table nil))
           (candidate (car candidates)))
      (should (string= candidate (beads-completion--issue-group candidate t))))))

;;; Issue Sorting Tests

(ert-deftest beads-completion-test-status-priority ()
  "Test that status priority is correct."
  (should (= 0 (beads-completion--status-priority "in_progress")))
  (should (= 1 (beads-completion--status-priority "open")))
  (should (= 2 (beads-completion--status-priority "blocked")))
  (should (= 3 (beads-completion--status-priority "closed")))
  (should (= 4 (beads-completion--status-priority "unknown"))))

(ert-deftest beads-completion-test-sort-issues-by-status ()
  "Test that issues are sorted by status priority."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Open issue" "open" 2)
                  (beads-completion-test--make-issue "bd-2" "In progress" "in_progress" 2)
                  (beads-completion-test--make-issue "bd-3" "Blocked" "blocked" 2)
                  (beads-completion-test--make-issue "bd-4" "Closed" "closed" 2)))
         (sorted (beads-completion--sort-issues issues)))
    ;; in_progress should be first
    (should (string= "bd-2" (oref (nth 0 sorted) id)))
    ;; open should be second
    (should (string= "bd-1" (oref (nth 1 sorted) id)))
    ;; blocked should be third
    (should (string= "bd-3" (oref (nth 2 sorted) id)))
    ;; closed should be last
    (should (string= "bd-4" (oref (nth 3 sorted) id)))))

(ert-deftest beads-completion-test-sort-issues-by-priority-within-status ()
  "Test that issues with same status are sorted by priority."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Low priority" "open" 3)
                  (beads-completion-test--make-issue "bd-2" "High priority" "open" 1)
                  (beads-completion-test--make-issue "bd-3" "Medium priority" "open" 2)))
         (sorted (beads-completion--sort-issues issues)))
    ;; High priority (P1) should be first
    (should (string= "bd-2" (oref (nth 0 sorted) id)))
    ;; Medium priority (P2) should be second
    (should (string= "bd-3" (oref (nth 1 sorted) id)))
    ;; Low priority (P3) should be third
    (should (string= "bd-1" (oref (nth 2 sorted) id)))))

(ert-deftest beads-completion-test-sort-issues-combined ()
  "Test sorting with both status and priority."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Open P0" "open" 0)
                  (beads-completion-test--make-issue "bd-2" "In progress P2" "in_progress" 2)
                  (beads-completion-test--make-issue "bd-3" "In progress P1" "in_progress" 1)
                  (beads-completion-test--make-issue "bd-4" "Open P1" "open" 1)))
         (sorted (beads-completion--sort-issues issues)))
    ;; in_progress P1 should be first (higher status priority + higher priority)
    (should (string= "bd-3" (oref (nth 0 sorted) id)))
    ;; in_progress P2 should be second
    (should (string= "bd-2" (oref (nth 1 sorted) id)))
    ;; open P0 should be third (lower status priority but highest priority)
    (should (string= "bd-1" (oref (nth 2 sorted) id)))
    ;; open P1 should be last
    (should (string= "bd-4" (oref (nth 3 sorted) id)))))

(ert-deftest beads-completion-test-sort-does-not-mutate-original ()
  "Test that sort returns a new list without mutating original."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Open" "open" 2)
                  (beads-completion-test--make-issue "bd-2" "In progress" "in_progress" 2)))
         (original-first-id (oref (car issues) id))
         (sorted (beads-completion--sort-issues issues)))
    ;; Original list should be unchanged
    (should (string= original-first-id (oref (car issues) id)))
    ;; Sorted list should have different order
    (should (string= "bd-2" (oref (car sorted) id)))))

(ert-deftest beads-completion-test-table-candidates-sorted ()
  "Test that completion table returns candidates sorted by status."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Open issue" "open" 2)
                  (beads-completion-test--make-issue "bd-2" "In progress" "in_progress" 2)
                  (beads-completion-test--make-issue "bd-3" "Blocked" "blocked" 2)))
         (beads-completion--cache (list (beads--get-database-path) (float-time) issues))
         (table (beads-completion-issue-table))
         (candidates (all-completions "" table nil)))
    ;; in_progress should be first
    (should (string= "bd-2" (nth 0 candidates)))
    ;; open should be second
    (should (string= "bd-1" (nth 1 candidates)))
    ;; blocked should be third
    (should (string= "bd-3" (nth 2 candidates)))))

;;; Cache Tests

(ert-deftest beads-completion-test-cache-invalidation ()
  "Test that cache can be invalidated."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (should beads-completion--cache)
    (beads-completion-invalidate-cache)
    (should (null beads-completion--cache))))

(ert-deftest beads-completion-test-cache-preserved-on-error ()
  "Test that stale cache is preserved when refresh fails."
  (let* ((mock-issues (beads-completion-test--make-mock-issues))
         ;; Use an old timestamp so refresh is attempted
         (beads-completion--cache (list "/test" 0 mock-issues))
         (message-shown nil))
    (cl-letf (((symbol-function 'beads-list-execute)
               (lambda (&rest _)
                 (error "Connection failed")))
              ((symbol-function 'beads--get-database-path)
               (lambda () "/test"))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-shown (apply #'format fmt args)))))
      ;; Get issues - should fail to refresh but return stale data
      (let ((result (beads-completion--get-cached-issues)))
        ;; Should return the stale cached issues
        (should (= (length result) (length mock-issues)))
        (should (equal (oref (car result) id) "bd-abc1"))
        ;; Should show warning
        (should message-shown)
        (should (string-match "using cached data" message-shown))))))

(ert-deftest beads-completion-test-nil-returned-when-no-cache-and-error ()
  "Test that nil is returned when refresh fails with no cache."
  (let ((beads-completion--cache nil))
    (cl-letf (((symbol-function 'beads-list-execute)
               (lambda (&rest _)
                 (error "Connection failed")))
              ((symbol-function 'beads--get-database-path)
               (lambda () "/test"))
              ;; Suppress any messages
              ((symbol-function 'message) #'ignore))
      ;; Get issues - should fail to refresh with no stale data
      (let ((result (beads-completion--get-cached-issues)))
        ;; Should return nil since no cache available
        (should (null result))))))

;;; Truncate Utility Tests

(ert-deftest beads-completion-test-truncate-string-short ()
  "Test truncation of strings shorter than max."
  (should (string= "short" (beads-completion--truncate-string "short" 10))))

(ert-deftest beads-completion-test-truncate-string-long ()
  "Test truncation of strings longer than max."
  (let ((result (beads-completion--truncate-string "this is a long string" 10)))
    (should (= 10 (length result)))
    (should (string-suffix-p "..." result))))

(ert-deftest beads-completion-test-truncate-string-nil ()
  "Test truncation handles nil gracefully."
  (should (string= "" (beads-completion--truncate-string nil 10))))

;;; Style Registration Tests

(ert-deftest beads-completion-test-style-registered ()
  "Test that beads-issue-title completion style is registered."
  (should (assq 'beads-issue-title completion-styles-alist)))

;;; Read Issue Function Tests

(ert-deftest beads-completion-test-read-issue-uses-title-style ()
  "Test that beads-completion-read-issue enables title-aware completion."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _args)
                 ;; Verify category override is set
                 (should (assq 'beads-issue completion-category-overrides))
                 ;; completion-category-overrides format: ((cat (styles ...)))
                 (let ((override (cdr (assq 'beads-issue completion-category-overrides))))
                   (should (member '(styles beads-issue-title basic) override)))
                 "bd-abc1")))
      (should (string= "bd-abc1" (beads-completion-read-issue "Test: "))))))

;;; Metadata Tests

(ert-deftest beads-completion-test-table-metadata ()
  "Test that completion table provides correct metadata."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-issue-table))
           (metadata (funcall table "" nil 'metadata)))
      (should (eq 'metadata (car metadata)))
      (should (eq 'beads-issue (cdr (assq 'category metadata))))
      (should (eq 'beads-completion--issue-annotate
                  (cdr (assq 'annotation-function metadata))))
      (should (eq 'beads-completion--issue-group
                  (cdr (assq 'group-function metadata)))))))

;;; Backward Compatibility Tests

(ert-deftest beads-completion-test-alias-issue-completion-table ()
  "Test that beads--issue-completion-table alias works."
  (should (fboundp 'beads--issue-completion-table))
  ;; Alias should return a working completion table
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let ((table (beads--issue-completion-table)))
      (should (functionp table))
      ;; Should work the same as the original
      (let ((candidates (all-completions "" table nil)))
        (should (= 4 (length candidates)))))))

(ert-deftest beads-completion-test-alias-invalidate-cache ()
  "Test that beads--invalidate-completion-cache alias works."
  (should (fboundp 'beads--invalidate-completion-cache))
  ;; Alias should invalidate the cache
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (should beads-completion--cache)
    (beads--invalidate-completion-cache)
    (should (null beads-completion--cache))))

;;; Completion-at-Point (CAPF) Tests

(ert-deftest beads-completion-test-capf-returns-nil-in-empty-buffer ()
  "Test CAPF returns nil when buffer is empty."
  (with-temp-buffer
    (should (null (beads-completion-at-point)))))

(ert-deftest beads-completion-test-capf-returns-nil-at-whitespace ()
  "Test CAPF returns nil when at whitespace."
  (with-temp-buffer
    (insert "   ")
    (should (null (beads-completion-at-point)))))

(ert-deftest beads-completion-test-capf-returns-nil-at-number ()
  "Test CAPF returns nil when at a plain number (not starting with letter)."
  (with-temp-buffer
    (insert "12345")
    (should (null (beads-completion-at-point)))))

(ert-deftest beads-completion-test-capf-returns-nil-single-char ()
  "Test CAPF returns nil when text is only one character."
  (with-temp-buffer
    (insert "b")
    (should (null (beads-completion-at-point)))))

(ert-deftest beads-completion-test-capf-triggers-with-two-chars ()
  "Test CAPF triggers with 2+ characters."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "bd")
      (should (beads-completion-at-point)))))

(ert-deftest beads-completion-test-capf-at-partial-id ()
  "Test CAPF returns correct bounds and table at partial issue ID."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "bd-ab")
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (= 1 (nth 0 result)))  ; START
        (should (= 6 (nth 1 result)))  ; END (point-max)
        (should (functionp (nth 2 result)))  ; TABLE
        (should (eq 'no (plist-get (nthcdr 3 result) :exclusive)))))))

(ert-deftest beads-completion-test-capf-at-project-prefix ()
  "Test CAPF works with various project prefixes."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    ;; Test with beads.el- prefix
    (with-temp-buffer
      (insert "beads.el-")
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (= 1 (nth 0 result)))
        (should (= 10 (nth 1 result)))))
    ;; Test with worker- prefix
    (with-temp-buffer
      (insert "worker-")
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (= 1 (nth 0 result)))
        (should (= 8 (nth 1 result)))))))

(ert-deftest beads-completion-test-capf-mid-word ()
  "Test CAPF detects ID when cursor is in the middle of text."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "bd-abc1")
      (goto-char 4)  ; Position after "bd-"
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (= 1 (nth 0 result)))
        (should (= 8 (nth 1 result)))))))

(ert-deftest beads-completion-test-capf-with-surrounding-text ()
  "Test CAPF works when issue ID is surrounded by other text."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "See issue bd-abc for details")
      (goto-char 16)  ; Position at "bd-abc"
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (= 11 (nth 0 result)))
        (should (= 17 (nth 1 result)))))))

(ert-deftest beads-completion-test-capf-exclusive-no ()
  "Test CAPF sets :exclusive to no."
  (let ((beads-completion--cache (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "bd-")
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (eq 'no (plist-get (nthcdr 3 result) :exclusive)))))))

;;; Store-agnostic table tests

(ert-deftest beads-completion-test-issue-table-from-metadata ()
  "Table from a caller-supplied list keeps the issue table contract."
  (let* ((issues (beads-completion-test--make-mock-issues))
         (table (beads-completion-issue-table-from issues))
         (meta (funcall table "" nil 'metadata)))
    (should (eq (cdr (assq 'category meta)) 'beads-issue))
    (should (eq (cdr (assq 'annotation-function meta))
                #'beads-completion--issue-annotate))
    (should (eq (cdr (assq 'group-function meta))
                #'beads-completion--issue-group))
    (let* ((candidates (all-completions "" table nil))
           (first (car candidates)))
      (should (= 4 (length candidates)))
      ;; Candidates are IDs carrying the title and issue object.
      (should (string= "Fix authentication bug"
                       (get-text-property 0 'beads-title
                                          (seq-find (lambda (c)
                                                      (string= c "bd-abc1"))
                                                    candidates))))
      (should (beads-issue-p (get-text-property 0 'beads-issue first)))
      ;; Annotation and group work on the supplied list's candidates.
      (should (string-match-p "\\[P1\\] \\[bug\\] OPEN - Fix authentication bug"
                              (beads-completion--issue-annotate
                               (seq-find (lambda (c)
                                           (string= c "bd-abc1"))
                                         candidates))))
      (should (string= "Open"
                       (beads-completion--issue-group
                        (seq-find (lambda (c) (string= c "bd-abc1"))
                                  candidates)
                        nil))))))

(ert-deftest beads-completion-test-issue-table-from-sorts-status-then-priority ()
  "Table from sorts supplied issues by status, then priority."
  (let ((table (beads-completion-issue-table-from
                (beads-completion-test--make-mock-issues))))
    (should (equal '("bd-def2" "bd-abc1" "bd-ghi3" "bd-jkl4")
                   (mapcar #'substring-no-properties
                           (all-completions "" table nil))))))

(ert-deftest beads-completion-test-issue-table-from-matches-id-and-title ()
  "Table from keeps ID and title matching through the issue style."
  (let ((table (beads-completion-issue-table-from
                (beads-completion-test--make-mock-issues))))
    (should (equal '("bd-abc1")
                   (mapcar #'substring-no-properties
                           (beads-completion--issue-style-all
                            "bd-abc" table nil nil))))
    (should (equal '("bd-def2")
                   (mapcar #'substring-no-properties
                           (beads-completion--issue-style-all
                            "dashboard" table nil nil))))))

(ert-deftest beads-completion-test-issue-table-from-empty-list ()
  "Table from an empty list completes nothing but stays a valid table."
  (let ((table (beads-completion-issue-table-from nil)))
    (should (functionp table))
    (should (null (all-completions "" table nil)))
    (should (eq (cdr (assq 'category (funcall table "" nil 'metadata)))
                'beads-issue))))

(ert-deftest beads-completion-test-issue-table-from-foreign-store ()
  "Table from a list not backed by the local store lists those issues."
  (let ((beads-completion--cache
         (list (beads--get-database-path) (float-time)
               (beads-completion-test--make-mock-issues))))
    (let ((table (beads-completion-issue-table-from
                  (list (beads-completion-test--make-issue
                         "other-xyz1" "Foreign store issue" "open" 0)))))
      (should (equal '("other-xyz1")
                     (all-completions "" table nil))))))

(ert-deftest beads-completion-test-issue-table-delegates-to-table-from ()
  "The single-store table is the cache fed to `...-table-from'."
  (let* ((issues (beads-completion-test--make-mock-issues))
         (beads-completion--cache
          (list (beads--get-database-path) (float-time) issues)))
    (should (equal (mapcar #'substring-no-properties
                           (all-completions
                            "" (beads-completion-issue-table) nil))
                   (mapcar #'substring-no-properties
                           (all-completions
                            "" (beads-completion-issue-table-from issues)
                            nil))))))

(ert-deftest beads-completion-test-capf-default-table-function ()
  "The CAPF default table function is the local-store table."
  (should (eq beads-completion-table-function #'beads-completion-issue-table))
  (let ((beads-completion--cache
         (list (beads--get-database-path) (float-time)
               (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (insert "bd-ab")
      (let* ((result (beads-completion-at-point))
             (candidates (all-completions "" (nth 2 result) nil)))
        (should (= 4 (length candidates)))))))

(ert-deftest beads-completion-test-capf-honors-table-function ()
  "The CAPF uses `beads-completion-table-function' buffer-locally."
  (let ((beads-completion--cache
         (list (beads--get-database-path) (float-time)
               (beads-completion-test--make-mock-issues))))
    (with-temp-buffer
      (setq-local beads-completion-table-function
                  (lambda ()
                    (beads-completion-issue-table-from
                     (list (beads-completion-test--make-issue
                            "other-capf1" "CAPF foreign issue" "open" 0)))))
      (insert "other-ca")
      (let ((result (beads-completion-at-point)))
        (should result)
        (should (equal '("other-capf1")
                       (all-completions "" (nth 2 result) nil)))))))

;;; Minor Mode Tests

(ert-deftest beads-completion-test-mode-adds-to-capf ()
  "Test that enabling beads-completion-mode adds to completion-at-point-functions."
  (unwind-protect
      (progn
        (beads-completion-mode 1)
        ;; Should be in buffer-local value
        (should (memq 'beads-completion-at-point
                      (buffer-local-value 'completion-at-point-functions
                                          (current-buffer)))))
    (beads-completion-mode -1)))

(ert-deftest beads-completion-test-mode-removes-from-capf ()
  "Test that disabling beads-completion-mode removes from completion-at-point-functions."
  (beads-completion-mode 1)
  (beads-completion-mode -1)
  (should-not (memq 'beads-completion-at-point
                    (buffer-local-value 'completion-at-point-functions
                                        (current-buffer)))))

;;; Backend Completion Tests

;; Mock backend class for testing
(defclass beads-completion-test--mock-backend (beads-agent-backend)
  ((available :initarg :available :initform t))
  :documentation "Mock backend for completion tests.")

(cl-defmethod beads-agent-backend-available-p
  ((backend beads-completion-test--mock-backend))
  "Return availability status for mock BACKEND."
  (oref backend available))

(defun beads-completion-test--make-mock-backends ()
  "Create a list of mock backends for testing."
  (list
   (beads-completion-test--mock-backend
    :name "claudemacs" :priority 10 :available t
    :description "AI pair programming via eat terminal")
   (beads-completion-test--mock-backend
    :name "agent-shell" :priority 20 :available t
    :description "AI agent via shell integration")
   (beads-completion-test--mock-backend
    :name "dummy-backend" :priority 99 :available nil
    :description "Unavailable test backend")))

(ert-deftest beads-completion-test-backend-table-metadata ()
  "Test that backend completion table provides correct metadata."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (metadata (funcall table "" nil 'metadata)))
      (should (eq 'metadata (car metadata)))
      (should (eq 'beads-agent-backend (cdr (assq 'category metadata))))
      (should (eq 'beads-completion--backend-annotate
                  (cdr (assq 'annotation-function metadata))))
      (should (eq 'beads-completion--backend-group
                  (cdr (assq 'group-function metadata)))))))

(ert-deftest beads-completion-test-backend-table-candidates ()
  "Test that backend completion table returns all backends."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil)))
      (should (= 3 (length candidates)))
      (should (member "claudemacs" candidates))
      (should (member "agent-shell" candidates))
      (should (member "dummy-backend" candidates)))))

(ert-deftest beads-completion-test-backend-candidates-have-properties ()
  "Test that backend candidates have expected text properties."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil)))
      (dolist (candidate candidates)
        (should (get-text-property 0 'beads-backend candidate))
        ;; Check that beads-available property exists (it may be t or nil)
        (should (plist-member (text-properties-at 0 candidate) 'beads-available))))))

(ert-deftest beads-completion-test-backend-available-property ()
  "Test that beads-available property reflects actual availability."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (claudemacs (seq-find (lambda (c) (string= "claudemacs" c)) candidates))
           (dummy (seq-find (lambda (c) (string= "dummy-backend" c)) candidates)))
      (should (eq t (get-text-property 0 'beads-available claudemacs)))
      (should (eq nil (get-text-property 0 'beads-available dummy))))))

(ert-deftest beads-completion-test-backend-annotate-available ()
  "Test annotation for available backend includes description."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (claudemacs (seq-find (lambda (c) (string= "claudemacs" c)) candidates))
           (annotation (beads-completion--backend-annotate claudemacs)))
      (should annotation)
      (should (string-match-p "\\[P10\\]" annotation))
      (should (string-match-p "Available" annotation))
      (should (string-match-p "AI pair programming via eat terminal" annotation)))))

(ert-deftest beads-completion-test-backend-annotate-unavailable ()
  "Test annotation for unavailable backend includes description."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (dummy (seq-find (lambda (c) (string= "dummy-backend" c)) candidates))
           (annotation (beads-completion--backend-annotate dummy)))
      (should annotation)
      (should (string-match-p "\\[P99\\]" annotation))
      (should (string-match-p "Unavailable" annotation))
      (should (string-match-p "Unavailable test backend" annotation)))))

(ert-deftest beads-completion-test-backend-annotate-handles-nil ()
  "Test that backend annotation handles invalid input gracefully."
  (should (string= "" (beads-completion--backend-annotate nil)))
  (should (null (beads-completion--backend-annotate "nonexistent"))))

(ert-deftest beads-completion-test-backend-annotate-empty-description ()
  "Test annotation for backend with empty description."
  (let ((backends (list (beads-completion-test--mock-backend
                         :name "no-desc" :priority 50 :available t
                         :description ""))))
    (cl-letf (((symbol-function 'beads-agent--get-all-backends)
               (lambda () backends)))
      (let* ((table (beads-completion-backend-table))
             (candidates (all-completions "" table nil))
             (no-desc (car candidates))
             (annotation (beads-completion--backend-annotate no-desc)))
        (should annotation)
        (should (string-match-p "\\[P50\\]" annotation))
        (should (string-match-p "Available" annotation))
        ;; Should NOT contain " - " since description is empty
        (should-not (string-match-p " - " annotation))))))

(ert-deftest beads-completion-test-backend-group-available ()
  "Test grouping for available backends."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (claudemacs (seq-find (lambda (c) (string= "claudemacs" c)) candidates)))
      (should (string= "Available"
                       (beads-completion--backend-group claudemacs nil))))))

(ert-deftest beads-completion-test-backend-group-unavailable ()
  "Test grouping for unavailable backends."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (dummy (seq-find (lambda (c) (string= "dummy-backend" c)) candidates)))
      (should (string= "Unavailable"
                       (beads-completion--backend-group dummy nil))))))

(ert-deftest beads-completion-test-backend-group-transform ()
  "Test that group function returns candidate when transform is non-nil."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil))
           (candidate (car candidates)))
      (should (string= candidate
                       (beads-completion--backend-group candidate t))))))

;;; Show Unavailable Backends Customization Tests

(ert-deftest beads-completion-test-backend-table-shows-all-when-setting-t ()
  "Test that all backends are shown when show-unavailable is t."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends)
            ((symbol-function 'beads-agent--get-available-backends)
             (lambda ()
               (seq-filter #'beads-agent-backend-available-p
                           (beads-completion-test--make-mock-backends)))))
    (let ((beads-completion-show-unavailable-backends t))
      (let* ((table (beads-completion-backend-table))
             (candidates (all-completions "" table nil)))
        (should (= 3 (length candidates)))
        (should (member "claudemacs" candidates))
        (should (member "agent-shell" candidates))
        (should (member "dummy-backend" candidates))))))

(ert-deftest beads-completion-test-backend-table-hides-unavailable-when-setting-nil ()
  "Test that only available backends are shown when show-unavailable is nil."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends)
            ((symbol-function 'beads-agent--get-available-backends)
             (lambda ()
               (seq-filter #'beads-agent-backend-available-p
                           (beads-completion-test--make-mock-backends)))))
    (let ((beads-completion-show-unavailable-backends nil))
      (let* ((table (beads-completion-backend-table))
             (candidates (all-completions "" table nil)))
        (should (= 2 (length candidates)))
        (should (member "claudemacs" candidates))
        (should (member "agent-shell" candidates))
        (should-not (member "dummy-backend" candidates))))))

(ert-deftest beads-completion-test-backend-table-default-shows-all ()
  "Test that default value of show-unavailable-backends is t."
  ;; This test verifies the default behavior matches the documented default
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends)
            ((symbol-function 'beads-agent--get-available-backends)
             (lambda ()
               (seq-filter #'beads-agent-backend-available-p
                           (beads-completion-test--make-mock-backends)))))
    ;; Use default value (should be t)
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil)))
      ;; With default t, all 3 backends should be visible
      (should (= 3 (length candidates))))))

(ert-deftest beads-completion-test-backend-available-property-when-hiding ()
  "Test that available property is correct even when hiding unavailable."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends)
            ((symbol-function 'beads-agent--get-available-backends)
             (lambda ()
               (seq-filter #'beads-agent-backend-available-p
                           (beads-completion-test--make-mock-backends)))))
    (let ((beads-completion-show-unavailable-backends nil))
      (let* ((table (beads-completion-backend-table))
             (candidates (all-completions "" table nil)))
        ;; All candidates should have beads-available = t since we only show available
        (dolist (candidate candidates)
          (should (eq t (get-text-property 0 'beads-available candidate))))))))

;;; Backend Description-Aware Completion Tests

(ert-deftest beads-completion-test-backend-style-match-name ()
  "Test that backend completion style matches on name."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (matches (beads-completion--backend-style-all "claudemacs" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "claudemacs" (car matches))))))

(ert-deftest beads-completion-test-backend-style-match-description ()
  "Test that backend completion style matches on description."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (matches (beads-completion--backend-style-all "terminal" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "claudemacs" (car matches))))))

(ert-deftest beads-completion-test-backend-style-match-description-partial ()
  "Test that backend completion style matches partial description."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (matches (beads-completion--backend-style-all "shell integration" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "agent-shell" (car matches))))))

(ert-deftest beads-completion-test-backend-style-case-insensitive ()
  "Test that backend matching is case-insensitive."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (matches-lower (beads-completion--backend-style-all "terminal" table nil nil))
           (matches-upper (beads-completion--backend-style-all "TERMINAL" table nil nil))
           (matches-mixed (beads-completion--backend-style-all "Terminal" table nil nil)))
      (should (= 1 (length matches-lower)))
      (should (= 1 (length matches-upper)))
      (should (= 1 (length matches-mixed)))
      (should (string= "claudemacs" (car matches-lower)))
      (should (string= "claudemacs" (car matches-upper)))
      (should (string= "claudemacs" (car matches-mixed))))))

(ert-deftest beads-completion-test-backend-style-no-match ()
  "Test that backend style returns empty list when no match."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (matches (beads-completion--backend-style-all "nonexistent" table nil nil)))
      (should (= 0 (length matches))))))

(ert-deftest beads-completion-test-backend-style-try-single-match ()
  "Test try-completion returns the match and its length when only one."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (result (beads-completion--backend-style-try "terminal" table nil nil)))
      (should (equal (cons "claudemacs" 10) result)))))

(ert-deftest beads-completion-test-backend-style-try-multiple-matches ()
  "Test try-completion returns input and point when multiple matches."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           ;; "AI" appears in both claudemacs' and agent-shell's descriptions.
           (result (beads-completion--backend-style-try "AI" table nil nil)))
      (should (equal (cons "AI" 2) result)))))

(ert-deftest beads-completion-test-backend-style-try-through-completion-machinery ()
  "Test the backend style is accepted by `completion-try-completion'.
TAB at the backend prompt calls this; a bare string result makes it
signal `wrong-type-argument listp' and shows no completions."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (completion-category-overrides
            (cons '(beads-agent-backend (styles beads-backend-description basic))
                  completion-category-overrides))
           (md (completion-metadata "" table nil)))
      (should (equal (cons "" 0)
                     (completion-try-completion "" table nil 0 md)))
      (should (equal (cons "claudemacs" 10)
                     (completion-try-completion "cl" table nil 2 md))))))

(ert-deftest beads-completion-test-backend-style-try-exact-match ()
  "Test try-completion returns t for exact unique match."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (result (beads-completion--backend-style-try "claudemacs" table nil nil)))
      (should (eq t result)))))

(ert-deftest beads-completion-test-backend-style-try-no-match ()
  "Test try-completion returns nil when no match."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (result (beads-completion--backend-style-try "nonexistent" table nil nil)))
      (should (null result)))))

(ert-deftest beads-completion-test-backend-style-registered ()
  "Test that beads-backend-description completion style is registered."
  (should (assq 'beads-backend-description completion-styles-alist)))

(ert-deftest beads-completion-test-read-backend-uses-description-style ()
  "Test that beads-completion-read-backend enables description-aware completion."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends)
            ((symbol-function 'completing-read)
             (lambda (prompt table &rest _args)
               ;; Verify category override is set
               (should (assq 'beads-agent-backend completion-category-overrides))
               ;; completion-category-overrides format: ((cat (styles ...)))
               (let ((override (cdr (assq 'beads-agent-backend completion-category-overrides))))
                 (should (member '(styles beads-backend-description basic) override)))
               "claudemacs")))
    (should (string= "claudemacs" (beads-completion-read-backend "Test: ")))))

(ert-deftest beads-completion-test-backend-candidates-have-description-property ()
  "Test that backend candidates have description text property."
  (cl-letf (((symbol-function 'beads-agent--get-all-backends)
             #'beads-completion-test--make-mock-backends))
    (let* ((table (beads-completion-backend-table))
           (candidates (all-completions "" table nil)))
      (dolist (candidate candidates)
        (should (plist-member (text-properties-at 0 candidate) 'beads-description))))))

;;; Worktree Completion Tests

(defun beads-completion-test--make-mock-worktree (name path branch is-main beads-state)
  "Create a mock beads-worktree object for testing.
NAME is the worktree name, PATH is the worktree path, BRANCH is the branch,
IS-MAIN is whether it's the main worktree, BEADS-STATE is the beads state."
  (require 'beads-command-worktree)
  (beads-worktree
   :name name
   :path path
   :branch branch
   :is-main is-main
   :beads-state beads-state))

(defun beads-completion-test--make-mock-worktrees ()
  "Create a list of mock worktrees for testing."
  (list
   (beads-completion-test--make-mock-worktree
    "beads.el" "/home/user/beads.el" "main" t "shared")
   (beads-completion-test--make-mock-worktree
    "feature-auth" "/home/user/worktrees/feature-auth" "feature/auth" nil "redirect")
   (beads-completion-test--make-mock-worktree
    "bugfix-login" "/home/user/worktrees/bugfix-login" "fix/login" nil "redirect")
   (beads-completion-test--make-mock-worktree
    "experiment" "/home/user/worktrees/experiment" "experiment" nil "none")))

;;; Worktree Completion Table Tests

(ert-deftest beads-completion-test-worktree-table-metadata ()
  "Test that worktree completion table provides correct metadata."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (metadata (funcall table "" nil 'metadata)))
      (should (eq 'metadata (car metadata)))
      (should (eq 'beads-worktree (cdr (assq 'category metadata))))
      (should (eq 'beads-completion--worktree-annotate
                  (cdr (assq 'annotation-function metadata))))
      (should (eq 'beads-completion--worktree-group
                  (cdr (assq 'group-function metadata)))))))

(ert-deftest beads-completion-test-worktree-table-candidates ()
  "Test that worktree completion table returns all worktrees."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil)))
      (should (= 4 (length candidates)))
      (should (member "beads.el" candidates))
      (should (member "feature-auth" candidates))
      (should (member "bugfix-login" candidates))
      (should (member "experiment" candidates)))))

(ert-deftest beads-completion-test-worktree-candidates-have-properties ()
  "Test that worktree candidates have expected text properties."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil)))
      (dolist (candidate candidates)
        (should (get-text-property 0 'beads-worktree candidate))
        (should (plist-member (text-properties-at 0 candidate) 'beads-branch))
        (should (plist-member (text-properties-at 0 candidate) 'beads-state))
        (should (plist-member (text-properties-at 0 candidate) 'beads-is-main))))))

(ert-deftest beads-completion-test-worktree-branch-property ()
  "Test that beads-branch property contains the correct branch."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (main-candidate (seq-find (lambda (c) (string= "beads.el" c)) candidates))
           (feature-candidate (seq-find (lambda (c) (string= "feature-auth" c)) candidates)))
      (should main-candidate)
      (should (string= "main" (get-text-property 0 'beads-branch main-candidate)))
      (should feature-candidate)
      (should (string= "feature/auth" (get-text-property 0 'beads-branch feature-candidate))))))

(ert-deftest beads-completion-test-worktree-state-property ()
  "Test that beads-state property contains the correct state."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (main-candidate (seq-find (lambda (c) (string= "beads.el" c)) candidates))
           (redirect-candidate (seq-find (lambda (c) (string= "feature-auth" c)) candidates))
           (none-candidate (seq-find (lambda (c) (string= "experiment" c)) candidates)))
      (should (string= "shared" (get-text-property 0 'beads-state main-candidate)))
      (should (string= "redirect" (get-text-property 0 'beads-state redirect-candidate)))
      (should (string= "none" (get-text-property 0 'beads-state none-candidate))))))

;;; Worktree Annotation Function Tests

(ert-deftest beads-completion-test-worktree-annotate-format ()
  "Test that worktree annotation returns expected format."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (main-candidate (seq-find (lambda (c) (string= "beads.el" c)) candidates))
           (annotation (beads-completion--worktree-annotate main-candidate)))
      (should annotation)
      (should (string-match-p "\\[main\\]" annotation))
      (should (string-match-p "shared" annotation))
      (should (string-match-p "(main)" annotation))
      (should (string-match-p "/home/user/beads.el" annotation)))))

(ert-deftest beads-completion-test-worktree-annotate-redirect ()
  "Test annotation for redirect worktree."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (redirect-candidate (seq-find (lambda (c) (string= "feature-auth" c)) candidates))
           (annotation (beads-completion--worktree-annotate redirect-candidate)))
      (should annotation)
      (should (string-match-p "\\[feature/auth\\]" annotation))
      (should (string-match-p "redirect" annotation))
      ;; Should NOT have (main) marker
      (should-not (string-match-p "(main)" annotation)))))

(ert-deftest beads-completion-test-worktree-annotate-none-state ()
  "Test annotation for worktree with no beads state."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (none-candidate (seq-find (lambda (c) (string= "experiment" c)) candidates))
           (annotation (beads-completion--worktree-annotate none-candidate)))
      (should annotation)
      (should (string-match-p "none" annotation)))))

(ert-deftest beads-completion-test-worktree-annotate-truncates-long-paths ()
  "Test that annotation truncates paths longer than 40 characters."
  (let* ((long-path "/home/user/very/long/path/to/worktree/directory/name")
         (worktrees (list (beads-completion-test--make-mock-worktree
                           "long-path-wt" long-path "main" nil "redirect")))
         (beads-completion--worktree-cache (cons (float-time) worktrees)))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (annotation (beads-completion--worktree-annotate (car candidates))))
      (should annotation)
      (should (string-match-p "\\.\\.\\." annotation)))))

(ert-deftest beads-completion-test-worktree-annotate-handles-nil ()
  "Test that worktree annotation handles invalid input gracefully."
  (should (null (beads-completion--worktree-annotate "nonexistent")))
  (should (string= "" (beads-completion--worktree-annotate nil))))

;;; Worktree Group Function Tests

(ert-deftest beads-completion-test-worktree-group-by-state ()
  "Test that grouping function groups by beads state correctly."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil)))
      (let ((shared-candidate (seq-find (lambda (c) (string= "beads.el" c)) candidates))
            (redirect-candidate (seq-find (lambda (c) (string= "feature-auth" c)) candidates))
            (none-candidate (seq-find (lambda (c) (string= "experiment" c)) candidates)))
        (should (string= "Shared (Main Repository)"
                         (beads-completion--worktree-group shared-candidate nil)))
        (should (string= "Redirect (Linked Worktrees)"
                         (beads-completion--worktree-group redirect-candidate nil)))
        (should (string= "None (No Beads)"
                         (beads-completion--worktree-group none-candidate nil)))))))

(ert-deftest beads-completion-test-worktree-group-transform ()
  "Test that group function returns candidate when transform is non-nil."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (candidates (all-completions "" table nil))
           (candidate (car candidates)))
      (should (string= candidate (beads-completion--worktree-group candidate t))))))

;;; Current Worktree Detection Tests

(defun beads-completion-test--make-tempdir-worktrees ()
  "Create mock worktrees rooted in a real temp directory.
Returns a cons (TMPDIR . WORKTREES) where TMPDIR is the parent
directory and WORKTREES is a list of mock worktrees with real
on-disk paths so `file-truename' resolves cleanly."
  (let* ((tmpdir (file-name-as-directory
                  (make-temp-file "beads-completion-test-" t)))
         (mk (lambda (subpath)
               (let ((p (expand-file-name subpath tmpdir)))
                 (make-directory p t)
                 p))))
    (cons
     tmpdir
     (list
      (beads-completion-test--make-mock-worktree
       "beads.el" (funcall mk "beads.el") "main" t "shared")
      (beads-completion-test--make-mock-worktree
       "feature-auth"
       (funcall mk "worktrees/feature-auth")
       "feature/auth" nil "redirect")
      (beads-completion-test--make-mock-worktree
       "nested"
       (funcall mk "beads.el/sub/nested")
       "nested" nil "redirect")))))

(ert-deftest beads-completion-test-current-worktree-match ()
  "Test that current-worktree returns the worktree enclosing default-directory."
  (let* ((fixture (beads-completion-test--make-tempdir-worktrees))
         (tmpdir (car fixture))
         (worktrees (cdr fixture))
         (target (seq-find (lambda (wt) (string= "beads.el" (oref wt name)))
                           worktrees)))
    (unwind-protect
        (let ((default-directory
               (file-name-as-directory
                (expand-file-name "beads.el" tmpdir))))
          (should (eq target
                      (beads-completion--current-worktree worktrees))))
      (delete-directory tmpdir t))))

(ert-deftest beads-completion-test-current-worktree-no-match ()
  "Test that current-worktree returns nil when no worktree encloses pwd."
  (let* ((fixture (beads-completion-test--make-tempdir-worktrees))
         (tmpdir (car fixture))
         (worktrees (cdr fixture)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory
                                  (temporary-file-directory))))
          (should (null (beads-completion--current-worktree worktrees))))
      (delete-directory tmpdir t))))

(ert-deftest beads-completion-test-current-worktree-longest-prefix ()
  "Test that nested worktrees resolve to the longest-prefix match."
  (let* ((fixture (beads-completion-test--make-tempdir-worktrees))
         (tmpdir (car fixture))
         (worktrees (cdr fixture))
         (nested (seq-find (lambda (wt) (string= "nested" (oref wt name)))
                           worktrees)))
    (unwind-protect
        (let ((default-directory
               (file-name-as-directory
                (expand-file-name "beads.el/sub/nested/deep" tmpdir))))
          (make-directory default-directory t)
          (should (eq nested
                      (beads-completion--current-worktree worktrees))))
      (delete-directory tmpdir t))))

;;; Worktree Table Ordering Tests

(ert-deftest beads-completion-test-worktree-table-current-first ()
  "Test that worktree table returns the current worktree first."
  (let* ((fixture (beads-completion-test--make-tempdir-worktrees))
         (tmpdir (car fixture))
         (worktrees (cdr fixture))
         (beads-completion--worktree-cache (cons (float-time) worktrees)))
    (unwind-protect
        (let* ((default-directory
                (file-name-as-directory
                 (expand-file-name "beads.el" tmpdir)))
               (table (beads-completion-worktree-table))
               (candidates (all-completions "" table nil))
               (first (car candidates)))
          (should (string= "beads.el" first))
          (should (get-text-property 0 'beads-is-current first))
          (should (string= "Current Worktree"
                           (beads-completion--worktree-group first nil))))
      (delete-directory tmpdir t))))

(ert-deftest beads-completion-test-worktree-table-no-current ()
  "Test that worktree ordering is unchanged outside any worktree."
  (let* ((fixture (beads-completion-test--make-tempdir-worktrees))
         (tmpdir (car fixture))
         (worktrees (cdr fixture))
         (beads-completion--worktree-cache (cons (float-time) worktrees)))
    (unwind-protect
        (let* ((default-directory (file-name-as-directory
                                   (temporary-file-directory)))
               (table (beads-completion-worktree-table))
               (candidates (all-completions "" table nil)))
          (dolist (c candidates)
            (should (null (get-text-property 0 'beads-is-current c)))
            (should-not (string= "Current Worktree"
                                 (beads-completion--worktree-group c nil)))))
      (delete-directory tmpdir t))))

;;; Worktree Completion Style Tests

(ert-deftest beads-completion-test-worktree-style-match-name ()
  "Test that worktree completion style matches on name."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (matches (beads-completion--worktree-style-all "feature-auth" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "feature-auth" (car matches))))))

(ert-deftest beads-completion-test-worktree-style-match-branch ()
  "Test that worktree completion style matches on branch."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (matches (beads-completion--worktree-style-all "feature/auth" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "feature-auth" (car matches))))))

(ert-deftest beads-completion-test-worktree-style-match-state ()
  "Test that worktree completion style matches on beads state."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (matches (beads-completion--worktree-style-all "redirect" table nil nil)))
      ;; Should match both redirect worktrees
      (should (= 2 (length matches)))
      (should (member "feature-auth" matches))
      (should (member "bugfix-login" matches)))))

(ert-deftest beads-completion-test-worktree-style-case-insensitive ()
  "Test that worktree matching is case-insensitive."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (matches-lower (beads-completion--worktree-style-all "shared" table nil nil))
           (matches-upper (beads-completion--worktree-style-all "SHARED" table nil nil))
           (matches-mixed (beads-completion--worktree-style-all "Shared" table nil nil)))
      (should (= 1 (length matches-lower)))
      (should (= 1 (length matches-upper)))
      (should (= 1 (length matches-mixed)))
      (should (string= "beads.el" (car matches-lower)))
      (should (string= "beads.el" (car matches-upper)))
      (should (string= "beads.el" (car matches-mixed))))))

(ert-deftest beads-completion-test-worktree-style-no-match ()
  "Test that worktree style returns empty list when no match."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (matches (beads-completion--worktree-style-all "nonexistent" table nil nil)))
      (should (= 0 (length matches))))))

(ert-deftest beads-completion-test-worktree-style-try-single-match ()
  "Test try-completion returns the match and its length when only one."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           ;; Use partial match "experi" which uniquely matches "experiment"
           (result (beads-completion--worktree-style-try "experi" table nil nil)))
      (should (equal (cons "experiment" 10) result)))))

(ert-deftest beads-completion-test-worktree-style-try-multiple-matches ()
  "Test try-completion returns input and point when multiple matches."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (result (beads-completion--worktree-style-try "redirect" table nil nil)))
      (should (equal (cons "redirect" 8) result)))))

(ert-deftest beads-completion-test-worktree-style-try-exact-match ()
  "Test try-completion returns t for exact unique match."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (result (beads-completion--worktree-style-try "beads.el" table nil nil)))
      (should (eq t result)))))

(ert-deftest beads-completion-test-worktree-style-try-no-match ()
  "Test try-completion returns nil when no match."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (let* ((table (beads-completion-worktree-table))
           (result (beads-completion--worktree-style-try "nonexistent" table nil nil)))
      (should (null result)))))

(ert-deftest beads-completion-test-worktree-style-registered ()
  "Test that beads-worktree-name completion style is registered."
  (should (assq 'beads-worktree-name completion-styles-alist)))

;;; Worktree Read Function Tests

(ert-deftest beads-completion-test-read-worktree-uses-worktree-style ()
  "Test that beads-completion-read-worktree enables worktree-aware completion."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _args)
                 ;; Verify category override is set
                 (should (assq 'beads-worktree completion-category-overrides))
                 ;; completion-category-overrides format: ((cat (styles ...)))
                 (let ((override (cdr (assq 'beads-worktree completion-category-overrides))))
                   (should (member '(styles beads-worktree-name basic) override)))
                 "feature-auth")))
      (should (string= "feature-auth" (beads-completion-read-worktree "Test: "))))))

;;; Worktree Cache Tests

(ert-deftest beads-completion-test-worktree-cache-invalidation ()
  "Test that worktree cache can be invalidated."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees))))
    (should beads-completion--worktree-cache)
    (beads-completion-invalidate-worktree-cache)
    (should (null beads-completion--worktree-cache))))

(ert-deftest beads-completion-test-worktree-cache-preserved-on-error ()
  "Test that stale worktree cache is preserved when refresh fails."
  (let* ((mock-worktrees (beads-completion-test--make-mock-worktrees))
         ;; Use an old timestamp so refresh is attempted
         (beads-completion--worktree-cache (cons 0 mock-worktrees))
         (message-shown nil))
    (cl-letf (((symbol-function 'beads-execute)
               (lambda (_class &rest _args)
                 (error "Connection failed")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-shown (apply #'format fmt args)))))
      ;; Get worktrees - should fail to refresh but return stale data
      (let ((result (beads-completion--get-cached-worktrees)))
        ;; Should return the stale cached worktrees
        (should (= (length result) (length mock-worktrees)))
        (should (equal (oref (car result) name) "beads.el"))
        ;; Should show warning
        (should message-shown)
        (should (string-match "using cached data" message-shown))))))

(ert-deftest beads-completion-test-worktree-nil-returned-when-no-cache-and-error ()
  "Test that nil is returned when worktree refresh fails with no cache."
  (let ((beads-completion--worktree-cache nil))
    (cl-letf (((symbol-function 'beads-execute)
               (lambda (_class &rest _args)
                 (error "Connection failed")))
              ;; Suppress any messages
              ((symbol-function 'message) #'ignore))
      ;; Get worktrees - should fail to refresh with no stale data
      (let ((result (beads-completion--get-cached-worktrees)))
        ;; Should return nil since no cache available
        (should (null result))))))

;;; Worktree Name (Combined) Completion Tests

(ert-deftest beads-completion-test-worktree-name-table-combines-worktrees-and-issues ()
  "Test that worktree name table shows both worktrees and issues."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache
         (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil)))
      ;; Should have 4 worktrees + 4 issues = 8 candidates
      (should (= 8 (length candidates)))
      ;; Check worktrees are present
      (should (member "beads.el" candidates))
      (should (member "feature-auth" candidates))
      ;; Check issues are present
      (should (member "bd-abc1" candidates))
      (should (member "bd-def2" candidates)))))

(ert-deftest beads-completion-test-worktree-name-worktrees-first ()
  "Test that worktrees appear before issues in completion list."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache
         (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil)))
      ;; First 4 should be worktrees (based on mock data)
      (dolist (wt-name '("beads.el" "feature-auth" "bugfix-login" "experiment"))
        (let ((wt-pos (seq-position candidates wt-name #'string=)))
          ;; Worktree should be in first 4 positions
          (should wt-pos)
          (should (< wt-pos 4)))))))

(ert-deftest beads-completion-test-worktree-name-issues-sorted-by-status ()
  "Test that issues are sorted by status priority in worktree name completion."
  (let* ((issues (list
                  (beads-completion-test--make-issue "bd-1" "Open" "open" 2)
                  (beads-completion-test--make-issue "bd-2" "In progress" "in_progress" 2)
                  (beads-completion-test--make-issue "bd-3" "Closed" "closed" 2)))
         (beads-completion--worktree-cache (cons (float-time) nil))
         (beads-completion--cache (list (beads--get-database-path) (float-time) issues))
         (table (beads-completion-worktree-name-table))
         (candidates (all-completions "" table nil)))
    ;; With no worktrees, first should be in_progress
    (should (string= "bd-2" (nth 0 candidates)))
    ;; Second should be open
    (should (string= "bd-1" (nth 1 candidates)))
    ;; Third should be closed
    (should (string= "bd-3" (nth 2 candidates)))))

(ert-deftest beads-completion-test-worktree-name-annotate-worktree ()
  "Test annotation for existing worktree in worktree name completion."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil))
           (beads-wt (seq-find (lambda (c) (string= "beads.el" c)) candidates))
           (annotation (beads-completion--worktree-name-annotate beads-wt)))
      (should annotation)
      ;; Should indicate it exists
      (should (string-match-p "\\[EXISTS\\]" annotation)))))

(ert-deftest beads-completion-test-worktree-name-annotate-issue ()
  "Test annotation for issue in worktree name completion."
  (let ((beads-completion--worktree-cache (cons (float-time) nil))
        (beads-completion--cache
         (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil))
           (issue-candidate (seq-find (lambda (c) (string= "bd-abc1" c)) candidates))
           (annotation (beads-completion--worktree-name-annotate issue-candidate)))
      (should annotation)
      ;; Should have priority and status
      (should (string-match-p "\\[P1\\]" annotation))
      (should (string-match-p "OPEN" annotation)))))

(ert-deftest beads-completion-test-worktree-name-group-worktree ()
  "Test grouping for existing worktree."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil))
           (beads-wt (seq-find (lambda (c) (string= "beads.el" c)) candidates)))
      (should (string= "Existing Worktrees"
                       (beads-completion--worktree-name-group beads-wt nil))))))

(ert-deftest beads-completion-test-worktree-name-group-issue-by-status ()
  "Test grouping for issues by status."
  (let ((beads-completion--worktree-cache (cons (float-time) nil))
        (beads-completion--cache
         (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-worktree-name-table))
           (candidates (all-completions "" table nil))
           (open-issue (seq-find (lambda (c) (string= "bd-abc1" c)) candidates))
           (in-progress-issue (seq-find (lambda (c) (string= "bd-def2" c)) candidates))
           (blocked-issue (seq-find (lambda (c) (string= "bd-ghi3" c)) candidates))
           (closed-issue (seq-find (lambda (c) (string= "bd-jkl4" c)) candidates)))
      (should (string= "Open Issues"
                       (beads-completion--worktree-name-group open-issue nil)))
      (should (string= "In Progress Issues"
                       (beads-completion--worktree-name-group in-progress-issue nil)))
      (should (string= "Blocked Issues"
                       (beads-completion--worktree-name-group blocked-issue nil)))
      (should (string= "Closed Issues"
                       (beads-completion--worktree-name-group closed-issue nil))))))

(ert-deftest beads-completion-test-worktree-name-style-match-issue-title ()
  "Test that worktree name style matches on issue title."
  (let ((beads-completion--worktree-cache (cons (float-time) nil))
        (beads-completion--cache
         (list (beads--get-database-path) (float-time) (beads-completion-test--make-mock-issues))))
    (let* ((table (beads-completion-worktree-name-table))
           (matches (beads-completion--worktree-name-style-all "authentication" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "bd-abc1" (car matches))))))

(ert-deftest beads-completion-test-worktree-name-style-match-worktree-branch ()
  "Test that worktree name style matches on worktree branch."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-worktree-name-table))
           ;; Match on "feature/auth" branch which belongs to "feature-auth" worktree
           (matches (beads-completion--worktree-name-style-all "feature/auth" table nil nil)))
      (should (= 1 (length matches)))
      (should (string= "feature-auth" (car matches))))))

;;; Branch Completion Tests

(defun beads-completion-test--mock-branch-records ()
  "Return a mock list of git branch records for tests."
  (list (list :name "feature/auth"
              :current-p t
              :upstream "origin/feature/auth"
              :date "2 hours ago"
              :subject "Add login flow")
        (list :name "main"
              :current-p nil
              :upstream "origin/main"
              :date "1 day ago"
              :subject "Merge pull request #42")
        (list :name "bugfix/typo"
              :current-p nil
              :upstream nil
              :date "3 days ago"
              :subject "Fix typo in README")))

(ert-deftest beads-completion-test-branch-table-metadata ()
  "Test that branch table exposes beads-branch metadata."
  (cl-letf (((symbol-function 'beads-completion--get-git-branches)
             #'beads-completion-test--mock-branch-records))
    (let* ((table (beads-completion-branch-table))
           (metadata (funcall table "" nil 'metadata)))
      (should (eq 'metadata (car metadata)))
      (should (eq 'beads-branch (cdr (assq 'category metadata))))
      (should (eq 'beads-completion--branch-annotate
                  (cdr (assq 'annotation-function metadata))))
      (should (eq 'beads-completion--branch-group
                  (cdr (assq 'group-function metadata)))))))

(ert-deftest beads-completion-test-branch-table-candidates ()
  "Test that branch table returns propertized candidate strings."
  (cl-letf (((symbol-function 'beads-completion--get-git-branches)
             #'beads-completion-test--mock-branch-records))
    (let* ((table (beads-completion-branch-table))
           (candidates (funcall table "" nil t)))
      (should (equal '("feature/auth" "main" "bugfix/typo") candidates))
      (let ((current (car candidates)))
        (should (get-text-property 0 'beads-branch-current current))
        (should (equal "origin/feature/auth"
                       (get-text-property 0 'beads-branch-upstream current)))
        (should (equal "2 hours ago"
                       (get-text-property 0 'beads-branch-date current)))
        (should (equal "Add login flow"
                       (get-text-property 0 'beads-branch-subject current)))))))

(ert-deftest beads-completion-test-branch-annotate ()
  "Test branch annotation formats date, upstream, and subject."
  (let ((candidate (propertize "feature/auth"
                               'beads-branch-current t
                               'beads-branch-upstream "origin/feature/auth"
                               'beads-branch-date "2 hours ago"
                               'beads-branch-subject "Add login flow")))
    (let ((annotation (beads-completion--branch-annotate candidate)))
      (should (string-match-p "2 hours ago" annotation))
      (should (string-match-p "origin/feature/auth" annotation))
      (should (string-match-p "Add login flow" annotation)))))

(ert-deftest beads-completion-test-branch-annotate-missing-fields ()
  "Test branch annotation handles missing upstream/subject gracefully."
  (let ((candidate (propertize "bugfix/typo"
                               'beads-branch-date "3 days ago")))
    (let ((annotation (beads-completion--branch-annotate candidate)))
      (should (stringp annotation))
      (should (string-match-p "3 days ago" annotation)))))

(ert-deftest beads-completion-test-branch-annotate-handles-error ()
  "Test that branch annotate returns empty string on nil input."
  (should (string= "" (beads-completion--branch-annotate nil))))

(ert-deftest beads-completion-test-branch-group-current ()
  "Test that current branch is grouped as Current Branch."
  (let ((candidate (propertize "feature/auth" 'beads-branch-current t)))
    (should (string= "Current Branch"
                     (beads-completion--branch-group candidate nil)))))

(ert-deftest beads-completion-test-branch-group-main ()
  "Test that main/master branches are grouped as Main."
  (let ((main (propertize "main" 'beads-branch-current nil))
        (master (propertize "master" 'beads-branch-current nil)))
    (should (string= "Main" (beads-completion--branch-group main nil)))
    (should (string= "Main" (beads-completion--branch-group master nil)))))

(ert-deftest beads-completion-test-branch-group-other ()
  "Test that non-current non-main branches fall into Other Branches."
  (let ((candidate (propertize "feature/auth" 'beads-branch-current nil)))
    (should (string= "Other Branches"
                     (beads-completion--branch-group candidate nil)))))

(ert-deftest beads-completion-test-branch-group-transform ()
  "Test that group returns candidate unchanged when TRANSFORM is non-nil."
  (let ((candidate (propertize "feature/auth" 'beads-branch-current t)))
    (should (eq candidate
                (beads-completion--branch-group candidate t)))))

(ert-deftest beads-completion-test-branch-ordering-current-first ()
  "Test that current branch sorts first even when not most-recently committed.
The raw `git for-each-ref --sort=-committerdate' output may yield the
current branch in any position; the parsed result must hoist it to
the front, then `main', then the rest."
  (cl-letf (((symbol-function 'call-process)
             (lambda (_program _infile _buffer _display &rest _args)
               (insert "main\0\0origin/main\0001 day ago\0Merge\n")
               (insert "feature/x\0\0\0002 days ago\0Some work\n")
               (insert "feature/auth\0*\0origin/feature/auth\0003 days ago\0Login\n")
               0)))
    (let ((records (beads-completion--get-git-branches)))
      (should (= 3 (length records)))
      (should (string= "feature/auth" (plist-get (nth 0 records) :name)))
      (should (plist-get (nth 0 records) :current-p))
      (should (string= "main" (plist-get (nth 1 records) :name)))
      (should (string= "feature/x" (plist-get (nth 2 records) :name))))))

(ert-deftest beads-completion-test-branch-ordering-no-current ()
  "Test branch ordering when no branch is current (e.g. detached HEAD)."
  (cl-letf (((symbol-function 'call-process)
             (lambda (_program _infile _buffer _display &rest _args)
               (insert "feature/x\0\0\0001 day ago\0X\n")
               (insert "main\0\0origin/main\0002 days ago\0Merge\n")
               (insert "feature/y\0\0\0003 days ago\0Y\n")
               0)))
    (let ((records (beads-completion--get-git-branches)))
      (should (= 3 (length records)))
      (should (string= "main" (plist-get (nth 0 records) :name)))
      (should (string= "feature/x" (plist-get (nth 1 records) :name)))
      (should (string= "feature/y" (plist-get (nth 2 records) :name))))))

(ert-deftest beads-completion-test-branch-table-current-marked ()
  "Test that the first table candidate carries the current-branch property."
  (cl-letf (((symbol-function 'beads-completion--get-git-branches)
             (lambda ()
               (list (list :name "feature/auth" :current-p t
                           :upstream nil :date "" :subject "")
                     (list :name "main" :current-p nil
                           :upstream nil :date "" :subject "")
                     (list :name "old" :current-p nil
                           :upstream nil :date "" :subject "")))))
    (let* ((table (beads-completion-branch-table))
           (candidates (funcall table "" nil t)))
      (should (string= "feature/auth" (car candidates)))
      (should (get-text-property 0 'beads-branch-current (car candidates)))
      (should (string= "Current Branch"
                       (beads-completion--branch-group (car candidates) nil))))))

(ert-deftest beads-completion-test-read-branch-delegates ()
  "Test that read-branch uses the branch table and returns selection."
  (cl-letf (((symbol-function 'beads-completion--get-git-branches)
             #'beads-completion-test--mock-branch-records)
            ((symbol-function 'completing-read)
             (lambda (prompt table &rest _args)
               (should (string= "Branch: " prompt))
               ;; Confirm the passed table exposes beads-branch metadata.
               (let ((metadata (funcall table "" nil 'metadata)))
                 (should (eq 'beads-branch (cdr (assq 'category metadata)))))
               "main")))
    (should (string= "main"
                     (beads-completion-read-branch "Branch: ")))))

;;; Agent Worktree Completion Tests

(ert-deftest beads-completion-test-agent-worktree-current-dir-constant ()
  "Test that current-dir constant is defined."
  (should (boundp 'beads-completion--current-dir-value))
  (should (string= "Current directory" beads-completion--current-dir-value)))

(ert-deftest beads-completion-test-agent-worktree-table-metadata ()
  "Test that agent worktree completion table provides correct metadata."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-agent-worktree-table))
           (metadata (funcall table "" nil 'metadata)))
      (should (eq 'beads-agent-worktree (cdr (assq 'category metadata))))
      (should (eq 'beads-completion--agent-worktree-annotate
                  (cdr (assq 'annotation-function metadata))))
      (should (eq 'beads-completion--agent-worktree-group
                  (cdr (assq 'group-function metadata)))))))

(ert-deftest beads-completion-test-agent-worktree-table-has-current-dir-first ()
  "Test that agent worktree table has Current directory as first candidate."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-agent-worktree-table))
           (candidates (funcall table "" nil t)))
      (should (string= "Current directory" (car candidates))))))

(ert-deftest beads-completion-test-agent-worktree-table-includes-worktrees ()
  "Test that agent worktree table includes existing worktrees."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (let* ((table (beads-completion-agent-worktree-table))
           (candidates (funcall table "" nil t)))
      ;; Should have Current directory + 4 worktrees = 5
      (should (>= (length candidates) 5))
      (should (member "beads.el" candidates))
      (should (member "feature-auth" candidates)))))

(ert-deftest beads-completion-test-agent-worktree-table-create-candidate ()
  "Test that agent worktree table includes create candidate when issue-id given.
The candidate text is the bare issue-id; the `create' type is carried
on the `beads-agent-wt-type' text property, not parsed from the string."
  (let ((beads-completion--worktree-cache (cons (float-time) nil)))
    (let* ((table (beads-completion-agent-worktree-table "bd-42"))
           (candidates (funcall table "" nil t))
           (create (cl-find-if
                    (lambda (c)
                      (eq 'create
                          (get-text-property 0 'beads-agent-wt-type c)))
                    candidates)))
      ;; Should have Current directory + create candidate = 2
      (should (= 2 (length candidates)))
      (should create)
      (should (string= "bd-42" create))
      (should (string= "bd-42"
                       (get-text-property 0 'beads-issue-id create))))))

(ert-deftest beads-completion-test-agent-worktree-table-no-create-without-issue ()
  "Test that agent worktree table omits create candidate when no issue-id."
  (let ((beads-completion--worktree-cache (cons (float-time) nil)))
    (let* ((table (beads-completion-agent-worktree-table))
           (candidates (funcall table "" nil t)))
      ;; Should only have Current directory
      (should (= 1 (length candidates)))
      (should (string= "Current directory" (car candidates))))))

(ert-deftest beads-completion-test-agent-worktree-annotate-none ()
  "Test annotation for Current directory option."
  (let ((candidate (propertize "Current directory" 'beads-agent-wt-type 'none)))
    (let ((annotation (beads-completion--agent-worktree-annotate candidate)))
      (should (string-match-p "run in current project" annotation)))))

(ert-deftest beads-completion-test-agent-worktree-annotate-worktree ()
  "Test annotation for existing worktree."
  (let* ((wt (beads-completion-test--make-mock-worktree
              "feature-auth" "/path" "feature/auth" nil "redirect"))
         (candidate (propertize "feature-auth"
                                'beads-agent-wt-type 'worktree
                                'beads-worktree wt)))
    (let ((annotation (beads-completion--agent-worktree-annotate candidate)))
      (should (string-match-p "feature/auth" annotation)))))

(ert-deftest beads-completion-test-agent-worktree-annotate-create ()
  "Test annotation for create candidate.
Candidate text is the bare issue-id; the annotation explains the
create semantics."
  (let ((candidate (propertize "bd-42"
                               'beads-agent-wt-type 'create
                               'beads-issue-id "bd-42")))
    (let ((annotation (beads-completion--agent-worktree-annotate candidate)))
      (should (string-match-p "new worktree \\+ branch" annotation)))))

(ert-deftest beads-completion-test-agent-worktree-annotate-handles-error ()
  "Test that annotation handles errors gracefully."
  (should (string= "" (beads-completion--agent-worktree-annotate nil))))

(ert-deftest beads-completion-test-agent-worktree-group-none ()
  "Test grouping for Current directory option."
  (let ((candidate (propertize "Current directory" 'beads-agent-wt-type 'none)))
    (should (string= "Default"
                     (beads-completion--agent-worktree-group candidate nil)))))

(ert-deftest beads-completion-test-agent-worktree-group-worktree ()
  "Test grouping for existing worktree."
  (let ((candidate (propertize "feature-auth" 'beads-agent-wt-type 'worktree)))
    (should (string= "Existing Worktrees"
                     (beads-completion--agent-worktree-group candidate nil)))))

(ert-deftest beads-completion-test-agent-worktree-group-create ()
  "Test grouping for create candidate (candidate text is the bare issue-id)."
  (let ((candidate (propertize "bd-42"
                               'beads-agent-wt-type 'create)))
    (should (string= "Create New"
                     (beads-completion--agent-worktree-group candidate nil)))))

(ert-deftest beads-completion-test-agent-worktree-group-transform ()
  "Test that group function returns candidate when transform is t."
  (let ((candidate (propertize "test" 'beads-agent-wt-type 'none)))
    (should (eq candidate
                (beads-completion--agent-worktree-group candidate t)))))

(ert-deftest beads-completion-test-read-agent-worktree-returns-nil-for-current-dir ()
  "Test that read-agent-worktree returns nil when Current directory is selected."
  (let ((beads-completion--worktree-cache (cons (float-time) nil))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Current directory")))
      (should (null (beads-completion-read-agent-worktree "Test: "))))))

(ert-deftest beads-completion-test-read-agent-worktree-returns-selection ()
  "Test that read-agent-worktree returns the selected value."
  (let ((beads-completion--worktree-cache
         (cons (float-time) (beads-completion-test--make-mock-worktrees)))
        (beads-completion--cache (list (beads--get-database-path) (float-time) nil)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "feature-auth")))
      (should (string= "feature-auth"
                       (beads-completion-read-agent-worktree "Test: "))))))

(ert-deftest beads-completion-test-read-agent-worktree-returns-issue-id-for-create ()
  "Test that read-agent-worktree returns the bare issue-id for a create selection.
The candidate text emitted by the table is the issue-id itself, so the
reader simply returns it — no display-string parsing required."
  (let ((beads-completion--worktree-cache (cons (float-time) nil)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "bd-42")))
      (should (string= "bd-42"
                       (beads-completion-read-agent-worktree
                        "Test: " nil nil nil nil "bd-42"))))))

(ert-deftest beads-completion-test-setup-marginalia-registers-categories ()
  "Test that setup-marginalia registers beads categories in marginalia-annotators."
  (let ((marginalia-annotators nil))
    (beads-completion-setup-marginalia)
    (should (assq 'beads-issue marginalia-annotators))
    (should (assq 'beads-agent-backend marginalia-annotators))
    (should (assq 'beads-worktree marginalia-annotators))
    (should (assq 'beads-worktree-name marginalia-annotators))
    (should (assq 'beads-agent-worktree marginalia-annotators))
    (should (assq 'beads-branch marginalia-annotators))))

(ert-deftest beads-completion-test-setup-marginalia-annotator-functions ()
  "Test that setup-marginalia registers correct annotator functions."
  (let ((marginalia-annotators nil))
    (beads-completion-setup-marginalia)
    (let ((entry (assq 'beads-issue marginalia-annotators)))
      (should entry)
      (should (eq 'beads-completion--marginalia-annotate-issue
                  (cadr entry))))))

;;; Sling target completion

(ert-deftest beads-completion-test-sling-target-table ()
  "Sling target table returns target names with kind/description metadata."
  (let ((beads-sling-target-functions
         (list (lambda ()
                 (list (beads-sling-target :name "beads.el/task"
                                           :kind 'role
                                           :description "Task work")
                       (beads-sling-target :name "worktree: be-x"
                                           :kind 'worktree
                                           :description "branch be-x"))))))
    (let* ((table (beads-completion-sling-target-table))
           (candidates (all-completions "" table nil)))
      (should (equal candidates '("beads.el/task" "worktree: be-x")))
      (let ((meta (funcall table "" nil 'metadata)))
        (should (eq (cdr (assq 'category meta)) 'beads-sling-target)))
      (should (eq (get-text-property 0 'beads-sling-kind
                                     (car candidates))
                  'role))
      (should (string= (beads-completion--sling-target-annotate
                        (car candidates))
                       " — role · Task work")))))

(ert-deftest beads-completion-test-sling-target-group ()
  "Sling targets group by capitalized kind; transform is identity."
  (let ((cand (propertize "beads.el/task" 'beads-sling-kind 'role)))
    (should (string= (beads-completion--sling-target-group cand nil) "Role"))
    (should (eq (beads-completion--sling-target-group cand t) cand))
    (should (string= (beads-completion--sling-target-group "x" nil) "Other"))))

(ert-deftest beads-completion-test-read-sling-target ()
  "The reader returns the selected sling target name."
  (let ((beads-sling-target-functions
         (list (lambda ()
                 (list (beads-sling-target :name "beads.el/task"
                                           :kind 'role))))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "beads.el/task")))
      (should (string= "beads.el/task"
                       (beads-completion-read-sling-target "Target: "))))))

(ert-deftest beads-completion-test-setup-marginalia-sling-target ()
  "Marginalia registration includes the sling target category."
  (let ((marginalia-annotators nil))
    (beads-completion-setup-marginalia)
    (should (assq 'beads-sling-target marginalia-annotators))))

(provide 'beads-completion-test)
;;; beads-completion-test.el ends here
