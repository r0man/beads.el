;;; beads-cursor-test.el --- Point anchors across view rebuilds -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ERT coverage for `beads-cursor' and every render path that uses it:
;; `beads-list-refresh', the pager (client and server pages, and mode
;; disable), the semantic re-render advice on `beads-section-mode'
;; buffers (the dashboard and its siblings), `beads-refresh-show' and
;; the debounced live-journal show refresh, and the durable command log.
;; The cases are the acceptance matrix of be-l4jor: a
;; vanished row lands on its nearest surviving neighbour, never on
;; `point-min'; a reorder follows its row; an empty list is the lone
;; `point-min' case; a no-op refresh moves neither point nor column;
;; every window showing the buffer keeps its point across the rebuild;
;; and a tail/top follower keeps following.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'beads-command-list)
(require 'beads-command-show)
(require 'beads-cursor)
(require 'beads-log)
(require 'beads-pager)
(require 'beads-section)
(require 'beads-test)
(require 'vui)

;;; Shared fixtures

(defun beads-cursor-test--row (id name note)
  "Return a tabulated-list entry with ID and the NAME/NOTE cells."
  (list id (vector name note)))

(defmacro beads-cursor-test--with-table (&rest body)
  "Run BODY in a ready `tabulated-list-mode' buffer with two columns."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (tabulated-list-mode)
     (beads-pager-mode 1)
     (setq-local tabulated-list-format [("Name" 10 t) ("Note" 12 t)]
                 tabulated-list-padding 1)
     (tabulated-list-init-header)
     ,@body))

(defun beads-cursor-test--goto (text)
  "Move point to the start of TEXT and return its column."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0))
  (current-column))

(defun beads-cursor-test--show-entries (entries)
  "Display ENTRIES as the current server page of the current buffer."
  (beads-pager-set-server-page 1 entries nil))

(defun beads-cursor-test--issue (id &optional title)
  "Return a beads-issue object with ID and TITLE."
  (beads-issue :id id :title (or title (format "Issue %s" id))
               :status "open" :priority 2 :issue-type "task"))

(defun beads-cursor-test--issue-names (issues)
  "Return a fresh list of tabulated-list entries for ISSUES."
  (mapcar (lambda (issue) (beads-cursor-test--row (oref issue id)
                                                  (oref issue title)
                                                  ""))
          issues))

;;; Tabulated-list path (through the pager)

(ert-deftest beads-cursor-test-tabulated-vanished-row-lands-on-next ()
  "Removing the row at point lands on the next row, same column."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")
           (beads-cursor-test--row 'c "C" "c-note")))
    (let ((col (beads-cursor-test--goto "b-note")))
      (beads-cursor-test--show-entries
       (list (beads-cursor-test--row 'a "A" "a-note")
             (beads-cursor-test--row 'c "C" "c-note")))
      (should (eq (tabulated-list-get-id) 'c))
      (should (= (current-column) col))
      (should (> (point) (point-min))))))

(ert-deftest beads-cursor-test-tabulated-vanished-last-row-lands-on-previous ()
  "Removing the last row lands on the previous (now last) row."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")))
    (let ((col (beads-cursor-test--goto "b-note")))
      (beads-cursor-test--show-entries
       (list (beads-cursor-test--row 'a "A" "a-note")))
      (should (eq (tabulated-list-get-id) 'a))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-tabulated-reorder-follows-row ()
  "A surviving row keeps point when the rows are reordered."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")
           (beads-cursor-test--row 'c "C" "c-note")))
    (let ((col (beads-cursor-test--goto "b-note")))
      (beads-cursor-test--show-entries
       (list (beads-cursor-test--row 'c "C" "c-note")
             (beads-cursor-test--row 'b "B" "b-note")
             (beads-cursor-test--row 'a "A" "a-note")))
      (should (eq (tabulated-list-get-id) 'b))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-tabulated-empty-list-is-point-min ()
  "An empty list is the only case that falls back to `point-min'."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")))
    (beads-cursor-test--goto "b-note")
    (beads-cursor-test--show-entries nil)
    (should (= (point) (point-min)))
    (should-not (tabulated-list-get-id))))

(ert-deftest beads-cursor-test-tabulated-no-op-refresh-keeps-point ()
  "Refreshing unchanged rows moves neither point nor column."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (let ((entries (list (beads-cursor-test--row 'a "A" "a-note")
                         (beads-cursor-test--row 'b "B" "b-note")
                         (beads-cursor-test--row 'c "C" "c-note"))))
      (beads-cursor-test--show-entries entries)
      (let ((col (beads-cursor-test--goto "b-note"))
            (pos (point)))
        (beads-cursor-test--show-entries entries)
        (should (= (point) pos))
        (should (= (current-column) col))
        (should (eq (tabulated-list-get-id) 'b))))))

(ert-deftest beads-cursor-test-tabulated-restores-every-window ()
  "A list in two windows keeps both window-points on the surviving row."
  :tags '(:unit)
  (let ((buf (get-buffer-create " *beads-cursor-test-tabulated*"))
        (config (current-window-configuration)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (tabulated-list-mode)
            (beads-pager-mode 1)
            (setq-local tabulated-list-format [("Name" 10 t) ("Note" 12 t)]
                        tabulated-list-padding 1)
            (tabulated-list-init-header))
          (delete-other-windows)
          (set-window-buffer (selected-window) buf)
          (let ((other (split-window (selected-window) nil 'below)))
            (set-window-buffer other buf)
            (with-current-buffer buf
              (beads-cursor-test--show-entries
               (list (beads-cursor-test--row 'a "A" "a-note")
                     (beads-cursor-test--row 'b "B" "b-note")
                     (beads-cursor-test--row 'c "C" "c-note")))
              (let ((col (beads-cursor-test--goto "b-note")))
                (set-window-point (selected-window) (point))
                (set-window-point other (point))
                (beads-cursor-test--show-entries
                 (list (beads-cursor-test--row 'a "A" "a-note")
                       (beads-cursor-test--row 'c "C" "c-note")))
                (dolist (window (list (selected-window) other))
                  (save-excursion
                    (goto-char (window-point window))
                    (should (eq (tabulated-list-get-id) 'c))
                    (should (= (current-column) col))))))))
      (set-window-configuration config)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

;;; Server-paged list path

(ert-deftest beads-cursor-test-server-page-refetch-keeps-row-by-id ()
  "A refetched page keeps point on its row after a reorder."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")
           (beads-cursor-test--row 'c "C" "c-note")))
    (let ((col (beads-cursor-test--goto "b-note")))
      (beads-cursor-test--show-entries
       (list (beads-cursor-test--row 'c "C" "c-note")
             (beads-cursor-test--row 'b "B" "b-note")
             (beads-cursor-test--row 'a "A" "a-note")))
      (should (eq (tabulated-list-get-id) 'b))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-server-page-row-moved-off-page-lands-on-neighbour ()
  "A last row that moved to another page lands on the previous row."
  :tags '(:unit)
  (beads-cursor-test--with-table
    (beads-cursor-test--show-entries
     (list (beads-cursor-test--row 'a "A" "a-note")
           (beads-cursor-test--row 'b "B" "b-note")
           (beads-cursor-test--row 'c "C" "c-note")))
    (let ((col (beads-cursor-test--goto "c-note")))
      ;; C moved to the next page; this page now ends at B.
      (beads-cursor-test--show-entries
       (list (beads-cursor-test--row 'a "A" "a-note")
             (beads-cursor-test--row 'b "B" "b-note")))
      (should (eq (tabulated-list-get-id) 'b))
      (should (= (current-column) col))
      (should (> (point) (point-min))))))

;;; `beads-list-refresh'

(defmacro beads-cursor-test--with-list (issues &rest body)
  "Run BODY in a flat `beads-list-mode' buffer showing ISSUES.
`beads-list-live-attach' is stubbed: these tests are about point, and
`with-temp-buffer' skips `kill-buffer-hook', so a real attach would
leave a stream behind in the global live registry."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'beads-list-live-attach) #'ignore))
     (with-temp-buffer
       (let ((beads-list-group-by-status nil))
         (beads-list-mode)
         (beads-list--populate-buffer (mapcar (lambda (i)
                                               (beads-cursor-test--issue
                                                (car i) (cdr i)))
                                             ,issues)
                                      'list)
         ,@body))))

(defun beads-cursor-test--mock-refresh (issues fn)
  "Run FN with `beads-command-execute' returning ISSUES as issue objects."
  (cl-letf (((symbol-function 'beads-command-execute)
             (lambda (&rest _)
               (mapcar (lambda (i) (beads-cursor-test--issue (car i) (cdr i)))
                       issues))))
    (funcall fn)))

(ert-deftest beads-cursor-test-list-refresh-keeps-row-on-reorder ()
  "A list refresh that reorders rows keeps point on its issue."
  :tags '(:unit)
  (beads-cursor-test--with-list '(("bd-1" . "One") ("bd-2" . "Two")
                                  ("bd-3" . "Three"))
    (let ((col (beads-cursor-test--goto "bd-2")))
      (beads-cursor-test--mock-refresh
       '(("bd-3" . "Three") ("bd-2" . "Two") ("bd-1" . "One"))
       (lambda () (beads-list-refresh 'silent)))
      (should (equal (beads-list--current-issue-id) "bd-2"))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-list-refresh-vanished-row-lands-on-next ()
  "A list refresh whose row disappeared lands on the next row."
  :tags '(:unit)
  (beads-cursor-test--with-list '(("bd-1" . "One") ("bd-2" . "Two")
                                  ("bd-3" . "Three"))
    (let ((col (beads-cursor-test--goto "bd-2")))
      (beads-cursor-test--mock-refresh
       '(("bd-1" . "One") ("bd-3" . "Three"))
       (lambda () (beads-list-refresh 'silent)))
      (should (equal (beads-list--current-issue-id) "bd-3"))
      (should (= (current-column) col))
      (should (> (point) (point-min))))))

(ert-deftest beads-cursor-test-list-refresh-restores-every-window ()
  "A list shown in a non-selected window does not jump to the top."
  :tags '(:unit)
  (let ((buf (get-buffer-create " *beads-cursor-test-list*"))
        (beads-list-group-by-status nil)
        (config (current-window-configuration)))
    (unwind-protect
        (progn
          (with-current-buffer buf (beads-list-mode))
          (delete-other-windows)
          (set-window-buffer (selected-window) buf)
          (let ((other (split-window (selected-window) nil 'below)))
            (set-window-buffer other buf)
            (with-current-buffer buf
              ;; No live stream in this test (see the `--with-list' macro).
              (cl-letf (((symbol-function 'beads-list-live-attach) #'ignore))
                (beads-list--populate-buffer
                 (mapcar (lambda (i) (beads-cursor-test--issue (car i) (cdr i)))
                         '(("bd-1" . "One") ("bd-2" . "Two") ("bd-3" . "Three")))
                 'list)
                (let ((col (beads-cursor-test--goto "bd-2")))
                  (set-window-point (selected-window) (point))
                  (set-window-point other (point))
                  (beads-cursor-test--mock-refresh
                   '(("bd-1" . "One") ("bd-3" . "Three"))
                   (lambda () (beads-list-refresh 'silent)))
                  (dolist (window (list (selected-window) other))
                    (save-excursion
                      (goto-char (window-point window))
                      (should (equal (beads-list--current-issue-id) "bd-3"))
                      (should (= (current-column) col)))))))))
      (set-window-configuration config)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

;;; Vui section path (dashboard and siblings)

(defun beads-cursor-test--section-insert (ids)
  "Replace the buffer with a section header and one issue row per ID.
Rows carry the `beads-section' identity property the dashboard renders,
and the header carries the section-key property."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Ready (3)"
                        'beads-thing '(:kind section)
                        'beads-dashboard-section-key 'ready)
            "\n")
    (dolist (id ids)
      (insert "  "
              (beads-section--propertize
               (format "row-%s" id)
               (beads-issue-section :issue (beads-cursor-test--issue id)))
              "\n"))))

(defun beads-cursor-test--section-rerender (instance ids)
  "Re-render INSTANCE's buffer as the section rows IDS."
  (beads-section--around-rerender
   (lambda (_instance)
     (beads-cursor-test--section-insert ids))
   instance))

(defmacro beads-cursor-test--with-section (&rest body)
  "Run BODY in a `beads-section-mode' buffer showing rows a, b and c."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (beads-section-mode)
     (let ((instance (vui-instance--create :buffer (current-buffer))))
       (beads-cursor-test--section-insert '("a" "b" "c"))
       ,@body)))

(ert-deftest beads-cursor-test-section-advice-installed ()
  "The semantic cursor advice is installed once on vui's re-render."
  :tags '(:unit)
  (should (advice-member-p #'beads-section--around-rerender
                           'vui--rerender-instance)))

(ert-deftest beads-cursor-test-section-vanished-row-lands-on-next ()
  "Removing the row at point lands on the next row, same column."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (let ((col (beads-cursor-test--goto "row-b")))
      (beads-cursor-test--section-rerender instance '("a" "c"))
      (should (equal (beads-section-issue-id-at-point) "c"))
      (should (= (current-column) col))
      (should (> (point) (point-min))))))

(ert-deftest beads-cursor-test-section-vanished-last-lands-on-previous ()
  "Removing the last section row lands on the previous row."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (let ((col (beads-cursor-test--goto "row-c")))
      (beads-cursor-test--section-rerender instance '("a" "b"))
      (should (equal (beads-section-issue-id-at-point) "b"))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-section-reorder-follows-row ()
  "A surviving row keeps point when the section rows are reordered."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (let ((col (beads-cursor-test--goto "row-b")))
      (beads-cursor-test--section-rerender instance '("c" "a" "b"))
      (should (equal (beads-section-issue-id-at-point) "b"))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-section-empty-is-point-min ()
  "A rebuild with no rows at all falls back to `point-min'."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (beads-cursor-test--goto "row-b")
    (beads-section--around-rerender
     (lambda (_instance)
       (let ((inhibit-read-only t))
         (erase-buffer)))
     instance)
    (should (= (point) (point-min)))))

(ert-deftest beads-cursor-test-section-headers-carry-no-row-id ()
  "A section header is not a row identity: only issue rows anchor point."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (goto-char (point-min))
    (should-not (beads-section--line-id))
    (beads-cursor-test--goto "row-b")
    (should (equal (beads-section--line-id) '(issue . "b")))))

(ert-deftest beads-cursor-test-section-no-op-keeps-point ()
  "Re-rendering identical rows moves neither point nor column."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (let ((col (beads-cursor-test--goto "row-b"))
          (pos (point)))
      (beads-cursor-test--section-rerender instance '("a" "b" "c"))
      (should (= (point) pos))
      (should (= (current-column) col))
      (should (equal (beads-section-issue-id-at-point) "b")))))

(ert-deftest beads-cursor-test-section-restores-every-window ()
  "A section buffer in two windows keeps both window-points on its row."
  :tags '(:unit)
  (let ((config (current-window-configuration)))
    (unwind-protect
        (with-temp-buffer
          (beads-section-mode)
          (let ((instance (vui-instance--create :buffer (current-buffer))))
            (beads-cursor-test--section-insert '("a" "b" "c"))
            (delete-other-windows)
            (set-window-buffer (selected-window) (current-buffer))
            (let ((other (split-window (selected-window) nil 'below)))
              (set-window-buffer other (current-buffer))
              (let ((col (beads-cursor-test--goto "row-b")))
                (set-window-point (selected-window) (point))
                (set-window-point other (point))
                (beads-cursor-test--section-rerender instance '("a" "c"))
                (dolist (window (list (selected-window) other))
                  (save-excursion
                    (goto-char (window-point window))
                    (should (equal (beads-section-issue-id-at-point) "c"))
                    (should (= (current-column) col))))))))
      (set-window-configuration config))))

(ert-deftest beads-cursor-test-section-header-survives-count-change ()
  "Point on a section header keeps its line when its row count changes."
  :tags '(:unit)
  (beads-cursor-test--with-section
    (goto-char (point-min))
    (search-forward "Ready")
    (goto-char (match-beginning 0))
    (let ((col (current-column)))
      (beads-section--around-rerender
       (lambda (_instance)
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert (propertize "Ready (1)"
                               'beads-thing '(:kind section)
                               'beads-dashboard-section-key 'ready)
                   "\n  row-a\n")))
       instance)
      (should (looking-at "Ready"))
      (should (= (current-column) col)))))

(ert-deftest beads-cursor-test-section-vanished-row-skips-header ()
  "A vanished row falls forward past a header onto the next issue row."
  :tags '(:unit)
  (beads-cursor-test--with-section
    ;; Point on the last row of the section; after the rebuild the line
    ;; now holds a second section's header, so the fallback must walk on
    ;; to its first issue row.
    (beads-cursor-test--goto "row-c")
    (beads-section--around-rerender
     (lambda (_instance)
       (let ((inhibit-read-only t))
         (erase-buffer)
         (insert (propertize "Ready (1)"
                             'beads-thing '(:kind section)
                             'beads-dashboard-section-key 'ready)
                 "\n")
         (insert "  "
                 (beads-section--propertize
                  "row-a" (beads-issue-section :issue (beads-cursor-test--issue "a")))
                 "\n")
         (insert "\n" (propertize "Blocked (1)"
                                   'beads-thing '(:kind section)
                                   'beads-dashboard-section-key 'blocked)
                 "\n")
         (insert "  "
                 (beads-section--propertize
                  "row-z" (beads-issue-section :issue (beads-cursor-test--issue "z")))
                 "\n")))
     instance)
    (should (equal (beads-section-issue-id-at-point) "z"))
    (should (> (point) (point-min)))))

;;; Show buffer refresh

(defconst beads-cursor-test--show-body
  "About this issue\n\nDESCRIPTION\n\nfirst line\nsecond line\n"
  "Show-buffer body used by the refresh tests.")

(defun beads-cursor-test--show-insert (prologue)
  "Replace the buffer with show-style content prefixed by PROLOGUE."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert prologue)
    (insert beads-cursor-test--show-body)
    (beads-show--stamp-things)
    (goto-char (point-min))))

(defmacro beads-cursor-test--with-show (prologue &rest body)
  "Run BODY in a `beads-show-mode' buffer rendered with PROLOGUE."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (beads-show-mode)
     (setq-local beads-show--issue-id "bd-1")
     (beads-cursor-test--show-insert ,prologue)
     ,@body))

(defun beads-cursor-test--refresh-show-with (prologue)
  "Refresh the current show buffer as if it re-rendered with PROLOGUE."
  (cl-letf (((symbol-function 'beads-show--load)
             (lambda (_buffer _issue-id &rest args)
               (beads-cursor-test--show-insert prologue)
               (when-let* ((after (plist-get args :after)))
                 (funcall after)))))
    (beads-refresh-show)))

(ert-deftest beads-cursor-test-show-refresh-keeps-section-line ()
  "Point in a section survives a change to a field above it."
  :tags '(:unit)
  (beads-cursor-test--with-show "About this issue\n\n"
    (search-forward "second line")
    (goto-char (match-beginning 0))
    (beads-cursor-test--refresh-show-with
     "About this issue\n\nAn extra field line\n\n")
    (should (looking-at "second line"))))

(ert-deftest beads-cursor-test-show-refresh-does-not-jump-to-first-line ()
  "A refresh that keeps the section but moves it does not land on line 1."
  :tags '(:unit)
  (beads-cursor-test--with-show ""
    (search-forward "first line")
    (goto-char (match-beginning 0))
    (beads-cursor-test--refresh-show-with "\n\n\n\n")
    (should (looking-at "first line"))
    (should (> (line-number-at-pos) 1))))

(ert-deftest beads-cursor-test-show-refresh-tail-keeps-end ()
  "A show buffer parked at the end stays at the end after a refresh."
  :tags '(:unit)
  (beads-cursor-test--with-show ""
    (goto-char (point-max))
    (beads-cursor-test--refresh-show-with "About this issue\n\nMore text\n\n")
    (should (= (point) (point-max)))))

;;; Show buffer live refresh

(ert-deftest beads-cursor-test-live-show-refresh-keeps-section-line ()
  "The live-journal refresh restores the semantic anchor, not an offset.
The debounced live re-render used to restore an absolute `point' from
before the rebuild, so a field that grew above point shifted it to a
different section line."
  :tags '(:unit)
  (beads-cursor-test--with-show "About this issue\n\n"
    (search-forward "second line")
    (goto-char (match-beginning 0))
    (setq beads-show--activity-dirty t)
    (cl-letf (((symbol-function 'beads-show--load)
               (lambda (_buffer _issue-id &rest args)
                 (beads-cursor-test--show-insert
                  "About this issue\n\nAn extra field line\n\n")
                 (when-let* ((after (plist-get args :after)))
                   (funcall after)))))
      (beads-show--live-refresh))
    (should (looking-at "second line"))
    (should (> (line-number-at-pos) 1))))

;;; Durable command log

(defun beads-cursor-test--log-entry (argv)
  "Return a log entry plist for ARGV."
  (list :timestamp (encode-time 0 0 12 1 1 2025)
        :status 'ok
        :store "/tmp/store"
        :argv argv
        :exit-code 0
        :duration 0.1))

(ert-deftest beads-cursor-test-log-refresh-keeps-entry ()
  "A live log refresh keeps point on its entry when new ones are prepended."
  :tags '(:unit)
  (let ((beads-log--entries nil))
    (with-temp-buffer
      (beads-log-mode)
      (setq beads-log--entries
            (list (beads-cursor-test--log-entry "bd show b")
                  (beads-cursor-test--log-entry "bd show a")))
      (beads-log--refresh)
      (goto-char (point-min))
      (search-forward "bd show a")
      (goto-char (match-beginning 0))
      (let ((entry (beads-log--cursor-id)))
        ;; A newer entry arrives at the top.
        (push (beads-cursor-test--log-entry "bd list") beads-log--entries)
        (beads-log--refresh)
        (should (equal (beads-log--cursor-id) entry))
        (should (looking-at "bd show a"))
        (should (> (line-number-at-pos) 1))))))

(ert-deftest beads-cursor-test-log-refresh-at-top-follows-newest ()
  "A reader parked on the newest entry keeps following the top."
  :tags '(:unit)
  (let ((beads-log--entries nil))
    (with-temp-buffer
      (beads-log-mode)
      (setq beads-log--entries
            (list (beads-cursor-test--log-entry "bd show a")))
      (beads-log--refresh)
      (goto-char (point-min))
      (push (beads-cursor-test--log-entry "bd list") beads-log--entries)
      (beads-log--refresh)
      (should (= (point) (point-min)))
      (should (looking-at "[0-9][0-9][0-9][0-9]-")))))

(provide 'beads-cursor-test)
;;; beads-cursor-test.el ends here
