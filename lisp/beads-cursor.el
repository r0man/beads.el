;;; beads-cursor.el --- Keep point on its row across view rebuilds -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Beads Contributors
;; Keywords: tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Every beads.el view repaints by rebuilding its contents: the
;; tabulated lists call `tabulated-list-print', the vui dashboards
;; `erase-buffer' and reinsert their tree, and the show buffer re-renders
;; the whole issue.  Emacs's own restore only remembers the id of the row
;; under point in the selected window, and gives up with
;; `goto-char (point-min)' when that row vanished; `erase-buffer' also
;; resets every other window's `window-point' to 1.  A refresh that
;; removes the selected row (a bead closed, a filter dropped it, it moved
;; to another page) therefore jumped to line 1, and a buffer shown in a
;; non-selected window jumped to the top on every tick.
;;
;; This module is the one capture/restore pair both rendering paths use.
;; A capture is semantic rather than positional: the row's stable
;; identity (`tabulated-list-get-id' for tables, the issue id carried by
;; the `beads-section' text property for vui sections), the cursor
;; column, the line index, and every window showing the buffer together
;; with its own position.  Restore finds the row again by identity, so a
;; reorder does not move point; when the row vanished it lands on the
;; nearest surviving row -- the next one, else the previous one -- and
;; never on line 1 unless the buffer holds no rows at all.  A view that
;; was following the end of the buffer (a log tail) keeps following it.
;; The restored position is copied to every captured window, so a buffer
;; shown in a non-selected window stays put.
;;
;; Callers pass the identity function once to both halves; it must return
;; the identity of the thing at point as a value comparable with `equal',
;; or nil when the line carries none (a blank line or a bare header).

;;; Code:

;;; Capture

(defun beads-cursor--capture-at-point (id-function record-tail)
  "Return the semantic position at point.
ID-FUNCTION returns the identity of the line at point (or nil).  When
RECORD-TAIL is non-nil, note whether point sits at the end of the
buffer, so a tail-following view can keep following it."
  (list :id (funcall id-function)
        :column (current-column)
        :line (line-number-at-pos)
        :at-end (and record-tail (eobp))))

(defun beads-cursor-capture (id-function)
  "Capture point's semantic position in the current buffer.
ID-FUNCTION is called at point and returns the stable identity of the
line there -- a value comparable with `equal' -- or nil when the line
carries none (a blank line or a bare header).  The returned
plist records that identity, the cursor column, the line index, whether
point was at the end of the buffer, and one position per window showing
the buffer.  Pass it to `beads-cursor-restore' after the buffer has been
rebuilt."
  (let ((main (beads-cursor--capture-at-point id-function t)))
    (append main
            (list :windows
                  (mapcar (lambda (window)
                            (cons window
                                  (save-excursion
                                    (goto-char (window-point window))
                                    (beads-cursor--capture-at-point
                                     id-function nil))))
                          (get-buffer-window-list (current-buffer) nil t))))))

;;; Restore

(defun beads-cursor--last-line-number ()
  "Return the number of the buffer's last content line.
The empty line after a trailing newline is ignored, so a table with two
rows has a last line number of two, not three."
  (save-excursion
    (goto-char (point-max))
    (if (and (> (point) (point-min))
             (bolp))
        (1- (line-number-at-pos))
      (line-number-at-pos))))

(defun beads-cursor--goto-line (n)
  "Move point to the start of line N, clamped to the buffer's last line.
N is 1-based; an empty buffer leaves point at `point-min'."
  (goto-char (point-min))
  (forward-line (1- (max 1 (min n (beads-cursor--last-line-number))))))

(defun beads-cursor--find-id (id id-function)
  "Move point to the start of the first line whose ID-FUNCTION value is ID.
Return non-nil when such a line exists; otherwise return nil with point
at `point-min'."
  (goto-char (point-min))
  (catch 'found
    (while (not (eobp))
      (when (equal (funcall id-function) id)
        (throw 'found t))
      (forward-line 1))
    (goto-char (point-min))
    nil))

(defun beads-cursor--nearest-line (id-function)
  "Move point to the nearest line carrying an identity, or return nil.
Search starts at the current line start, letting ID-FUNCTION say whether
a line carries an identity.  The current line is assumed not to carry
one.  Look forward first -- after a removed row, the next row has shifted
up into its place -- then backward, for the case where the removed row
was the last one."
  (let ((start (point))
        (found nil))
    (while (and (not found) (not (eobp)))
      (forward-line 1)
      (unless (eobp)
        (setq found (funcall id-function))))
    (unless found
      (goto-char start)
      (while (and (not found) (not (bobp)))
        (forward-line -1)
        (setq found (funcall id-function))))
    (when (not found)
      (goto-char start))
    found))

(defun beads-cursor--restore-position (position id-function)
  "Move point to POSITION, a plist captured by `beads-cursor--capture-at-point'.
ID-FUNCTION is the line-identity function used to capture it.  Point
returns to the row carrying POSITION's id, so a reorder leaves it on its
row; a vanished row lands on the nearest surviving row (the next one,
else the previous one) at the captured column, and only an empty buffer
falls back to `point-min'.  Return non-nil when the exact row was found."
  (let* ((id (plist-get position :id))
         (col (plist-get position :column))
         (line (plist-get position :line))
         (exact (and id (beads-cursor--find-id id id-function))))
    (cond
     ;; A tail-following view stays at the end regardless of the rebuild.
     ((plist-get position :at-end)
      (goto-char (point-max)))
     (exact
      (move-to-column col))
     (t
      (beads-cursor--goto-line line)
      (cond
       ;; The captured line carried no identity (a blank or header
       ;; line): keep its index, clamped to the new contents.
       ((null id) (move-to-column col))
       ;; The row that shifted up into the captured line's place is the
       ;; preferred neighbour.
       ((funcall id-function) (move-to-column col))
       ((beads-cursor--nearest-line id-function) (move-to-column col))
       ;; No identity anywhere: the list is empty.  Leave point at line 1.
       (t (goto-char (point-min))))))
    exact))

(defun beads-cursor-restore (cursor id-function)
  "Restore the semantic position CURSOR captured by `beads-cursor-capture'.
ID-FUNCTION is the same line-identity function used to capture it.  Point
returns to the row carrying CURSOR's id, so a reorder leaves it on its
row; a vanished row lands on the nearest surviving row (the next one,
else the previous one) at the captured column, and only an empty buffer
falls back to `point-min'.  Each window that was showing the buffer gets
its own captured position back, so a non-selected window does not jump to
the top.  Return non-nil when the exact row was found."
  (let* ((exact (beads-cursor--restore-position cursor id-function))
         (main-pos (point))
         (buffer (current-buffer))
         (selected (selected-window))
         targets)
    (dolist (pair (plist-get cursor :windows))
      (let ((window (car pair)))
        (when (and (window-live-p window)
                   (eq (window-buffer window) buffer))
          (let ((pos (if (eq window selected)
                         main-pos
                       (save-excursion
                         (beads-cursor--restore-position
                          (cdr pair) id-function)
                         (point)))))
            (push (cons window pos) targets)))))
    ;; Restoring a non-selected window's position moved the shared buffer
    ;; point; put the buffer point back where it belongs.
    (goto-char (or (cdr (assq selected targets)) main-pos))
    (dolist (pair targets)
      (set-window-point (car pair) (cdr pair)))
    exact))

(provide 'beads-cursor)
;;; beads-cursor.el ends here
