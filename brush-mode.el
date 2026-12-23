;;; brush-mode.el --- Major mode for brush shell sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; Version: 0.1.0
;; Homepage: https://github.com/nagy/emacs-brush
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Keywords: tools

;; This file is NOT part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; `brush-mode' derives from `list-mode' and runs a brush shell session
;; in one buffer.  Executed commands are rows of a tabulated list, each
;; one expandable into its stdout and stderr lines.  An editable prompt
;; sits at the end of the buffer: RET submits its command, creates a row
;; and clears the input for the next command.  Commands run in a FIFO
;; queue on the session's worker thread, so Emacs stays responsive.
;;
;; `M-x brush' always starts a fresh session in a fresh buffer named by
;; one global counter: `*brush-1*', `*brush-2*', and so on.
;;
;; `brush-mode.el` carries the optional evil setup, like the other house
;; packages.  Loading evil without the package still loads no evil code.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'cursor-sensor)
(require 'list-mode)
(require 'brush)

(declare-function list-mode-evil-mode "list-mode-evil" (&optional arg))

(defgroup brush nil
  "Drive brush shell sessions from Emacs."
  :group 'tools
  :prefix "brush-")

(defcustom brush-output-line-limit 1000
  "Maximum output lines shown as child rows per stream.
Each command can show at most this many stdout lines and this many
stderr lines as child rows, then a summary child row.  The full
output stays available from the detail buffer.  Set to nil for no
limit."
  :type '(choice (natnum :tag "Lines") (const :tag "No limit" nil))
  :group 'brush)

;;; Faces

(defface brush-date
  '((t :inherit org-date))
  "Face of a timestamp in the Time column.
The face inherits `org-date', so a timestamp looks the same as in an
Org buffer.  Org stays optional, because Emacs ignores an undefined
parent face."
  :group 'brush)

(defvar brush--session-counter 0
  "Global counter that names new brush sessions.")

(cl-defstruct (brush-execution-row (:include list-row)
                                   (:constructor brush-execution-row-create))
  "Row of one shell execution."
  execution)

(cl-defstruct (brush-output-row (:include list-row)
                                (:constructor brush-output-row-create))
  "Row of one output line of a shell execution."
  stream
  text)

;;; Output

(defun brush--decode-output (string)
  "Return STRING decoded from UTF-8 when it is a unibyte string."
  (if (or (null string) (multibyte-string-p string))
      string
    (decode-coding-string string 'utf-8 t)))

(defun brush--strip-ansi (string)
  "Return STRING with ANSI escape sequences removed."
  (let ((i 0)
        (n (length string))
        (out nil))
    (while (< i n)
      (let ((char (aref string i)))
        (if (/= char ?\e)
            (progn
              (push char out)
              (setq i (1+ i)))
          (setq i (1+ i))
          (when (< i n)
            (let ((next (aref string i)))
              (cond
               ((= next ?\[)
                (setq i (1+ i))
                (while (and (< i n) (<= #x30 (aref string i) #x3f))
                  (setq i (1+ i)))
                (while (and (< i n) (<= #x20 (aref string i) #x2f))
                  (setq i (1+ i)))
                (when (< i n)
                  (setq i (1+ i))))
               ((= next ?\])
                (setq i (1+ i))
                (while (and (< i n)
                            (/= (aref string i) ?\a)
                            (not (and (= (aref string i) ?\e)
                                      (< (1+ i) n)
                                      (= (aref string (1+ i)) ?\\))))
                  (setq i (1+ i)))
                (when (< i n)
                  (if (= (aref string i) ?\a)
                      (setq i (1+ i))
                    (setq i (min n (+ i 2))))))
               (t
                (while (and (< i n) (<= #x20 (aref string i) #x2f))
                  (setq i (1+ i)))
                (when (< i n)
                  (setq i (1+ i))))))))))
    (concat (nreverse out))))

(defun brush--render-line (line)
  "Render LINE as terminal text with tabs, carriage returns and controls."
  (let ((cells (vector))
        (column 0))
    (cl-labels ((ensure (width)
                 (when (> width (length cells))
                   (let ((grown (make-vector width ?\s)))
                     (dotimes (index (length cells))
                       (aset grown index (aref cells index)))
                     (setq cells grown))))
                (put (index char)
                  (ensure (1+ index))
                  (aset cells index char)))
      (dolist (char (string-to-list line))
        (cond
         ((= char ?\t)
          (let ((spaces (- tab-width (% column tab-width))))
            (dotimes (_ spaces)
              (put column ?\s)
              (setq column (1+ column)))))
         ((= char ?\r)
          (setq column 0))
         ((or (< char #x20) (= char #x7f))
          nil)
         (t
          (put column char)
          (setq column (1+ column))))))
    (concat cells)))

(defun brush--split-output (string)
  "Split shell output STRING into cleaned lines."
  (let* ((cleaned (brush--strip-ansi (brush--decode-output (or string "")))))
    (if (string-empty-p cleaned)
        nil
      (let ((lines (split-string cleaned "\n")))
        (when (string-suffix-p "\n" cleaned)
          (setq lines (butlast lines)))
        (mapcar #'brush--render-line lines)))))

(defun brush--clean-output (string)
  "Return the cleaned full text of STRING."
  (let ((lines (brush--split-output string)))
    (if lines
        (mapconcat #'identity lines "\n")
      "")))

;;; Rows

(defvar-local brush-mode--session nil
  "The `brush-session' of the current buffer.")

(defvar-local brush-mode--draft ""
  "The text currently typed on the prompt line.")

(defvar-local brush-mode--history nil
  "Submitted commands of the current session, newest first.")

(defvar-local brush-mode--history-index nil
  "Index into `brush-mode--history', or nil when not browsing history.")

(defvar-local brush-mode--history-draft ""
  "Prompt draft saved before browsing history.")

(defvar-local brush-mode--auto-expanded (make-hash-table :test #'eql)
  "Execution ids that already received their initial auto-expansion.")

(defvar-local brush-mode--prompt-marker (make-marker)
  "Marker at the start of the prompt line, or nil before it exists.")

(defvar-local brush-mode--prompt-prefix-length 0
  "Length of the read-only prompt prefix.")

(defvar-local brush-mode--prompt-live nil
  "Non-nil when the prompt is editable and the session is live.")

(defvar-local brush-mode--prompt-active nil
  "Non-nil when point was on the prompt line before the last render.")

(defvar-local brush-mode--prompt-offset 0
  "Point offset inside the prompt input text.")

(defvar-local brush-mode--closing nil
  "Non-nil while the brush buffer is being killed.")

(defvar-local brush-mode--updating-prompt nil
  "Non-nil while brush replaces the prompt text itself.")

(defvar-local brush-mode--rendering nil
  "Non-nil while brush rebuilds the table.")

(defvar-local brush-mode--paint-timer nil
  "Pending timer for the first paint of a running command.")

(defconst brush-mode--paint-delay 0.05
  "Seconds to wait before painting a command's running row.")

(defvar-local brush-mode--prompt-window-points nil
  "Prompt input offsets of non-selected windows at the last capture.")

(defun brush--execution-time (execution)
  "Return the printed start time of EXECUTION."
  (let ((started (brush-execution-started execution)))
    (cond
     ((stringp started) started)
     ((numberp started) (format-time-string "%H:%M:%S" started))
     (t ""))))

(defun brush-mode--execution-status-text (execution)
  "Return the `?' cell text of EXECUTION."
  (let ((state (brush-execution-state execution))
        (status (brush-execution-status execution)))
    (pcase state
      ('queued "queued")
      ('running "running")
      ('cancelled "cancelled")
      ('error "error")
      ('done (if (integerp status) (number-to-string status) "done"))
      (_ (if (integerp status) (number-to-string status) "")))))

(defun brush-mode--command-display (command)
  "Return COMMAND as one table cell line."
  (replace-regexp-in-string "[\t\r\n]" " " (or command "")))

(defun brush-mode--output-rows (execution)
  "Return the child rows of EXECUTION."
  (let ((id (brush-execution-id execution))
        (limit brush-output-line-limit)
        (rows nil))
    (dolist (pair (list (cons "stdout" (brush-execution-stdout execution))
                        (cons "stderr" (brush-execution-stderr execution))))
      (let* ((stream (car pair))
             (lines (brush--split-output (cdr pair)))
             (count (length lines))
             (index 0))
        (dolist (line lines)
          (when (or (null limit) (< index limit))
            (push (brush-output-row-create
                   :key (list 'output id stream index)
                   :stream stream
                   :text line)
                  rows))
          (setq index (1+ index)))
        (when (and limit (> count limit))
          (push (brush-output-row-create
                 :key (list 'output id stream 'more)
                 :stream stream
                 :text (format "... %d more lines (press d for full output)"
                               (- count limit)))
                rows))))
    (nreverse rows)))

(cl-defmethod list-row-cells ((row brush-execution-row) _columns)
  "Return the table cells of EXECUTION ROW."
  (let ((execution (brush-execution-row-execution row)))
    (vector (brush--execution-time execution)
            (brush-mode--execution-status-text execution)
            (brush-mode--command-display
             (brush-execution-command execution)))))

(cl-defmethod list-row-children ((row brush-execution-row))
  "Return the output child rows of EXECUTION ROW."
  (brush-mode--output-rows (brush-execution-row-execution row)))

(cl-defmethod list-row-cell-faces ((row brush-execution-row))
  "Return the `?' cell face of EXECUTION ROW."
  (let ((execution (brush-execution-row-execution row)))
    (pcase (brush-execution-state execution)
      ('error '(("?" . error)))
      ('cancelled '(("?" . warning)))
      ('done (when (numberp (brush-execution-status execution))
               (if (= (brush-execution-status execution) 0)
                   '(("?" . success))
                 '(("?" . error)))))
      ((or 'queued 'running) '(("?" . shadow)))
      (_ nil))))

(cl-defmethod list-row-visit ((row brush-execution-row))
  "Recall the command of EXECUTION ROW into the prompt."
  (brush-mode--recall-command
   (brush-execution-command (brush-execution-row-execution row))))

(cl-defmethod list-row-details ((row brush-execution-row))
  "Return the detail map of EXECUTION ROW."
  (let* ((execution (brush-execution-row-execution row))
         (entries
          (list (cons "Time" (brush--execution-time execution))
                (cons "Command" (brush-execution-command execution))
                (cons "Status"
                      (brush-mode--execution-status-text execution))))
         (stdout (brush--clean-output (brush-execution-stdout execution)))
         (stderr (brush--clean-output (brush-execution-stderr execution))))
    (when (not (string-empty-p stdout))
      (setq entries (append entries (list (cons "Stdout" stdout)))))
    (when (not (string-empty-p stderr))
      (setq entries (append entries (list (cons "Stderr" stderr)))))
    (when-let* ((error (brush-execution-error execution)))
      (setq entries (append entries (list (cons "Error" error)))))
    entries))

(cl-defmethod list-row-cells ((row brush-output-row) _columns)
  "Return the table cells of OUTPUT ROW."
  (vector (brush-output-row-stream row)
          ""
          (brush-output-row-text row)))

(cl-defmethod list-row-cell-faces ((row brush-output-row))
  "Return the faces of OUTPUT ROW."
  (if (equal (brush-output-row-stream row) "stderr")
      '(("Time" . shadow) ("Command" . error))
    '(("Time" . shadow))))

(defun brush-mode--execution-row (execution)
  "Return a fresh row object for EXECUTION."
  (let* ((children
          (and (eq (brush-execution-state execution) 'done)
               (brush-mode--output-rows execution)))
         (id (brush-execution-id execution))
         (row (brush-execution-row-create
               :key id
               :execution execution
               :expandable (and children t)
               :child-rows children)))
    (when (and children
               (not (gethash id brush-mode--auto-expanded)))
      (puthash id t brush-mode--auto-expanded)
      (setf (list-row-expanded row) t))
    row))

(defun brush-mode--rows ()
  "Return the top-level table rows of the current session."
  (let ((rows nil))
    (when brush-mode--session
      (dolist (execution (brush-session-executions brush-mode--session))
        (push (brush-mode--execution-row execution) rows)))
    (nreverse rows)))

;;; Prompt

(defun brush-mode--session-live-p ()
  "Return non-nil when the brush session still has a shell handle."
  (and brush-mode--session
       (brush-session-handle brush-mode--session)
       t))

(defun brush-mode--prompt-start ()
  "Return the buffer position where the prompt starts, or nil."
  (when (and brush-mode--prompt-marker
             (marker-position brush-mode--prompt-marker))
    (let ((position (marker-position brush-mode--prompt-marker)))
      (when (and (<= (point-min) position)
                 (< position (point-max))
                 (get-text-property position 'brush-prompt))
        position))))

(defun brush-mode--in-prompt-p ()
  "Return non-nil when point is on the prompt line."
  (when-let* ((start (brush-mode--prompt-start)))
    (>= (point) start)))

(defun brush-mode--prompt-input-start ()
  "Return the start of the editable prompt input, or nil."
  (when (and brush-mode--prompt-live
             (brush-mode--prompt-start))
    (+ (brush-mode--prompt-start)
       brush-mode--prompt-prefix-length)))

(defun brush-mode--prompt-input ()
  "Return the current prompt input text."
  (if-let* ((start (brush-mode--prompt-input-start)))
      (buffer-substring-no-properties start (point-max))
    brush-mode--draft))

(defun brush-mode--prompt-prefix ()
  "Return the read-only prompt prefix."
  (let ((cwd (and brush-mode--session
                  (brush-session-cwd brush-mode--session))))
    (if (and (stringp cwd) (not (string-empty-p cwd)))
        (format "%s $ " (abbreviate-file-name cwd))
      "$ ")))

(defun brush-mode--update-prompt-map ()
  "Enable the prompt keymap only while point is on the prompt line."
  (brush-prompt-local-mode (if (brush-mode--in-prompt-p) 1 -1)))

(defun brush-mode--capture-prompt-state ()
  "Record the prompt draft, point position and window points."
  (when-let* ((start (brush-mode--prompt-start)))
    (let ((live brush-mode--prompt-live)
          (point (point)))
      (setq-local brush-mode--prompt-active (>= point start))
      (when live
        (let ((input-start (+ start brush-mode--prompt-prefix-length)))
          (setq-local brush-mode--draft
                      (buffer-substring-no-properties input-start (point-max)))
          (when brush-mode--prompt-active
            (setq-local brush-mode--prompt-offset
                        (max 0 (- point input-start))))))
      (setq-local brush-mode--prompt-window-points
                  (brush-mode--window-prompt-points)))))

(defun brush-mode--window-prompt-points ()
  "Return the prompt input offsets of non-selected windows showing this buffer."
  (when (and brush-mode--prompt-live
             (brush-mode--prompt-start))
    (let ((start (brush-mode--prompt-start))
          (input-start (brush-mode--prompt-input-start))
          (selected (selected-window))
          records)
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (unless (eq window selected)
          (let ((point (window-point window)))
            (when (>= point start)
              (push (cons window (max 0 (- point input-start))) records)))))
      (nreverse records))))

(defun brush-mode--restore-window-prompt-points (input-start)
  "Restore window points from `brush-mode--prompt-window-points'.
INPUT-START is the new start of the prompt input, or nil when the
prompt is no longer editable."
  (dolist (record brush-mode--prompt-window-points)
    (let ((window (car record))
          (offset (cdr record)))
      (when (and (window-live-p window)
                 (eq (window-buffer window) (current-buffer))
                 (not (eq window (selected-window))))
        (set-window-point window
                          (if input-start
                              (min (point-max) (+ input-start offset))
                            (point-max)))))))

(defun brush-mode--recenter-prompt-windows (start)
  "Put the prompt at the bottom of windows whose point is on it.
START is the beginning of the prompt line."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (let ((position (if (eq window (selected-window))
                        (point)
                      (window-point window))))
      (when (>= position start)
        (with-selected-window window
          (recenter -1))))))

(defun brush-mode--render-prompt ()
  "Insert the prompt at the end of the rendered table."
  (let* ((inhibit-read-only t)
         (start (point-max))
         (saved-point (point))
         (live (brush-mode--session-live-p))
         (was-active brush-mode--prompt-active)
         (offset (max 0 brush-mode--prompt-offset))
         (prefix (brush-mode--prompt-prefix))
         (draft (or brush-mode--draft "")))
    (let ((brush-mode--updating-prompt t))
      (if live
          (let ((input-start (+ start (length prefix))))
            (goto-char start)
            (insert (propertize prefix
                                'read-only t
                                'brush-prompt t
                                'cursor-intangible t
                                'face 'minibuffer-prompt))
            (put-text-property (1- (point)) (point) 'rear-nonsticky t)
            (set-marker brush-mode--prompt-marker start)
            (setq-local brush-mode--prompt-prefix-length (length prefix)
                        brush-mode--prompt-live t)
            (insert draft)
            (when (> start (point-min))
              (add-text-properties (point-min) start '(read-only t))
              (put-text-property (1- start) start 'rear-nonsticky t))
            (if was-active
                (goto-char (min (point-max) (+ input-start offset)))
              (goto-char saved-point))
            (brush-mode--restore-window-prompt-points input-start))
        (goto-char start)
        (insert (propertize "[session ended]"
                            'read-only t
                            'rear-nonsticky t
                            'brush-prompt t
                            'face 'shadow))
        (set-marker brush-mode--prompt-marker start)
        (setq-local brush-mode--prompt-prefix-length 0
                    brush-mode--prompt-live nil)
        (when (> start (point-min))
          (add-text-properties (point-min) start '(read-only t))
          (put-text-property (1- start) start 'rear-nonsticky t))
        (if was-active
            (goto-char (point-max))
          (goto-char saved-point))
        (brush-mode--restore-window-prompt-points nil))
      (when was-active
        (brush-mode--recenter-prompt-windows start)))))

(defun brush-mode--cancel-paint-timer ()
  "Cancel the pending delayed table paint."
  (when brush-mode--paint-timer
    (cancel-timer brush-mode--paint-timer)
    (setq-local brush-mode--paint-timer nil)))

(defun brush-mode--paint-later (buffer)
  "Refresh BUFFER when a running command did not finish yet."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local brush-mode--paint-timer nil)
      (unless brush-mode--closing
        (brush-mode--refresh)))))

(defun brush-mode--schedule-paint ()
  "Schedule the first paint of the current buffer's running command."
  (unless brush-mode--paint-timer
    (setq-local brush-mode--paint-timer
                (run-at-time brush-mode--paint-delay nil
                             #'brush-mode--paint-later
                             (current-buffer)))))

(defun brush-mode--refresh ()
  "Render the current session rows and prompt again."
  (unless brush-mode--closing
    (brush-mode--capture-prompt-state)
    (let ((brush-mode--rendering t)
          (rows (brush-mode--rows)))
      (if (equal rows list-mode-rows)
          (list-mode-reprint)
        (list-mode-set-rows rows)))
    (brush-mode--update-prompt-map)))

(defun brush-mode--set-prompt-input (text)
  "Replace the prompt input with TEXT and focus the prompt."
  (let ((start (brush-mode--prompt-input-start)))
    (unless start
      (user-error "Brush prompt is not editable"))
    (let ((brush-mode--updating-prompt t)
          (inhibit-read-only t))
      (goto-char start)
      (delete-region start (point-max))
      (insert text)
      (goto-char (point-max)))
    (setq-local brush-mode--draft text
                brush-mode--prompt-active t
                brush-mode--prompt-offset (length text))
    (setq-local brush-mode--prompt-window-points
                (brush-mode--window-prompt-points))
    (brush-mode--update-prompt-map)))

(defun brush-mode--recall-command (command)
  "Put COMMAND into the prompt for editing without executing it."
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (setq-local brush-mode--history-index nil
              brush-mode--history-draft "")
  (brush-mode--set-prompt-input (or command "")))

(defun brush-prompt-self-insert ()
  "Insert the typed character on the brush prompt line."
  (declare (modes brush-mode))
  (interactive)
  (self-insert-command 1))

(defun brush-mode--after-change (&rest _ignored)
  "Keep the prompt draft in step with buffer edits."
  (unless (or brush-mode--updating-prompt brush-mode--rendering)
    (brush-mode--capture-prompt-state)))

(defun brush-mode--leave-prompt-prefix ()
  "Move point to the prompt input when it sits in the read-only prefix."
  (when brush-mode--prompt-live
    (when-let* ((start (brush-mode--prompt-start)))
      (let ((input-start (+ start brush-mode--prompt-prefix-length)))
        (when (and (>= (point) start)
                   (< (point) input-start))
          (goto-char input-start))))))

(defun brush-mode--post-command ()
  "Keep point out of the prompt prefix and prompt state in step."
  (brush-mode--leave-prompt-prefix)
  (brush-mode--capture-prompt-state)
  (brush-mode--update-prompt-map))

(defun brush-mode--kill-buffer ()
  "Close the brush session when its buffer is killed."
  (unless brush-mode--closing
    (setq-local brush-mode--closing t)
    (brush-mode--cancel-paint-timer)
    (when brush-mode--session
      (brush-session-close brush-mode--session))))

(defun brush-mode--run-callback (buffer)
  "Return the async completion callback that refreshes BUFFER."
  (lambda (_execution)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless brush-mode--closing
          (brush-mode--cancel-paint-timer)
          (brush-mode--refresh))))))

;;; Commands

(defun brush-submit ()
  "Submit the command on the prompt line."
  (declare (modes brush-mode))
  (interactive)
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (let ((command (brush-mode--prompt-input)))
    (unless (string-blank-p command)
      (let ((session brush-mode--session)
            (buffer (current-buffer)))
        (brush-mode--set-prompt-input "")
        (setq-local brush-mode--history (cons command brush-mode--history)
                    brush-mode--history-index nil
                    brush-mode--history-draft "")
        (brush-session-run-async
         session command
         (brush-mode--run-callback buffer))
        (when (brush-session-busy-p session)
          (brush-mode--schedule-paint))))))

(defun brush-history-previous ()
  "Replace the prompt input with the previous submitted command."
  (declare (modes brush-mode))
  (interactive)
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (when brush-mode--history
    (if (null brush-mode--history-index)
        (progn
          (setq-local brush-mode--history-draft
                      (brush-mode--prompt-input))
          (setq-local brush-mode--history-index 0))
      (setq-local brush-mode--history-index
                  (min (1- (length brush-mode--history))
                       (1+ brush-mode--history-index))))
    (brush-mode--set-prompt-input
     (nth brush-mode--history-index brush-mode--history))))

(defun brush-history-next ()
  "Replace the prompt input with the next newer history command."
  (declare (modes brush-mode))
  (interactive)
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (when brush-mode--history-index
    (if (<= brush-mode--history-index 0)
        (progn
          (setq-local brush-mode--history-index nil)
          (brush-mode--set-prompt-input brush-mode--history-draft))
      (setq-local brush-mode--history-index
                  (1- brush-mode--history-index))
      (brush-mode--set-prompt-input
       (nth brush-mode--history-index brush-mode--history)))))

(defun brush-cancel ()
  "Cancel the running command and clear the queued commands."
  (declare (modes brush-mode))
  (interactive)
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (when (brush-session-cancel brush-mode--session)
    (brush-mode--cancel-paint-timer)
    (brush-mode--refresh)))

(defun brush-revert (&rest _ignored)
  "Reset the brush session and clear its history.
This is the `revert-buffer-function' of `brush-mode'.  It closes the
current shell, starts a fresh session in the same working directory
and clears the table, command history and prompt."
  (declare (modes brush-mode))
  (interactive)
  (brush-mode--cancel-paint-timer)
  (let* ((old brush-mode--session)
         (directory (or (and old (brush-session-cwd old))
                        default-directory))
         (session (brush-session-start directory)))
    (when old
      (let ((brush-mode--closing t))
        (brush-session-close old)))
    (setq-local brush-mode--session session)
    (setq-local brush-mode--history nil
                brush-mode--history-index nil
                brush-mode--history-draft ""
                brush-mode--auto-expanded (make-hash-table :test #'eql))
    (brush-mode--refresh)
    (brush-mode--set-prompt-input "")
    t))

;;; Keymaps

(defvar-keymap brush-mode-map
  :doc "Keymap of `brush-mode'."
  :parent list-mode-map
  "C-c C-c" #'brush-cancel)

(defvar-keymap brush-prompt-map
  :doc "Keymap active while point is on the brush prompt line."
  "RET" #'brush-submit
  "M-p" #'brush-history-previous
  "M-n" #'brush-history-next
  "C-c C-c" #'brush-cancel
  "DEL" #'delete-backward-char
  "<backspace>" #'delete-backward-char
  "<delete>" #'delete-char
  "TAB" #'self-insert-command)

(define-key brush-prompt-map [remap self-insert-command]
            #'brush-prompt-self-insert)

(dolist (event (number-sequence #x20 #x7e))
  (define-key brush-prompt-map (vector event) #'self-insert-command))

(define-minor-mode brush-prompt-local-mode
  "Minor mode active while point is on the brush prompt line."
  :init-value nil
  :lighter nil
  :interactive nil
  :group 'brush
  :keymap brush-prompt-map)

(defun brush-mode--disable-parent-evil ()
  "Keep the parent `list-mode-evil-mode' off in a brush buffer."
  (when (bound-and-true-p list-mode-evil-mode)
    (list-mode-evil-mode -1)))

;;; Mode

;;;###autoload
(define-derived-mode brush-mode list-mode "Brush"
  "Major mode for a brush shell session.

The table shows one row per command with Time, ?, and Command
columns.  A completed command expands into its stdout and stderr
lines.  An editable prompt at the end of the buffer submits shell
commands with RET; the prompt and table use position-sensitive
keymaps.

\\{brush-mode-map}"
  :group 'brush
  :interactive nil
  (setq-local buffer-read-only nil)
  (setq-local list-mode-columns
              (vector '("Time" 8 nil :face brush-date)
                      (list (propertize "?" 'help-echo "Status") 1 nil)
                      '("Command" 0 nil)))
  (setq-local list-mode-default-sort-key nil)
  (setq-local list-mode-refresh-function #'brush-mode--refresh)
  (setq-local revert-buffer-function #'brush-revert)
  (setq-local brush-mode--session (brush-session-start default-directory))
  (setq-local brush-mode--draft "")
  (setq-local brush-mode--history nil)
  (setq-local brush-mode--history-index nil)
  (setq-local brush-mode--history-draft "")
  (setq-local brush-mode--auto-expanded (make-hash-table :test #'eql))
  (setq-local brush-mode--prompt-marker (make-marker))
  (setq-local brush-mode--prompt-prefix-length 0)
  (setq-local brush-mode--prompt-live nil)
  (setq-local brush-mode--prompt-active t)
  (setq-local brush-mode--prompt-offset 0)
  (setq-local brush-mode--closing nil)
  (setq-local brush-mode--updating-prompt nil)
  (setq-local brush-mode--rendering nil)
  (setq-local brush-mode--paint-timer nil)
  (setq-local brush-mode--prompt-window-points nil)
  ;; The parent hook runs after the body, so the brush hook disables
  ;; `list-mode-evil-mode' after it and the optional brush-evil layer
  ;; installs its own bindings.
  (add-hook 'brush-mode-hook #'brush-mode--disable-parent-evil nil t)
  (cursor-intangible-mode 1)
  (add-hook 'list-mode-after-render-functions
            #'brush-mode--render-prompt nil t)
  (add-hook 'post-command-hook #'brush-mode--post-command nil t)
  (add-hook 'after-change-functions #'brush-mode--after-change nil t)
  (add-hook 'kill-buffer-hook #'brush-mode--kill-buffer nil t)
  (list-mode-init)
  (brush-mode--refresh))

;;;###autoload
(defun brush ()
  "Start a new brush shell session in a fresh buffer."
  (interactive)
  (let* ((directory default-directory)
         (number (setq brush--session-counter (1+ brush--session-counter)))
         (buffer (generate-new-buffer (format "*brush-%d*" number))))
    (with-current-buffer buffer
      (setq-local default-directory directory)
      (brush-mode))
    (pop-to-buffer buffer)
    buffer))

(provide 'brush-mode)

;;; Optional evil layer

(declare-function brush-evil-mode "brush-evil" (&optional arg))
(declare-function brush-evil--auto-enable "brush-evil" ())
(declare-function brush-evil--enable-buffer "brush-evil" ())

(defcustom brush-evil-auto-enable t
  "Non-nil if brush buffers take their evil bindings on their own.
`brush-evil-auto-setup' then loads the evil layer and enables
`brush-evil-mode' in every brush buffer.  Set this option to nil
before evil loads to keep the bindings off until a user calls
`brush-evil-mode'."
  :type 'boolean
  :group 'brush)

;;;###autoload
(defun brush-evil-auto-setup ()
  "Load the evil layer and enable its bindings when the option allows it."
  (when (require 'brush-evil nil t)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'brush-mode)
          (when (bound-and-true-p list-mode-evil-mode)
            (list-mode-evil-mode -1))
          (when brush-evil-auto-enable
            (brush-evil--enable-buffer)))))
    (when brush-evil-auto-enable
      (add-hook 'brush-mode-hook #'brush-evil--auto-enable))))

;;;###autoload
(add-hook 'evil-after-load-hook #'brush-evil-auto-setup)

(when (featurep 'evil)
  (brush-evil-auto-setup))

;;; brush-mode.el ends here
