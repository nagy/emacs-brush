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
;; from `list-mode-prompt' sits at the end of the buffer: RET submits
;; its command, creates a row and clears the input for the next command.
;; Commands run in a FIFO queue on the session's worker thread, so Emacs
;; stays responsive.
;;
;; `M-x brush' always starts a fresh session in a fresh buffer named by
;; one global counter: `*brush-1*', `*brush-2*', and so on.
;;
;; `brush-mode.el` carries the optional evil setup, like the other house
;; packages.  Loading evil without the package still loads no evil code.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'list-mode)
(require 'list-mode-prompt)
(require 'brush)

(declare-function list-mode-evil-mode "list-mode-evil" (&optional arg))
(declare-function tired-shorten-path "tired-core")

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

(defcustom brush-binary-sniff-bytes 8192
  "Maximum bytes inspected per output stream to detect binary data."
  :type 'natnum
  :group 'brush)

(defcustom brush-binary-control-ratio 0.1
  "Fraction of suspicious bytes that marks an output stream as binary.
Suspicious bytes are disallowed control bytes and invalid UTF-8 bytes,
counted after ignoring ANSI escape sequences.  While a command is still
running, ratio-based detection starts after 64 inspected bytes.  Stream
end classifies any inspected bytes unless a NUL byte or a known binary
signature already marked the stream binary."
  :type 'float
  :group 'brush)

;;; Faces

(defface brush-date
  '((t :inherit org-date))
  "Face of a timestamp in the Time column.
The face inherits `org-date', so a timestamp looks the same as in an
Org buffer.  Org stays optional, because Emacs ignores an undefined
parent face."
  :group 'brush)

(defface brush-stderr
  '((t :inherit error))
  "Face of an stderr output line.
The face inherits `error'."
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

(cl-defstruct (brush-mode-sniff
               (:constructor brush-mode-sniff-create))
  "Binary detection state of one output stream."
  (kind 'unknown)
  label
  (window "")
  (scanned 0)
  (bytes 0))

(cl-defstruct (brush-mode-output-state
               (:constructor brush-mode-output-state-create))
  "Line-buffered output parsed and rendered for one execution."
  tail
  stdout-pending
  stderr-pending
  pending-order
  lines-reversed
  (stdout-count 0)
  (stderr-count 0)
  (stdout-sniff (brush-mode-sniff-create))
  (stderr-sniff (brush-mode-sniff-create))
  execution-state
  terminal
  dirty)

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
        (used 0)
        (column 0))
    (cl-labels ((ensure (width)
                 (when (> width (length cells))
                   (let ((grown (make-vector
                                 (max width (* 2 (length cells)) 16)
                                 ?\s)))
                     (dotimes (index (length cells))
                       (aset grown index (aref cells index)))
                     (setq cells grown))))
                (put (index char)
                  (ensure (1+ index))
                  (aset cells index char)
                  (setq used (max used (1+ index)))))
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
    (concat (substring cells 0 used))))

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

(defun brush--clean-line (line)
  "Return raw LINE cleaned for display."
  (brush--render-line (brush--strip-ansi (brush--decode-output line))))

;;; Binary detection

(defconst brush-mode--binary-sniff-min-bytes 64
  "Minimum inspected bytes before ratio-based binary detection.")

(defconst brush-mode--binary-sniff-step 256
  "Bytes between incremental ratio scans of a growing sniff window.")

(defconst brush-mode--binary-signatures
  (list
   (cons (unibyte-string #x25 ?P ?D ?F ?-) "PDF")
   (cons (unibyte-string #x89 ?P ?N ?G #x0d #x0a #x1a #x0a) "PNG")
   (cons (unibyte-string #xff #xd8 #xff) "JPEG")
   (cons (unibyte-string ?G ?I ?F ?8 ?7 ?a) "GIF")
   (cons (unibyte-string ?G ?I ?F ?8 ?9 ?a) "GIF")
   (cons (unibyte-string ?P ?K #x03 #x04) "ZIP")
   (cons (unibyte-string ?P ?K #x05 #x06) "ZIP")
   (cons (unibyte-string ?P ?K #x07 #x08) "ZIP")
   (cons (unibyte-string #x1f #x8b) "gzip")
   (cons (unibyte-string ?B ?Z ?h) "bzip2")
   (cons (unibyte-string #xfd ?7 ?z ?X ?Z #x00) "xz")
   (cons (unibyte-string #x28 #xb5 #x2f #xfd) "zstd")
   (cons (unibyte-string #x7f ?E ?L ?F) "ELF")
   (cons (unibyte-string #xcf #xfa #xed #xfe) "Mach-O")
   (cons (unibyte-string #xce #xfa #xed #xfe) "Mach-O")
   (cons (unibyte-string #xfe #xed #xfa #xcf) "Mach-O")
   (cons (unibyte-string #xfe #xed #xfa #xce) "Mach-O")
   (cons (unibyte-string ?R ?a ?r ?! #x1a #x07) "RAR")
   (cons (unibyte-string ?7 ?z #xbc #xaf #x27 #x1c) "7z")
   (cons (unibyte-string ?O ?g ?g ?S) "Ogg")
   (cons (unibyte-string ?f ?L ?a ?C) "FLAC")
   (cons (unibyte-string ?S ?Q ?L ?i ?t ?e ?\s ?f ?o ?r ?m ?a ?t ?\s ?3 #x00)
         "SQLite"))
  "Known binary signatures as (PREFIX . LABEL) pairs.")

(defun brush-mode--binary-signature (window)
  "Return the format label when WINDOW starts with a binary signature."
  (catch 'found
    (dolist (entry brush-mode--binary-signatures)
      (let ((signature (car entry)))
        (when (and (<= (length signature) (length window))
                   (string-prefix-p signature window))
          (throw 'found (cdr entry)))))
    nil))

(defun brush-mode--skip-escape-sequence (string index)
  "Return the index after the escape sequence in STRING at INDEX.
INDEX points just past the ESC byte."
  (let ((end (length string)))
    (if (>= index end)
        index
      (let ((next (aref string index)))
        (cond
         ((= next ?\[)
          (setq index (1+ index))
          (while (and (< index end)
                      (<= #x30 (aref string index) #x3f))
            (setq index (1+ index)))
          (while (and (< index end)
                      (<= #x20 (aref string index) #x2f))
            (setq index (1+ index)))
          (if (and (< index end)
                   (<= #x40 (aref string index) #x7e))
              (1+ index)
            index))
         ((= next ?\])
          (setq index (1+ index))
          (while (and (< index end)
                      (let ((byte (aref string index)))
                        (and (/= byte ?\a)
                             (or (>= byte #x20) (= byte ?\e))
                             (not (and (= byte ?\e)
                                       (< (1+ index) end)
                                       (= (aref string (1+ index)) ?\\))))))
            (setq index (1+ index)))
          (cond
           ((>= index end) index)
           ((= (aref string index) ?\a) (1+ index))
           ((and (= (aref string index) ?\e)
                 (< (1+ index) end)
                 (= (aref string (1+ index)) ?\\))
            (+ index 2))
           (t index)))
         (t
          (while (and (< index end)
                      (<= #x20 (aref string index) #x2f))
            (setq index (1+ index)))
          (if (and (< index end)
                   (<= #x30 (aref string index) #x7e))
              (1+ index)
            index)))))))

(defun brush-mode--utf8-sequence-length (string index)
  "Return the length of the UTF-8 sequence in STRING at INDEX.
Return `incomplete' when the available bytes are a valid prefix, or nil
when the bytes are invalid."
  (let* ((end (length string))
         (lead (aref string index))
         (need (cond
                ((and (>= lead #xc2) (<= lead #xdf)) 1)
                ((and (>= lead #xe0) (<= lead #xef)) 2)
                ((and (>= lead #xf0) (<= lead #xf4)) 3)
                (t nil))))
    (when need
      (let ((offset 1)
            (valid t)
            (incomplete nil))
        (while (and (<= offset need) valid (not incomplete))
          (let ((position (+ index offset)))
            (if (>= position end)
                (setq incomplete t)
              (let* ((byte (aref string position))
                     (low (cond
                           ((and (= offset 1) (= lead #xe0)) #xa0)
                           ((and (= offset 1) (= lead #xed)) #x80)
                           ((and (= offset 1) (= lead #xf0)) #x90)
                           ((and (= offset 1) (= lead #xf4)) #x80)
                           (t #x80)))
                     (high (cond
                            ((and (= offset 1) (= lead #xed)) #x9f)
                            ((and (= offset 1) (= lead #xf4)) #x8f)
                            (t #xbf))))
                (if (<= low byte high)
                    (setq offset (1+ offset))
                  (setq valid nil))))))
        (cond
         ((not valid) nil)
         (incomplete 'incomplete)
         (t (1+ need)))))))

(defun brush-mode--sniff-scan (string terminal)
  "Scan raw STRING bytes and return (NUL BAD SAMPLE).
Skip ANSI escape sequences.  When TERMINAL is nil, ignore a trailing
incomplete UTF-8 sequence."
  (let ((index 0)
        (end (length string))
        (bad 0)
        (sample 0)
        (nul (not (null (string-search (unibyte-string 0) string)))))
    (while (< index end)
      (let ((byte (aref string index)))
        (cond
         ((= byte 0)
          (setq nul t
                bad (1+ bad)
                sample (1+ sample)
                index (1+ index)))
         ((= byte ?\e)
          (setq index (brush-mode--skip-escape-sequence string (1+ index))))
         ((or (= byte ?\t) (= byte ?\n) (= byte ?\r)
              (= byte ?\f) (= byte ?\b))
          (setq sample (1+ sample)
                index (1+ index)))
         ((or (< byte #x20) (= byte #x7f))
          (setq bad (1+ bad)
                sample (1+ sample)
                index (1+ index)))
         ((< byte #x80)
          (setq sample (1+ sample)
                index (1+ index)))
         (t
          (let ((length (brush-mode--utf8-sequence-length string index)))
            (cond
             ((eq length 'incomplete)
              (if terminal
                  (let ((remaining (- end index)))
                    (setq bad (+ bad remaining)
                          sample (+ sample remaining)
                          index end))
                (setq index end)))
             ((null length)
              (setq bad (1+ bad)
                    sample (1+ sample)
                    index (1+ index)))
             (t
              (setq sample (+ sample length)
                    index (+ index length)))))))))
    (list nul bad sample)))

(defun brush-mode--sniff-classify (window terminal)
  "Classify raw bytes WINDOW and return (KIND LABEL).
TERMINAL non-nil means the stream has ended."
  (let ((label (brush-mode--binary-signature window)))
    (if label
        (list 'binary label)
      (pcase-let ((`(,nul ,bad ,sample)
                   (brush-mode--sniff-scan window terminal)))
        (cond
         (nul (list 'binary nil))
         ((= sample 0) (list 'unknown nil))
         ((and (not terminal)
               (< sample brush-mode--binary-sniff-min-bytes))
          (list 'unknown nil))
         ((> (/ (float bad) sample) brush-binary-control-ratio)
          (list 'binary nil))
         (t (list 'text nil)))))))

;;; Rows

(defvar-local brush-mode--session nil
  "The `brush-session' of the current buffer.")

(defvar-local brush-mode--auto-expanded (make-hash-table :test #'eql)
  "Execution ids that already received their initial auto-expansion.")

(defvar-local brush-mode--row-cache (make-hash-table :test #'eql)
  "Hash table mapping an execution id to its reusable row object.")

(defvar-local brush-mode--output-states (make-hash-table :test #'eql)
  "Hash table mapping an execution id to its output state.")

(defvar-local brush-mode--row-cache-settings nil
  "Output settings that the row cache was built with.")

(defvar-local brush-mode--closing nil
  "Non-nil while the brush buffer is being killed.")

(defvar-local brush-mode--paint-timer nil
  "Pending timer for the first paint of a running command.")

(defconst brush-mode--paint-delay 0.05
  "Seconds to wait before painting a command's running row.")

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

(defun brush-mode--output-state (execution)
  "Return the output state for EXECUTION, creating it when missing."
  (let* ((id (brush-execution-id execution))
         (state (gethash id brush-mode--output-states)))
    (unless state
      (setq state (brush-mode-output-state-create))
      (puthash id state brush-mode--output-states))
    state))

(defun brush-mode--output-state-pending (state stream)
  "Return STATE's pending text for STREAM."
  (if (eq stream 'stdout)
      (brush-mode-output-state-stdout-pending state)
    (brush-mode-output-state-stderr-pending state)))

(defun brush-mode--set-output-state-pending (state stream value)
  "Set STATE's pending text for STREAM to VALUE."
  (if (eq stream 'stdout)
      (setf (brush-mode-output-state-stdout-pending state) value)
    (setf (brush-mode-output-state-stderr-pending state) value)))

(defun brush-mode--output-state-sniff (state stream)
  "Return STATE's sniff state for STREAM."
  (if (eq stream 'stdout)
      (brush-mode-output-state-stdout-sniff state)
    (brush-mode-output-state-stderr-sniff state)))

(defun brush-mode--output-state-binary-p (state stream)
  "Return non-nil when STATE classified STREAM as binary."
  (eq (brush-mode-sniff-kind
       (brush-mode--output-state-sniff state stream))
      'binary))

(defun brush-mode--binary-summary-text (sniff)
  "Return the display text for binary stream SNIFF."
  (format "[binary output: %d bytes%s]"
          (brush-mode-sniff-bytes sniff)
          (if-let* ((label (brush-mode-sniff-label sniff)))
              (format ", %s" label)
            "")))

(defun brush-mode--output-state-count (state stream)
  "Return STATE's completed line count for STREAM."
  (if (eq stream 'stdout)
      (brush-mode-output-state-stdout-count state)
    (brush-mode-output-state-stderr-count state)))

(defun brush-mode--bump-output-state-count (state stream)
  "Increment and return STATE's completed line count for STREAM."
  (if (eq stream 'stdout)
      (setf (brush-mode-output-state-stdout-count state)
            (1+ (brush-mode-output-state-stdout-count state)))
    (setf (brush-mode-output-state-stderr-count state)
          (1+ (brush-mode-output-state-stderr-count state)))))

(defun brush-mode--push-output-line (state stream line)
  "Push into STATE the rendered text of STREAM's LINE when within the limit."
  (unless (brush-mode--output-state-binary-p state stream)
    (let ((count (brush-mode--bump-output-state-count state stream))
          (limit brush-output-line-limit))
      (when (or (null limit) (<= count limit))
        (push (cons stream (brush--clean-line line))
              (brush-mode-output-state-lines-reversed state))))))

(defun brush-mode--mark-stream-binary (state stream)
  "In STATE, hide STREAM's stored lines after binary detection."
  (setf (brush-mode-output-state-lines-reversed state)
        (cl-remove-if (lambda (line) (eq (car line) stream))
                      (brush-mode-output-state-lines-reversed state)))
  (brush-mode--set-output-state-pending state stream nil)
  (setf (brush-mode-output-state-pending-order state)
        (delq stream (brush-mode-output-state-pending-order state)))
  (if (eq stream 'stdout)
      (setf (brush-mode-output-state-stdout-count state) 0)
    (setf (brush-mode-output-state-stderr-count state) 0))
  (setf (brush-mode-output-state-dirty state) t))

(defun brush-mode--output-state-observe (state stream chunk)
  "Update STATE's sniff state for STREAM with raw CHUNK."
  (let ((sniff (brush-mode--output-state-sniff state stream)))
    (setf (brush-mode-sniff-bytes sniff)
          (+ (brush-mode-sniff-bytes sniff) (length chunk)))
    (unless (eq (brush-mode-sniff-kind sniff) 'binary)
      (cond
       ((string-search (unibyte-string 0) chunk)
        (setf (brush-mode-sniff-kind sniff) 'binary
              (brush-mode-sniff-label sniff) nil)
        (brush-mode--mark-stream-binary state stream))
       (t
        (let* ((old (brush-mode-sniff-window sniff))
               (limit brush-binary-sniff-bytes)
               (window (if (>= (length old) limit)
                           old
                         (let ((combined (concat old chunk)))
                           (if (> (length combined) limit)
                               (substring combined 0 limit)
                             combined)))))
          (setf (brush-mode-sniff-window sniff) window)
          (if-let* ((label (brush-mode--binary-signature window)))
              (progn
                (setf (brush-mode-sniff-kind sniff) 'binary
                      (brush-mode-sniff-label sniff) label)
                (brush-mode--mark-stream-binary state stream))
            (let ((length (length window))
                  (scanned (brush-mode-sniff-scanned sniff)))
              (when (and (>= length brush-mode--binary-sniff-min-bytes)
                         (or (< scanned brush-mode--binary-sniff-min-bytes)
                             (>= (- length scanned)
                                 brush-mode--binary-sniff-step)
                             (and (>= length limit) (< scanned limit))))
                (pcase-let ((`(,kind ,label)
                             (brush-mode--sniff-classify window nil)))
                  (setf (brush-mode-sniff-kind sniff) kind
                        (brush-mode-sniff-label sniff) label
                        (brush-mode-sniff-scanned sniff) length)
                  (when (eq kind 'binary)
                    (brush-mode--mark-stream-binary state stream))))))))))))

(defun brush-mode--output-state-finish-sniff (state)
  "Finish STATE's binary detection at stream end."
  (dolist (stream '(stdout stderr))
    (let ((sniff (brush-mode--output-state-sniff state stream)))
      (unless (eq (brush-mode-sniff-kind sniff) 'binary)
        (pcase-let ((`(,kind ,label)
                     (brush-mode--sniff-classify
                      (brush-mode-sniff-window sniff) t)))
          (setf (brush-mode-sniff-kind sniff) kind
                (brush-mode-sniff-label sniff) label)
          (when (eq kind 'binary)
            (brush-mode--mark-stream-binary state stream)))))))

(defun brush-mode--output-state-feed (state stream chunk)
  "Update STATE with raw output from STREAM: feed CHUNK into lines."
  (unless (string-empty-p chunk)
    (brush-mode--output-state-observe state stream chunk)
    (unless (brush-mode--output-state-binary-p state stream)
      (let* ((old (brush-mode--output-state-pending state stream))
             (order (brush-mode-output-state-pending-order state))
             (chunks (cons chunk old)))
        (if (null (string-search "\n" chunk))
            (progn
              (brush-mode--set-output-state-pending state stream chunks)
              (unless (memq stream order)
                (setf (brush-mode-output-state-pending-order state)
                      (append order (list stream)))))
          (let* ((combined (if (null old)
                               chunk
                             (apply #'concat (reverse chunks))))
                 (start 0)
                 (newline (string-search "\n" combined)))
            (while newline
              (brush-mode--push-output-line
               state stream (substring combined start newline))
              (setq start (1+ newline)
                    newline (string-search "\n" combined start)))
            (let ((pending (if (< start (length combined))
                               (substring combined start)
                             "")))
              (if (string-empty-p pending)
                  (progn
                    (brush-mode--set-output-state-pending state stream nil)
                    (setf (brush-mode-output-state-pending-order state)
                          (delq stream
                                (brush-mode-output-state-pending-order state))))
                (brush-mode--set-output-state-pending
                 state stream (list pending))
                (unless (memq stream
                              (brush-mode-output-state-pending-order state))
                  (setf (brush-mode-output-state-pending-order state)
                        (append (brush-mode-output-state-pending-order state)
                                (list stream))))))))))))

(defun brush-mode--output-state-flush (state)
  "Flush STATE's pending partial lines in start order."
  (dolist (stream (brush-mode-output-state-pending-order state))
    (unless (brush-mode--output-state-binary-p state stream)
      (let ((pending (brush-mode--output-state-pending state stream)))
        (when pending
          (brush-mode--push-output-line
           state stream (apply #'concat (reverse pending)))))))
  (setf (brush-mode-output-state-stdout-pending state) nil
        (brush-mode-output-state-stderr-pending state) nil
        (brush-mode-output-state-pending-order state) nil))

(defun brush-mode--update-output-state (execution)
  "Consume EXECUTION's new output chunks and return its state."
  (let* ((state (brush-mode--output-state execution))
         (head (brush-execution-output-reversed execution))
         (cursor head)
         (current (brush-execution-state execution))
         (events nil))
    (while (not (eq cursor (brush-mode-output-state-tail state)))
      (push (car cursor) events)
      (setq cursor (cdr cursor)))
    (setf (brush-mode-output-state-tail state) head)
    (unless (eq current (brush-mode-output-state-execution-state state))
      (setf (brush-mode-output-state-execution-state state) current
            (brush-mode-output-state-dirty state) t))
    (when events
      (setf (brush-mode-output-state-dirty state) t)
      (dolist (event events)
        (brush-mode--output-state-feed state (car event) (cdr event))))
    (when (and (not (brush-mode-output-state-terminal state))
               (not (memq (brush-execution-state execution)
                          '(queued running))))
      (brush-mode--output-state-finish-sniff state)
      (brush-mode--output-state-flush state)
      (setf (brush-mode-output-state-terminal state) t
            (brush-mode-output-state-dirty state) t))
    state))

(defun brush-mode--output-rows (execution)
  "Return the child rows of EXECUTION."
  (let* ((state (brush-mode--update-output-state execution))
         (id (brush-execution-id execution))
         (lines (reverse (brush-mode-output-state-lines-reversed state)))
         (limit brush-output-line-limit)
         (seen (list (cons 'stdout 0) (cons 'stderr 0)))
         (rows nil))
    (dolist (line lines)
      (let* ((stream (car line))
             (cell (assq stream seen))
             (index (cdr cell)))
        (when (or (null limit) (< index limit))
          (push (brush-output-row-create
                 :key (list 'output id stream index)
                 :stream (symbol-name stream)
                 :text (cdr line))
                rows))
        (setcdr cell (1+ index))))
    (dolist (stream '(stdout stderr))
      (let ((sniff (brush-mode--output-state-sniff state stream))
            (count (brush-mode--output-state-count state stream)))
        (cond
         ((eq (brush-mode-sniff-kind sniff) 'binary)
          (push (brush-output-row-create
                 :key (list 'output id stream 'binary)
                 :stream (symbol-name stream)
                 :text (brush-mode--binary-summary-text sniff))
                rows))
         ((and limit (> count limit))
          (push (brush-output-row-create
                 :key (list 'output id stream 'more)
                 :stream (symbol-name stream)
                 :text (format "... %d more lines (press d for full output)"
                               (- count limit)))
                rows)))))
    (when (and (null rows)
               (eq (brush-execution-state execution) 'running))
      (push (brush-output-row-create
             :key (list 'output id 'running)
             :stream "running"
             :text "")
            rows))
    (nreverse rows)))

(cl-defmethod list-row-cells ((row brush-execution-row) _columns)
  "Return the table cells of EXECUTION ROW."
  (let* ((execution (brush-execution-row-execution row))
         (state (brush-execution-state execution)))
    (vector (brush--execution-time execution)
            (if (memq state '(queued running))
                ""
              (brush-mode--execution-status-text execution))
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

(defun brush-mode--detail-output (state stream raw)
  "Using STATE, return STREAM's detail text from RAW output."
  (let ((sniff (and state (brush-mode--output-state-sniff state stream))))
    (if (and sniff (eq (brush-mode-sniff-kind sniff) 'binary))
        (brush-mode--binary-summary-text sniff)
      (brush--clean-output raw))))

(cl-defmethod list-row-details ((row brush-execution-row))
  "Return the detail map of EXECUTION ROW."
  (let* ((execution (brush-execution-row-execution row))
         (state (brush-mode--update-output-state execution))
         (entries
          (list (cons "Time" (brush--execution-time execution))
                (cons "Command" (brush-execution-command execution))
                (cons "Status"
                      (brush-mode--execution-status-text execution))))
         (stdout (brush-mode--detail-output state 'stdout
                                           (brush-execution-stdout execution)))
         (stderr (brush-mode--detail-output state 'stderr
                                           (brush-execution-stderr execution))))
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
      '(("Time" . shadow) ("Command" . brush-stderr))
    '(("Time" . shadow))))

(defun brush-mode--output-display-text (row)
  "Return the plain text shown for OUTPUT ROW."
  (if (equal (brush-output-row-stream row) "running")
      "running"
    (brush-output-row-text row)))

(defun brush-mode--output-display-face (row)
  "Return the face of OUTPUT ROW, or nil."
  (pcase (brush-output-row-stream row)
    ("stderr" 'brush-stderr)
    ("running" 'shadow)
    (_ nil)))

(defun brush-mode--print-output-entry (row entry columns)
  "Print OUTPUT ROW for ENTRY with COLUMNS as one plain line.
Attach the list-mode properties afterwards."
  (let ((start (point))
        (text (brush-mode--output-display-text row))
        (face (brush-mode--output-display-face row)))
    (insert (if face (propertize text 'face face) text) ?\n)
    (add-text-properties start (point)
                         (list 'tabulated-list-id (list-row-key row)
                               'tabulated-list-entry columns
                               'list-mode-row row
                               'list-mode-depth (nth 1 entry)
                               'list-mode-parent (nth 2 entry)
                               'list-mode-key-path (nth 3 entry)))
    (when-let* ((help (list-row-help-echo row)))
      (add-text-properties start (point) (list 'help-echo help)))))

(defun brush-mode--print-entry (print-entry id columns)
  "Print PRINT-ENTRY for ID with COLUMNS, plain for brush output rows."
  (let* ((entry (and (hash-table-p list-mode--entry-by-key)
                     (gethash id list-mode--entry-by-key)))
         (row (nth 0 entry)))
    (if (brush-output-row-p row)
        (brush-mode--print-output-entry row entry columns)
      (funcall print-entry id columns))))

;; `list-mode' prints every row through columns, and the partial renderer
;; calls its entry printer directly, so wrap it to cover both paths.
(advice-add 'list-mode--print-entry :around #'brush-mode--print-entry)

(defun brush-mode--sync-execution-row (row execution)
  "Give ROW the child rows and initial expansion of EXECUTION."
  (let* ((id (brush-execution-id execution))
         (state (brush-mode--update-output-state execution)))
    (when (brush-mode-output-state-dirty state)
      (setf (brush-mode-output-state-dirty state) nil)
      (let ((children (brush-mode--output-rows execution)))
        (if children
            (progn
              (setf (list-row-child-rows row) children
                    (list-row-expandable row) t)
              (unless (gethash id brush-mode--auto-expanded)
                (puthash id t brush-mode--auto-expanded)
                (setf (list-row-expanded row) t)))
          (setf (list-row-child-rows row) nil
                (list-row-expandable row) nil
                (list-row-expanded row) nil)))))
  row)

(defun brush-mode--execution-row (execution)
  "Return the cached row object for EXECUTION."
  (let* ((id (brush-execution-id execution))
         (row (gethash id brush-mode--row-cache)))
    (unless row
      (setq row (brush-execution-row-create
                 :key id
                 :execution execution))
      (puthash id row brush-mode--row-cache))
    (brush-mode--sync-execution-row row execution)))

(defun brush-mode--rows ()
  "Return the top-level table rows of the current session."
  (let ((settings (list brush-output-line-limit tab-width
                        brush-binary-sniff-bytes
                        brush-binary-control-ratio)))
    (unless (equal settings brush-mode--row-cache-settings)
      (setq-local brush-mode--row-cache-settings settings)
      (setq-local brush-mode--row-cache (make-hash-table :test #'eql))
      (setq-local brush-mode--output-states (make-hash-table :test #'eql)))
    (let ((rows nil))
      (when brush-mode--session
        (dolist (execution (brush-session-executions brush-mode--session))
          (push (brush-mode--execution-row execution) rows)))
      (nreverse rows))))

;;; Prompt

(defun brush-mode--session-live-p ()
  "Return non-nil when the brush session still has a shell handle."
  (and brush-mode--session
       (brush-session-handle brush-mode--session)
       t))

(defun brush-mode--prompt-directory (cwd)
  "Return CWD shortened for the prompt."
  (let ((directory (abbreviate-file-name cwd)))
    (if (fboundp 'tired-shorten-path)
        (tired-shorten-path directory)
      directory)))

(defun brush-mode--prompt-prefix ()
  "Return the read-only prompt prefix."
  (let ((cwd (and brush-mode--session
                  (brush-session-cwd brush-mode--session))))
    (if (and (stringp cwd) (not (string-empty-p cwd)))
        (concat (propertize (brush-mode--prompt-directory cwd)
                            'face 'dired-directory)
                " $ ")
      "$ ")))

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

(defun brush-mode--sync-default-directory ()
  "Set `default-directory' to the session's working directory."
  (let ((cwd (and brush-mode--session
                  (brush-session-cwd brush-mode--session))))
    (when (and (stringp cwd) (not (string-empty-p cwd)))
      (setq-local default-directory (file-name-as-directory cwd)))))

(defun brush-mode--refresh ()
  "Render the current session rows and prompt again."
  (unless brush-mode--closing
    (brush-mode--sync-default-directory)
    (let ((rows (brush-mode--rows)))
      (if (equal rows list-mode-rows)
          (list-mode-reprint)
        (list-mode-set-rows rows)))))

(defun brush-mode--find-directory (directory)
  "Change the brush session to DIRECTORY and return the brush buffer.
Return nil when the session is closed or busy, or DIRECTORY is remote,
so `find-file' continues to its normal directory handler."
  (let ((directory (expand-file-name directory)))
    (when (and (brush-mode--session-live-p)
               (not (brush-session-busy-p brush-mode--session))
               (not (file-remote-p directory)))
      (unwind-protect
          (brush-session-chdir brush-mode--session directory)
        (brush-mode--refresh))
      (current-buffer))))

(defun brush-mode--skip-save ()
  "Treat the brush buffer as saved without writing a file."
  (set-buffer-modified-p nil)
  t)

(defun brush-mode--recall-command (command)
  "Put COMMAND into the prompt for editing without executing it."
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (list-mode-prompt-set-input (or command "")))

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
          (if (brush-session-busy-p brush-mode--session)
              (brush-mode--schedule-paint)
            (brush-mode--cancel-paint-timer)
            (brush-mode--refresh)))))))

;;; Commands

;;;###autoload
(defun brush-jump ()
  "Change the current brush session to its parent directory."
  (declare (modes brush-mode))
  (interactive)
  (unless (derived-mode-p 'brush-mode)
    (user-error "Not in a brush buffer"))
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (let ((parent (file-name-parent-directory
                 (brush-session-cwd brush-mode--session))))
    (unless parent
      (user-error "Already at the root directory"))
    (unwind-protect
        (brush-session-chdir brush-mode--session parent)
      (brush-mode--refresh))))

;;;###autoload
(defun brush-undo-jump ()
  "Undo the current brush session's most recent directory change."
  (declare (modes brush-mode))
  (interactive)
  (unless (derived-mode-p 'brush-mode)
    (user-error "Not in a brush buffer"))
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (unwind-protect
      (brush-session-undo-chdir brush-mode--session)
    (brush-mode--refresh)))

(defun brush-mode--submit-input (command)
  "Submit COMMAND from the prompt to the session."
  (unless (brush-mode--session-live-p)
    (user-error "Brush session is closed"))
  (unless (string-blank-p command)
    (let ((session brush-mode--session)
          (buffer (current-buffer)))
      (list-mode-prompt-set-input "")
      (list-mode-prompt-add-history command)
      (let ((callback (brush-mode--run-callback buffer)))
        (brush-session-run-async session command callback callback))
      (when (brush-session-busy-p session)
        (brush-mode--schedule-paint)))))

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
    (setq-local brush-mode--auto-expanded (make-hash-table :test #'eql))
    (setq-local brush-mode--row-cache (make-hash-table :test #'eql))
    (setq-local brush-mode--output-states (make-hash-table :test #'eql))
    (setq-local brush-mode--row-cache-settings nil)
    (list-mode-prompt-clear-history)
    (brush-mode--refresh)
    (list-mode-prompt-set-input "")
    t))

;;; Keymaps

(defvar-keymap brush-mode-map
  :doc "Keymap of `brush-mode'."
  :parent list-mode-map
  "C-c C-c" #'brush-cancel
  "C-c C-u" #'brush-undo-jump
  "<remap> <dired-jump>" #'brush-jump
  "<remap> <tired-jump>" #'brush-jump)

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
  (setq-local list-mode-columns
              (vector '("Time" 8 nil :face brush-date :min-width 8)
                      (list (propertize "?" 'help-echo "Status") 1 nil)
                      '("Command" 0 nil)))
  (setq-local list-mode-indent 1)
  (setq-local list-mode-default-sort-key nil)
  (setq-local list-mode-refresh-function #'brush-mode--refresh)
  (setq-local revert-buffer-function #'brush-revert)
  (setq-local brush-mode--session (brush-session-start default-directory))
  (setq-local brush-mode--auto-expanded (make-hash-table :test #'eql))
  (setq-local brush-mode--row-cache (make-hash-table :test #'eql))
  (setq-local brush-mode--output-states (make-hash-table :test #'eql))
  (setq-local brush-mode--row-cache-settings nil)
  (setq-local brush-mode--closing nil)
  (setq-local brush-mode--paint-timer nil)
  (setq-local find-directory-functions
              (cons #'brush-mode--find-directory find-directory-functions))
  ;; The parent hook runs after the body, so the brush hook disables
  ;; `list-mode-evil-mode' after it and the optional brush-evil layer
  ;; installs its own bindings.
  (add-hook 'brush-mode-hook #'brush-mode--disable-parent-evil nil t)
  (add-hook 'kill-buffer-hook #'brush-mode--kill-buffer nil t)
  (add-hook 'write-contents-functions #'brush-mode--skip-save nil t)
  (setq-local list-mode-prompt-prefix-function
              #'brush-mode--prompt-prefix)
  (setq-local list-mode-prompt-submit-function
              #'brush-mode--submit-input)
  (setq-local list-mode-prompt-enabled-function
              #'brush-mode--session-live-p)
  (setq-local list-mode-prompt-disabled-text "[session ended]")
  (list-mode-init)
  (list-mode-prompt-mode 1)
  (visual-line-mode 1)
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
