;;; brush.el --- Drive persistent brush shell sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; Created: December 22, 2026
;; Version: 0.1.0
;; Homepage: https://github.com/nagy/emacs-brush
;; Package-Requires: ((emacs "31.1") (list-mode "0.2.0"))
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

;; Drive a persistent brush shell from Emacs.  `brush-session-start'
;; creates a clean non-interactive shell with the standard Bash builtins;
;; `brush-session-run' runs shell source in it and returns a
;; `brush-execution' while keeping variables, functions and the working
;; directory for the next call.  `brush-session-run-async' runs shell
;; source on the worker runtime, keeps the session's commands in a FIFO
;; queue, and calls its callback on completion.  `brush-session-close'
;; releases the native handle explicitly, and the garbage collector
;; drops it too.
;;
;; A `brush-session' is a `seq.el' sequence of its executions, oldest
;; first.  Each `brush-execution' is a read-only `map.el' map with the
;; keys `command', `stdout', `stderr' and `status'.
;;
;; `brush-core' is the native dynamic module; it must be on `load-path'
;; as `brush-core.so'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'brush-core)

(defgroup brush nil
  "Drive brush shell sessions from Emacs."
  :group 'tools
  :prefix "brush-")

(declare-function brush-core-session-start "ext:brush-core" ())
(declare-function brush-core-session-start-in "ext:brush-core" (directory))
(declare-function brush-core-session-run "ext:brush-core" (session command))
(declare-function brush-core-session-run-async "ext:brush-core" (session command))
(declare-function brush-core-session-set-notifier "ext:brush-core" (session process))
(declare-function brush-core-session-poll "ext:brush-core" (session))
(declare-function brush-core-session-take-output "ext:brush-core" (session))
(declare-function brush-core-session-cancel "ext:brush-core" (session))
(declare-function brush-core-session-cwd "ext:brush-core" (session))
(declare-function brush-core-session-set-cwd "ext:brush-core" (session directory))
(declare-function brush-core-session-close "ext:brush-core" (session))

(cl-defstruct (brush-execution (:conc-name brush-execution-))
  "The command, output and exit status of one shell execution.
ID is unique in its session.  STATE is one of `queued', `running',
`done', `cancelled' or `error'.  STARTED and FINISHED are float
times, and ERROR holds the message of a failed run.  OUTPUT-REVERSED
holds the streamed output chunks, newest first."
  command stdout stderr status id state started finished error
  (output-reversed nil))

(cl-defstruct (brush-job (:conc-name brush-job-))
  "One queued async execution and the callback that receives it."
  execution callback update-callback)

(cl-defstruct (brush-session (:conc-name brush-session-))
  "A live brush shell handle and its recorded executions."
  handle
  (executions-reversed nil)
  (next-id 0)
  (queue nil)
  (current nil)
  (notifier nil)
  (notifier-finalizer nil)
  (cwd nil)
  (cwd-history nil))

(defun brush-session-executions (session)
  "Return SESSION's executions, oldest first."
  (reverse (brush-session-executions-reversed session)))

(defun brush-execution-output (execution)
  "Return EXECUTION's output chunks, oldest first.
Each chunk is a cons of STREAM, either `stdout' or `stderr', and a
unibyte string of bytes as they arrived."
  (reverse (brush-execution-output-reversed execution)))

(defun brush--map-elt-by-test (key map default testfn)
  "Find KEY in MAP, returning DEFAULT when absent, comparing keys with TESTFN."
  (catch 'brush--found
    (map-do (lambda (candidate value)
              (when (funcall testfn candidate key)
                (throw 'brush--found value)))
            map)
    default))

(cl-defmethod mapp ((_execution brush-execution))
  "Return non-nil because `brush-execution' instances are maps."
  t)

(cl-defmethod map-do (function (execution brush-execution))
  "Call FUNCTION on each key-value pair of EXECUTION."
  (funcall function 'command (brush-execution-command execution))
  (funcall function 'stdout (brush-execution-stdout execution))
  (funcall function 'stderr (brush-execution-stderr execution))
  (funcall function 'status (brush-execution-status execution))
  nil)

(cl-defmethod map-elt ((execution brush-execution) key &optional default testfn)
  "Return EXECUTION's value for KEY, or DEFAULT when absent.
With TESTFN, compare keys using TESTFN instead of the fast slot lookup."
  (if testfn
      (brush--map-elt-by-test key execution default testfn)
    (pcase key
      ('command (brush-execution-command execution))
      ('stdout (brush-execution-stdout execution))
      ('stderr (brush-execution-stderr execution))
      ('status (brush-execution-status execution))
      (_ default))))

(cl-defmethod map-put! ((_execution brush-execution) key _value &optional _testfn)
  "Signal a user error when KEY is written: `brush-execution' maps are read-only."
  (user-error "Cannot write key %S to brush-execution" key))

(cl-defmethod map-delete ((_execution brush-execution) key)
  "Signal a user error: KEY cannot be deleted from `brush-execution'."
  (user-error "Cannot delete key %S from brush-execution" key))

(cl-defmethod map-copy ((execution brush-execution))
  "Return a shallow copy of EXECUTION."
  (copy-brush-execution execution))

(cl-defmethod seqp ((_session brush-session))
  "Return non-nil because `brush-session' instances are sequences."
  t)

(cl-defmethod seq-length ((session brush-session))
  "Return the number of executions recorded in SESSION."
  (length (brush-session-executions-reversed session)))

(cl-defmethod seq-elt ((session brush-session) n)
  "Return SESSION's execution N, or nil when out of range."
  (let ((executions (brush-session-executions-reversed session)))
    (when (and (integerp n) (>= n 0) (< n (length executions)))
      (nth (- (length executions) n 1) executions))))

(cl-defmethod seq-do (function (session brush-session))
  "Call FUNCTION on each execution recorded in SESSION."
  (mapc function (brush-session-executions session))
  session)

(cl-defmethod seq-subseq ((session brush-session) start &optional end)
  "Return SESSION's executions from START to END as a list."
  (seq-subseq (brush-session-executions session) start end))

(cl-defmethod seq-take ((session brush-session) n)
  "Return SESSION's first N executions as a list."
  (seq-take (brush-session-executions session) n))

(cl-defmethod seq-drop ((session brush-session) n)
  "Return SESSION's executions after the first N as a list."
  (seq-drop (brush-session-executions session) n))

(cl-defmethod seq-take-while (pred (session brush-session))
  "Using PRED to select leading executions, return the prefix of SESSION as a list."
  (seq-take-while pred (brush-session-executions session)))

(cl-defmethod seq-drop-while (pred (session brush-session))
  "Using PRED to skip leading executions, return the rest of SESSION as a list."
  (seq-drop-while pred (brush-session-executions session)))

(cl-defmethod seq-remove-at-position ((session brush-session) n)
  "Return SESSION's executions without the one at position N."
  (seq-remove-at-position (brush-session-executions session) n))

(cl-defmethod seq-reverse ((session brush-session))
  "Return SESSION's executions in reverse order as a list."
  (seq-reverse (brush-session-executions session)))

(cl-defmethod seq-sort (pred (session brush-session))
  "Using PRED, sort SESSION's executions and return them as a list."
  (seq-sort pred (brush-session-executions session)))

(cl-defmethod seq-copy ((session brush-session))
  "Return a snapshot of SESSION's executions as a list."
  (brush-session-executions session))

(cl-defmethod seq-into-sequence ((session brush-session))
  "Return SESSION's executions as a list."
  (seq-into-sequence (brush-session-executions session)))

(cl-defmethod seq-into ((session brush-session) target)
  "Return SESSION's executions converted to TARGET."
  (seq-into (brush-session-executions session) target))

(defvar brush--notifiers (make-hash-table :test #'eq :weakness 'value)
  "Map completion notification processes to their sessions.")

(defun brush--notifier-filter (process _output)
  "Collect the session behind notification PROCESS."
  (when-let* ((session (gethash process brush--notifiers)))
    (brush--poll session)))

(defun brush--notifier-sentinel (process _event)
  "Replace PROCESS when SESSION's notification pipe closes unexpectedly."
  (unless (process-live-p process)
    (when-let* ((session (gethash process brush--notifiers)))
      (remhash process brush--notifiers)
      (when (eq process (brush-session-notifier session))
        (setf (brush-session-notifier session) nil
              (brush-session-notifier-finalizer session) nil)
        (when (brush-session-handle session)
          (condition-case err
              (brush--install-notifier session)
            (error
             (message "Brush notifier failed: %s"
                      (error-message-string err)))))
        (brush--poll session)))))

(defun brush--close-notifier (session)
  "Delete SESSION's completion notification pipe process."
  (when-let* ((process (brush-session-notifier session)))
    (setf (brush-session-notifier session) nil
          (brush-session-notifier-finalizer session) nil)
    (remhash process brush--notifiers)
    (when (process-live-p process)
      (delete-process process))))

(defun brush--install-notifier (session)
  "Create SESSION's completion notification pipe process."
  (let ((process
         (make-pipe-process
          :name "brush-notify"
          :buffer nil
          :noquery t
          :coding 'binary
          :filter #'brush--notifier-filter
          :sentinel #'brush--notifier-sentinel)))
    (condition-case err
        (brush-core-session-set-notifier (brush-session-handle session)
                                         process)
      (error
       (delete-process process)
       (signal (car err) (cdr err))))
    (puthash process session brush--notifiers)
    (setf (brush-session-notifier session) process
          (brush-session-notifier-finalizer session)
          (make-finalizer
           (lambda ()
             (remhash process brush--notifiers)
             (when (process-live-p process)
               (delete-process process)))))))

(defun brush-session-start (&optional directory)
  "Start a new brush shell session and return it.
DIRECTORY is the initial working directory, defaulting to the
current buffer's `default-directory'."
  (let* ((directory (or directory default-directory))
         (handle (brush-core-session-start-in
                  (and (stringp directory)
                       (not (string-empty-p directory))
                       (directory-file-name
                        (expand-file-name directory)))))
         (session (make-brush-session :handle handle)))
    (setf (brush-session-cwd session)
          (condition-case nil
              (brush-core-session-cwd handle)
            (error nil)))
    (brush--install-notifier session)
    session))

(defun brush-session-busy-p (session)
  "Return non-nil when SESSION has an active or queued async execution."
  (and (or (brush-session-current session)
           (brush-session-queue session))
       t))

(defun brush--same-directory-p (first second)
  "Return non-nil when FIRST and SECOND name the same directory."
  (and (stringp first)
       (stringp second)
       (or (equal first second)
           (condition-case nil
               (equal (file-name-as-directory (file-truename first))
                      (file-name-as-directory (file-truename second)))
             (error nil)))))

(defun brush--update-cwd (session handle &optional keep-history)
  "Update SESSION's working directory from native HANDLE.
Clear SESSION's recorded directory history when the shell changed the
working directory itself, unless KEEP-HISTORY is non-nil."
  (condition-case nil
      (let ((previous (brush-session-cwd session))
            (current (brush-core-session-cwd handle)))
        (when (stringp current)
          (unless (or keep-history
                      (brush--same-directory-p previous current))
            (setf (brush-session-cwd-history session) nil))
          (setf (brush-session-cwd session) current)))
    (error nil)))

(defun brush--session-apply-chdir (session directory)
  "Set SESSION's working directory to DIRECTORY without recording it."
  (unwind-protect
      (brush-core-session-set-cwd (brush-session-handle session)
                                  directory)
    (brush--update-cwd session (brush-session-handle session) t)))

(defun brush-session-chdir (session directory)
  "Change SESSION's working directory to DIRECTORY and return it.
Record the directory left behind for `brush-session-undo-chdir'.
Signal `user-error' when SESSION is closed or busy."
  (unless (brush-session-handle session)
    (user-error "Brush session is closed"))
  (when (brush-session-busy-p session)
    (user-error "Brush session is busy"))
  (let ((previous (brush-session-cwd session)))
    (unwind-protect
        (brush--session-apply-chdir session directory)
      (let ((current (brush-session-cwd session)))
        (when (and (stringp previous)
                   (stringp current)
                   (not (brush--same-directory-p previous current)))
          (push previous (brush-session-cwd-history session)))))))

(defun brush-session-undo-chdir (session)
  "Undo SESSION's most recent recorded directory change and return it.
Signal `user-error' when SESSION is closed or busy, or when there is
no recorded directory change to undo."
  (unless (brush-session-handle session)
    (user-error "Brush session is closed"))
  (when (brush-session-busy-p session)
    (user-error "Brush session is busy"))
  (let ((history (brush-session-cwd-history session)))
    (unless history
      (user-error "No previous directory"))
    (let ((previous (brush-session-cwd session))
          (applied nil))
      (unwind-protect
          (prog1 (brush--session-apply-chdir session (car history))
            (setq applied t))
        (when (or applied
                  (not (brush--same-directory-p
                        previous (brush-session-cwd session))))
          (setf (brush-session-cwd-history session) (cdr history)))))))

(defun brush--next-id (session)
  "Return SESSION's next execution id and advance its counter."
  (let ((id (brush-session-next-id session)))
    (setf (brush-session-next-id session) (1+ id))
    id))

(defun brush--mark-cancelled (execution)
  "Mark EXECUTION as cancelled and record its finish time."
  (setf (brush-execution-state execution) 'cancelled
        (brush-execution-finished execution) (float-time)))

(defun brush--call-callback (job)
  "Call JOB's callback with its execution, reporting callback errors."
  (let ((callback (brush-job-callback job)))
    (when (functionp callback)
      (condition-case err
          (funcall callback (brush-job-execution job))
        (error
         (message "Brush callback failed: %s" (error-message-string err)))))))

(defun brush--call-update-callback (job)
  "Call JOB's update callback with its execution, reporting errors."
  (let ((callback (brush-job-update-callback job)))
    (when (functionp callback)
      (condition-case err
          (funcall callback (brush-job-execution job))
        (error
         (message "Brush update callback failed: %s"
                  (error-message-string err)))))))

(defun brush--append-output (execution events)
  "Append to EXECUTION the output EVENTS."
  (dolist (event events)
    (push (cons (car event) (cadr event))
          (brush-execution-output-reversed execution))))

(defun brush--append-final-output (execution)
  "Append missing final output to EXECUTION's streamed output events.
The completion notification can race with the last output poll, leaving
the tail of STDOUT or STDERR only in the final result."
  (let ((recorded (make-hash-table :test #'eq)))
    (dolist (event (brush-execution-output execution))
      (let ((stream (car event)))
        (puthash stream
                 (concat (gethash stream recorded "") (cdr event))
                 recorded)))
    (dolist (entry (list (cons 'stdout (brush-execution-stdout execution))
                         (cons 'stderr (brush-execution-stderr execution))))
      (let* ((stream (car entry))
             (final (cdr entry))
             (seen (gethash stream recorded "")))
        (when (and (stringp final)
                   (string-prefix-p seen final)
                   (< (length seen) (length final)))
          (push (cons stream (substring final (length seen)))
                (brush-execution-output-reversed execution)))))))

(defun brush--cancel-pending (session)
  "Cancel SESSION's active and queued jobs and call their callbacks."
  (let ((jobs nil))
    (when-let* ((current (brush-session-current session)))
      (setf (brush-session-current session) nil)
      (brush--mark-cancelled (brush-job-execution current))
      (push current jobs))
    (let ((queued (brush-session-queue session)))
      (setf (brush-session-queue session) nil)
      (dolist (job queued)
        (brush--mark-cancelled (brush-job-execution job))
        (push job jobs)))
    (dolist (job (nreverse jobs))
      (brush--call-callback job))))

(defun brush--start-next (session)
  "Start SESSION's next queued job when none is active."
  (when (and (null (brush-session-current session))
             (brush-session-queue session))
    (if (not (brush-session-handle session))
        (brush--cancel-pending session)
      (let ((job (car (brush-session-queue session))))
        (setf (brush-session-queue session)
              (cdr (brush-session-queue session)))
        (setf (brush-session-current session) job)
        (let ((execution (brush-job-execution job)))
          (setf (brush-execution-state execution) 'running
                (brush-execution-started execution) (float-time))
          (condition-case err
              (brush-core-session-run-async
               (brush-session-handle session)
               (brush-execution-command execution))
            (error
             (setf (brush-execution-state execution) 'error
                   (brush-execution-error execution) (error-message-string err)
                   (brush-execution-finished execution) (float-time))
             (setf (brush-session-current session) nil)
             (brush--call-callback job)
             (brush--start-next session))))))))

(defun brush--poll (session)
  "Collect SESSION's active async output and outcome and advance its queue."
  (when-let* ((job (brush-session-current session))
              (handle (brush-session-handle session)))
    (let ((events (condition-case nil
                      (brush-core-session-take-output handle)
                    (error nil))))
      (when events
        (brush--append-output (brush-job-execution job) events)
        (brush--call-update-callback job)))
    (when (and (eq job (brush-session-current session))
               (eq handle (brush-session-handle session)))
      (let* ((answer (condition-case err
                         (list 'ok (brush-core-session-poll handle))
                       (error (list 'error (error-message-string err)))))
             (kind (car answer))
             (value (cadr answer)))
        (cond
         ((eq kind 'error)
          (let ((execution (brush-job-execution job)))
            (setf (brush-execution-state execution) 'error
                  (brush-execution-error execution) value
                  (brush-execution-finished execution) (float-time))
            (brush--update-cwd session handle)
            (setf (brush-session-current session) nil)
            (brush--start-next session)
            (brush--call-callback job)))
         ((null value) nil)
         ((eq value 'cancelled)
          (brush--mark-cancelled (brush-job-execution job))
          (brush--update-cwd session handle)
          (setf (brush-session-current session) nil)
          (brush--start-next session)
          (brush--call-callback job))
         ((consp value)
          (pcase-let ((`(,stdout ,stderr ,status ,exited) value))
            (let ((execution (brush-job-execution job)))
              (setf (brush-execution-stdout execution) stdout
                    (brush-execution-stderr execution) stderr
                    (brush-execution-status execution) status
                    (brush-execution-state execution) 'done
                    (brush-execution-finished execution) (float-time))
              (brush--append-final-output execution)
              (setf (brush-session-current session) nil)
              (if exited
                  (let ((queued (brush-session-queue session)))
                    (setf (brush-session-handle session) nil
                          (brush-session-queue session) nil)
                    (brush--close-notifier session)
                    (dolist (queued-job queued)
                      (brush--mark-cancelled (brush-job-execution queued-job)))
                    (brush--call-callback job)
                    (dolist (queued-job queued)
                      (brush--call-callback queued-job)))
                (brush--update-cwd session handle)
                (brush--start-next session)
                (brush--call-callback job))))))))))

(defun brush-session-close (session)
  "Close SESSION's shell and release its native handle.
The recorded executions stay readable, and closing SESSION again does
nothing.  Any active or queued async executions become cancelled and
receive their callbacks."
  (when-let* ((handle (brush-session-handle session)))
    (when (brush-session-current session)
      (ignore-errors (brush-core-session-cancel handle)))
    (ignore-errors (brush-core-session-close handle))
    (setf (brush-session-handle session) nil))
  (brush--close-notifier session)
  (brush--cancel-pending session)
  nil)

(defun brush-session-cancel (session)
  "Cancel SESSION's active async execution and queued executions.
Queued executions become `cancelled' immediately and receive their
callbacks; the active execution becomes `cancelled' when its worker
reports the cancellation."
  (unless (brush-session-handle session)
    (user-error "Brush session is closed"))
  (let ((active (brush-session-current session))
        (queued (brush-session-queue session)))
    (when active
      (ignore-errors
        (brush-core-session-cancel (brush-session-handle session))))
    (setf (brush-session-queue session) nil)
    (dolist (job queued)
      (brush--mark-cancelled (brush-job-execution job)))
    (dolist (job queued)
      (brush--call-callback job))
    (and (or active (consp queued)) t)))

(defun brush-session-run (session command)
  "In SESSION, run shell source COMMAND and return its `brush-execution'.
The execution is appended to SESSION's history even when the command
fails with a non-zero status.  Signal `user-error' when SESSION has
an active or queued async execution."
  (let ((handle (brush-session-handle session)))
    (unless handle
      (user-error "Brush session is closed"))
    (when (brush-session-busy-p session)
      (user-error "Brush session is busy"))
    (let ((execution (make-brush-execution
                      :command command
                      :id (brush--next-id session)
                      :state 'running
                      :started (float-time))))
      (pcase-let ((`(,stdout ,stderr ,status ,exited)
                   (brush-core-session-run handle command)))
        (setf (brush-execution-stdout execution) stdout
              (brush-execution-stderr execution) stderr
              (brush-execution-status execution) status
              (brush-execution-state execution) 'done
              (brush-execution-finished execution) (float-time))
        (setf (brush-session-executions-reversed session)
              (cons execution (brush-session-executions-reversed session)))
        (if exited
            (progn
              (setf (brush-session-handle session) nil)
              (brush--close-notifier session))
          (brush--update-cwd session handle))
        execution))))

(defun brush-session-run-async (session command callback &optional update-callback)
  "In SESSION, run COMMAND asynchronously and call CALLBACK with the execution.
The returned `brush-execution' is appended to SESSION immediately with
state `queued'.  Commands run one at a time in FIFO order.  CALLBACK
runs once on the Emacs main thread with that same execution when it
finishes, is cancelled, or fails to start.  UPDATE-CALLBACK, when
non-nil, runs with the execution whenever new output arrives."
  (unless (brush-session-handle session)
    (user-error "Brush session is closed"))
  (let* ((execution (make-brush-execution
                     :command command
                     :id (brush--next-id session)
                     :state 'queued))
         (job (make-brush-job :execution execution
                              :callback callback
                              :update-callback update-callback)))
    (setf (brush-session-executions-reversed session)
          (cons execution (brush-session-executions-reversed session)))
    (setf (brush-session-queue session)
          (append (brush-session-queue session) (list job)))
    (brush--start-next session)
    execution))

(provide 'brush)
;;; brush.el ends here
