;;; brush-core-test.el --- Tests for raw brush module bindings -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for the native `brush-core' dynamic module functions.

;;; Code:

(require 'ert)
(require 'brush-core)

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

(defun brush-core-test--poll (session)
  "Poll SESSION's async run until it answers, or return nil on timeout."
  (let ((deadline (+ (float-time) 5))
        result)
    (while (and (null result) (< (float-time) deadline))
      (sleep-for 0.02)
      (setq result (brush-core-session-poll session)))
    result))

(defun brush-core-test--wait (predicate &optional timeout)
  "Wait until PREDICATE holds, or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (sleep-for 0.02))
    (funcall predicate)))

(defun brush-core-test--read-pid (file)
  "Return the positive PID stored in FILE, or nil if it is not written yet."
  (when (file-exists-p file)
    (let ((pid (with-temp-buffer
                 (insert-file-contents file)
                 (string-to-number (string-trim (buffer-string))))))
      (and (> pid 0) pid))))

(ert-deftest brush-core-test-session ()
  "Start a raw session, run a command and close it."
  (let ((session (brush-core-session-start)))
    (unwind-protect
        (let ((result (brush-core-session-run session "echo hello")))
          (should (equal (nth 0 result) "hello\n"))
          (should (equal (nth 1 result) ""))
          (should (equal (nth 2 result) 0))
          (should-not (nth 3 result)))
      (brush-core-session-close session))))

(ert-deftest brush-core-test-start-directory ()
  "A raw session starts in the requested directory."
  (let* ((directory (make-temp-file "brush-core-start-dir-" t))
         (session (brush-core-session-start-in directory)))
    (unwind-protect
        (should (equal (file-name-as-directory
                        (file-truename (brush-core-session-cwd session)))
                       (file-name-as-directory
                        (file-truename directory))))
      (brush-core-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-core-test-exit ()
  "An exit command returns its status and reports that the shell exited."
  (let* ((session (brush-core-session-start))
         (result (brush-core-session-run session "exit 5")))
    (should (equal (nth 2 result) 5))
    (should (nth 3 result))
    (should-error (brush-core-session-run session "echo hello"))))

(ert-deftest brush-core-test-closed-session ()
  "Running a closed raw handle signals an error."
  (let ((session (brush-core-session-start)))
    (brush-core-session-close session)
    (should-error (brush-core-session-run session "echo hello"))
    (should-error (brush-core-session-set-cwd session "/tmp"))))

(ert-deftest brush-core-test-set-cwd ()
  "Changing the working directory updates the shell's cwd and PWD."
  (let* ((directory (make-temp-file "brush-core-set-cwd-" t))
         (session (brush-core-session-start)))
    (unwind-protect
        (let ((cwd (brush-core-session-set-cwd session directory)))
          (should (equal (file-name-as-directory (file-truename cwd))
                         (file-name-as-directory
                          (file-truename directory))))
          (should (equal (nth 0 (brush-core-session-run session "echo $PWD"))
                         (format "%s\n" cwd))))
      (brush-core-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-core-test-set-cwd-rejects-invalid-path ()
  "Changing to a missing path leaves the working directory alone."
  (let ((session (brush-core-session-start))
        (cwd nil))
    (unwind-protect
        (progn
          (setq cwd (brush-core-session-cwd session))
          (should-error (brush-core-session-set-cwd
                         session "/nonexistent/brush-path"))
          (should (equal (brush-core-session-cwd session) cwd)))
      (brush-core-session-close session))))

(ert-deftest brush-core-test-notifier-pipe ()
  "An async worker writes to the session's notification pipe."
  (let* ((session (brush-core-session-start))
         (output nil)
         (process (make-pipe-process
                   :name "brush-core-test-notify"
                   :buffer nil
                   :noquery t
                   :filter (lambda (_process chunk)
                             (push chunk output)))))
    (unwind-protect
        (progn
          (brush-core-session-set-notifier session process)
          (should-not (brush-core-session-run-async session "echo notified"))
          (should (brush-core-test--wait (lambda () output)))
          (should (equal (brush-core-test--poll session)
                         '("notified\n" "" 0 nil))))
      (brush-core-session-close session)
      (when (process-live-p process)
        (delete-process process)))))

(ert-deftest brush-core-test-async-run-and-cwd ()
  "Async runs return output and keep the working directory."
  (let ((session (brush-core-session-start))
        (directory (make-temp-file "brush-core-cwd-" t)))
    (unwind-protect
        (progn
          (should-not (brush-core-session-run-async session "echo async"))
          (should (equal (brush-core-test--poll session)
                         '("async\n" "" 0 nil)))
          (brush-core-session-run-async
           session (format "cd %s" directory))
          (let ((result (brush-core-test--poll session)))
            (should (consp result))
            (should (string-suffix-p (file-truename directory)
                                     (brush-core-session-cwd session))))
          (should (equal (nth 0 (brush-core-session-run session "echo sync"))
                         "sync\n")))
      (brush-core-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-core-test-async-output-streams-in-order ()
  "Async output is available in chunks before completion, in order."
  (let ((session (brush-core-session-start))
        (events nil)
        result)
    (unwind-protect
        (progn
          (brush-core-session-run-async
           session
           "echo out; sleep 0.15; echo err >&2; sleep 0.15; echo end")
          (should (brush-core-test--wait
                   (lambda ()
                     (dolist (event (brush-core-session-take-output session))
                       (setq events (append events (list event))))
                     (member 'stdout (mapcar #'car events)))))
          (should-not (brush-core-session-poll session))
          (should (brush-core-test--wait
                   (lambda ()
                     (dolist (event (brush-core-session-take-output session))
                       (setq events (append events (list event))))
                     (member 'stderr (mapcar #'car events)))))
          (should-not (brush-core-session-poll session))
          (let ((deadline (+ (float-time) 5)))
            (while (and (null result) (< (float-time) deadline))
              (dolist (event (brush-core-session-take-output session))
                (setq events (append events (list event))))
              (setq result (brush-core-session-poll session))
              (unless result
                (sleep-for 0.02))))
          (should (equal result '("out\nend\n" "err\n" 0 nil)))
          (should (equal (mapcar #'car events) '(stdout stderr stdout)))
          (should (equal (mapcar #'cadr events)
                         '("out\n" "err\n" "end\n"))))
      (brush-core-session-close session))))

(ert-deftest brush-core-test-async-background-does-not-block ()
  "An async background job does not hold up completion."
  (let ((session (brush-core-session-start))
        (start (float-time)))
    (unwind-protect
        (progn
          (brush-core-session-run-async session "sleep 3 &")
          (should (equal (brush-core-test--poll session) '("" "" 0 nil)))
          (should (< (- (float-time) start) 2.0)))
      (brush-core-session-close session))))

(ert-deftest brush-core-test-async-busy-and-cancel ()
  "A busy async session rejects calls and cancels cleanly."
  (let ((session (brush-core-session-start)))
    (unwind-protect
        (progn
          (should-not (brush-core-session-run-async session "sleep 5"))
          (should-error (brush-core-session-run session "echo no"))
          (should-error (brush-core-session-run-async session "echo no"))
          (should (brush-core-session-cancel session))
          (should-not (brush-core-session-cancel session))
          (should (eq (brush-core-test--poll session) 'cancelled))
          (should-not (brush-core-session-cancel session))
          (should (equal (nth 0 (brush-core-session-run session "echo ok"))
                         "ok\n")))
      (brush-core-session-close session))))

(ert-deftest brush-core-test-async-exit-and-close ()
  "Async exit closes the session, and close interrupts a long run."
  (let ((session (brush-core-session-start)))
    (brush-core-session-run-async session "exit 3")
    (should (equal (brush-core-test--poll session) '("" "" 3 t)))
    (should-error (brush-core-session-run session "echo no")))
  (let ((session (brush-core-session-start))
        (start (float-time)))
    (brush-core-session-run-async session "sleep 30")
    (brush-core-session-close session)
    (should (< (- (float-time) start) 2.0))))

(ert-deftest brush-core-test-cancel-and-close-kill-process-tree ()
  "Cancellation and close signal the process group of the running command."
  (let* ((directory (make-temp-file "brush-core-tree-" t))
         (pid-file (expand-file-name "pid" directory))
         (command (format "sh -c 'sleep 30 & echo $! > %s; wait'"
                          pid-file))
         (session (brush-core-session-start)))
    (unwind-protect
        (progn
          (brush-core-session-run-async session command)
          (let ((pid (brush-core-test--wait
                      (lambda () (brush-core-test--read-pid pid-file)))))
            (should pid)
            (should (file-directory-p (format "/proc/%d" pid)))
            (should (brush-core-session-cancel session))
            (should (eq (brush-core-test--poll session) 'cancelled))
            (should (brush-core-test--wait
                     (lambda ()
                       (not (file-directory-p (format "/proc/%d" pid))))))))
      (brush-core-session-close session)
      (delete-directory directory t)))
  (let* ((directory (make-temp-file "brush-core-tree-" t))
         (pid-file (expand-file-name "pid" directory))
         (command (format "sh -c 'sleep 30 & echo $! > %s; wait'"
                          pid-file))
         (session (brush-core-session-start)))
    (unwind-protect
        (progn
          (brush-core-session-run-async session command)
          (let ((pid (brush-core-test--wait
                      (lambda () (brush-core-test--read-pid pid-file)))))
            (should pid)
            (should (file-directory-p (format "/proc/%d" pid)))
            (brush-core-session-close session)
            (should (brush-core-test--wait
                     (lambda ()
                       (not (file-directory-p (format "/proc/%d" pid))))))))
      (brush-core-session-close session)
      (delete-directory directory t))))

(provide 'brush-core-test)
;;; brush-core-test.el ends here
