;;; brush-test.el --- Tests for brush sessions and executions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for the `brush' package: shell state, execution maps,
;; session sequences and lifecycle handling.

;;; Code:

(require 'ert)
(require 'brush)

(defun brush-test--wait (predicate &optional timeout)
  "Wait until PREDICATE holds, or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (sleep-for 0.02))
    (funcall predicate)))

(ert-deftest brush-test-same-directory-skips-truename-for-equal-paths ()
  "Equal path strings compare equal without resolving the filesystem."
  (let ((called nil))
    (cl-letf (((symbol-function 'file-truename)
               (lambda (name)
                 (setq called t)
                 name)))
      (should (brush--same-directory-p "/tmp/" "/tmp/"))
      (should-not called))))

(ert-deftest brush-test-session-run-and-history ()
  "Run commands in one session, keep state and record executions in order."
  (let ((session (brush-session-start)))
    (unwind-protect
        (progn
          (should (brush-session-p session))
          (should (seqp session))
          (should (mapp (make-brush-execution)))
          (should (= (seq-length session) 0))
          (let ((first (brush-session-run session "echo hello")))
            (should (brush-execution-p first))
            (should (mapp first))
            (should (equal (map-elt first 'command) "echo hello"))
            (should (equal (map-elt first 'stdout) "hello\n"))
            (should (equal (map-elt first 'stderr) ""))
            (should (equal (map-elt first 'status) 0)))
          (let ((second (brush-session-run session "X=world; echo \"$X\"")))
            (should (equal (map-elt second 'stdout) "world\n"))
            (should (equal (map-elt second 'status) 0)))
          (let ((third (brush-session-run session "echo \"$X\"")))
            (should (equal (map-elt third 'stdout) "world\n")))
          (should (= (seq-length session) 3))
          (should (equal (map-elt (seq-elt session 0) 'command) "echo hello"))
          (should (equal (map-elt (seq-elt session 2) 'stdout) "world\n"))
          (should-not (seq-elt session 3))
          (should-not (seq-elt session -1))
          (should (equal (mapcar #'brush-execution-command
                                 (brush-session-executions session))
                         '("echo hello"
                           "X=world; echo \"$X\""
                           "echo \"$X\"")))
          (should (equal (seq-into session 'list)
                         (brush-session-executions session)))
          (should (equal (seq-map #'brush-execution-status session) '(0 0 0)))
          (should (= (length (seq-reverse session)) 3))
          (should (= (length (seq-take session 2)) 2))
          (should (= (length (seq-drop session 1)) 2))
          (should (= (length (seq-subseq session 1 2)) 1)))
      (brush-session-close session))))

(ert-deftest brush-test-starts-in-default-directory ()
  "A session starts in the current buffer's `default-directory'."
  (let* ((directory (make-temp-file "brush-test-start-" t))
         (other (make-temp-file "brush-test-other-" t))
         (default-directory (file-name-as-directory directory))
         (session (brush-session-start)))
    (unwind-protect
        (progn
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename directory))))
          (should (equal (string-trim
                          (map-elt (brush-session-run session "pwd") 'stdout))
                         (file-truename directory)))
          (brush-session-close session)
          (setq session (brush-session-start other))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename other)))))
      (brush-session-close session)
      (delete-directory directory t)
      (delete-directory other t))))

(ert-deftest brush-test-shell-state-persists ()
  "Working directory and variables persist across runs."
  (let* ((directory (make-temp-file "brush-test-" t))
         (session (brush-session-start)))
    (unwind-protect
        (progn
          (brush-session-run session (format "cd %s" directory))
          (let ((execution (brush-session-run session "pwd")))
            (should (equal (string-trim (map-elt execution 'stdout))
                           (file-truename directory))))
          (brush-session-run session "GREETING=hi")
          (should (equal (map-elt (brush-session-run session "echo $GREETING")
                                  'stdout)
                         "hi\n")))
      (brush-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-test-nonzero-status-and-errors ()
  "Failed commands return executions with status and stderr."
  (let ((session (brush-session-start)))
    (unwind-protect
        (let ((execution (brush-session-run session "false")))
          (should (equal (map-elt execution 'status) 1))
          (should (equal (map-elt execution 'stdout) ""))
          (should (equal (map-elt execution 'stderr) "")))
      (brush-session-close session))))

(ert-deftest brush-test-execution-map ()
  "Exercise read-only map.el methods on brush-execution."
  (let ((execution (make-brush-execution :command "echo hi"
                                         :stdout "hi\n"
                                         :stderr ""
                                         :status 0)))
    (should (mapp execution))
    (should (equal (map-elt execution 'command) "echo hi"))
    (should (equal (map-elt execution 'stdout) "hi\n"))
    (should (equal (map-elt execution 'stderr) ""))
    (should (equal (map-elt execution 'status) 0))
    (should (equal (map-elt execution 'missing 'fallback) 'fallback))
    (should (equal (with-suppressed-warnings ((callargs map-elt))
                     (map-elt execution 'command nil #'equal))
                   "echo hi"))
    (should (equal (map-keys execution) '(command stdout stderr status)))
    (should (equal (map-values execution) '("echo hi" "hi\n" "" 0)))
    (should (= (map-length execution) 4))
    (should (map-contains-key execution 'stdout))
    (should-not (map-contains-key execution 'missing))
    (should (equal (map-pairs execution)
                   '((command . "echo hi")
                     (stdout . "hi\n")
                     (stderr . "")
                     (status . 0))))
    (let ((copy (map-copy execution)))
      (should (brush-execution-p copy))
      (should-not (eq copy execution))
      (should (equal (brush-execution-command copy) "echo hi")))
    (should-error (map-put! execution 'status 1) :type 'user-error)
    (should-error (map-delete execution 'status) :type 'user-error)))

(ert-deftest brush-test-blocked-builtins ()
  "Process-wide builtins refuse to touch Emacs."
  (let ((session (brush-session-start)))
    (unwind-protect
        (dolist (command '("exec echo no" "suspend" "kill $$"
                           "umask" "ulimit" "fg" "bg"))
          (let ((execution (brush-session-run session command)))
            (should (= (map-elt execution 'status) 1))
            (should (string-match-p "unavailable"
                                    (map-elt execution 'stderr)))))
      (brush-session-close session))))

(ert-deftest brush-test-background-does-not-block ()
  "A background job does not delay the returning execution."
  (let ((session (brush-session-start)))
    (unwind-protect
        (let ((start (float-time))
              (execution (brush-session-run session "sleep 3 &")))
          (should (< (- (float-time) start) 2.0))
          (should (= (map-elt execution 'status) 0)))
      (brush-session-close session))))

(ert-deftest brush-test-exit-closes-session ()
  "An exit command closes the session after recording the execution."
  (let ((session (brush-session-start)))
    (let ((execution (brush-session-run session "exit 5")))
      (should (equal (map-elt execution 'status) 5))
      (should-not (brush-session-handle session)))
    (should (= (seq-length session) 1))
    (should-error (brush-session-run session "echo hello") :type 'user-error)))

(ert-deftest brush-test-close ()
  "Closing a session releases the handle and rejects further runs."
  (let ((session (brush-session-start)))
    (should (process-live-p (brush-session-notifier session)))
    (brush-session-run session "echo hi")
    (should-not (brush-session-close session))
    (should-not (brush-session-handle session))
    (should-not (brush-session-notifier session))
    (should-error (brush-session-run session "echo hi") :type 'user-error)
    (should-not (brush-session-close session))
    (should (= (seq-length session) 1))))

(ert-deftest brush-test-gc-deletes-notifier ()
  "Collecting a session deletes its notification pipe."
  (let (process)
    (let ((session (brush-session-start)))
      (setq process (brush-session-notifier session)))
    (garbage-collect)
    (garbage-collect)
    (should-not (process-live-p process))))

(ert-deftest brush-test-notifier-recovers-from-deletion ()
  "Deleting the notification pipe does not wedge an async run."
  (let* ((session (brush-session-start))
         (done nil))
    (unwind-protect
        (progn
          (brush-session-run-async
           session
           "sleep 0.05; echo recovered"
           (lambda (execution)
             (setq done execution)))
          (delete-process (brush-session-notifier session))
          (should (brush-test--wait (lambda () done)))
          (should (eq (brush-execution-state done) 'done))
          (should (equal (brush-execution-stdout done) "recovered\n"))
          (should (process-live-p (brush-session-notifier session))))
      (brush-session-close session))))

(ert-deftest brush-test-async-queue-and-callbacks ()
  "Async commands run FIFO and call their callbacks in order."
  (let ((session (brush-session-start))
        (events nil))
    (unwind-protect
        (let* ((first (brush-session-run-async
                       session "echo one"
                       (lambda (execution)
                         (setq events (append events (list execution))))))
               (second (brush-session-run-async
                        session "echo two"
                        (lambda (execution)
                          (setq events (append events (list execution)))))))
          (should (eq (brush-execution-state first) 'running))
          (should (eq (brush-execution-state second) 'queued))
          (should (= (seq-length session) 2))
          (should (brush-session-busy-p session))
          (should-error (brush-session-run session "echo no") :type 'user-error)
          (should (brush-test--wait
                   (lambda () (not (brush-session-busy-p session)))))
          (should-not (brush-session-busy-p session))
          (should (eq (brush-execution-state first) 'done))
          (should (eq (brush-execution-state second) 'done))
          (should (equal (brush-execution-stdout first) "one\n"))
          (should (equal (brush-execution-stdout second) "two\n"))
          (should (= (length events) 2))
          (should (eq (nth 0 events) first))
          (should (eq (nth 1 events) second))
          (should (equal (brush-execution-stdout
                          (brush-session-run session "echo sync"))
                         "sync\n")))
      (brush-session-close session))))

(ert-deftest brush-test-async-streams-output-updates ()
  "Async runs stream ordered output chunks to the update callback."
  (let* ((session (brush-session-start))
         (done nil)
         (updates 0)
         (execution
          (brush-session-run-async
           session
           "echo out; sleep 0.15; echo err >&2; sleep 0.15; echo end"
           (lambda (execution) (setq done execution))
           (lambda (_execution) (setq updates (1+ updates))))))
    (unwind-protect
        (progn
          (should (brush-test--wait
                   (lambda ()
                     (and (> updates 0)
                          (let ((streams (mapcar #'car
                                                 (brush-execution-output
                                                  execution))))
                            (member 'stdout streams))))))
          (should-not done)
          (should (brush-test--wait (lambda () done)))
          (should (equal (brush-execution-stdout execution) "out\nend\n"))
          (should (equal (brush-execution-stderr execution) "err\n"))
          (should (equal (mapcar #'car (brush-execution-output execution))
                         '(stdout stderr stdout)))
          (should (equal (mapcar #'cdr (brush-execution-output execution))
                         '("out\n" "err\n" "end\n"))))
      (brush-session-close session))))

(ert-deftest brush-test-update-callback-close-leaves-cancelled ()
  "Closing the session from the update callback cancels once."
  (let* ((session (brush-session-start))
         (callbacks 0)
         (execution
          (brush-session-run-async
           session "echo out; sleep 0.2; echo more"
           (lambda (_execution) (setq callbacks (1+ callbacks)))
           (lambda (_execution) (brush-session-close session)))))
    (unwind-protect
        (progn
          (should (brush-test--wait (lambda () (= callbacks 1))))
          (sleep-for 0.1)
          (should (= callbacks 1))
          (should (eq (brush-execution-state execution) 'cancelled))
          (should-not (brush-execution-error execution)))
      (brush-session-close session))))

(ert-deftest brush-test-async-continuous-background-does-not-block ()
  "A continuously writing background job does not delay completion."
  (let ((session (brush-session-start))
        (start (float-time))
        (done nil))
    (unwind-protect
        (progn
          (brush-session-run-async
           session "yes &" (lambda (execution) (setq done execution)))
          (should (brush-test--wait (lambda () done) 2))
          (should (< (- (float-time) start) 2.0))
          (should (eq (brush-execution-state done) 'done)))
      (brush-session-close session))))

(ert-deftest brush-test-async-cancel-keeps-partial-output ()
  "Cancelling keeps output that already streamed."
  (let ((session (brush-session-start))
        (done nil))
    (unwind-protect
        (let ((execution
               (brush-session-run-async
                session "echo before; sleep 5"
                (lambda (execution) (setq done execution)))))
          (should (brush-test--wait
                   (lambda ()
                     (member 'stdout
                             (mapcar #'car
                                     (brush-execution-output execution))))))
          (should (brush-session-cancel session))
          (should (brush-test--wait (lambda () done)))
          (should (eq (brush-execution-state done) 'cancelled))
          (should (member "before\n"
                          (mapcar #'cdr
                                  (brush-execution-output execution)))))
      (brush-session-close session))))

(ert-deftest brush-test-async-background-does-not-block ()
  "An async background job does not delay the execution."
  (let ((session (brush-session-start))
        (start (float-time))
        (done nil))
    (unwind-protect
        (progn
          (brush-session-run-async
           session "sleep 3 &" (lambda (execution) (setq done execution)))
          (should (brush-test--wait (lambda () done) 2))
          (should (< (- (float-time) start) 2.0))
          (should (eq (brush-execution-state done) 'done)))
      (brush-session-close session))))

(ert-deftest brush-test-async-cancel-and-close ()
  "Cancelling drops the active command, clears the queue and keeps the shell."
  (let ((session (brush-session-start))
        (events nil))
    (unwind-protect
        (let ((running (brush-session-run-async
                        session "sleep 5"
                        (lambda (execution)
                          (push (cons 'running execution) events))))
              (queued (brush-session-run-async
                       session "echo no"
                       (lambda (execution)
                         (push (cons 'queued execution) events)))))
          (should (brush-session-cancel session))
          (should (eq (brush-execution-state queued) 'cancelled))
          (should (brush-test--wait
                   (lambda () (not (brush-session-busy-p session)))))
          (should (eq (brush-execution-state running) 'cancelled))
          (should (= (length events) 2))
          (should-not (brush-session-cancel session))
          (should (equal (brush-execution-stdout
                          (brush-session-run session "echo ok"))
                         "ok\n")))
      (brush-session-close session)))
  (let* ((session (brush-session-start))
         (events nil)
         (running (brush-session-run-async
                   session "sleep 5"
                   (lambda (execution)
                     (push (cons 'running execution) events))))
         (queued (brush-session-run-async
                  session "echo no"
                  (lambda (execution)
                    (push (cons 'queued execution) events))))
         (start (float-time)))
    (should-not (brush-session-close session))
    (should (< (- (float-time) start) 2.0))
    (should (eq (brush-execution-state running) 'cancelled))
    (should (eq (brush-execution-state queued) 'cancelled))
    (should (= (length events) 2))
    (should-not (brush-session-busy-p session))))

(ert-deftest brush-test-async-exit-cancels-queue ()
  "An async exit records its status and cancels queued commands."
  (let ((session (brush-session-start))
        (events nil))
    (unwind-protect
        (let ((first (brush-session-run-async
                      session "echo first"
                      (lambda (execution) (push execution events))))
              (exit (brush-session-run-async
                     session "exit 5"
                     (lambda (execution) (push execution events))))
              (never (brush-session-run-async
                      session "echo never"
                      (lambda (execution) (push execution events)))))
          (should (brush-test--wait
                   (lambda () (not (brush-session-busy-p session)))))
          (should-not (brush-session-handle session))
          (should (eq (brush-execution-state first) 'done))
          (should (eq (brush-execution-state exit) 'done))
          (should (= (brush-execution-status exit) 5))
          (should (eq (brush-execution-state never) 'cancelled))
          (should (= (length events) 3)))
      (brush-session-close session))))

(ert-deftest brush-test-cancel-updates-cwd ()
  "Cancelling refreshes the session working directory."
  (let* ((session (brush-session-start))
         (directory (make-temp-file "brush-test-cancel-cwd-" t))
         (marker (expand-file-name "started" directory))
         (done nil))
    (unwind-protect
        (progn
          (brush-session-run-async
           session
           (format "cd %s && touch %s && sleep 5" directory marker)
           (lambda (execution) (setq done execution)))
          (should (brush-test--wait (lambda () (file-exists-p marker))))
          (should (brush-session-cancel session))
          (should (brush-test--wait (lambda () done)))
          (should (eq (brush-execution-state done) 'cancelled))
          (should (string-suffix-p (file-truename directory)
                                   (brush-session-cwd session))))
      (brush-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-test-chdir-undo-stack-walks-back ()
  "Emacs-invoked chdir records a stack that undo pops to the bottom."
  (let* ((root (make-temp-file "brush-test-undo-" t))
         (first (expand-file-name "first" root))
         (second (expand-file-name "second" root))
         (session (brush-session-start root)))
    (unwind-protect
        (progn
          (make-directory first)
          (make-directory second)
          (brush-session-chdir session first)
          (brush-session-chdir session second)
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-undo-chdir session)))
                         (file-name-as-directory
                          (file-truename first))))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename first))))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-undo-chdir session)))
                         (file-name-as-directory
                          (file-truename root))))
          (should-error (brush-session-undo-chdir session) :type 'user-error)
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename root)))))
      (brush-session-close session)
      (delete-directory root t))))

(ert-deftest brush-test-failed-chdir-does-not-record-history ()
  "A rejected chdir leaves the undo history empty."
  (let* ((root (make-temp-file "brush-test-chdir-fail-" t))
         (session (brush-session-start root)))
    (unwind-protect
        (progn
          (should-error (brush-session-chdir
                         session "/nonexistent/brush-path"))
          (should-error (brush-session-undo-chdir session) :type 'user-error)
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename root)))))
      (brush-session-close session)
      (delete-directory root t))))

(ert-deftest brush-test-shell-cwd-change-clears-undo-history ()
  "A shell command that changes cwd clears the directory history."
  (let* ((root (make-temp-file "brush-test-clear-undo-" t))
         (first (expand-file-name "first" root))
         (second (expand-file-name "second" root))
         (session (brush-session-start root)))
    (unwind-protect
        (progn
          (make-directory first)
          (make-directory second)
          (brush-session-chdir session first)
          (brush-session-run session "true")
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-undo-chdir session)))
                         (file-name-as-directory
                          (file-truename root))))
          (brush-session-chdir session first)
          (brush-session-run session (format "cd %s" second))
          (should-error (brush-session-undo-chdir session) :type 'user-error)
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename second)))))
      (brush-session-close session)
      (delete-directory root t))))

(ert-deftest brush-test-async-shell-cwd-change-clears-undo-history ()
  "An async command that changes cwd clears the directory history."
  (let* ((root (make-temp-file "brush-test-async-clear-" t))
         (first (expand-file-name "first" root))
         (second (expand-file-name "second" root))
         (done nil)
         (session (brush-session-start root)))
    (unwind-protect
        (progn
          (make-directory first)
          (make-directory second)
          (brush-session-chdir session first)
          (brush-session-run-async
           session (format "cd %s" second)
           (lambda (execution) (setq done execution)))
          (should (brush-test--wait (lambda () done)))
          (should-error (brush-session-undo-chdir session) :type 'user-error)
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename second)))))
      (brush-session-close session)
      (delete-directory root t))))

(ert-deftest brush-test-undo-chdir-rejects-closed-and-busy ()
  "Undoing a directory change needs an open idle session."
  (let ((session (brush-session-start)))
    (unwind-protect
        (progn
          (brush-session-run-async session "sleep 5" #'ignore)
          (should-error (brush-session-undo-chdir session) :type 'user-error)
          (should (brush-session-cancel session))
          (should (brush-test--wait
                   (lambda () (not (brush-session-busy-p session))))))
      (brush-session-close session)))
  (let ((session (brush-session-start)))
    (brush-session-close session)
    (should-error (brush-session-undo-chdir session) :type 'user-error)))

(ert-deftest brush-test-chdir-changes-cwd ()
  "`brush-session-chdir' updates the cached and shell working directory."
  (let* ((directory (make-temp-file "brush-test-chdir-" t))
         (session (brush-session-start)))
    (unwind-protect
        (progn
          (should (equal (brush-session-chdir session directory)
                         (brush-session-cwd session)))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename directory))))
          (should (equal (string-trim
                          (map-elt (brush-session-run session "pwd") 'stdout))
                         (file-truename directory)))
          (should-error (brush-session-chdir session "/nonexistent/brush-path"))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename directory)))))
      (brush-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-test-chdir-keeps-cache-in-sync-on-partial-error ()
  "A failed OLDPWD update still refreshes the cached cwd."
  (let* ((directory (make-temp-file "brush-test-chdir-partial-" t))
         (session (brush-session-start)))
    (unwind-protect
        (progn
          (brush-session-run session "readonly OLDPWD")
          (should-error (brush-session-chdir session directory))
          (should (equal (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename directory))))
          (should (equal (string-trim
                          (map-elt (brush-session-run session "pwd") 'stdout))
                         (file-truename directory))))
      (brush-session-close session)
      (delete-directory directory t))))

(ert-deftest brush-test-chdir-rejects-closed-and-busy ()
  "Changing directory needs an open idle session."
  (let ((session (brush-session-start)))
    (unwind-protect
        (progn
          (brush-session-run-async session "sleep 5" #'ignore)
          (should-error (brush-session-chdir session "/tmp") :type 'user-error)
          (should (brush-session-cancel session))
          (should (brush-test--wait
                   (lambda () (not (brush-session-busy-p session))))))
      (brush-session-close session)))
  (let ((session (brush-session-start)))
    (brush-session-close session)
    (should-error (brush-session-chdir session "/tmp") :type 'user-error)))

(ert-deftest brush-test-cwd-follows-commands ()
  "The session working directory follows sync and async cd commands."
  (let ((session (brush-session-start))
        (directory (make-temp-file "brush-test-cwd-" t))
        (done nil))
    (unwind-protect
        (progn
          (should (stringp (brush-session-cwd session)))
          (brush-session-run session (format "cd %s" directory))
          (should (string-suffix-p (file-truename directory)
                                   (brush-session-cwd session)))
          (brush-session-run-async
           session "cd /"
           (lambda (execution) (setq done execution)))
          (should (brush-test--wait (lambda () done)))
          (should (eq (brush-execution-state done) 'done))
          (should (string-suffix-p "/" (brush-session-cwd session))))
      (brush-session-close session)
      (delete-directory directory t))))

(provide 'brush-test)
;;; brush-test.el ends here
