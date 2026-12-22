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
    (brush-session-run session "echo hi")
    (should-not (brush-session-close session))
    (should-not (brush-session-handle session))
    (should-error (brush-session-run session "echo hi") :type 'user-error)
    (should-not (brush-session-close session))
    (should (= (seq-length session) 1))))

(provide 'brush-test)
;;; brush-test.el ends here
