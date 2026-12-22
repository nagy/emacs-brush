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
(declare-function brush-core-session-run "ext:brush-core" (session command))
(declare-function brush-core-session-close "ext:brush-core" (session))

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
    (should-error (brush-core-session-run session "echo hello"))))

(provide 'brush-core-test)
;;; brush-core-test.el ends here
