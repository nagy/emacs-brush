;;; brush.el --- Drive persistent brush shell sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; Maintainer: Daniel Nagy <danielnagy@posteo.de>
;; Created: December 22, 2026
;; Version: 0.1.0
;; Homepage: https://github.com/nagy/emacs-brush
;; Package-Requires: ((emacs "31.1"))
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
;; directory for the next call.  `brush-session-close' releases the
;; native handle explicitly, and the garbage collector drops it too.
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
(declare-function brush-core-session-run "ext:brush-core" (session command))
(declare-function brush-core-session-close "ext:brush-core" (session))

(cl-defstruct (brush-execution (:conc-name brush-execution-))
  "The command, output and exit status of one shell execution."
  command stdout stderr status)

(cl-defstruct (brush-session (:conc-name brush-session-))
  "A live brush shell handle and its recorded executions."
  handle
  (executions-reversed nil))

(defun brush-session-executions (session)
  "Return SESSION's executions, oldest first."
  (reverse (brush-session-executions-reversed session)))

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

(defun brush-session-start ()
  "Start a new brush shell session and return it."
  (make-brush-session :handle (brush-core-session-start)))

(defun brush-session-close (session)
  "Close SESSION's shell and release its native handle.
The recorded executions stay readable, and closing SESSION again does
nothing."
  (when-let* ((handle (brush-session-handle session)))
    (brush-core-session-close handle)
    (setf (brush-session-handle session) nil))
  nil)

(defun brush-session-run (session command)
  "In SESSION, run shell source COMMAND and return its `brush-execution'.
The execution is appended to SESSION's history even when the command
fails with a non-zero status."
  (let ((handle (brush-session-handle session)))
    (unless handle
      (user-error "Brush session is closed"))
    (pcase-let ((`(,stdout ,stderr ,status ,exited)
                 (brush-core-session-run handle command)))
      (let ((execution (make-brush-execution
                        :command command
                        :stdout stdout
                        :stderr stderr
                        :status status)))
        (setf (brush-session-executions-reversed session)
              (cons execution (brush-session-executions-reversed session)))
        (when exited
          (setf (brush-session-handle session) nil))
        execution))))

(provide 'brush)
;;; brush.el ends here
