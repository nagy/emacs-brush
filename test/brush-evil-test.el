;;; brush-evil-test.el --- Tests for the optional evil layer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for `brush-evil.el': manual evil state, table bindings and
;; disabling the parent list-mode evil layer in brush buffers.

;;; Code:

(require 'ert)
(require 'evil)
(require 'brush-mode)
(require 'brush-evil)

(defun brush-evil-test--wait (predicate &optional timeout)
  "Wait until PREDICATE holds, or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (sleep-for 0.02))
    (funcall predicate)))

(defmacro brush-evil-test--with-buffer (&rest body)
  "Run BODY in a fresh brush buffer with evil enabled."
  (declare (indent 0) (debug t))
  `(let ((list-mode-evil-auto-enable nil)
         (brush-evil-auto-enable nil))
     (with-temp-buffer
       (brush-mode)
       (evil-local-mode 1)
       (brush-evil--enable-buffer)
       ,@body)))

(ert-deftest brush-evil-enables-table-and-disables-parent ()
  "The brush layer owns evil, turns list-mode-evil off and leaves state alone."
  (brush-evil-test--with-buffer
    (should brush-evil-local-mode)
    (should-not (bound-and-true-p list-mode-evil-mode))
    (should (evil-normal-state-p))
    (should (eq (key-binding (kbd "RET")) 'list-mode-prompt-submit))
    (run-hooks 'post-command-hook)
    (should (evil-normal-state-p))
    (evil-insert-state)
    (run-hooks 'post-command-hook)
    (should (evil-insert-state-p))))

(ert-deftest brush-evil-commands-declare-their-modes ()
  "The evil layer hides its internal mode and annotates its global mode."
  (should-not (commandp 'brush-evil-local-mode))
  (should (equal (command-modes 'brush-evil-mode) '(brush-mode))))

(ert-deftest brush-evil-table-normal-state-keys ()
  "The normal state mirrors the table keys and adds brush cancel."
  (brush-evil-test--with-buffer
    (list-mode-prompt-set-input "echo hi")
    (list-mode-prompt-submit)
    (should (brush-evil-test--wait
             (lambda () (not (brush-session-busy-p brush-mode--session)))))
    (goto-char (point-min))
    (run-hooks 'post-command-hook)
    (should (evil-normal-state-p))
    (should (eq (key-binding (kbd "TAB")) 'list-mode-toggle-row))
    (should (eq (key-binding (kbd "RET")) 'list-mode-visit-row))
    (should (eq (key-binding (kbd "o"))
                'list-mode-visit-row-other-window))
    (should (eq (key-binding (kbd "d")) 'list-mode-show-detail))
    (should (eq (key-binding (kbd "S")) 'list-mode-sort))
    (should (eq (key-binding (kbd "zo")) 'list-mode-expand-row))
    (should (eq (key-binding (kbd "zc")) 'list-mode-collapse-row))
    (should (eq (key-binding (kbd "zR")) 'list-mode-expand-all))
    (should (eq (key-binding (kbd "zM")) 'list-mode-collapse-all))
    (should (eq (key-binding (kbd "C-c C-c")) 'brush-cancel))
    (should (eq (key-binding (kbd "j")) 'evil-next-line))
    (should (eq (key-binding (kbd "k")) 'evil-previous-line))
    (should (eq (key-binding (kbd "G")) 'brush-evil-goto-line))
    (should (eq (key-binding (kbd "i"))
                'brush-evil-insert-at-prompt-end))
    (should (eq (key-binding (kbd "a"))
                'brush-evil-insert-at-prompt-end))
    (should (eq (key-binding (kbd "A"))
                'brush-evil-insert-at-prompt-end))
    (should (eq (key-binding (kbd "O"))
                'brush-evil-insert-at-prompt-end))
    (should (eq (key-binding (kbd "I"))
                'brush-evil-insert-at-prompt-start))
    (should (eq (key-binding (kbd "gI"))
                'brush-evil-insert-at-prompt-start))))

(ert-deftest brush-evil-insert-commands-jump-to-prompt ()
  "Insert commands move to the prompt input and enter Insert state."
  (brush-evil-test--with-buffer
    (list-mode-prompt-set-input "echo hi")
    (list-mode-prompt-submit)
    (should (brush-evil-test--wait
             (lambda () (not (brush-session-busy-p brush-mode--session)))))
    (list-mode-prompt-set-input "echo draft")
    (let ((start (list-mode-prompt-input-start))
          (end (point-max)))
      (dolist (case `(("i" . ,end)
                      ("a" . ,end)
                      ("A" . ,end)
                      ("O" . ,end)
                      ("I" . ,start)
                      ("gI" . ,start)))
        (evil-force-normal-state)
        (goto-char (point-min))
        (run-hooks 'post-command-hook)
        (call-interactively (key-binding (kbd (car case))))
        (should (evil-insert-state-p))
        (should (= (point) (cdr case)))
        (should (list-mode-prompt-in-prompt-p))))
    (evil-force-normal-state)
    (goto-char (point-min))
    (let ((list-mode-prompt-enabled-function (lambda () nil)))
      (list-mode-reprint)
      (goto-char (point-min))
      (should-error
       (call-interactively #'brush-evil-insert-at-prompt-end)
       :type 'user-error)
      (should-error
       (call-interactively #'brush-evil-insert-at-prompt-start)
       :type 'user-error))))

(ert-deftest brush-evil-goto-line-scrolls-to-bottom ()
  "Remapped `G' goes to the target line and scrolls it to the bottom."
  (brush-evil-test--with-buffer
    (insert "one\ntwo\nthree\nfour")
    (goto-char (point-min))
    (let ((scrolled-at nil))
      (cl-letf (((symbol-function 'evil-scroll-line-to-bottom)
                 (lambda (&optional _count)
                   (setq scrolled-at (line-number-at-pos)))))
        (call-interactively #'brush-evil-goto-line)
        (should (= (line-number-at-pos) 4))
        (should (= scrolled-at 4))))
    (let (count scrolled-at)
      (cl-letf (((symbol-function 'evil-goto-line)
                 (lambda (arg) (setq count arg)))
                ((symbol-function 'evil-scroll-line-to-bottom)
                 (lambda (&optional _count)
                   (setq scrolled-at t))))
        (let ((current-prefix-arg 2))
          (call-interactively #'brush-evil-goto-line))
        (should (= count 2))
        (should scrolled-at)))))

(ert-deftest brush-evil-recall-keeps-state-at-prompt ()
  "Visiting an execution row recalls it without switching state."
  (brush-evil-test--with-buffer
    (list-mode-prompt-set-input "echo hi")
    (list-mode-prompt-submit)
    (should (brush-evil-test--wait
             (lambda () (not (brush-session-busy-p brush-mode--session)))))
    (goto-char (point-min))
    (should (evil-normal-state-p))
    (call-interactively #'list-mode-visit-row)
    (should (equal (list-mode-prompt-input) "echo hi"))
    (run-hooks 'post-command-hook)
    (should (list-mode-prompt-in-prompt-p))
    (should (evil-normal-state-p))))

(ert-deftest brush-evil-auto-enable-nil-keeps-parent-off ()
  "Disabling brush evil leaves the parent list-mode evil mode off too."
  (let ((list-mode-evil-auto-enable t)
        (brush-evil-auto-enable nil))
    (with-temp-buffer
      (brush-mode)
      (should-not (bound-and-true-p list-mode-evil-mode))
      (should-not (bound-and-true-p brush-evil-local-mode)))))

(ert-deftest brush-evil-auto-setup-hook ()
  "The entry library puts its setup on `evil-after-load-hook'."
  (should (memq 'brush-evil-auto-setup evil-after-load-hook)))

(provide 'brush-evil-test)
;;; brush-evil-test.el ends here
