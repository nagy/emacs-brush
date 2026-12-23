;;; brush-mode-test.el --- Tests for the brush major mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for `brush-mode': prompt rendering, row cells, async
;; updates, output cleanup, history, cancellation, exit and lifecycle.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'brush-mode)

(defun brush-mode-test--wait (predicate &optional timeout)
  "Wait until PREDICATE holds, or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (sleep-for 0.02))
    (funcall predicate)))

(defmacro brush-mode-test--with-buffer (&rest body)
  "Run BODY in a fresh brush buffer and kill it afterwards."
  (declare (indent 0) (debug t))
  `(let ((list-mode-evil-auto-enable nil)
         (brush-evil-auto-enable nil))
     (with-temp-buffer
       (brush-mode)
       ,@body)))

(defun brush-mode-test--submit (command)
  "Put COMMAND on the prompt and submit it."
  (brush-mode--set-prompt-input command)
  (brush-submit))

(defun brush-mode-test--wait-idle ()
  "Wait for the current buffer's session to finish all queued work."
  (should (brush-mode-test--wait
           (lambda () (not (brush-session-busy-p brush-mode--session))))))

(defun brush-mode-test--cells (row)
  "Return the table cells of ROW as a list."
  (append (list-row-cells row list-mode-columns) nil))

(ert-deftest brush-mode-starts-with-a-prompt ()
  "A fresh brush buffer has the columns, prompt and prompt keymap."
  (brush-mode-test--with-buffer
    (should (eq major-mode 'brush-mode))
    (should (derived-mode-p 'list-mode))
    (should-not buffer-read-only)
    (should (equal (mapcar #'car list-mode-columns)
                   '("Time" "?" "Command")))
    (should (= (nth 1 (aref list-mode-columns 1)) 1))
    (should (eq (plist-get (nthcdr 3 (aref list-mode-columns 0)) :face)
                'brush-date))
    (should (eq (face-attribute 'brush-date :inherit) 'org-date))
    (let ((header (car (last header-line-format))))
      (should (equal (get-text-property (string-search "?" header)
                                        'help-echo
                                        header)
                     "Status")))
    (should (string-suffix-p "$ " (buffer-string)))
    (should (brush-mode--in-prompt-p))
    (should cursor-intangible-mode)
    (let ((start (brush-mode--prompt-start))
          (input-start (brush-mode--prompt-input-start)))
      (should (get-text-property start 'cursor-intangible))
      (should (get-pos-property (1+ start) 'cursor-intangible))
      (should-not (get-pos-property input-start 'cursor-intangible))
      (goto-char input-start)
      (call-interactively #'backward-char)
      (should (< (point) input-start))
      (brush-mode--post-command)
      (should (= (point) input-start)))
    (should brush-prompt-local-mode)
    (should (eq (key-binding (kbd "RET")) 'brush-submit))
    (should (eq (key-binding (kbd "M-p")) 'brush-history-previous))
    (should (eq (key-binding (kbd "M-n")) 'brush-history-next))
    (should (eq (key-binding (kbd "C-c C-c")) 'brush-cancel))
    (should (eq revert-buffer-function 'brush-revert))
    (should (eq (key-binding (kbd "DEL")) 'delete-backward-char))
    (should (eq (key-binding (kbd "<backspace>"))
                'delete-backward-char))
    (should (eq (key-binding (kbd "<delete>")) 'delete-char))
    (should (eq (key-binding (kbd "TAB")) 'brush-prompt-self-insert))
    (should (eq (key-binding (kbd "d")) 'brush-prompt-self-insert))
    (should (eq (key-binding "a") 'brush-prompt-self-insert))
    (should (eobp))
    (dolist (event '(?a ?b))
      (let ((last-command-event event))
        (call-interactively #'brush-prompt-self-insert)))
    (should (equal (brush-mode--prompt-input) "ab"))
    (should-error (list-mode-set-sort "Command"))))

(ert-deftest brush-mode-prompt-separates-cwd-and-marker ()
  "The prompt prefix puts a space between the working directory and $."
  (brush-mode-test--with-buffer
    (let ((brush-mode--session (make-brush-session :cwd "/tmp")))
      (should (equal (brush-mode--prompt-prefix) "/tmp $ ")))))

(ert-deftest brush-mode-commands-declare-their-modes ()
  "Brush buffer commands are annotated for `brush-mode'."
  (dolist (command '(brush-submit
                     brush-history-previous
                     brush-history-next
                     brush-cancel
                     brush-revert
                     brush-prompt-self-insert))
    (should (equal (command-modes command) '(brush-mode))))
  (should-not (commandp 'brush-prompt-local-mode))
  (should (commandp 'brush)))

(ert-deftest brush-mode-fast-command-paints-once ()
  "A fast command skips the running row and renders once."
  (let ((renders 0)
        (brush-mode--paint-delay 5)
        (original (symbol-function 'list-mode--render)))
    (cl-letf (((symbol-function 'list-mode--render)
               (lambda (&rest args)
                 (setq renders (1+ renders))
                 (apply original args))))
      (brush-mode-test--with-buffer
        (setq renders 0)
        (brush-mode-test--submit "echo hi")
        (should (null list-mode-rows))
        (brush-mode-test--wait-idle)
        (should (= renders 1))
        (should-not brush-mode--paint-timer)
        (should (= (length list-mode-rows) 1))))))

(ert-deftest brush-mode-submit-renders-row-and-output ()
  "Submitting a command clears the prompt and renders its output."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "echo hi")
    (should (equal (brush-mode--prompt-input) ""))
    (should (= (seq-length brush-mode--session) 1))
    (brush-mode-test--wait-idle)
    (should (= (length list-mode-rows) 1))
    (let* ((row (car list-mode-rows))
           (execution (brush-execution-row-execution row)))
      (should (brush-execution-row-p row))
      (should (eq (brush-execution-state execution) 'done))
      (should (equal (brush-mode-test--cells row)
                     (list (format-time-string "%H:%M:%S"
                                              (brush-execution-started execution))
                           "0" "echo hi")))
      (should (equal (list-row-cell-faces row) '(("?" . success))))
      (should (list-row-expanded row))
      (should (equal (mapcar #'brush-output-row-stream
                             (list-row-child-rows row))
                     '("stdout")))
      (should (equal (mapcar #'brush-output-row-text
                             (list-row-child-rows row))
                     '("hi")))
      (should (equal (brush-mode-test--cells (car (list-row-child-rows row)))
                     '("stdout" "" "hi"))))
    (should (= (length (list-mode-visible-rows)) 2))
    (should (brush-mode--in-prompt-p))
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'brush-date))
    (brush-mode--post-command)
    (should (eq (key-binding (kbd "d")) 'list-mode-show-detail))
    (should (eq (key-binding (kbd "RET")) 'list-mode-visit-row))))

(ert-deftest brush-mode-refresh-preserves-prompt-draft ()
  "A completion refresh keeps the prompt text and point."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "sleep 0.2")
    (brush-mode--set-prompt-input "echo draft")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode--prompt-input) "echo draft"))
    (should (equal brush-mode--draft "echo draft"))
    (should (brush-mode--in-prompt-p))
    (should (eobp))))

(ert-deftest brush-mode-refresh-preserves-window-prompt-point ()
  "A refresh keeps the prompt point of a window that is not selected."
  (let ((list-mode-evil-auto-enable nil)
        (brush-evil-auto-enable nil))
    (save-window-excursion
      (delete-other-windows)
      (let* ((brush-buffer (generate-new-buffer "*brush-window-test*"))
             (other-buffer (generate-new-buffer "*brush-window-other*"))
             brush-window)
        (unwind-protect
            (progn
              (switch-to-buffer brush-buffer)
              (brush-mode)
              (setq brush-window (selected-window))
              (brush-mode-test--submit "sleep 0.05")
              (brush-mode--set-prompt-input "echo draft")
              (goto-char (+ (brush-mode--prompt-input-start) 5))
              (let ((other-window (split-window-right)))
                (set-window-buffer other-window other-buffer)
                (select-window other-window))
              (should (brush-mode-test--wait
                       (lambda ()
                         (with-current-buffer brush-buffer
                           (not (brush-session-busy-p
                                 brush-mode--session))))))
              (with-current-buffer brush-buffer
                (should (= (window-point brush-window)
                           (+ (brush-mode--prompt-input-start) 5)))
                (brush-mode--refresh)
                (should (= (window-point brush-window)
                           (+ (brush-mode--prompt-input-start) 5))))
              (select-window brush-window)
              (should (brush-mode--in-prompt-p))
              (should (equal (brush-mode--prompt-input) "echo draft"))
              (should (= (- (point) (brush-mode--prompt-input-start)) 5)))
          (when (buffer-live-p brush-buffer)
            (kill-buffer brush-buffer))
          (when (buffer-live-p other-buffer)
            (kill-buffer other-buffer)))))))

(ert-deftest brush-mode-refresh-scrolls-prompt-to-bottom ()
  "A refresh with point on the prompt shows it at the window bottom."
  (let ((list-mode-evil-auto-enable nil)
        (brush-evil-auto-enable nil))
    (save-window-excursion
      (delete-other-windows)
      (let ((buffer (generate-new-buffer "*brush-scroll-test*")))
        (unwind-protect
            (progn
              (switch-to-buffer buffer)
              (brush-mode)
              (brush-mode-test--submit "seq 1 100")
              (brush-mode-test--wait-idle)
              (should (brush-mode--in-prompt-p))
              (should (= (1+ (- (line-number-at-pos (point))
                                (line-number-at-pos (window-start))))
                         (window-body-height))))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(ert-deftest brush-mode-cleans-ansi-cr-tabs-and-controls ()
  "Output cleanup removes escapes, overwrites carriage returns and expands tabs."
  (let ((tab-width 8))
    (should (equal (brush--split-output
                    (concat "one\rtwo\tX\e[31mred\e[0m\a\n"))
                   (list "two     Xred")))
    (should (equal (brush--split-output "") nil))
    (should (equal (brush--split-output "\n") '("")))
    (should (equal (brush--split-output "a\tb\r123\n")
                   '("123     b")))
    (should (equal (brush--strip-ansi
                    (concat "a\e]0;title\a" "b\e(B" "c"))
                   "abc"))))

(ert-deftest brush-mode-output-cap-keeps-full-details ()
  "Large output caps child rows and keeps the full text in details."
  (let ((brush-output-line-limit 2))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "seq 1 5")
      (brush-mode-test--wait-idle)
      (let* ((row (car list-mode-rows))
             (children (list-row-child-rows row))
             (details (list-row-details row)))
        (should (= (length children) 3))
        (should (equal (mapcar #'brush-output-row-text (butlast children))
                       '("1" "2")))
        (should (string-match-p "3 more lines"
                                (brush-output-row-text (car (last children)))))
        (should (string-match-p "5" (cdr (assoc "Stdout" details))))
        (should (= (length (list-mode-visible-rows)) 4))))))

(ert-deftest brush-mode-history-and-recall ()
  "History commands navigate past commands and a row recalls its command."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "echo first")
    (brush-mode-test--wait-idle)
    (brush-mode-test--submit "echo second")
    (brush-mode-test--wait-idle)
    (goto-char (point-max))
    (brush-history-previous)
    (should (equal (brush-mode--prompt-input) "echo second"))
    (brush-history-previous)
    (should (equal (brush-mode--prompt-input) "echo first"))
    (brush-history-next)
    (should (equal (brush-mode--prompt-input) "echo second"))
    (brush-history-next)
    (should (equal (brush-mode--prompt-input) ""))
    (goto-char (point-max))
    (brush-history-previous)
    (should (equal (brush-mode--prompt-input) "echo second"))
    (goto-char (point-min))
    (list-mode-visit-row)
    (should (equal (brush-mode--prompt-input) "echo first"))
    (should-not brush-mode--history-index)
    (should (equal brush-mode--history-draft ""))
    (brush-history-next)
    (should (equal (brush-mode--prompt-input) "echo first"))
    (should (brush-mode--in-prompt-p))
    (should (= (seq-length brush-mode--session) 2))
    (brush-mode--recall-command "echo one\necho two")
    (should (equal (brush-mode--prompt-input) "echo one\necho two"))))

(ert-deftest brush-mode-cancel-clears-running-and-queue ()
  "`brush-cancel' cancels the running command and queued commands."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "sleep 5")
    (brush-mode-test--submit "echo queued")
    (should (= (seq-length brush-mode--session) 2))
    (brush-cancel)
    (brush-mode-test--wait-idle)
    (should (cl-every
             (lambda (row)
               (eq (brush-execution-state
                    (brush-execution-row-execution row))
                   'cancelled))
             list-mode-rows))
    (brush-mode-test--submit "echo after")
    (brush-mode-test--wait-idle)
    (let ((last-row (car (last list-mode-rows))))
      (should (equal (brush-mode-test--cells last-row)
                     (list (format-time-string
                            "%H:%M:%S"
                            (brush-execution-started
                             (brush-execution-row-execution last-row)))
                           "0" "echo after"))))))

(ert-deftest brush-mode-revert-resets-session-and-history ()
  "Reverting replaces the session, closes the old shell and clears history."
  (brush-mode-test--with-buffer
    (let ((directory (make-temp-file "brush-mode-revert-" t))
          old cwd)
      (unwind-protect
          (progn
            (brush-mode-test--submit
             (format "cd %s" (shell-quote-argument directory)))
            (brush-mode-test--wait-idle)
            (brush-mode-test--submit "echo old")
            (brush-mode-test--wait-idle)
            (brush-mode--set-prompt-input "draft")
            (goto-char (point-max))
            (brush-history-previous)
            (should (equal (brush-mode--prompt-input) "echo old"))
            (setq old brush-mode--session
                  cwd (brush-session-cwd old))
            (revert-buffer t t)
            (should-not (eq brush-mode--session old))
            (should-not (brush-session-handle old))
            (should (= (seq-length brush-mode--session) 0))
            (should (equal (file-name-as-directory
                            (file-truename
                             (brush-session-cwd brush-mode--session)))
                           (file-name-as-directory
                            (file-truename cwd))))
            (should (null list-mode-rows))
            (should-not brush-mode--history)
            (should-not brush-mode--history-index)
            (should (equal (brush-mode--prompt-input) ""))
            (should (brush-mode--in-prompt-p))
            (brush-history-previous)
            (should (equal (brush-mode--prompt-input) ""))
            (brush-mode-test--submit "echo fresh")
            (brush-mode-test--wait-idle)
            (should (= (seq-length brush-mode--session) 1))
            (should (equal (brush-mode-test--cells (car list-mode-rows))
                           (list (format-time-string
                                  "%H:%M:%S"
                                  (brush-execution-started
                                   (brush-execution-row-execution
                                    (car list-mode-rows))))
                                 "0" "echo fresh"))))
        (when (brush-mode--session-live-p)
          (brush-session-close brush-mode--session))
        (delete-directory directory t)))))

(ert-deftest brush-mode-status-face-follows-exit-code ()
  "Zero status uses the success face and non-zero status uses error."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "true")
    (brush-mode-test--wait-idle)
    (should (equal (list-row-cell-faces (car list-mode-rows))
                   '(("?" . success))))
    (brush-mode-test--submit "false")
    (brush-mode-test--wait-idle)
    (let ((row (car (last list-mode-rows))))
      (should (equal (list-row-cell-faces row) '(("?" . error))))
      (should (equal (nth 1 (brush-mode-test--cells row)) "1")))))

(ert-deftest brush-mode-exit-disables-prompt ()
  "An exit command keeps the table and turns the prompt read-only."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "echo first")
    (brush-mode-test--submit "exit 5")
    (brush-mode-test--submit "echo never")
    (brush-mode-test--wait-idle)
    (should-not (brush-session-handle brush-mode--session))
    (should (string-suffix-p "[session ended]" (buffer-string)))
    (let ((executions (brush-session-executions brush-mode--session)))
      (should (= (length executions) 3))
      (should (eq (brush-execution-state (nth 0 executions)) 'done))
      (should (eq (brush-execution-state (nth 1 executions)) 'done))
      (should (= (brush-execution-status (nth 1 executions)) 5))
      (should (eq (brush-execution-state (nth 2 executions)) 'cancelled)))
    (should-error (brush-submit) :type 'user-error)))

(ert-deftest brush-mode-kill-cancels-pending-and-runs-callbacks ()
  "Killing a brush buffer cancels work and invokes pending callbacks."
  (let (callbacks)
    (let ((list-mode-evil-auto-enable nil)
          (brush-evil-auto-enable nil)
          (buffer (generate-new-buffer "*brush-test-kill*")))
      (unwind-protect
          (with-current-buffer buffer
            (brush-mode)
            (let ((session brush-mode--session))
              (brush-session-run-async
               session "sleep 5"
               (lambda (execution)
                 (push (cons 'running execution) callbacks)))
              (brush-session-run-async
               session "echo no"
               (lambda (execution)
                 (push (cons 'queued execution) callbacks)))
              (kill-buffer buffer)
              (should-not (buffer-live-p buffer))
              (should-not (brush-session-handle session))
              (should (= (length callbacks) 2))
              (should (cl-every
                       (lambda (event)
                         (eq (brush-execution-state (cdr event))
                             'cancelled))
                       callbacks))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest brush-mode-starts-in-invoking-directory ()
  "`brush' starts its shell in the invoking buffer's directory."
  (let ((directory (make-temp-file "brush-mode-start-" t))
        (brush--session-counter 0)
        buffer)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (created &rest _)
                       (setq buffer created)
                       created)))
            (with-temp-buffer
              (setq default-directory (file-name-as-directory directory))
              (brush)))
          (with-current-buffer buffer
            (should (equal (file-name-as-directory
                            (file-truename
                             (brush-session-cwd brush-mode--session)))
                           (file-name-as-directory
                            (file-truename directory))))
            (should (string-prefix-p
                     (format "%s $ " (abbreviate-file-name directory))
                     (buffer-substring-no-properties (point-min) (point-max))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest brush-mode-entry-counts-sessions ()
  "`brush' names each fresh buffer from the global counter."
  (let ((brush--session-counter 0)
        (buffers nil))
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buffer &rest _) buffer)))
      (unwind-protect
          (progn
            (push (brush) buffers)
            (push (brush) buffers)
            (should (equal (mapcar #'buffer-name (reverse buffers))
                           '("*brush-1*" "*brush-2*"))))
        (dolist (buffer buffers)
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(provide 'brush-mode-test)
;;; brush-mode-test.el ends here
