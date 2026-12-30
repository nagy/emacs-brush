;;; brush-mode-test.el --- Tests for the brush major mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT tests for `brush-mode': prompt rendering, row cells, async
;; updates, output cleanup, history, cancellation, exit and lifecycle.

;;; Code:

(require 'ert)
(require 'bookmark)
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
  (list-mode-prompt-set-input command)
  (list-mode-prompt-submit))

(defun brush-mode-test--raw (string)
  "Return STRING encoded as unibyte UTF-8 bytes."
  (encode-coding-string string 'utf-8))

(defun brush-mode-test--wait-idle ()
  "Wait for the current buffer's session to finish all queued work."
  (should (brush-mode-test--wait
           (lambda () (not (brush-session-busy-p brush-mode--session))))))

(defun brush-mode-test--cells (row)
  "Return the table cells of ROW as a list."
  (append (list-row-cells row list-mode-columns) nil))

(defun brush-mode-test--face-at (regexp)
  "Return the face at the start of the first REGEXP match."
  (goto-char (point-min))
  (unless (re-search-forward regexp nil t)
    (error "No match for %s" regexp))
  (get-text-property (match-beginning 0) 'face))

(defun brush-mode-test--face-at-group (regexp group)
  "Search REGEXP and return face at capture GROUP."
  (goto-char (point-min))
  (unless (re-search-forward regexp nil t)
    (error "No match for %s" regexp))
  (get-text-property (match-beginning group) 'face))

(ert-deftest brush-mode-starts-with-a-prompt ()
  "A fresh brush buffer has the brush columns and a trailing prompt."
  (brush-mode-test--with-buffer
    (should (eq major-mode 'brush-mode))
    (should (derived-mode-p 'list-mode))
    (should (equal (mapcar #'car list-mode-columns)
                   '("Time" "?" "Command")))
    (should (= (nth 1 (aref list-mode-columns 1)) 1))
    (should (= (plist-get (nthcdr 3 (aref list-mode-columns 0)) :min-width)
               8))
    (should (eq (plist-get (nthcdr 3 (aref list-mode-columns 0)) :face)
                'brush-date))
    (should (= list-mode-indent 1))
    (should visual-line-mode)
    (should (eq (face-attribute 'brush-date :inherit) 'org-date))
    (let ((header (car (last header-line-format))))
      (should (equal (get-text-property (string-search "?" header)
                                        'help-echo
                                        header)
                     "Status")))
    (should (string-suffix-p "$ " (buffer-string)))
    (should list-mode-prompt-mode)
    (should (list-mode-prompt-in-prompt-p))
    (should (eq (key-binding (kbd "C-c C-c")) 'brush-cancel))
    (should (eq (key-binding (kbd "C-c C-u")) 'brush-undo-jump))
    (should (eq (lookup-key brush-mode-map [remap dired-jump]) #'brush-jump))
    (should (eq (lookup-key brush-mode-map [remap tired-jump]) #'brush-jump))
    (should (eq revert-buffer-function 'brush-revert))
    (should-error (list-mode-set-sort "Command"))))

(ert-deftest brush-mode-prompt-separates-cwd-and-marker ()
  "The prompt prefix paints the working directory and separates $."
  (cl-letf (((symbol-function 'tired-shorten-path) nil))
    (brush-mode-test--with-buffer
      (let* ((brush-mode--session (make-brush-session :cwd "/tmp"))
             (prefix (brush-mode--prompt-prefix)))
        (should (equal prefix "/tmp $ "))
        (should (eq (get-text-property 0 'face prefix) 'dired-directory))
        (should-not (get-text-property 5 'face prefix))))))

(ert-deftest brush-mode-prompt-shortens-directory-with-tired ()
  "The prompt applies `tired-shorten-path' before abbreviating."
  (let ((seen nil)
        (cwd (expand-file-name "~/agent/2025/build-bot"))
        (short (expand-file-name "~/lib/build-bot")))
    (cl-letf (((symbol-function 'tired-shorten-path)
               (lambda (path)
                 (setq seen path)
                 short)))
      (brush-mode-test--with-buffer
        (let* ((brush-mode--session (make-brush-session :cwd cwd))
               (prefix (brush-mode--prompt-prefix)))
          (should (equal seen cwd))
          (should (equal prefix "~/lib/build-bot $ "))
          (should (eq (get-text-property 0 'face prefix) 'dired-directory))
          (should-not (get-text-property 15 'face prefix)))))))

(ert-deftest brush-mode-commands-declare-their-modes ()
  "Brush buffer commands are annotated for `brush-mode'."
  (dolist (command '(brush-cancel brush-revert brush-jump brush-undo-jump))
    (should (equal (command-modes command) '(brush-mode))))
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
    (should (equal (list-mode-prompt-input) ""))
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
    (should (save-excursion
              (goto-char (point-min))
              (and (re-search-forward "^hi$" nil t)
                   (null (get-text-property (match-beginning 0) 'face)))))
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'brush-date))))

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

(ert-deftest brush-mode-streams-output-in-order-while-running ()
  "Output rows appear in arrival order while the command runs."
  (brush-mode-test--with-buffer
    (let ((session brush-mode--session))
      (brush-mode-test--submit
       "echo first; sleep 0.4; echo second >&2; sleep 0.4; echo third")
      (let ((execution (car (brush-session-executions session))))
        (should (brush-mode-test--wait
                 (lambda ()
                   (let ((children
                          (and list-mode-rows
                               (list-row-child-rows (car list-mode-rows)))))
                     (and children
                          (equal (mapcar #'brush-output-row-text children)
                                 '("first")))))))
        (should (brush-session-busy-p session))
        (brush-mode-test--wait-idle)
        (let* ((row (car list-mode-rows))
               (children (list-row-child-rows row)))
          (should (list-row-expanded row))
          (should (equal (mapcar #'brush-output-row-stream children)
                         '("stdout" "stderr" "stdout")))
          (should (equal (mapcar #'brush-output-row-text children)
                         '("first" "second" "third"))))
        (should (eq (brush-execution-state execution) 'done))
        (should (equal (brush-execution-stdout execution)
                       "first\nthird\n"))
        (should (equal (brush-execution-stderr execution)
                       "second\n"))))))

(ert-deftest brush-mode-output-prints-as-plain-flush-left-text ()
  "Output prints flush-left without stream tags; stderr uses brush-stderr."
  (brush-mode-test--with-buffer
    (should (eq (face-attribute 'brush-stderr :inherit) 'error))
    (brush-mode-test--submit
     "echo out; echo err >&2; printf 'a long output line wider than the time column\\n'")
    (brush-mode-test--wait-idle)
    (should-not (string-search "stdout" (buffer-string)))
    (should-not (string-search "stderr" (buffer-string)))
    (goto-char (point-min))
    (should (re-search-forward "^out$" nil t))
    (should (brush-output-row-p (list-mode-row-at-point)))
    (should-not (get-text-property (match-beginning 0) 'face))
    (goto-char (point-min))
    (should (re-search-forward "^err$" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face)
                'brush-stderr))
    (goto-char (point-min))
    (should (re-search-forward
             "^a long output line wider than the time column$" nil t))))

(ert-deftest brush-mode-shows-running-row-until-output ()
  "A running command shows a shadowed running line while it has no output."
  (let ((brush-mode--paint-delay 0.01))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "sleep 0.3; echo done")
      (should (brush-mode-test--wait
               (lambda ()
                 (let ((children (and list-mode-rows
                                      (list-row-child-rows
                                       (car list-mode-rows)))))
                   (and children
                        (equal (mapcar #'brush-output-row-stream children)
                               '("running")))))))
      (let* ((row (car list-mode-rows))
             (execution (brush-execution-row-execution row))
             (child (car (list-row-child-rows row))))
        (should (equal (brush-mode-test--cells row)
                       (list (format-time-string
                              "%H:%M:%S"
                              (brush-execution-started execution))
                             "" "sleep 0.3; echo done")))
        (should (equal (brush-mode-test--cells child)
                       '("running" "" "")))
        (should (equal (list-row-cell-faces child)
                       '(("Time" . shadow))))
        (should (list-row-expanded row))
        (should (= (nth 1 (aref list-mode--render-format 0)) 8))
        (should (save-excursion
                  (goto-char (point-min))
                  (and (re-search-forward "^running$" nil t)
                       (eq (get-text-property (match-beginning 0) 'face)
                           'shadow)))))
      (should (brush-mode-test--wait
               (lambda ()
                 (let ((children (and list-mode-rows
                                      (list-row-child-rows
                                       (car list-mode-rows)))))
                   (and children
                        (equal (mapcar #'brush-output-row-stream children)
                               '("stdout")))))))
      (brush-mode-test--wait-idle)
      (should (equal (mapcar #'brush-output-row-text
                             (list-row-child-rows (car list-mode-rows)))
                     '("done"))))))

(ert-deftest brush-mode-removes-running-row-without-output ()
  "The running row disappears when a command ends with no output."
  (let ((brush-mode--paint-delay 0.01))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "sleep 0.3")
      (should (brush-mode-test--wait
               (lambda ()
                 (let ((children (and list-mode-rows
                                      (list-row-child-rows
                                       (car list-mode-rows)))))
                   (and children
                        (equal (mapcar #'brush-output-row-stream children)
                               '("running")))))))
      (brush-mode-test--wait-idle)
      (let ((row (car list-mode-rows)))
        (should-not (list-row-child-rows row))
        (should-not (list-row-expandable row))
        (should-not (list-row-expanded row))
        (should (= (length (list-mode-visible-rows)) 1))))))

(ert-deftest brush-mode-buffers-partial-output-lines ()
  "Partial output stays hidden until a newline or completion."
  (brush-mode-test--with-buffer
    (let ((session brush-mode--session))
      (brush-mode-test--submit
       "printf one; sleep 0.4; printf ' two\n'; sleep 0.4; printf tail")
      (let ((execution (car (brush-session-executions session))))
        (should (brush-mode-test--wait
                 (lambda ()
                   (member 'stdout
                           (mapcar #'car
                                   (brush-execution-output execution))))))
        (brush-mode--cancel-paint-timer)
        (brush-mode--refresh)
        (should (equal (mapcar #'brush-output-row-stream
                               (list-row-child-rows (car list-mode-rows)))
                       '("running")))
        (should (brush-mode-test--wait
                 (lambda ()
                   (let ((children
                          (and list-mode-rows
                               (list-row-child-rows (car list-mode-rows)))))
                     (and children
                          (equal (mapcar #'brush-output-row-text children)
                                 '("one two")))))))
        (should (brush-session-busy-p session))
        (brush-mode-test--wait-idle)
        (let* ((row (car list-mode-rows))
               (children (list-row-child-rows row)))
          (should (equal (mapcar #'brush-output-row-text children)
                         '("one two" "tail"))))))))

(ert-deftest brush-mode-output-cap-keeps-full-details ()
  "Large output caps child rows and keeps the full text in details."
  (let ((brush-output-line-limit 2))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "seq 1 5")
      (brush-mode-test--wait-idle)
      (let* ((row (car list-mode-rows))
             (execution (brush-execution-row-execution row))
             (state (gethash (brush-execution-id execution)
                             brush-mode--output-states))
             (children (list-row-child-rows row))
             (details (list-row-details row)))
        (should (= (length children) 3))
        (should (= (length (brush-mode-output-state-lines-reversed state)) 2))
        (should (equal (mapcar #'brush-output-row-text (butlast children))
                       '("1" "2")))
        (should (string-match-p "3 more lines"
                                (brush-output-row-text (car (last children)))))
        (should (string-match-p "5" (cdr (assoc "Stdout" details))))
        (should (= (length (list-mode-visible-rows)) 4))))))

(ert-deftest brush-mode-sniffs-known-binary-output ()
  "Known signatures, NUL bytes and short control output classify binary."
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed
     state 'stdout (brush-mode-test--raw "%PDF-1.4\nbody\n"))
    (let ((sniff (brush-mode--output-state-sniff state 'stdout)))
      (should (eq (brush-mode-sniff-kind sniff) 'binary))
      (should (equal (brush-mode-sniff-label sniff) "PDF"))
      (should (= (brush-mode-sniff-bytes sniff) 14))
      (should (equal (brush-mode--binary-summary-text sniff)
                     "[binary output: 14 bytes, PDF]"))
      (should-not (brush-mode-output-state-lines-reversed state))))
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed
     state 'stdout (unibyte-string ?a 0 ?b ?\n))
    (should (brush-mode--output-state-binary-p state 'stdout))
    (should-not (brush-mode-output-state-lines-reversed state)))
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed
     state 'stdout (unibyte-string 1 2 3))
    (brush-mode--output-state-finish-sniff state)
    (should (brush-mode--output-state-binary-p state 'stdout))
    (should-not (brush-mode-output-state-stdout-pending state))))

(ert-deftest brush-mode-sniffs-signatures-across-chunks ()
  "A signature split across chunks is still detected."
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed state 'stdout (unibyte-string ?% ?P))
    (should-not (brush-mode--output-state-binary-p state 'stdout))
    (brush-mode--output-state-feed
     state 'stdout (unibyte-string ?D ?F ?- ?1))
    (should (brush-mode--output-state-binary-p state 'stdout))
    (should (equal (brush-mode-sniff-label
                    (brush-mode--output-state-sniff state 'stdout))
                   "PDF"))))

(ert-deftest brush-mode-sniff-keeps-text-and-ansi-as-text ()
  "Valid UTF-8 and ANSI sequences do not classify as binary."
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed
     state 'stdout (unibyte-string ?h #xc3))
    (should-not (brush-mode--output-state-binary-p state 'stdout))
    (brush-mode--output-state-feed
     state 'stdout (unibyte-string #xa9 ?\n))
    (brush-mode--output-state-feed
     state 'stdout (concat (unibyte-string ?\e ?\[ ?3 ?1 ?m)
                           (brush-mode-test--raw "héllo")
                           (unibyte-string ?\e ?\[ ?0 ?m ?\n)))
    (brush-mode--output-state-finish-sniff state)
    (should (eq (brush-mode-sniff-kind
                 (brush-mode--output-state-sniff state 'stdout))
                'text))
    (should (equal (brush-mode-output-state-lines-reversed state)
                   (list (cons 'stdout "héllo") (cons 'stdout "hé"))))))

(ert-deftest brush-mode-sniff-sees-controls-inside-escapes ()
  "NUL and control bytes inside escape sequences still classify binary."
  (dolist (bytes (list (list ?\e 0)
                       (list ?\e ?\[ 0)
                       (list ?\e ?\] 0)
                       (list ?\e 1 ?x)))
    (let ((state (brush-mode-output-state-create)))
      (brush-mode--output-state-feed
       state 'stdout (apply #'unibyte-string bytes))
      (brush-mode--output-state-finish-sniff state)
      (should (brush-mode--output-state-binary-p state 'stdout)))))

(ert-deftest brush-mode-retracts-lines-when-output-turns-binary ()
  "Previously stored lines disappear once a stream becomes binary."
  (let ((state (brush-mode-output-state-create)))
    (brush-mode--output-state-feed
     state 'stdout (brush-mode-test--raw "first\nsecond\n"))
    (should (= (length (brush-mode-output-state-lines-reversed state)) 2))
    (brush-mode--output-state-feed state 'stderr
                                  (brush-mode-test--raw "problem\n"))
    (brush-mode--output-state-feed state 'stdout (unibyte-string 0))
    (should (brush-mode--output-state-binary-p state 'stdout))
    (should-not (brush-mode--output-state-binary-p state 'stderr))
    (should (equal (brush-mode-output-state-lines-reversed state)
                   (list (cons 'stderr "problem"))))
    (should-not (brush-mode-output-state-stdout-pending state))))

(ert-deftest brush-mode-renders-binary-output-summary ()
  "Binary stdout collapses to a summary while stderr stays visible."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf '%%PDF-1.4\\nbody\\n'; echo problem >&2")
    (brush-mode-test--wait-idle)
    (let* ((row (car list-mode-rows))
           (execution (brush-execution-row-execution row))
           (children (list-row-child-rows row))
           (details (list-row-details row)))
      (should (equal (brush-execution-stdout execution)
                     "%PDF-1.4\nbody\n"))
      (should (equal (brush-execution-stderr execution) "problem\n"))
      (should (equal (mapcar #'brush-output-row-stream children)
                     '("stderr" "stdout")))
      (should (equal (mapcar #'brush-output-row-text children)
                     '("problem" "[binary output: 14 bytes, PDF]")))
      (should (equal (cdr (assoc "Stdout" details))
                     "[binary output: 14 bytes, PDF]"))
      (should (equal (cdr (assoc "Stderr" details)) "problem")))))

(ert-deftest brush-mode-sniff-settings-rebuild-output-state ()
  "Changing a binary sniff setting resets cached output state."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "printf '%%PDF-1.4\\nbody\\n'")
    (brush-mode-test--wait-idle)
    (let* ((row (car list-mode-rows))
           (execution (brush-execution-row-execution row))
           (id (brush-execution-id execution))
           (old-state (gethash id brush-mode--output-states)))
      (should (brush-mode--output-state-binary-p old-state 'stdout))
      (let ((brush-binary-control-ratio 0.5))
        (brush-mode--refresh)
        (let ((new-state (gethash id brush-mode--output-states)))
          (should-not (eq new-state old-state))
          (should (brush-mode--output-state-binary-p new-state 'stdout)))))))

(ert-deftest brush-mode-binary-details-rebuild-sniff-state ()
  "Details update sniff state when the output state is missing."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "printf '%%PDF-1.4\\nbody\\n'")
    (brush-mode-test--wait-idle)
    (let ((row (car list-mode-rows)))
      (clrhash brush-mode--output-states)
      (should (equal (cdr (assoc "Stdout" (list-row-details row)))
                     "[binary output: 14 bytes, PDF]")))))

(ert-deftest brush-mode-history-and-recall ()
  "Submitting populates history and a row recalls its command."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "echo first")
    (brush-mode-test--wait-idle)
    (brush-mode-test--submit "echo second")
    (brush-mode-test--wait-idle)
    (should (equal list-mode-prompt-history
                   '("echo second" "echo first")))
    (goto-char (point-min))
    (list-mode-visit-row)
    (should (equal (list-mode-prompt-input) "echo first"))
    (should (list-mode-prompt-in-prompt-p))
    (brush-mode--recall-command "echo one\necho two")
    (should (equal (list-mode-prompt-input) "echo one\necho two"))))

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

(ert-deftest brush-mode-revert-preserves-prompt-history ()
  "Reverting replaces the session but keeps the prompt history."
  (brush-mode-test--with-buffer
    (let ((directory (make-temp-file "brush-mode-revert-" t))
          old cwd history)
      (unwind-protect
          (progn
            (brush-mode-test--submit
             (format "cd %s" (shell-quote-argument directory)))
            (brush-mode-test--wait-idle)
            (brush-mode-test--submit "echo old")
            (brush-mode-test--wait-idle)
            (should list-mode-prompt-history)
            (setq history list-mode-prompt-history)
            (list-mode-prompt-set-input "draft")
            (setq old brush-mode--session
                  cwd (brush-session-cwd old))
            (revert-buffer t t)
            (should (equal list-mode-prompt-history history))
            (list-mode-prompt-previous)
            (should (equal (list-mode-prompt-input) "echo old"))
            (list-mode-prompt-set-input "")
            (should-not (eq brush-mode--session old))
            (should-not (brush-session-handle old))
            (should (= (seq-length brush-mode--session) 0))
            (should (equal (file-name-as-directory
                            (file-truename
                             (brush-session-cwd brush-mode--session)))
                           (file-name-as-directory
                            (file-truename cwd))))
            (should (null list-mode-rows))
            (should (equal (list-mode-prompt-input) ""))
            (should (list-mode-prompt-in-prompt-p))
            (brush-mode-test--submit "echo fresh")
            (brush-mode-test--wait-idle)
            (should (= (seq-length brush-mode--session) 1))
            (should (equal (brush-mode-test--cells (car list-mode-rows))
                           (list (format-time-string
                                  "%H:%M:%S"
                                  (brush-execution-started
                                   (brush-execution-row-execution
                                    (car list-mode-rows))))
                                 "0" "echo fresh")))
            (should (equal list-mode-prompt-history
                           (cons "echo fresh" history))))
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
    (should-error (list-mode-prompt-submit) :type 'user-error)))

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

(ert-deftest brush-mode-refresh-reuses-execution-rows ()
  "A refresh keeps existing execution rows and their child rows."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "echo one")
    (brush-mode-test--wait-idle)
    (let* ((row (car list-mode-rows))
           (children (list-row-child-rows row)))
      (brush-mode-test--submit "echo two")
      (brush-mode-test--wait-idle)
      (let ((rows list-mode-rows))
        (should (= (length rows) 2))
        (should (eq (car rows) row))
        (should (list-row-expanded row))
        (should (eq (list-row-child-rows row) children))))))

(ert-deftest brush-mode-refresh-recomputes-children-on-limit-change ()
  "Changing the output limit rebuilds the cached child rows."
  (let ((brush-output-line-limit 2))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "seq 1 5")
      (brush-mode-test--wait-idle)
      (let ((row (car list-mode-rows)))
        (should (= (length (list-row-child-rows row)) 3))
        (let ((brush-output-line-limit nil))
          (brush-mode--refresh)
          (let ((new-row (car list-mode-rows)))
            (should (= (length (list-row-child-rows new-row)) 5))
            (should (list-row-expanded new-row))))))))

(ert-deftest brush-mode-empty-output-prepares-once ()
  "A completed command with no output parses its child rows once."
  (brush-mode-test--with-buffer
    (let ((calls 0)
          (original (symbol-function 'brush-mode--output-rows)))
      (cl-letf (((symbol-function 'brush-mode--output-rows)
                 (lambda (execution)
                   (setq calls (1+ calls))
                   (funcall original execution))))
        (brush-mode-test--submit "true")
        (brush-mode-test--wait-idle)
        (let ((before calls))
          (brush-mode--refresh)
          (should (= calls before)))))))

(ert-deftest brush-mode-busy-completion-defers-refresh ()
  "A completion callback waits while the session still has work."
  (let ((brush-mode--paint-delay 60))
    (brush-mode-test--with-buffer
      (let ((renders 0)
            (session brush-mode--session)
            (callback nil))
        (cl-letf (((symbol-function 'brush-mode--refresh)
                   (lambda () (setq renders (1+ renders)))))
          (setq callback (brush-mode--run-callback (current-buffer)))
          (setf (brush-session-queue session) (list 'pending))
          (unwind-protect
              (progn
                (funcall callback nil)
                (should (= renders 0))
                (should brush-mode--paint-timer))
            (setf (brush-session-queue session) nil)
            (brush-mode--cancel-paint-timer))
          (funcall callback nil)
          (should (= renders 1))
          (should-not brush-mode--paint-timer))))))

(ert-deftest brush-mode-default-directory-follows-shell-cd ()
  "The brush buffer's `default-directory' follows shell cd commands."
  (let ((directory (make-temp-file "brush-mode-shell-cd-" t)))
    (unwind-protect
        (brush-mode-test--with-buffer
          (should-not (equal (file-name-as-directory
                              (file-truename default-directory))
                             (file-name-as-directory
                              (file-truename directory))))
          (brush-mode-test--submit (format "cd %s" directory))
          (brush-mode-test--wait-idle)
          (should (equal (file-name-as-directory
                          (file-truename default-directory))
                         (file-name-as-directory
                          (file-truename directory)))))
      (delete-directory directory t))))

(ert-deftest brush-mode-jump-goes-to-parent-directory ()
  "`brush-jump' changes the session to its parent and refreshes the prompt."
  (let* ((root (make-temp-file "brush-mode-jump-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory child)))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session))
                (call-interactively #'brush-jump)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename root))))
                (should (= (seq-length session) 0))
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename root))))
                (should (string-prefix-p
                         (format "%s $ " (abbreviate-file-name
                                            (brush-session-cwd session)))
                         (buffer-substring-no-properties
                          (point-min) (point-max))))
                (brush-mode-test--submit "pwd")
                (brush-mode-test--wait-idle)
                (should (equal (string-trim
                                (brush-execution-stdout
                                 (brush-execution-row-execution
                                  (car list-mode-rows))))
                               (directory-file-name
                                (file-truename root))))))))
      (delete-directory root t))))

(ert-deftest brush-mode-jump-refreshes-after-partial-error ()
  "`brush-jump' refreshes the prompt when the native update errors late."
  (let* ((root (make-temp-file "brush-mode-jump-partial-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory child)))
            (brush-mode-test--with-buffer
              (brush-session-run brush-mode--session "readonly OLDPWD")
              (should-error (brush-jump))
              (should (equal
                       (directory-file-name
                        (file-truename
                         (brush-session-cwd brush-mode--session)))
                       (directory-file-name (file-truename root))))
              (should (equal (file-name-as-directory
                              (file-truename default-directory))
                             (file-name-as-directory
                              (file-truename root))))
              (should (string-suffix-p
                       (format "%s $ " (abbreviate-file-name
                                          (brush-session-cwd
                                           brush-mode--session)))
                       (buffer-substring-no-properties
                        (point-min) (point-max)))))))
      (delete-directory root t))))

(ert-deftest brush-mode-jump-refuses-root-and-closed ()
  "`brush-jump' signals at the root and when the session ended."
  (brush-mode-test--with-buffer
    (brush-session-chdir brush-mode--session "/")
    (should-error (brush-jump) :type 'user-error)
    (brush-mode-test--submit "exit")
    (brush-mode-test--wait-idle)
    (should-error (brush-jump) :type 'user-error))
  (with-temp-buffer
    (should-error (brush-jump) :type 'user-error)))

(ert-deftest brush-mode-undo-jump-walks-back-the-undo-stack ()
  "`brush-undo-jump' walks back recorded directories and stops at the bottom."
  (let* ((root (make-temp-file "brush-mode-undo-jump-" t))
         (middle (expand-file-name "middle" root))
         (leaf (expand-file-name "leaf" middle)))
    (unwind-protect
        (progn
          (make-directory leaf t)
          (let ((default-directory (file-name-as-directory leaf)))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session))
                (call-interactively #'brush-jump)
                (call-interactively #'brush-jump)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename root))))
                (call-interactively #'brush-undo-jump)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename middle))))
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename middle))))
                (should (string-prefix-p
                         (format "%s $ " (abbreviate-file-name middle))
                         (buffer-substring-no-properties
                          (point-min) (point-max))))
                (call-interactively #'brush-undo-jump)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename leaf))))
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename leaf))))
                (should-error (call-interactively #'brush-undo-jump)
                              :type 'user-error)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory (file-truename leaf))))
                (should (= (seq-length session) 0))))))
      (delete-directory root t))))

(ert-deftest brush-mode-shell-cwd-change-clears-undo-history ()
  "A shell command that changes cwd clears `brush-undo-jump' history."
  (let* ((root (make-temp-file "brush-mode-clear-undo-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory child)))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session))
                (call-interactively #'brush-jump)
                (brush-mode-test--submit (format "cd %s" child))
                (brush-mode-test--wait-idle)
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename child))))
                (should-error (call-interactively #'brush-undo-jump)
                              :type 'user-error)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename child))))))))
      (delete-directory root t))))

(ert-deftest brush-mode-unchanged-shell-cwd-keeps-undo-history ()
  "A shell command that keeps the cwd preserves `brush-undo-jump' history."
  (let* ((root (make-temp-file "brush-mode-keep-undo-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory child)))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session))
                (call-interactively #'brush-jump)
                (brush-mode-test--submit "echo hi")
                (brush-mode-test--wait-idle)
                (call-interactively #'brush-undo-jump)
                (should (equal
                         (file-name-as-directory
                          (file-truename (brush-session-cwd session)))
                         (file-name-as-directory
                          (file-truename child))))))))
      (delete-directory root t))))

(ert-deftest brush-mode-find-file-directory-changes-session-directory ()
  "`find-file' on a directory in brush mode cds instead of opening Dired."
  (let* ((root (make-temp-file "brush-mode-find-dir-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory root)))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session)
                    (buffer (current-buffer)))
                (call-interactively
                 (lambda () (interactive) (find-file child)))
                (should (eq (current-buffer) buffer))
                (should-not (derived-mode-p 'dired-mode))
                (should (= (seq-length session) 0))
                (should (equal (file-name-as-directory
                                (file-truename (brush-session-cwd session)))
                               (file-name-as-directory
                                (file-truename child))))
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename child))))
                (call-interactively #'brush-undo-jump)
                (should (equal (file-name-as-directory
                                (file-truename (brush-session-cwd session)))
                               (file-name-as-directory
                                (file-truename root))))))))
      (delete-directory root t))))

(ert-deftest brush-mode-find-directory-expands-abbreviated-path ()
  "An abbreviated directory path is expanded before changing the session."
  (let* ((root (make-temp-file "brush-mode-find-home-" t))
         (child (expand-file-name "child" root))
         (seen nil)
         (process-environment
          (cons (format "HOME=%s" root) process-environment)))
    (unwind-protect
        (progn
          (make-directory child)
          (cl-letf (((symbol-function 'brush-session-chdir)
                     (lambda (_session directory)
                       (setq seen directory)
                       child)))
            (brush-mode-test--with-buffer
              (should (brush-mode--find-directory "~/child"))
              (should (equal seen child)))))
      (delete-directory root t))))

(ert-deftest brush-mode-find-file-regular-file-visits-file ()
  "`find-file' on a regular file in brush mode still visits the file."
  (let* ((root (make-temp-file "brush-mode-find-file-" t))
         (file (expand-file-name "note.txt" root))
         (file-buffer nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert "hello"))
          (let ((default-directory (file-name-as-directory root)))
            (brush-mode-test--with-buffer
              (let ((brush-buffer (current-buffer)))
                (call-interactively
                 (lambda () (interactive) (find-file file)))
                (setq file-buffer (current-buffer))
                (should-not (eq file-buffer brush-buffer))
                (should (equal buffer-file-name file))
                (should-not (derived-mode-p 'dired-mode))))))
      (when (buffer-live-p file-buffer)
        (kill-buffer file-buffer))
      (delete-directory root t))))

(ert-deftest brush-mode-bookmark-directory-changes-session-directory ()
  "Jumping to a directory bookmark in brush mode cds into it."
  (let* ((root (make-temp-file "brush-mode-bookmark-" t))
         (child (expand-file-name "child" root)))
    (unwind-protect
        (progn
          (make-directory child)
          (let ((default-directory (file-name-as-directory root))
                (bookmark-automatically-show-annotations nil)
                (bookmark-fringe-mark nil))
            (brush-mode-test--with-buffer
              (let ((session brush-mode--session)
                    (buffer (current-buffer))
                    (record (list "brush-test-dir"
                                  (cons 'filename
                                        (file-name-as-directory child))
                                  (cons 'position 1))))
                (bookmark-jump record)
                (should (eq (current-buffer) buffer))
                (should-not (derived-mode-p 'dired-mode))
                (should (equal (file-name-as-directory
                                (file-truename (brush-session-cwd session)))
                               (file-name-as-directory
                                (file-truename child))))
                (should (equal (file-name-as-directory
                                (file-truename default-directory))
                               (file-name-as-directory
                                (file-truename child))))))))
      (delete-directory root t))))

(ert-deftest brush-mode-save-buffer-does-not-prompt ()
  "`save-buffer' clears the modified flag without asking for a file."
  (brush-mode-test--with-buffer
    (set-buffer-modified-p t)
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (&rest _) (error "save-buffer prompted"))))
      (save-buffer))
    (should-not buffer-file-name)
    (should-not (buffer-modified-p))))

(ert-deftest brush-mode-find-directory-falls-back-when-closed-or-busy ()
  "The directory handler declines when the session cannot chdir."
  (let ((directory (make-temp-file "brush-mode-find-fallback-" t)))
    (unwind-protect
        (brush-mode-test--with-buffer
          (let ((session brush-mode--session))
            (brush-session-run-async session "sleep 5" #'ignore)
            (should-not (brush-mode--find-directory directory))
            (should (brush-session-cancel session))
            (should (brush-mode-test--wait
                     (lambda () (not (brush-session-busy-p session)))))
            (brush-session-close session)
            (should-not (brush-mode--find-directory directory))))
      (delete-directory directory t))))

(ert-deftest brush-mode-undo-jump-refuses-without-history-and-closed ()
  "`brush-undo-jump' signals with no history, after exit and outside brush."
  (brush-mode-test--with-buffer
    (should-error (brush-undo-jump) :type 'user-error)
    (brush-mode-test--submit "exit")
    (brush-mode-test--wait-idle)
    (should-error (brush-undo-jump) :type 'user-error))
  (with-temp-buffer
    (should-error (brush-undo-jump) :type 'user-error)))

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

(ert-deftest brush-mode-output-format-registry-has-builtins ()
  "The default registry lists the built-in output formats in priority order."
  (should (custom-variable-p 'brush-output-formats))
  (should (equal (mapcar #'brush-output-format-name brush-output-formats)
                 '(diff json http-headers git-status git-log-oneline
                   compiler-diagnostics grep test-runner file-listing)))
  (dolist (face '(diff-header diff-added compilation-info dired-directory))
    (should (facep face))))

(ert-deftest brush-mode-grep-format-styles-existing-paths ()
  "Grep format styles file:line matches and verifies the path exists."
  (let ((directory (make-temp-file "brush-mode-grep-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file (expand-file-name "note.txt" directory)
            (insert "one\ntwo\n"))
          (brush-mode-test--with-buffer
            (brush-mode-test--submit "printf 'note.txt:3:hello\\n'")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^note\\.txt:3:hello$")
                           'compilation-info))
            (goto-char (point-min))
            (re-search-forward "^note\\.txt:3:hello$")
            (should (eq (get-text-property (+ (match-beginning 0) 9) 'face)
                        'compilation-line-number))
            (brush-mode-test--submit "printf 'missing.txt:3:hello\\n'")
            (brush-mode-test--wait-idle)
            (should-not (brush-mode-test--face-at
                         "^missing\\.txt:3:hello$"))))
      (delete-directory directory t))))

(ert-deftest brush-mode-file-listing-format-styles-existing-paths ()
  "File listing format verifies paths and uses Dired faces at the end."
  (let ((directory (make-temp-file "brush-mode-listing-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file (expand-file-name "note.txt" directory)
            (insert "one\n"))
          (make-directory (expand-file-name "subdir/nested" directory) t)
          (make-symbolic-link "note.txt"
                              (expand-file-name "link" directory))
          (brush-mode-test--with-buffer
            (brush-mode-test--submit "ls")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^subdir$")
                           'dired-directory))
            (should (equal (brush-mode-test--face-at "^link$")
                           'dired-symlink))
            (should-not (brush-mode-test--face-at "^note\\.txt$"))
            (brush-mode-test--submit "ls subdir")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^nested$")
                           'dired-directory))
            (brush-mode-test--submit
             "printf 'subdir/\\nmissing.txt\\n'")
            (brush-mode-test--wait-idle)
            (should-not (brush-mode-test--face-at "^subdir/$"))
            (should-not (brush-mode-test--face-at "^missing\\.txt$"))))
      (delete-directory directory t))))

(ert-deftest brush-mode-format-path-checks-use-command-cwd ()
  "Path checks use the command's starting directory and final fallback."
  (let ((directory (make-temp-file "brush-mode-cwd-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file (expand-file-name "note.txt" directory)
            (insert "one\n"))
          (make-directory (expand-file-name "subdir" directory))
          (with-temp-file (expand-file-name "subdir/other.txt" directory)
            (insert "two\n"))
          (brush-mode-test--with-buffer
            (brush-mode-test--submit
             "printf 'note.txt:1:hello\\n'; cd subdir")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^note\\.txt:1:hello$")
                           'compilation-info)))
          (brush-mode-test--with-buffer
            (brush-mode-test--submit
             "cd subdir && printf 'other.txt:1:hello\\n'")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^other\\.txt:1:hello$")
                           'compilation-info))))
      (delete-directory directory t))))

(ert-deftest brush-mode-compiler-format-styles-diagnostics ()
  "Compiler format styles diagnostics with compilation faces."
  (let ((directory (make-temp-file "brush-mode-compiler-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (with-temp-file (expand-file-name "prog.c" directory) (insert ""))
          (brush-mode-test--with-buffer
            (brush-mode-test--submit
             "printf 'prog.c:2:1: error: bad thing\\nmake: *** [Makefile:1] Error 1\\n'")
            (brush-mode-test--wait-idle)
            (should (equal (brush-mode-test--face-at "^prog\\.c:2:1: error")
                           'compilation-info))
            (goto-char (point-min))
            (re-search-forward "^prog\\.c:2:1: error")
            (should (eq (get-text-property (+ (match-beginning 0) 7) 'face)
                        'compilation-line-number))
            (should (equal (brush-mode-test--face-at "error: bad thing$")
                           'compilation-error))))
      (delete-directory directory t))))

(ert-deftest brush-mode-diff-format-styles-lines ()
  "Diff format styles headers, hunks and changed lines."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf 'diff --git a/x b/x\\n--- a/x\\n+++ b/x\\n@@ -1 +1 @@\\n-old\\n+new\\n'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at "^diff --git")
                   'diff-header))
    (should (equal (brush-mode-test--face-at "^@@ -1")
                   'diff-hunk-header))
    (goto-char (point-min))
    (re-search-forward "^\\+new$")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'diff-indicator-added))
    (should (eq (get-text-property (1+ (match-beginning 0)) 'face)
                'diff-added))
    (goto-char (point-min))
    (re-search-forward "^-old$")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'diff-indicator-removed))
    (should (eq (get-text-property (1+ (match-beginning 0)) 'face)
                'diff-removed))))

(ert-deftest brush-mode-diff-format-styles-header-like-hunk-lines ()
  "Diff hunk lines that look like file headers style as content."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf 'diff --git a/x b/x\\n--- a/x\\n+++ b/x\\n@@ -1 +1 @@\\n--- old\\n+++ new\\n'")
    (brush-mode-test--wait-idle)
    (goto-char (point-min))
    (should (re-search-forward "^--- old$" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face)
                'diff-indicator-removed))
    (should (eq (get-text-property (1+ (match-beginning 0)) 'face)
                'diff-removed))
    (goto-char (point-min))
    (should (re-search-forward "^\\+\\+\\+ new$" nil t))
    (should (eq (get-text-property (match-beginning 0) 'face)
                'diff-indicator-added))
    (should (eq (get-text-property (1+ (match-beginning 0)) 'face)
                'diff-added))))

(ert-deftest brush-mode-json-format-styles-valid-json ()
  "JSON format styles valid output and rejects invalid output."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf '{\\n  \"a\": [1, true, null],\\n  \"b\": \"hi\"\\n}\\n'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at-group
                    "^  \\(\"a\"\\): \\[" 1)
                   'font-lock-property-use-face))
    (should (equal (brush-mode-test--face-at-group
                    "^  \"a\": \\[\\(1\\)" 1)
                   'font-lock-number-face))
    (should (equal (brush-mode-test--face-at-group
                    "^  \"a\": \\[1, \\(true\\)" 1)
                   'font-lock-constant-face))
    (should (equal (brush-mode-test--face-at-group
                    "^  \"b\": \\(\"hi\"\\)" 1)
                   'font-lock-string-face))
    (should (equal (brush-mode-test--face-at-group
                    "^  \"a\": \\(\\[\\)" 1)
                   'font-lock-bracket-face))
    (brush-mode-test--submit "printf '{\"bad\": }\\n'")
    (brush-mode-test--wait-idle)
    (should-not (brush-mode-test--face-at "^{\"bad\": }$"))))

(ert-deftest brush-mode-json-fallback-keeps-closing-quote-face ()
  "A JSON string ending in a backslash keeps its closing quote face."
  (let* ((line "\"a\\\\\"")
         (styled (brush-mode--format-json-fontify-line line)))
    (should (eq (get-text-property 0 'face styled)
                'font-lock-string-face))
    (should (eq (get-text-property (1- (length styled)) 'face styled)
                'font-lock-string-face))))

(ert-deftest brush-mode-http-format-styles-headers ()
  "HTTP format styles status lines and header names."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf 'HTTP/1.1 200 OK\\nContent-Type: text/plain\\n\\nx: y\\n'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at-group
                    "^HTTP/1\\.1 \\(200\\)" 1)
                   'success))
    (should (equal (brush-mode-test--face-at "^Content-Type")
                   'font-lock-keyword-face))
    (should-not (brush-mode-test--face-at "^x: y$"))))

(ert-deftest brush-mode-git-status-format-styles-codes ()
  "Git status format styles the two-character status codes."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf '## main\\n M brush.el\\n?? new.txt\\n'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at "^## main$")
                   'font-lock-keyword-face))
    (should (equal (brush-mode-test--face-at "^ M brush\\.el$")
                   'warning))
    (should (equal (brush-mode-test--face-at "^\\?\\? new\\.txt$")
                   'shadow))))

(ert-deftest brush-mode-git-log-format-styles-hashes ()
  "Git log oneline format styles commit hashes."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit "printf 'abc1234 Initial commit\\n'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at "^abc1234")
                   'font-lock-constant-face))))

(ert-deftest brush-mode-test-runner-format-styles-results ()
  "Test runner format colors pass and fail result lines."
  (brush-mode-test--with-buffer
    (brush-mode-test--submit
     "printf '%s\\n' '--- PASS: TestFoo' '--- FAIL: TestBar'")
    (brush-mode-test--wait-idle)
    (should (equal (brush-mode-test--face-at "^--- PASS:") 'success))
    (should (equal (brush-mode-test--face-at "^--- FAIL:") 'error))))

(ert-deftest brush-mode-test-runner-format-covers-common-variants ()
  "Test runner status recognizes Python, TAP directives and Go subtests."
  (should (eq (brush-mode--format-test-line-status
               "test_x (__main__.TestX) ... FAIL")
              'fail))
  (should (eq (brush-mode--format-test-line-status
               "test_x (__main__.TestX) ... ERROR")
              'fail))
  (should (eq (brush-mode--format-test-line-status
               "test_x (__main__.TestX) ... skipped 'no'")
              'skip))
  (should (eq (brush-mode--format-test-line-status "ok 1 # SKIP")
              'skip))
  (should (eq (brush-mode--format-test-line-status "not ok 2 # TODO")
              'skip))
  (should (eq (brush-mode--format-test-line-status
               "    --- FAIL: TestSub")
              'fail)))

(ert-deftest brush-mode-custom-output-format-styles-output ()
  "A custom `brush-output-formats' entry styles matching output."
  (let ((brush-output-formats
         (list
          (brush-output-format-create
           :name 'custom-test
           :init #'brush-mode--format-state-create
           :probe (lambda (_state _lines context)
                    (if (brush-output-context-terminal context)
                        'match
                      'pending))
           :fontify (lambda (_state lines _context)
                      (mapcar (lambda (line)
                                (propertize line 'face 'bold))
                              lines))))))
    (brush-mode-test--with-buffer
      (brush-mode-test--submit "printf 'hello\\n'")
      (brush-mode-test--wait-idle)
      (should (eq (brush-mode-test--face-at "^hello$") 'bold)))))

(ert-deftest brush-mode-formats-with-duplicate-names-both-run ()
  "Format state is keyed by format object, not by its name."
  (let ((second-called nil))
    (let ((brush-output-formats
           (list
            (brush-output-format-create
             :name nil
             :init #'brush-mode--format-state-create
             :probe (lambda (_state _lines _context) 'reject)
             :fontify (lambda (_state lines _context) lines))
            (brush-output-format-create
             :name nil
             :init #'brush-mode--format-state-create
             :probe (lambda (_state _lines context)
                      (when (brush-output-context-terminal context)
                        (setq second-called t)
                        'match))
             :fontify (lambda (_state lines _context)
                        (mapcar (lambda (line)
                                  (propertize line 'face 'bold))
                                lines))))))
      (brush-mode-test--with-buffer
        (brush-mode-test--submit "printf 'hello\\n'")
        (brush-mode-test--wait-idle)
        (should second-called)
        (should (eq (brush-mode-test--face-at "^hello$") 'bold))))))

(ert-deftest brush-mode-rejected-output-format-not-probed-again ()
  "A rejected output format is not probed by later output lines."
  (let ((brush-mode--paint-delay 0.01)
        (calls 0))
    (let ((brush-output-formats
           (list
            (brush-output-format-create
             :name 'rejecting
             :init #'brush-mode--format-state-create
             :probe (lambda (_state _lines _context)
                      (setq calls (1+ calls))
                      'reject)
             :fontify (lambda (_state lines _context) lines)))))
      (brush-mode-test--with-buffer
        (brush-mode-test--submit
         "printf 'one\\n'; sleep 0.2; printf 'two\\n'")
        (should (brush-mode-test--wait
                 (lambda ()
                   (let ((children
                          (and list-mode-rows
                               (list-row-child-rows
                                (car list-mode-rows)))))
                     (and children
                          (equal (mapcar #'brush-output-row-text children)
                                 '("one")))))))
        (brush-mode-test--wait-idle)
        (should (= calls 1))))))

(provide 'brush-mode-test)
;;; brush-mode-test.el ends here
