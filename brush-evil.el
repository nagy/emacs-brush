;;; brush-evil.el --- Evil bindings for brush-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nagy
;;
;; Author: Daniel Nagy <https://github.com/nagy>
;; URL: https://github.com/nagy/emacs-brush
;; Keywords: tools convenience
;; This file is not part of GNU Emacs.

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
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Optional evil layer for `brush-mode'.  The package does not depend
;; on evil, so a user without it installs nothing.  `brush-mode' loads
;; this file once evil loads, and enables the bindings in every brush
;; buffer while `brush-evil-auto-enable' holds, which is the default.
;;
;; Evil state stays under user control: the layer does not switch
;; between insert and normal as point moves.  Insert commands jump to
;; the prompt and enter Insert state: i, a, A and O go to the end of
;; the prompt input, while I and gI go to its beginning.  The normal
;; state mirrors the table keys of `list-mode-evil': TAB toggles
;; output, RET visits or recalls the command, d opens details, o visits
;; in another window, and the zo/zc/za/zR/zM keys expand and collapse
;; output.
;; On the prompt line, RET submits the command in normal state too,
;; through the prompt module of `list-mode'.
;; G also scrolls its target line to the bottom of the window; other
;; evil motions stay untouched.  `brush-mode' turns off
;; `list-mode-evil-mode' in its own buffers, because this layer owns
;; both the table and prompt bindings.
;;
;; Design notes for a change in this file:
;;
;; - `evil-define-key' is a macro, so the table goes through the
;;   function `evil-define-minor-mode-key' instead.  A string key is
;;   parsed with `key-parse' first.

;;; Code:

(declare-function evil-define-minor-mode-key "evil" (state mode key def))
(declare-function evil-goto-line "evil-commands" (count))
(declare-function evil-insert "evil-commands" (count &optional vcount skip-empty-lines))
(declare-function evil-scroll-line-to-bottom "evil-commands" (count))
(declare-function evil-set-command-properties "evil-common" (command &rest properties))
(declare-function list-mode-evil-mode "list-mode-evil" (&optional arg))
(declare-function list-mode-prompt-focus "list-mode-prompt" ())
(declare-function list-mode-prompt-input-start "list-mode-prompt" ())
(declare-function list-mode-prompt-submit "list-mode-prompt" ())

(unless (fboundp 'evil-define-minor-mode-key)
  (require 'evil))

(require 'brush-mode)

(defun brush-evil-goto-line (count)
  "Go to line COUNT and scroll that line to the bottom of the window."
  (interactive (list (when current-prefix-arg
                       (prefix-numeric-value current-prefix-arg))))
  (evil-goto-line count)
  (evil-scroll-line-to-bottom nil))

(evil-set-command-properties 'brush-evil-goto-line
                             :jump t
                             :type 'line
                             :repeat 'motion
                             :keep-visual t)

(defun brush-evil--insert-at-prompt (beginning)
  "Enter Insert state in the prompt.
Move to the beginning of the prompt input when BEGINNING is non-nil,
otherwise to its end."
  (let ((start (list-mode-prompt-input-start)))
    (unless start
      (user-error "The prompt is not editable"))
    (list-mode-prompt-focus)
    (when beginning
      (goto-char start))
    (evil-insert 1)))

(defun brush-evil-insert-at-prompt-end ()
  "Move to the end of the prompt input and enter Insert state."
  (interactive)
  (brush-evil--insert-at-prompt nil))

(defun brush-evil-insert-at-prompt-start ()
  "Move to the beginning of the prompt input and enter Insert state."
  (interactive)
  (brush-evil--insert-at-prompt t))

(evil-define-minor-mode-key 'normal 'list-mode-prompt-local-mode
                            (kbd "RET") #'list-mode-prompt-submit)

(defvar brush-evil-keys
  '(([remap evil-goto-line] . brush-evil-goto-line)
    ([remap evil-insert] . brush-evil-insert-at-prompt-end)
    ([remap evil-append] . brush-evil-insert-at-prompt-end)
    ([remap evil-insert-line] . brush-evil-insert-at-prompt-start)
    ([remap evil-append-line] . brush-evil-insert-at-prompt-end)
    ([remap evil-insert-0-line] . brush-evil-insert-at-prompt-start)
    ([remap evil-open-above] . brush-evil-insert-at-prompt-end)
    ([remap evil-ret] . list-mode-visit-row)
    ([remap evil-open-below] . list-mode-visit-row-other-window)
    ([remap evil-change-whole-line] . list-mode-sort)
    ("d" . list-mode-show-detail)
    ("TAB" . list-mode-toggle-row)
    ("zo" . list-mode-expand-row)
    ("zc" . list-mode-collapse-row)
    ("za" . list-mode-toggle-row)
    ("zR" . list-mode-expand-all)
    ("zM" . list-mode-collapse-all)
    ("<mouse-2>" . list-mode-mouse-visit)
    ("C-c C-c" . brush-cancel))
  "Keys that `brush-evil-local-mode' binds in normal state.
A key is a key string or a `[remap COMMAND]' vector, and the value is
the command to run.")

(defun brush-evil--key (key)
  "Return KEY as a key sequence for `define-key'."
  (if (stringp key) (key-parse key) key))

(defun brush-evil--install ()
  "Bind `brush-evil-keys' in the current buffer."
  (dolist (pair brush-evil-keys)
    (evil-define-minor-mode-key 'normal 'brush-evil-local-mode
                                (brush-evil--key (car pair))
                                (cdr pair))))

(define-minor-mode brush-evil-local-mode
  "Minor mode that installs the evil bindings of `brush-evil-mode'."
  :group 'brush
  :lighter nil
  :interactive nil
  (when brush-evil-local-mode
    (brush-evil--install)))

(defun brush-evil--enable-buffer ()
  "Turn on the brush evil layer in a brush buffer."
  (when (derived-mode-p 'brush-mode)
    (when (bound-and-true-p list-mode-evil-mode)
      (list-mode-evil-mode -1))
    (brush-evil-local-mode 1)))

(defun brush-evil--auto-enable ()
  "Enable the local evil layer in a brush buffer when the option allows."
  (when brush-evil-auto-enable
    (brush-evil--enable-buffer)))

;;;###autoload
(define-minor-mode brush-evil-mode
  "Global minor mode that gives `brush-mode' buffers evil bindings."
  :global t
  :group 'brush
  :lighter nil
  :interactive (brush-mode)
  (if brush-evil-mode
      (progn
        (add-hook 'brush-mode-hook #'brush-evil--enable-buffer)
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer
            (brush-evil--enable-buffer))))
    (remove-hook 'brush-mode-hook #'brush-evil--enable-buffer)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (bound-and-true-p brush-evil-local-mode)
          (brush-evil-local-mode -1))))))

(provide 'brush-evil)
;;; brush-evil.el ends here
