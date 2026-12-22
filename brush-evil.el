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
;; The prompt enters the evil insert state and the table enters the
;; normal state.  The normal state mirrors the table keys of
;; `list-mode-evil': TAB toggles output, RET visits or recalls the
;; command, d opens details, o visits in another window, and the
;; zo/zc/za/zR/zM keys expand and collapse output.  Evil motions stay
;; untouched.  `brush-mode' turns off `list-mode-evil-mode' in its own
;; buffers, because this layer owns both the table and prompt bindings.
;;
;; Design notes for a change in this file:
;;
;; - `evil-define-key' is a macro, so the table goes through the
;;   function `evil-define-minor-mode-key' instead.  A string key is
;;   parsed with `key-parse' first.
;; - The state sync runs from `post-command-hook', so the key that
;;   moves point into or out of the prompt sees the right state on the
;;   next command.  ESC in the prompt stays normal until `i' or another
;;   prompt command enters insert.

;;; Code:

(declare-function evil-define-minor-mode-key "evil" (state mode key def))
(declare-function evil-insert-state "evil" (&optional force))
(declare-function evil-insert-state-p "evil" (&optional state))
(declare-function evil-normal-state "evil" (&optional force))
(declare-function list-mode-evil-mode "list-mode-evil" (&optional arg))

(unless (fboundp 'evil-define-minor-mode-key)
  (require 'evil))

(require 'brush-mode)

(defvar brush-evil-keys
  '(([remap evil-ret] . list-mode-visit-row)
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

(defun brush-evil--sync-state ()
  "Enter insert on the prompt and normal in the table."
  (when (derived-mode-p 'brush-mode)
    (if (brush-mode--in-prompt-p)
        (unless (or (evil-insert-state-p)
                    (memq this-command '(evil-force-normal-state
                                         evil-normal-state)))
          (evil-insert-state))
      (when (evil-insert-state-p)
        (evil-normal-state)))))

(define-minor-mode brush-evil-local-mode
  "Minor mode that installs the evil bindings of `brush-evil-mode'."
  :group 'brush
  :lighter nil
  :interactive nil
  (if brush-evil-local-mode
      (progn
        (brush-evil--install)
        (add-hook 'post-command-hook #'brush-evil--sync-state nil t))
    (remove-hook 'post-command-hook #'brush-evil--sync-state t)))

(defun brush-evil--enable-buffer ()
  "Turn on the brush evil layer in a brush buffer."
  (when (derived-mode-p 'brush-mode)
    (when (bound-and-true-p list-mode-evil-mode)
      (list-mode-evil-mode -1))
    (brush-evil-local-mode 1)
    (brush-evil--sync-state)))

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
