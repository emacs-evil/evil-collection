;;; evil-collection-unimpaired.el --- Evil Collection port of Unimpaired -*- lexical-binding: t -*-

;; Copyright (C) 2019 James Nguyen

;; Author: James Nguyen <james@jojojames.com>
;; Maintainer: James Nguyen <james@jojojames.com>
;; Pierre Neidhardt <mail@ambrevar.xyz>
;; URL: https://github.com/emacs-evil/evil-collection
;; Version: 0.0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: evil, unimpaired, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;; `evil' port of unimpaired for `evil-collection'.
;; https://github.com/tpope/vim-unimpaired

;;; Code:
(require 'evil-collection)

;; Externals
(defvar flycheck-current-errors)
(defvar display-line-numbers-type)
(defvar global-hl-line-mode)
(declare-function flyspell-buffer "flyspell")
(declare-function global-hl-line-unhighlight "hl-line")

(defgroup evil-collection-unimpaired nil
  "Evil port of unimpaired for `evil-collection'."
  :group 'evil-collection)

(defcustom evil-collection-unimpaired-want-repeat-mode-integration nil
  "Whether or not to enable `repeat-mode' integration."
  :type 'boolean
  :group 'evil-collection)

(defcustom evil-collection-unimpaired-wrap-with-visual-line-mode nil
  "Whether turning on line wrapping also turns on `visual-line-mode'.
If nil, `visual-line-mode' is only turned on again where turning off
wrapping had turned it off."
  :type 'boolean
  :group 'evil-collection)

(defconst evil-collection-unimpaired-maps '(evil-collection-unimpaired-mode-map))

(defvar evil-collection-unimpaired-mode-map (make-sparse-keymap)
  "Keymap for `evil-collection-unimpaired-mode'.")

(define-minor-mode evil-collection-unimpaired-mode
  "Evil port of unimpaired."
  :lighter " unimpaired"
  :group 'evil-collection-unimpaired)

;;;###autoload
(define-globalized-minor-mode global-evil-collection-unimpaired-mode
  evil-collection-unimpaired-mode evil-collection-unimpaired-mode-on)

(defun evil-collection-unimpaired-mode-on ()
  "Turn on `evil-collection-unimpaired-mode'."
  (evil-collection-unimpaired-mode 1)
  (evil-normalize-keymaps))

(evil-define-motion evil-collection-unimpaired-next-error (count)
  "Go to next error."
  :jump t
  (setq count (or count 1))
  (cond
   ((and (bound-and-true-p flycheck-mode)
         (fboundp 'flycheck-next-error))
    (flycheck-next-error count))
   ((and (bound-and-true-p flymake-mode)
         (fboundp 'flymake-goto-next-error))
    (flymake-goto-next-error count))
   (:default
    (message "No linting modes are on."))))

(evil-define-motion evil-collection-unimpaired-previous-error (count)
  "Go to previous error."
  :jump t
  (evil-collection-unimpaired-next-error (- (or count 1))))

(defun evil-collection-unimpaired--flycheck-count-errors ()
  "Count the number of flycheck errors."
  (length (delete-dups (mapcar 'flycheck-error-line flycheck-current-errors))))

(evil-define-motion evil-collection-unimpaired-first-error ()
  "Go to the first error."
  :jump t
  (cond
   ((and (bound-and-true-p flycheck-mode)
         (fboundp 'flycheck-first-error))
    (flycheck-first-error))
   ((bound-and-true-p flymake-mode)
    (message "flymake unsupported."))
   (:default
    (message "No linting modes are on."))))

(evil-define-motion evil-collection-unimpaired-last-error ()
  "Go to the last error."
  :jump t
  (cond
   ((and (bound-and-true-p flycheck-mode)
         (fboundp 'flycheck-first-error))
    (flycheck-first-error (evil-collection-unimpaired--flycheck-count-errors)))
   ((bound-and-true-p flymake-mode)
    (message "flymake unsupported."))
   (:default
    (message "No linting modes are on."))))

(defconst evil-collection-unimpaired--SCM-conflict-marker "^\\(@@@ .* @@@\\|[<=>]\\{7\\}\\)"
  "A regexp to match SCM conflict marker.")

(evil-define-motion evil-collection-unimpaired-previous-SCM-conflict-marker (count)
  "Go to the previous SCM conflict marker or diff/patch hunk."
  :jump t
  (evil-collection-unimpaired-next-SCM-conflict-marker (- (or count 1))))

(evil-define-motion evil-collection-unimpaired-next-SCM-conflict-marker (count)
  "Go to the next SCM conflict marker or diff/patch hunk."
  :jump t
  (evil-motion-loop (dir (or count 1))
    (cond
     ((> dir 0)
      (forward-line 1)
      (when (not (search-forward-regexp evil-collection-unimpaired--SCM-conflict-marker nil t))
        (forward-line -1))
      (move-beginning-of-line nil))
     (t
      (search-backward-regexp evil-collection-unimpaired--SCM-conflict-marker nil t)
      (move-beginning-of-line nil)))))

(defun evil-collection-unimpaired-paste-above ()
  "Paste above current line with preserving indentation."
  (interactive)
  (let ((indent (current-indentation))
        (column (current-column)))
    (evil-insert-newline-above)
    (indent-to indent)
    (evil-paste-after 1)
    (move-to-column column)))

(defun evil-collection-unimpaired-paste-below ()
  "Paste below current line with preserving indentation."
  (interactive)
  (let ((indent (current-indentation))
        (column (current-column)))
    (evil-insert-newline-below)
    (indent-to indent)
    (evil-paste-after 1)
    (move-to-column column)))

(defun evil-collection-unimpaired-insert-newline-above (count)
  "Insert COUNT blank line(s) above current line."
  (interactive "p")
  (save-excursion (dotimes (_ count) (evil-insert-newline-above)))
  (when (bolp) (forward-char count)))

(defun evil-collection-unimpaired-insert-newline-below (count)
  "Insert COUNT blank line(s) below current line."
  (interactive "p")
  (save-excursion (dotimes (_ count) (evil-insert-newline-below))))

(defun evil-collection-unimpaired--encode (beg end fn)
  "Apply FN from BEG to END."
  (save-excursion
    (goto-char beg)
    (let* ((end (if (eq evil-this-type 'line) (1- end) end))
           (text (buffer-substring-no-properties beg end)))
      (delete-region beg end)
      (insert (funcall fn text)))))

(evil-define-operator evil-collection-unimpaired-url-encode (count &optional beg end)
  "Encode a URL string."
  (interactive "<c><r>")
  (ignore count)
  (evil-collection-unimpaired--encode beg end #'url-encode-url))

(evil-define-operator evil-collection-unimpaired-url-decode (count &optional beg end)
  "Decode a URL string."
  (interactive "<c><r>")
  (ignore count)
  (evil-collection-unimpaired--encode beg end #'url-unhex-string))

(evil-define-operator evil-collection-unimpaired-b64-encode (count &optional beg end)
  "Encode a base64 string."
  (interactive "<c><r>")
  (ignore count)
  (evil-collection-unimpaired--encode beg end #'base64-encode-string))

(evil-define-operator evil-collection-unimpaired-b64-decode (count &optional beg end)
  "Decode a base64 string."
  (interactive "<c><r>")
  (ignore count)
  (evil-collection-unimpaired--encode beg end #'base64-decode-string))

;; https://stackoverflow.com/questions/2423834/move-line-region-up-and-down-in-emacs
(defun evil-collection-unimpaired--move-text (arg)
  "Move text down if ARG is positive, otherwise move text up."
  (cond
   ((and mark-active transient-mark-mode)
    (when (> (point) (mark))
      (exchange-point-and-mark))
    (let ((column (current-column))
          (text (delete-and-extract-region (point) (mark))))
      (forward-line arg)
      (move-to-column column :force)
      (set-mark (point))
      (insert text)
      (exchange-point-and-mark)
      (setq deactivate-mark nil)))
   (t
    (let ((column (current-column)))
      (beginning-of-line)
      (when (or (> arg 0) (not (bobp)))
        (forward-line)
        (when (or (< arg 0) (not (eobp)))
          (transpose-lines arg))
        (forward-line -1))
      (move-to-column column)))))

(defun evil-collection-unimpaired-move-text-down (arg)
  "Move region (transient-mark-mode active) or current line ARG lines down."
  (interactive "*p")
  (evil-collection-unimpaired--move-text arg))

(defun evil-collection-unimpaired-move-text-up (arg)
  "Move region (transient-mark-mode active) or current line ARG lines up."
  (interactive "*p")
  (evil-collection-unimpaired--move-text (- arg)))

;;; 'repeat-mode' integration. Emacs 28+
(defmacro evil-collection-unimpaired-defvar-keymap (name &rest bindings)
  "Define NAME a keymap with BINDINGS."
  (declare (indent 1))
  (cl-assert (cl-evenp (length bindings)))
  `(progn
     (defvar ,name
       (let ((map (make-sparse-keymap)))
         map))
     (evil-collection-define-key nil ',name ,@bindings)))

;; "[b" and "]b"
(evil-collection-unimpaired-defvar-keymap evil-prev-buffer-repeat-map
  "b" #'evil-prev-buffer
  "B" #'evil-next-buffer)
(evil-collection-unimpaired-defvar-keymap evil-next-buffer-repeat-map
  "b" #'evil-next-buffer
  "B" #'evil-prev-buffer)

;; "[e" and "]e"
(evil-collection-unimpaired-defvar-keymap evil-collection-unimpaired-move-text-up-repeat-map
  "e" #'evil-collection-unimpaired-move-text-up
  "E" #'evil-collection-unimpaired-move-text-down)
(evil-collection-unimpaired-defvar-keymap evil-collection-unimpaired-move-text-down-repeat-map
  "e" #'evil-collection-unimpaired-move-text-down
  "E" #'evil-collection-unimpaired-move-text-up)

;; "[q" and "]q"
(evil-collection-unimpaired-defvar-keymap evil-collection-unimpaired-previous-error-repeat-map
  "q" #'evil-collection-unimpaired-previous-error
  "Q" #'evil-collection-unimpaired-next-error)
(evil-collection-unimpaired-defvar-keymap evil-collection-unimpaired-next-error-repeat-map
  "q" #'evil-collection-unimpaired-next-error
  "Q" #'evil-collection-unimpaired-previous-error)

;; Options, on "[o", "]o" and "yo"
(defmacro evil-collection-unimpaired--define-option (name description state setter)
  "Define commands to enable, disable and toggle the option NAME.
DESCRIPTION names the option in docstrings and messages.  STATE is a
form that is non-nil when the option is on.  SETTER is a function called
with non-nil to turn the option on and nil to turn it off."
  (declare (indent 2) (debug (symbolp stringp form form)))
  (cl-flet ((command (verb)
              (intern (format "evil-collection-unimpaired-%s-%s" verb name)))
            (set-option (value)
              `(let ((on ,value))
                 (funcall ,setter on)
                 (message "%s %s" ,description (if on "on" "off")))))
    `(progn
       (evil-define-command ,(command "enable") ()
         ,(format "Turn on %s." description)
         :repeat nil
         ,(set-option t))
       (evil-define-command ,(command "disable") ()
         ,(format "Turn off %s." description)
         :repeat nil
         ,(set-option nil))
       (evil-define-command ,(command "toggle") ()
         ,(format "Toggle %s." description)
         :repeat nil
         ;; Evil clears the echo area once an operator has read its motion.
         (when (evil-operator-state-p)
           (setq evil-write-echo-area t))
         ,(set-option `(not ,state))))))

(defun evil-collection-unimpaired--mode-setter (mode)
  "Return a function that turns the minor MODE on or off."
  (lambda (on) (funcall mode (if on 1 -1))))

(defun evil-collection-unimpaired--cursor-line-p ()
  "Return non-nil if the current line is highlighted."
  (or (bound-and-true-p hl-line-mode)
      (bound-and-true-p global-hl-line-mode)))

(defun evil-collection-unimpaired--set-cursor-line (on)
  "Highlight the current line if ON."
  (if on
      (unless (evil-collection-unimpaired--cursor-line-p)
        (hl-line-mode 1))
    (hl-line-mode -1)
    (when global-hl-line-mode
      (setq-local global-hl-line-mode nil)
      (global-hl-line-unhighlight))))

(defvar-local evil-collection-unimpaired--absolute-numbers t
  "Whether to show absolute line numbers when relative ones are turned off.
Nil if turning on relative line numbers also made line numbers appear.")

(defun evil-collection-unimpaired--relative-numbers-p ()
  "Return non-nil if the current buffer shows relative line numbers."
  (memq display-line-numbers '(relative visual)))

(defun evil-collection-unimpaired--set-relative-numbers (on)
  "Show relative line numbers if ON, else what was shown before them."
  (let ((relative (evil-collection-unimpaired--relative-numbers-p)))
    (cond
     ((not on)
      (setq-local display-line-numbers-type t)
      (when relative
        (display-line-numbers-mode
         (if evil-collection-unimpaired--absolute-numbers 1 -1)))
      (setq evil-collection-unimpaired--absolute-numbers t))
     ((not relative)
      (setq evil-collection-unimpaired--absolute-numbers
            (and display-line-numbers t))
      (setq-local display-line-numbers-type 'relative)
      (display-line-numbers-mode 1)))))

(defun evil-collection-unimpaired--set-search-highlight (on)
  "Highlight all matches of the last search if ON."
  (unless (evil-collection-evil-search-enabled)
    (user-error "Search highlighting needs `evil-search-module' to be `evil-search'"))
  (setq evil-ex-search-highlight-all on)
  (if on
      (when evil-ex-search-pattern
        (evil-ex-search-activate-highlight evil-ex-search-pattern))
    ;; The option is global, but highlights belong to a buffer.
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (evil-ex-delete-hl 'evil-ex-search)))))

(defun evil-collection-unimpaired--set-spelling (on)
  "Check spelling if ON; in programming modes, only comments and strings."
  (if (not on)
      (flyspell-mode -1)
    (if (not (derived-mode-p 'prog-mode))
        (flyspell-mode 1)
      (flyspell-prog-mode)
      ;; It finds comments and strings by their faces.
      (font-lock-ensure))
    ;; Flyspell only checks words as point passes them.
    (flyspell-buffer)))

(defvar-local evil-collection-unimpaired--visual-line nil
  "Whether to restore `visual-line-mode' when wrapping is turned back on.")

(defun evil-collection-unimpaired--set-wrap (on)
  "Wrap long lines if ON, else truncate them.
See also `evil-collection-unimpaired-wrap-with-visual-line-mode'."
  (cond
   (on
    (let ((visual-line (or evil-collection-unimpaired-wrap-with-visual-line-mode
                           (and truncate-lines
                                evil-collection-unimpaired--visual-line))))
      (toggle-truncate-lines -1)
      (when visual-line
        (visual-line-mode 1))))
   ((not truncate-lines)
    (setq evil-collection-unimpaired--visual-line visual-line-mode)
    ;; `visual-line-mode' would restore the old `truncate-lines' later.
    (visual-line-mode -1)
    (toggle-truncate-lines 1))))

(evil-collection-unimpaired--define-option cursor-line "current line highlighting"
  (evil-collection-unimpaired--cursor-line-p)
  #'evil-collection-unimpaired--set-cursor-line)

(evil-collection-unimpaired--define-option search-highlight "search highlighting"
  evil-ex-search-highlight-all
  #'evil-collection-unimpaired--set-search-highlight)

(evil-collection-unimpaired--define-option whitespace "visible whitespace"
  (bound-and-true-p whitespace-mode)
  (evil-collection-unimpaired--mode-setter 'whitespace-mode))

(evil-collection-unimpaired--define-option line-numbers "line numbers"
  display-line-numbers
  (evil-collection-unimpaired--mode-setter 'display-line-numbers-mode))

(evil-collection-unimpaired--define-option relative-numbers "relative line numbers"
  (evil-collection-unimpaired--relative-numbers-p)
  #'evil-collection-unimpaired--set-relative-numbers)

(evil-collection-unimpaired--define-option spelling "spell checking"
  (bound-and-true-p flyspell-mode)
  #'evil-collection-unimpaired--set-spelling)

(evil-collection-unimpaired--define-option fill-column "fill column indicator"
  (bound-and-true-p display-fill-column-indicator-mode)
  (evil-collection-unimpaired--mode-setter 'display-fill-column-indicator-mode))

(evil-collection-unimpaired--define-option wrap "line wrapping"
  (not truncate-lines)
  #'evil-collection-unimpaired--set-wrap)

;;;###autoload
(defun evil-collection-unimpaired-setup ()
  "Set up unimpaired-like bindings."
  (global-evil-collection-unimpaired-mode 1)
  (evil-collection-define-key 'normal 'evil-collection-unimpaired-mode-map
    "[b" 'evil-prev-buffer
    "]b" 'evil-next-buffer
    "[e" 'evil-collection-unimpaired-move-text-up
    "]e" 'evil-collection-unimpaired-move-text-down
    "[l" 'evil-collection-unimpaired-previous-error
    "]l" 'evil-collection-unimpaired-next-error
    "[L" 'evil-collection-unimpaired-first-error
    "]L" 'evil-collection-unimpaired-last-error
    "[q" 'evil-collection-unimpaired-previous-error
    "]q" 'evil-collection-unimpaired-next-error
    "[Q" 'evil-collection-unimpaired-first-error
    "]Q" 'evil-collection-unimpaired-last-error
    "[n" 'evil-collection-unimpaired-previous-SCM-conflict-marker
    "]n" 'evil-collection-unimpaired-next-SCM-conflict-marker
    "[p" 'evil-collection-unimpaired-paste-above
    "]p" 'evil-collection-unimpaired-paste-below
    "[P" 'evil-collection-unimpaired-paste-above
    "]P" 'evil-collection-unimpaired-paste-below
    (kbd "[ SPC") 'evil-collection-unimpaired-insert-newline-above
    (kbd "] SPC") 'evil-collection-unimpaired-insert-newline-below
    "[oc" 'evil-collection-unimpaired-enable-cursor-line
    "[oh" 'evil-collection-unimpaired-enable-search-highlight
    "[ol" 'evil-collection-unimpaired-enable-whitespace
    "[on" 'evil-collection-unimpaired-enable-line-numbers
    "[or" 'evil-collection-unimpaired-enable-relative-numbers
    "[os" 'evil-collection-unimpaired-enable-spelling
    "[ot" 'evil-collection-unimpaired-enable-fill-column
    "[ow" 'evil-collection-unimpaired-enable-wrap
    "]oc" 'evil-collection-unimpaired-disable-cursor-line
    "]oh" 'evil-collection-unimpaired-disable-search-highlight
    "]ol" 'evil-collection-unimpaired-disable-whitespace
    "]on" 'evil-collection-unimpaired-disable-line-numbers
    "]or" 'evil-collection-unimpaired-disable-relative-numbers
    "]os" 'evil-collection-unimpaired-disable-spelling
    "]ot" 'evil-collection-unimpaired-disable-fill-column
    "]ow" 'evil-collection-unimpaired-disable-wrap)
  ;; "yo"; `y' is an operator, so the rest is bound where it reads a motion.
  (evil-collection-define-operator-key 'yank 'evil-collection-unimpaired-mode-map
    "oc" 'evil-collection-unimpaired-toggle-cursor-line
    "oh" 'evil-collection-unimpaired-toggle-search-highlight
    "ol" 'evil-collection-unimpaired-toggle-whitespace
    "on" 'evil-collection-unimpaired-toggle-line-numbers
    "or" 'evil-collection-unimpaired-toggle-relative-numbers
    "os" 'evil-collection-unimpaired-toggle-spelling
    "ot" 'evil-collection-unimpaired-toggle-fill-column
    "ow" 'evil-collection-unimpaired-toggle-wrap)
  (evil-collection-define-key 'visual 'evil-collection-unimpaired-mode-map
    "[e" 'evil-collection-unimpaired-move-text-up
    "]e" 'evil-collection-unimpaired-move-text-down
    "[n" 'evil-collection-unimpaired-previous-SCM-conflict-marker
    "]n" 'evil-collection-unimpaired-next-SCM-conflict-marker)
  (evil-collection-define-key 'motion 'evil-collection-unimpaired-mode-map
    "[u" 'evil-collection-unimpaired-url-encode
    "]u" 'evil-collection-unimpaired-url-decode
    "[6" 'evil-collection-unimpaired-b64-encode
    "]6" 'evil-collection-unimpaired-b64-decode)

  (when evil-collection-unimpaired-want-repeat-mode-integration
    (dolist (cmd '(evil-prev-buffer
                   evil-next-buffer
                   evil-collection-unimpaired-move-text-up
                   evil-collection-unimpaired-move-text-down
                   evil-collection-unimpaired-previous-error
                   evil-collection-unimpaired-next-error))
      (put cmd 'repeat-map (intern (format "%s-repeat-map" cmd))))))

(provide 'evil-collection-unimpaired)
;;; evil-collection-unimpaired.el ends here
