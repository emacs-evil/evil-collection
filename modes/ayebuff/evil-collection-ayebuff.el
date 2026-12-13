;;; evil-collection-ayebuff.el --- Bindings for `ayebuff' -*- lexical-binding: t -*-

;; Copyright (C) 2026 James Nguyen

;; Author: James Nguyen <james@jojojames.com>
;; Pierre Neidhardt <mail@ambrevar.xyz>
;; Maintainer: James Nguyen <james@jojojames.com>
;; Pierre Neidhardt <mail@ambrevar.xyz>
;; URL: https://github.com/emacs-evil/evil-collection
;; Version: 3.0.3
;; Package-Requires: ((emacs "29.1") (evil "1.2.13"))
;; Keywords: evil, tools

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
;;; Bindings for ayebuff.

;;; Code:
(require 'evil-collection)
(require 'ayebuff nil t)

(defvar ayebuff-mode-map)
(defconst evil-collection-ayebuff-maps '(ayebuff-mode-map))

;;;###autoload
(defun evil-collection-ayebuff-setup ()
  "Set up `evil' bindings for `ayebuff'."
  (evil-set-initial-state 'ayebuff-mode 'normal)
  (evil-collection-inhibit-insert-state 'ayebuff-mode-map)

  (evil-collection-define-key 'normal 'ayebuff-mode-map
    (kbd "C-d") (if evil-want-C-d-scroll
                    'evil-scroll-down
                  'ayebuff-flag-backward)

    "t" 'ayebuff-toggle-marks

    ;; mark
    (kbd "DEL") 'ayebuff-unmark-backward
    (kbd "M-DEL") 'ayebuff-unmark-all

    ;; immediate operations
    (kbd "M-o") 'ayebuff-visit-only-window
    "X" 'ayebuff-bury
    "o" 'ayebuff-sort
    (kbd "TAB") 'ayebuff-next-group
    (kbd "<backtab>") 'ayebuff-previous-group
    (kbd "M-n") 'ayebuff-next-group
    (kbd "M-p") 'ayebuff-previous-group

    ;; marked operations
    "S" 'ayebuff-save
    "D" 'ayebuff-kill
    "V" 'ayebuff-revert
    "T" 'ayebuff-toggle-read-only
    "M" 'ayebuff-toggle-modified)

  (evil-collection-define-key 'visual 'ayebuff-mode-map
    "m" 'ayebuff-mark
    "u" 'ayebuff-unmark
    "d" 'ayebuff-flag)

  (evil-collection-bind 'ayebuff-mode-map
                        'mark 'ayebuff-mark
                        'unmark 'ayebuff-unmark
                        'unmark-all 'ayebuff-unmark-all
                        'toggle-all 'ayebuff-toggle-marks
                        'mark-delete 'ayebuff-flag
                        'execute-marks 'ayebuff-kill-flagged
                        'action 'ayebuff-visit
                        'action-other 'ayebuff-visit-other-window
                        'action-stay 'ayebuff-display
                        'next-section 'ayebuff-next-group
                        'prev-section 'ayebuff-previous-group
                        'next-section-2 'ayebuff-next-group
                        'prev-section-2 'ayebuff-previous-group
                        'jump 'ayebuff-jump
                        'refresh 'ayebuff-refresh
                        'describe-mode 'describe-mode
                        'quit 'quit-window
                        'quit-save 'quit-window
                        'quit-cancel 'quit-window))

(provide 'evil-collection-ayebuff)
;;; evil-collection-ayebuff.el ends here
