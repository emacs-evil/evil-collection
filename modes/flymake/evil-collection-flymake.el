;;; evil-collection-flymake.el --- Evil Bindings for Flymake -*- lexical-binding: t -*-

;; Copyright (C) 2018, 2022 James Nguyen

;; Author: James Nguyen <james@jojojames.com>
;; Maintainer: James Nguyen <james@jojojames.com>
;; Pierre Neidhardt <mail@ambrevar.xyz>
;; URL: https://github.com/emacs-evil/evil-collection
;; Version: 0.0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: evil, flymake, tools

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
;; Evil bindings for `flymake-mode'.

;;; Code:
(require 'flymake)
(require 'evil-collection)

(defconst evil-collection-flymake-maps '(flymake-mode-map
					 flymake-project-diagnostics-mode-map
					 flymake-diagnostics-buffer-mode-map))

;;;###autoload
(defun evil-collection-flymake-setup ()
  "Set up `evil' bindings for `flymake'."
  (dolist (map '(flymake-diagnostics-buffer-mode-map flymake-project-diagnostics-mode-map))
    (evil-collection-set-readonly-bindings map)
    (evil-collection-bind map
                          'action 'flymake-goto-diagnostic
                          'action-other 'flymake-show-diagnostic
                          'action-stay 'flymake-show-diagnostic
                          'next-item 'flymake-goto-next-error
                          'prev-item 'flymake-goto-prev-error
                          'next-section 'flymake-goto-next-error
                          'prev-section 'flymake-goto-prev-error
                          'next-section-2 'flymake-goto-next-error
                          'prev-section-2 'flymake-goto-prev-error)))

(provide 'evil-collection-flymake)
;;; evil-collection-flymake.el ends here
