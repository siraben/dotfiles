;;; early-init.el --- Configure Emacs before package and frame startup -*- lexical-binding: t; -*-

;;; License:

;; This program is free software: you can redistribute it and/or modify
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

;; Keep package.el from loading packages before init.el bootstraps the
;; straight.el/use-package setup.

;;; Code:

(setq package-enable-at-startup nil
      inhibit-startup-screen t
      initial-scratch-message nil)

;; Log background compiler diagnostics without splitting the active window.
(setq native-comp-async-report-warnings-errors 'silent)

;; Remove UI elements early to prevent flashing
(menu-bar-mode -1)
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))
(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode -1))
(setq-default cursor-type 'box)

(when (eq system-type 'darwin)
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark)))

;;; early-init.el ends here
