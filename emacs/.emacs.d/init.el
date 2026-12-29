;;; init.el --- Entry point for siraben's Emacs -*- lexical-binding: t; -*-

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

;; Welcome to siraben's Emacs init file!
;;
;; See early-init.el for the initial frame settings.  The rest of my
;; configuration lives in modules/, loaded in order below.

;;; Code:

(setq gc-cons-threshold (* 64 1024 1024)
      gc-cons-percentage 0.1
      read-process-output-max (* 1024 1024))

;; Keep scratch at home without changing a project buffer on init reload.
(when (eq (current-buffer) (get-buffer "*scratch*"))
  (setq default-directory "~/"))

;; Define configuration directories
(defvar siraben-root-dir user-emacs-directory
  "The root directory of the Emacs configuration.")

(defvar siraben-modules-dir
  (expand-file-name "modules/" siraben-root-dir)
  "The directory that contains all the modules for my configuration.")

;; Add modules to load path
(add-to-list 'load-path siraben-modules-dir)

;; Set custom file location (but don't load it automatically)
(setq custom-file (expand-file-name "custom.el" siraben-root-dir))

;; Give package loading more headroom.  The interactive limits return
;; automatically, including when a module signals an error.
(let ((gc-cons-threshold (* 128 1024 1024))
      (gc-cons-percentage 0.6))
  ;; Load configuration modules
  (require 'siraben-core)
  (require 'siraben-capabilities)
  (require 'siraben-packages)
  (require 'siraben-projects)

  (require 'siraben-ui)
  (require 'siraben-modeline)
  (require 'siraben-fonts)
  (require 'siraben-editor)
  (require 'siraben-keybindings)
  (require 'siraben-programming)
  (require 'siraben-shell)
  (require 'siraben-org)

  ;; Load OS-specific configuration
  (pcase system-type
    ('gnu/linux (require 'siraben-linux))
    ('darwin (require 'siraben-macos))))

;;; init.el ends here
