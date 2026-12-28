;;; siraben-lisp.el --- Configure Lisp-family editing support -*- lexical-binding: t; -*-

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

;; Enable structural editing, delimiter highlighting, and related packages for
;; Lisp-family modes.

;;; Code:

(require 'paren)

(defun siraben-enable-lisp-editing-modes ()
  "Enables a collection of modes for editing Lisp code."
  (interactive)
  (setq-local show-paren-style 'mixed)
  (electric-pair-local-mode -1)
  (paredit-mode 1)
  (rainbow-delimiters-mode 1)
  (aggressive-indent-mode 1))

(defvar siraben-lispy-mode-hooks
  '(clojure-mode-hook
    emacs-lisp-mode-hook
    lisp-mode-hook
    scheme-mode-hook
    racket-mode-hook))

(dolist (hook siraben-lispy-mode-hooks)
  (add-hook hook #'siraben-enable-lisp-editing-modes))

(use-package scheme
  :straight nil
  :config
  (setq scheme-program-name "guile"))

(add-hook 'ielm-mode-hook #'siraben--setup-ielm)

(defun siraben--setup-ielm ()
  "Configure IELM mode."
  (siraben-enable-lisp-editing-modes)
  (undo-tree-mode -1)
  (aggressive-indent-mode -1))

(defun siraben-lisp-flymake ()
  "Avoid asking Flymake to compile scratch or untrusted Lisp."
  (when (and buffer-file-name
             (or (not (fboundp 'trusted-content-p)) (trusted-content-p)))
    (flymake-mode 1)))

(add-hook 'emacs-lisp-mode-hook #'siraben-lisp-flymake)

(use-package racket-mode)

(defun siraben-racket-tools ()
  "Start XP only when this buffer's environment supplies Racket."
  (when (and (derived-mode-p 'racket-mode)
             (executable-find (if (consp racket-program)
                                  (car racket-program)
                                racket-program)))
    (racket-xp-mode 1)))

(add-hook 'siraben-project-tools-hook #'siraben-racket-tools)

(provide 'siraben-lisp)
;;; siraben-lisp.el ends here
