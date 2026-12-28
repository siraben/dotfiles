;;; siraben-c.el --- Configure Emacs for C and C++ development -*- lexical-binding: t; -*-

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

;; Configures packages and various modes for C programming.

;;; Code:

;; Code auto completion packages for C code.
(use-package clang-format+)

(defvar c-prettify-symbols-alist
  '(("->"     . ?→)
    ("!"      . ?¬)
    ("&&"     . ?∧)
    ("||"     . ?∨)
    ("!="     . ?≠)
    ("=="     . ?≡)
    ("<="     . ?≤)
    (">="     . ?≥)
    ("<<"     . ?≪)
    (">>"     . ?≫)
    ("..."    . ?…)
    ("*"      . ?∗)
    ("="      . ?≔)
    ("x_1" . (?x (Br . Bl) ?₁))
    ("x_2" . (?x (Br . Bl) ?₂))
    ("y_1" . (?y (Br . Bl) ?₁))
    ("y_2" . (?y (Br . Bl) ?₂))))

(require 'siraben-capabilities)

(defun siraben--maybe-enable-clang-format ()
  "Use clang-format for CC Mode when supplied by the project."
  (when (derived-mode-p 'c-mode 'c++-mode)
    (cond ((siraben-have-p "clang-format") (clang-format+-mode 1))
          ((bound-and-true-p clang-format+-mode) (clang-format+-mode -1)))))

(defun siraben-c-setup ()
  "Configure C indentation and symbols."
  (electric-indent-local-mode 1)
  (setq-local prettify-symbols-alist c-prettify-symbols-alist)
  (prettify-symbols-mode 1))

(add-hook 'c-mode-hook #'siraben-c-setup)
(add-hook 'siraben-project-tools-hook #'siraben--maybe-enable-clang-format)

(with-eval-after-load 'cc-mode
  (define-key c-mode-base-map (kbd "s-b") #'recompile))

(provide 'siraben-c)
;;; siraben-c.el ends here
