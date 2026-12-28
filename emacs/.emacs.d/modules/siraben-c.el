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
(use-package clang-format
  :commands clang-format-buffer)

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

(defun siraben-c-format-on-save ()
  "Use the project's clang-format only when it specifies a style file."
  (when (and (not (file-remote-p default-directory))
             (executable-find "clang-format")
             (or (locate-dominating-file default-directory ".clang-format")
                 (locate-dominating-file default-directory "_clang-format")))
    (clang-format-buffer "file" buffer-file-name)))

(defun siraben-c-enable-formatting ()
  "Check the current environment at save time."
  (add-hook 'before-save-hook #'siraben-c-format-on-save nil t))

(defun siraben-c-setup ()
  "Configure C indentation and symbols."
  (electric-indent-local-mode 1)
  (setq-local prettify-symbols-alist c-prettify-symbols-alist)
  (prettify-symbols-mode 1))

(add-hook 'c-mode-hook #'siraben-c-setup)
(dolist (hook '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook))
  (add-hook hook #'siraben-c-enable-formatting))

(with-eval-after-load 'cc-mode
  (define-key c-mode-base-map (kbd "s-b") #'recompile))

(provide 'siraben-c)
;;; siraben-c.el ends here
