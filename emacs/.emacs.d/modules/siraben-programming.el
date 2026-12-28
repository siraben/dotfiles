;;; siraben-programming.el --- Load programming language configuration -*- lexical-binding: t; -*-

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

;; Set shared programming-mode defaults and load language-specific modules.

;;; Code:

(global-set-key (kbd "M-C") 'comment-or-uncomment-region)

(defun siraben-prog-mode-defaults ()
  "Default programming mode hook, useful with any programming language."
  (electric-pair-local-mode 1)
  (setq-local comment-auto-fill-only-comments t)
  (font-lock-add-keywords
   nil '(("\\<\\(\\(FIX\\(ME\\)?\\|TODO\\|REFACTOR\\):\\)"
          1 font-lock-warning-face t))))

(add-hook 'prog-mode-hook #'siraben-prog-mode-defaults)

;; https://emacs.stackexchange.com/questions/8135/why-does-compilation-buffer-show-control-characters
(require 'ansi-color)

;; Color only the new process output, not the entire growing buffer.
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

(defcustom siraben-format-on-save t
  "Format C, C++ and Rust buffers before saving when their tools are ready."
  :type 'boolean :group 'tools)
(put 'siraben-format-on-save 'safe-local-variable #'null)

(defun siraben-format-on-save-p ()
  "Avoid running the wrong formatter while a project shell is unavailable."
  (and siraben-format-on-save
       (not (file-remote-p default-directory))
       (not (bound-and-true-p untrusted-content))
       siraben-project--ready
       siraben-project--environment-ok
       (not siraben-project--waiting)
       (not (bound-and-true-p envrc--running))
       (not (memq (bound-and-true-p envrc--status) '(denied error)))
       (not (getenv "NIX_DIRENV_DID_FALLBACK"))))

(require 'siraben-c)
(require 'siraben-coq)
(require 'siraben-forth)
(require 'siraben-haskell)
(require 'siraben-lisp)
(require 'siraben-nix)
(require 'siraben-prolog)
(require 'siraben-rust)
(require 'siraben-sml)
(require 'siraben-typescript)
(require 'siraben-ocaml)

(provide 'siraben-programming)
;;; siraben-programming.el ends here
