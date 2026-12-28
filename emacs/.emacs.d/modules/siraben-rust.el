;;; siraben-rust.el --- Rust programming customizations. -*- lexical-binding: t; -*-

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

;; Configures packages and various modes for Rust programming.

;;; Code:

(use-package rust-mode)

(defun siraben-rust-mode ()
  "Use the native parser when available and rust-mode otherwise."
  (interactive)
  (if (and (require 'treesit nil t) (fboundp 'rust-ts-mode)
           (treesit-ready-p 'rust t))
      (rust-ts-mode)
    (rust-mode)))

(defun siraben-rust-format-on-save ()
  "Look up rustfmt at save time so environment changes take effect."
  (when (and (not (file-remote-p default-directory))
             (executable-find "rustfmt"))
    (if (and (featurep 'eglot) (eglot-managed-p))
        ;; rust-analyzer knows the crate's edition.
        (eglot-format-buffer)
      (require 'rust-rustfmt)
      (rust-format-buffer))))

(defun siraben-rust-setup ()
  "Share Rust bindings and formatting between both major modes."
  (local-set-key (kbd "s-b") #'recompile)
  (subword-mode 1)
  (add-hook 'before-save-hook #'siraben-rust-format-on-save nil t))

(add-to-list 'auto-mode-alist '("\\.rs\\'" . siraben-rust-mode))
(add-hook 'rust-mode-hook #'siraben-rust-setup)
(add-hook 'rust-ts-mode-hook #'siraben-rust-setup)

(provide 'siraben-rust)
;;; siraben-rust.el ends here
