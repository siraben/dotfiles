;;; siraben-packages.el --- Bootstrap and configure Emacs packages -*- lexical-binding: t; -*-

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

;; Bootstrap straight.el and use-package, then declare package-level
;; configuration shared across the Emacs setup.

;;; Code:

;; These defaults affect macro expansion, so establish them in both the
;; compiler and runtime environments before expanding package declarations.
(eval-and-compile
  (require 'siraben-bootstrap)
  ;; Track saves in Emacs.  Reserve full checkout scans for straight-check-all.
  (defvar straight-check-for-modifications '(check-on-save find-when-checking))
  ;; Emacs owns these libraries, including transitive dependencies.  Nix owns
  ;; the matched vterm Lisp/native pair; straight must not build another copy.
  (setq straight-recipe-overrides
        '((nil (use-package :type built-in) (bind-key :type built-in)
               (eglot :type built-in) (project :type built-in)
               (org :type built-in) (seq :type built-in) (flymake :type built-in)
               (which-key :type built-in) (editorconfig :type built-in)
               (vterm :type built-in))))
  (setq straight-use-package-by-default t
        straight-vc-git-default-clone-depth 1)
  (siraben-bootstrap)
  (require 'use-package)
  ;; Do not turn provisioning/load failures into apparently successful startup.
  (setq use-package-expand-minimally t)

  ;; Load packages as I need them.
  (setq use-package-always-defer t
        use-package-compute-statistics init-file-debug
        use-package-verbose init-file-debug))

(use-package multiple-cursors
  :bind (("C-<" . mc/mark-previous-like-this)
         ("C->" . mc/mark-next-like-this)
         ("C-S-c C-S-c" . mc/edit-lines)
         ("C-M-m" . mc/mark-more-like-this-extended)
         ("s-G" . mc/mark-all-like-this)))

(use-package rainbow-delimiters)

(use-package markdown-mode
  :hook
  (markdown-mode . (lambda ()
                     (markdown-toggle-wiki-links t)))
  :config
  (setq markdown-link-space-sub-char " "
        markdown-wiki-link-alias-first nil
        markdown-enable-math t
        markdown-fontify-code-blocks-natively t))

(use-package magit
  :commands (magit-dispatch magit-blame)
  :bind
  (("C-x g" . magit-dispatch)
   ("M-L" . magit-blame)))

;; Don't show the graph by default in log buffers.  Keep the toggle in Magit.
(with-eval-after-load 'magit-log
  (put 'magit-log-mode 'magit-log-default-arguments
       (remove "--graph" (get 'magit-log-mode 'magit-log-default-arguments))))

(use-package yasnippet
  :hook ((prog-mode text-mode) . yas-minor-mode)
  :init
  (setq yas-snippet-dirs (list (expand-file-name "snippets" siraben-root-dir))))

(use-package yasnippet-snippets
  ;; Parse packaged snippets once per rebuild.  Leave personal snippets
  ;; editable and keep generated files out of both source trees.
  :straight (yasnippet-snippets
             :post-build
             (progn
               (require 'yasnippet)
               (yas-compile-directory
                (straight--build-dir "yasnippet-snippets" "snippets")))))

(use-package paredit
  :hook ((racket-repl-mode . paredit-mode)))

(use-package undo-tree
  :commands (global-undo-tree-mode)
  :hook ((after-init . global-undo-tree-mode))
  :config
  ;; Compress undo-tree history files when gzip is available.  Emacs uses the
  ;; external gzip program for .gz files, which is not installed by default
  ;; on Windows.
  (when (executable-find "gzip")
    (advice-add 'undo-tree-make-history-save-file-name :filter-return
                (lambda (filename) (concat filename ".gz"))))

  (setq undo-tree-history-directory-alist
        `((".*" . ,(siraben-state-directory "undo")))
        undo-tree-auto-save-history t))

(use-package aggressive-indent)

(use-package corfu
  :hook (after-init . global-corfu-mode)
  :config
  (setq global-corfu-modes '(not coq-mode boogie-mode dafny-mode)
        corfu-auto t
        corfu-auto-prefix 2
        corfu-auto-delay 0.35)
  (corfu-popupinfo-mode 1)
  (setq corfu-popupinfo-delay '(0.5 . 0.2)))

;; Emacs versions without TTY child frames need an overlay renderer.
(use-package corfu-terminal
  :if (version< emacs-version "31")
  :no-require t
  :after corfu
  :demand t
  :config
  (corfu-terminal-mode 1))

(use-package which-key
  :straight nil
  :commands (which-key-mode)
  :hook (after-init . which-key-mode))

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :hook (after-init . siraben--setup-exec-path)
  :config
  (defun siraben--setup-exec-path ()
    "Configure exec-path-from-shell for macOS."
    ;; Home Manager preserves Nix PATH order in .zshenv and .zprofile.
    ;; Skip the interactive prompt, plugins and shell history setup.
    (setq exec-path-from-shell-arguments '("-l"))
    (dolist (variable '("PATH" "NIX_PATH" "NIX_SSL_CERT_FILE" "COQPATH"))
      (add-to-list 'exec-path-from-shell-variables variable t))
    (exec-path-from-shell-initialize)))

(defun siraben-vertico-fit ()
  "Keep the prompt visible on short frames and in stacked layouts."
  (when (and vertico-mode minibuffer-completion-table)
    ;; Reverse display puts all candidates before point.  If the overlay
    ;; can't fit, Emacs can scroll the entire prompt out of view.
    (let ((root (frame-root-window)))
      (setq-local vertico-count
                  (max 1 (min vertico-count (/ (frame-height) 3)
                              (- (window-total-height root) (window-min-size root) 1)))))))

(use-package vertico
  :hook (after-init . vertico-mode)
  :config
  ;; Keep the input on the last row as candidates arrive or disappear.
  (setq vertico-resize nil)
  (vertico-reverse-mode 1)
  (add-hook 'minibuffer-setup-hook #'siraben-vertico-fit 90))

(use-package orderless
  :demand
  :config
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("C-x C-b" . consult-buffer)
         ("M-G"     . consult-ripgrep)
         ("M-g g"   . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-s l"   . consult-line)))

;; Enable my favorite color scheme.
(use-package color-theme-sanityinc-tomorrow
  :demand
  :config (load-theme 'sanityinc-tomorrow-night t))

(use-package auctex
  :hook (LaTeX-mode . siraben--setup-latex)
  :config
  (setq TeX-auto-save t
        TeX-parse-self t
        TeX-master t
        TeX-PDF-mode t
        ;; Modern AUCTeX completion settings
        TeX-complete-expert-commands t
        TeX-insert-braces nil
        LaTeX-electric-left-right-brace t)

  ;; Enable preview-latex if available
  (when (locate-library "preview")
    (setq preview-scale-function 1.2))

  (defun siraben--setup-latex ()
    "Configure LaTeX mode settings."
    (setq-local TeX-command-extra-options "-no-shell-escape")))

(use-package yaml-mode)

(use-package editorconfig
  :straight nil
  :hook (after-init . editorconfig-mode))

(use-package graphviz-dot-mode)

(use-package solidity-mode)

;; Native treesit modes are selected only when their grammars are installed.
;; Do not download grammars or globally enable a second parser stack at startup.

(defun siraben-vterm-available-p ()
  "Return non-nil when the externally supplied vterm pair is available."
  (and (locate-library "vterm") (require 'vterm-module nil t)))

(defun siraben-open-vterm ()
  "Open a terminal using the matched system vterm Lisp/native package."
  (interactive)
  (unless (siraben-vterm-available-p)
    (user-error "Install the matched Emacs vterm Lisp/native package (Nix emacsPackages.vterm)"))
  (require 'multi-vterm)
  (multi-vterm))

(use-package multi-vterm
  :no-require t
  :commands multi-vterm)
(global-set-key (kbd "<f8>") #'siraben-open-vterm)

(use-package kotlin-mode)

(use-package boogie-friends)

(provide 'siraben-packages)
;;; siraben-packages.el ends here
