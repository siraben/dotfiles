;;; siraben-capabilities.el --- Capability detection for external tools -*- lexical-binding: t; -*-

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

;; This module centralises detection of external programs (compilers,
;; language servers, formatters, etc.) so that the rest of the config
;; can be capability-driven: features auto-enable when their backing
;; binary is installed and silently skip otherwise.
;;
;; Use:
;;   (siraben-have-p "rust-analyzer")            ; buffer environment lookup
;;
;; Lookups deliberately use the current buffer environment without a cache.

;;; Code:

(require 'cl-lib)

(defun siraben-have-p (program)
  "Find PROGRAM in this buffer's `exec-path', without cross-project caching.
PROGRAM may be a string or a list of alternatives."
  (cond ((null program) nil)
        ((listp program) (cl-some #'siraben-have-p program))
        (t (executable-find program))))

;; ---------------------------------------------------------------------------
;; Eglot helpers

(defvar-local siraben-typescript-use-tsc nil
  "Prefer TypeScript 7's built-in LSP in this project.")
(put 'siraben-typescript-use-tsc 'safe-local-variable #'booleanp)

(defconst siraben-lsp-servers
  '((((python-mode . "python") (python-ts-mode . "python"))
     ("basedpyright-langserver" "--stdio") ("pyright-langserver" "--stdio")
     ("pylsp"))
    (((rust-mode . "rust") (rust-ts-mode . "rust"))
     ("rust-analyzer"))
    (((js-mode . "javascript") (js-ts-mode . "javascript")
      (typescript-mode . "typescript") (typescript-ts-mode . "typescript")
      (tsx-ts-mode . "typescriptreact"))
     ("typescript-language-server" "--stdio"))
    (((c-mode . "c") (c-ts-mode . "c") (c++-mode . "cpp")
      (c++-ts-mode . "cpp") (objc-mode . "objective-c"))
     ("clangd") ("ccls"))
    (((nix-mode . "nix") (nix-ts-mode . "nix"))
     ("nixd") ("nil"))
    (((haskell-mode . "haskell"))
     ("haskell-language-server-wrapper" "--lsp")
     ;; Limit HLS worker contention when other projects are indexing.
     ("haskell-language-server" "--lsp" "-j" "2"))
    (((tuareg-mode . "ocaml") (caml-mode . "ocaml") (ocaml-ts-mode . "ocaml")
      (reason-mode . "reason"))
     ("ocamllsp"))
    (((kotlin-mode . "kotlin") (kotlin-ts-mode . "kotlin"))
     ("kotlin-lsp" "--stdio")))
  "Groups of (MODE . LANGUAGE-ID) pairs followed by ordered server commands.")

(defun siraben-lsp-group ()
  "Return the server group for the current major mode."
  (cl-find-if (lambda (group) (assq major-mode (car group)))
              siraben-lsp-servers))

(defun siraben-eglot-contact (group)
  "Resolve GROUP's command in the requesting buffer, after direnv."
  (let ((commands (cdr group)))
    (cond
     ;; Prefer direct startup for a Nix-provided toolchain.  Elsewhere
     ;; the wrapper chooses among the installed compiler versions.
     ((and (assq 'haskell-mode (car group)) (getenv "IN_NIX_SHELL")
           (cl-every (lambda (tool)
                       (string-prefix-p "/nix/store/" (or (siraben-have-p tool) "")))
                     '("ghc" "haskell-language-server")))
      (setq commands (reverse commands)))
     ((and (assq 'typescript-mode (car group)) siraben-typescript-use-tsc)
      (push '("tsc" "--lsp" "--stdio") commands)))
    (cl-loop for (program . args) in commands
             for path = (siraben-have-p program)
             when path return (cons path args))))

;; ---------------------------------------------------------------------------
;; Reporting

(defun siraben-capabilities-report ()
  "Display a buffer listing which optional tools are detected.
Useful to see at a glance what is enabled on the current host."
  (interactive)
  (let ((source (current-buffer))
        (buf (get-buffer-create "*siraben-capabilities*"))
        (tools (append (cl-loop for group in siraben-lsp-servers
                                append (mapcar #'car (cdr group)))
                       '("tsc" "clang-format" "rustfmt" "black" "ruff" "prettier"
                         "nixfmt" "ormolu" "stylish-haskell" "cargo" "rustc"
                         "cabal" "stack" "ghc" "nix" "make" "python" "python3"
                         "zsh" "bash" "fish" "pwsh" "sbcl" "ccl" "clisp"
                         "git" "rg" "direnv"))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format ";; Capabilities on %s (%s)\n\n"
                        system-type
                        (or (and (boundp 'system-configuration)
                                 system-configuration)
                            "?")))
        (dolist (tool tools)
          (insert (format "  %-40s %s\n"
                          tool
                          (or (with-current-buffer source (siraben-have-p tool)) "—"))))
        (special-mode)))
    (pop-to-buffer buf)))

(provide 'siraben-capabilities)
;;; siraben-capabilities.el ends here
