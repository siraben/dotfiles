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
;;   (siraben-when-program "clang-format" ...)   ; eval body conditionally
;;   (siraben-eglot-ensure-if-server-available)  ; safe LSP hook
;;
;; Lookups deliberately use the current buffer environment without a cache.

;;; Code:

(require 'cl-lib)

(defun siraben-capabilities-refresh ()
  "Refresh capability reporting (lookups are uncached)."
  (interactive))

(defun siraben-have-p (program)
  "Find PROGRAM in this buffer's `exec-path', without cross-project caching.
PROGRAM may be a string or a list of alternatives."
  (cond ((null program) nil)
        ((listp program) (cl-some #'siraben-have-p program))
        (t (executable-find program))))

(defmacro siraben-when-program (program &rest body)
  "Evaluate BODY only if PROGRAM is installed.
PROGRAM is a string (or list of alternatives) accepted by
`siraben-have-p'.  Returns the body's value or nil."
  (declare (indent 1))
  `(when (siraben-have-p ,program)
     ,@body))

;; ---------------------------------------------------------------------------
;; eglot helpers

(defvar siraben-lsp-servers
  '((python-mode . (("basedpyright-langserver" "--stdio") ("pyright-langserver" "--stdio") ("pylsp") ("jedi-language-server")))
    (python-ts-mode . (("basedpyright-langserver" "--stdio") ("pyright-langserver" "--stdio") ("pylsp") ("jedi-language-server")))
    (rustic-mode . (("rust-analyzer")))
    (rust-mode . (("rust-analyzer")))
    (rust-ts-mode . (("rust-analyzer")))
    (typescript-mode . (("typescript-language-server" "--stdio")))
    (typescript-ts-mode . (("typescript-language-server" "--stdio")))
    (tsx-ts-mode . (("typescript-language-server" "--stdio")))
    (js-mode . (("typescript-language-server" "--stdio")))
    (js-ts-mode . (("typescript-language-server" "--stdio")))
    (kotlin-mode . (("kotlin-language-server")))
    (c-mode . (("clangd") ("ccls")))
    (c++-mode . (("clangd") ("ccls")))
    (c-ts-mode . (("clangd") ("ccls")))
    (c++-ts-mode . (("clangd") ("ccls")))
    (nix-mode . (("nil") ("nixd") ("rnix-lsp")))
    (haskell-mode . (("haskell-language-server-wrapper" "--lsp") ("haskell-language-server" "--lsp")))
    (tuareg-mode . (("ocamllsp"))))
  "Mode to ordered LSP commands.  Eligibility and contacts share this registry.
Bare tsserver is not an LSP server and is deliberately not an alternative.")

(defun siraben-python-ruff-server-p ()
  "Return non-nil if this environment's Ruff implements `ruff server'."
  (when-let* ((ruff (siraben-have-p "ruff")))
    (eq 0 (call-process ruff nil nil nil "server" "--help"))))

(defun siraben-eglot-contact (&optional _interactive _project)
  "Resolve an Eglot contact in the requesting buffer's environment."
  (if (and (memq major-mode '(python-mode python-ts-mode))
           (siraben-have-p "rass")
           (siraben-have-p "basedpyright-langserver")
           (siraben-python-ruff-server-p))
      (list (siraben-have-p "rass") "--"
            (siraben-have-p "basedpyright-langserver") "--stdio" "--"
            (siraben-have-p "ruff") "server")
    (cl-loop for command in (cdr (assq major-mode siraben-lsp-servers))
             for executable = (siraben-have-p (car command))
             when executable return (cons executable (cdr command)))))

(defcustom siraben-eglot-idle-delay 0.5
  "Idle seconds before automatically starting a language server."
  :type 'number
  :group 'tools)

(defvar-local siraben-eglot--ensure-timer nil
  "Pending idle timer for this buffer's automatic Eglot connection.")

(defun siraben-eglot--cancel-ensure ()
  "Cancel this buffer's pending automatic Eglot connection."
  (when (timerp siraben-eglot--ensure-timer)
    (cancel-timer siraben-eglot--ensure-timer))
  (setq siraben-eglot--ensure-timer nil))

(defun siraben-eglot--ensure-buffer (buffer)
  "Start Eglot in BUFFER if it is still live and eligible."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq siraben-eglot--ensure-timer nil)
      (when (and buffer-file-name
                 (not (file-remote-p buffer-file-name)))
        ;; Apply the project environment before checking for its server.
        (when (and (fboundp 'envrc-mode)
                   (not (bound-and-true-p envrc-mode))
                   (siraben-have-p "direnv"))
          (envrc-mode 1)
          (siraben-capabilities-refresh))
        (when (siraben-eglot-contact)
          (require 'eglot)
          (unless (eglot-managed-p)
            (eglot-ensure)))))))

(defun siraben-eglot-ensure-if-server-available ()
  "Defer automatic Eglot startup until idle and a server is available.
Check executable availability in the callback so project environments
can supply servers that are absent from the initial PATH."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (assq major-mode siraben-lsp-servers))
    (siraben-eglot--cancel-ensure)
    (add-hook 'kill-buffer-hook #'siraben-eglot--cancel-ensure nil t)
    (add-hook 'change-major-mode-hook #'siraben-eglot--cancel-ensure nil t)
    (setq siraben-eglot--ensure-timer
          (run-with-idle-timer siraben-eglot-idle-delay nil
                               #'siraben-eglot--ensure-buffer
                               (current-buffer)))))

;; ---------------------------------------------------------------------------
;; Reporting

(defun siraben-capabilities-report ()
  "Display a buffer listing which optional tools are detected.
Useful to see at a glance what is enabled on the current host."
  (interactive)
  (let ((source (current-buffer))
        (buf (get-buffer-create "*siraben-capabilities*"))
        (tools '(;; LSP servers
                 "basedpyright-langserver" "pyright-langserver" "pylsp"
                 "rust-analyzer"
                 "typescript-language-server" "tsserver"
                 "clangd" "ccls"
                 "nil" "nixd"
                 "haskell-language-server-wrapper"
                 "kotlin-language-server"
                 ;; Formatters / linters
                 "clang-format" "rustfmt" "black" "ruff"
                 "prettier" "nixfmt" "ormolu" "stylish-haskell"
                 ;; Multiplexers
                 "rass"
                 ;; Build / package tools
                 "cargo" "rustc" "cabal" "stack" "ghc" "nix" "make"
                 ;; Shells
                 "zsh" "bash" "fish" "pwsh"
                 ;; Lisps
                 "sbcl" "ccl" "clisp"
                 ;; Misc
                 "git" "rg" "direnv")))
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
