;;; siraben-haskell.el --- Haskell programming customizations -*- lexical-binding: t; -*-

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

;; Configures packages and various modes for Haskell programming.

;;; Code:

(use-package haskell-mode
  :config
  (setq haskell-process-suggest-add-package nil)
  (defvar haskell-prettify-symbols-alist
    '(("::"     . ?∷)
      ("forall" . ?∀)
      ;; ("exists" . ?∃)
      ("->"     . ?→)
      ("<-"     . ?←)
      ("=>"     . ?⇒)
      ("~>"     . ?⇝)
      ("<~"     . ?⇜)
      ("<>"     . ?⨂)
      ("msum"   . ?⨁)
      ("\\"     . ?λ)
      ("not"    . ?¬)
      ("&&"     . ?∧)
      ("||"     . ?∨)
      ("/="     . ?≠)
      ("<="     . ?≤)
      (">="     . ?≥)
      ("<<<"    . ?⋘)
      (">>>"    . ?⋙)

      ("`elem`"             . ?∈)
      ("`notElem`"          . ?∉)
      ("`member`"           . ?∈)
      ("`notMember`"        . ?∉)
      ("`union`"            . ?∪)
      ("`intersection`"     . ?∩)
      ("`isSubsetOf`"       . ?⊆)
      ("`isProperSubsetOf`" . ?⊂)
      ("undefined"          . ?⊥)))

  (require 'siraben-capabilities)
  (defun siraben--haskell-mode-setup ()
    (subword-mode 1)
    (setq-local prettify-symbols-alist haskell-prettify-symbols-alist)
    (prettify-symbols-mode 1))

  (defun siraben-haskell-tools ()
    "Enable GHCi integration once the project toolchain is visible."
    (when (derived-mode-p 'haskell-mode)
      (cond
       ;; `interactive-haskell-mode' shells out to ghci, cabal or stack.
       ;; Only turn it on when one of them is installed.
       ((siraben-have-p '("ghci" "cabal" "stack" "ghc"))
        (interactive-haskell-mode 1))
       ((bound-and-true-p interactive-haskell-mode)
        (interactive-haskell-mode -1)
        ;; Upstream installs the completion function even when disabling.
        (remove-hook 'completion-at-point-functions
                     #'haskell-completions-sync-repl-completion-at-point t)))))

  ;; The major mode already enables indentation in its body.  Leave REPL
  ;; setup to the project hook after environment and trust checks.
  (remove-hook 'haskell-mode-hook #'haskell-indentation-mode)
  (remove-hook 'haskell-mode-hook #'interactive-haskell-mode)
  (add-hook 'siraben-project-tools-hook #'siraben-haskell-tools)
  (add-hook 'haskell-mode-hook #'siraben--haskell-mode-setup)
  (add-hook 'inferior-haskell-mode-hook (lambda () (paredit-mode -1))))

;; Prefer the project's language server for M-. while Eglot manages the
;; buffer.  Keep GHCi's own definition command in REPL-only sessions.
(with-eval-after-load 'eglot
  (keymap-set eglot-mode-map "<remap> <haskell-mode-jump-to-def-or-tag>"
              #'xref-find-definitions))

(provide 'siraben-haskell)
;;; siraben-haskell.el ends here
