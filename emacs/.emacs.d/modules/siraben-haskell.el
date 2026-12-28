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
    (prettify-symbols-mode 1)
    (haskell-indentation-mode t))

  (defun siraben-haskell-tools ()
    "Enable GHCi integration once the project toolchain is visible."
    (when (derived-mode-p 'haskell-mode)
      (interactive-haskell-mode
       (if (siraben-have-p '("ghci" "cabal" "stack" "ghc")) 1 -1))))

  (add-hook 'siraben-project-tools-hook #'siraben-haskell-tools)
  (add-hook 'haskell-mode-hook #'siraben--haskell-mode-setup)
  (add-hook 'inferior-haskell-mode-hook (lambda () (paredit-mode -1))))

(provide 'siraben-haskell)
;;; siraben-haskell.el ends here
