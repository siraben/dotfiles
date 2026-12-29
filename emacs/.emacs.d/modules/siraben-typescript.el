;;; siraben-typescript.el --- TypeScript editing -*- lexical-binding: t; -*-

;;; Commentary:
;; Prefer Emacs treesit with installed grammars; preserve the legacy fallback.
;; Grammar installation is explicit, never a side effect of visiting a file.

;;; Code:
(use-package typescript-mode
  :init
  ;; Native TypeScript inherits from this deferred fallback.  Declare its
  ;; parent now so Emacs and YASnippet agree on the order of inherited modes.
  (derived-mode-add-parents 'typescript-mode '(prog-mode)))

(defun siraben-typescript-mode ()
  "Select native TypeScript/TSX when its grammar is ready, else legacy mode."
  (interactive)
  (let* ((tsx (and buffer-file-name (string-match-p "\\.tsx\\'" buffer-file-name)))
         (language (if tsx 'tsx 'typescript)))
    (if (and (require 'treesit nil t) (treesit-ready-p language t))
        (if tsx (tsx-ts-mode) (typescript-ts-mode))
      (typescript-mode))))

(add-to-list 'auto-mode-alist '("\\.tsx?\\'" . siraben-typescript-mode))
(setq typescript-indent-level 2
      js-indent-level 2)
(if (>= emacs-major-version 31)
    (setq typescript-ts-indent-offset 2)
  (setq typescript-ts-mode-indent-offset 2))

(provide 'siraben-typescript)
;;; siraben-typescript.el ends here
