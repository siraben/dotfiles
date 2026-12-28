;;; siraben-coq.el --- Coq programming customizations. -*- lexical-binding: t; -*-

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

;; This file has Coq and Proof General specific customizations.

;;; Code:

(use-package proof-general
  :init
  (setq proof-splash-enable nil)
  (setq proof-three-window-mode-policy 'hybrid))

(use-package company-coq
  :commands company-coq-mode
  :config
  (setq company-coq-live-on-the-edge nil)
  (setq company-coq-disabled-features '(spinner)))

(with-eval-after-load 'coq-mode
  (define-key coq-mode-map (kbd "C-M-h") #'company-coq-toggle-definition-overlay))

(defun siraben-coq-setup ()
  "Use Company for Proof General's Coq integration."
  (company-coq-mode 1)
  (electric-indent-local-mode 1))

(add-hook 'coq-mode-hook #'siraben-coq-setup)

(provide 'siraben-coq)
;;; siraben-coq.el ends here
