;;; siraben-modeline.el --- Compact native status line -*- lexical-binding: t; -*-

;;; Commentary:

;; Show me which project I'm in and whether its tools are ready.
;; Redisplay happens often, so leave the PATH lookups to siraben-projects.

;;; Code:

(defun siraben-modeline-tools ()
  "Read buffer-local state without searching for projects or executables."
  (cond
   ((or (bound-and-true-p envrc--running) (bound-and-true-p siraben-project--waiting))
    '(:propertize "  env…" face warning))
   ((bound-and-true-p siraben-project--checking) "  trust…")
   ((eq (bound-and-true-p envrc--status) 'denied)
    '(:propertize "  env blocked C-c e" face warning))
   ((or (eq (bound-and-true-p envrc--status) 'error)
        (and (bound-and-true-p envrc-mode)
             (not (bound-and-true-p siraben-project--environment-ok))))
    '(:propertize "  check env" face error))
   ((and (featurep 'eglot) (eglot-managed-p))
    '(:propertize "  LSP" face success))
   ((bound-and-true-p untrusted-content) "  untrusted")
   ((bound-and-true-p siraben-project--no-server)
    '(:propertize "  no server" face warning))
   ((bound-and-true-p siraben-project--ready) "  LSP idle")
   ((bound-and-true-p siraben-project--directory) "  LSP C-c e")
   ((eq (bound-and-true-p envrc--status) 'on) "  env")))

(defun siraben-modeline-context ()
  "Show tools first, adding secondary details only when space permits."
  (when (mode-line-window-selected-p)
    (let ((width (window-body-width)))
      (list ""
            (when (>= width 42) (siraben-modeline-tools))
            (when (>= width 64) '(flymake-mode (" " flymake-mode-line-counters)))
            (when (>= width 96)
              '(siraben-project--label ("  " (-18 ("" siraben-project--label)))))
            (when (>= width 76) '(-22 ("" vc-mode)))
            (when (and (>= width 55) (use-region-p))
              (format "  %d chars" (abs (- (point) (mark)))))
            (when (>= width 135) 'mode-line-misc-info)))))

(column-number-mode 1)

(setq-default
 mode-line-format
 `("%e "
   (:eval (cond ((buffer-modified-p) '(:propertize "*" face warning))
                (buffer-read-only "R")
                ((mode-line-window-selected-p) '(:propertize "●" face success))
                (t " ")))
   " " (-25 ("" mode-line-buffer-identification))
   (defining-kbd-macro " REC") "%n" mode-line-process
   (:eval (siraben-modeline-context))
   mode-line-format-right-align
   (:eval (when (and (mode-line-window-selected-p) (>= (window-body-width) 55))
            '(" " (:propertize mode-name mouse-face mode-line-highlight
                               local-map ,mode-line-major-mode-keymap) "  ")))
   " %l:%c "))

(provide 'siraben-modeline)
;;; siraben-modeline.el ends here
