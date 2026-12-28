;;; siraben-direnv-trust.el --- Verify individual direnv approvals -*- lexical-binding: t; -*-

;;; Commentary:

;; A whole directory can be on direnv's allowlist.  Only inherit editor
;; trust when I've approved this project's own .envrc.

;;; Code:

(require 'cl-lib)

(defcustom siraben-project-trust-direnv t
  "Allow automatic project tools for an individually approved root .envrc.
A directory allowlist or an allowed .env alone never grants editor trust."
  :type 'boolean :group 'tools)
(put 'siraben-project-trust-direnv 'risky-local-variable t)

(defvar siraben-direnv--approvals (make-hash-table :test #'equal)
  "Successful checks for this session, keyed by canonical project directory.")
(defvar siraben-direnv--pending (make-hash-table :test #'equal)
  "Callbacks waiting for the same directory's status process.")

(defun siraben-direnv--stamp (root)
  "Identify the current regular, non-symlink .envrc in ROOT."
  (let* ((file (expand-file-name ".envrc" root))
         (attrs (file-attributes file)))
    (when (and attrs (null (file-attribute-type attrs)) (file-regular-p file))
      (list (file-attribute-file-identifier attrs)
            (file-attribute-size attrs)
            (file-attribute-modification-time attrs)
            (file-attribute-status-change-time attrs)))))

(defun siraben-direnv-approved-p (root)
  "Check a cached individual approval without starting another process."
  (when-let* ((_ siraben-project-trust-direnv)
              (approval (gethash root siraben-direnv--approvals)))
    (and (equal (car approval) (siraben-direnv--stamp root))
         (file-regular-p (cdr approval)))))

(defun siraben-direnv--receipt (root output)
  "Read the current allow file from direnv status OUTPUT for ROOT.
The JSON status only says allowed, including for a blanket allowlist.
The text status also gives the path of the individual approval file.
Fail closed on unknown formats.  Never evaluate the shell to check trust."
  (let ((case-fold-search nil)
        (file (expand-file-name ".envrc" root)))
    (when (and (not (string-match-p "[\r\n]" file))
               (string-match-p (concat "^Found RC path " (regexp-quote file) "$") output)
               (string-match "^Found RC allowed 0\nFound RC allowPath \\(/[^\r\n]+\\)\n?\\'" output))
      (let ((receipt (match-string 1 output)))
        (and (not (file-remote-p receipt))
             (file-regular-p receipt)
             receipt)))))

(defun siraben-direnv-check (root callback)
  "Check ROOT asynchronously, then call CALLBACK with its approval status.
Coalesce simultaneous visits.  Use Emacs's own PATH and environment so
the project cannot supply the verification program or its data directory."
  (let ((waiting (gethash root siraben-direnv--pending))
        (stamp (siraben-direnv--stamp root)))
    (puthash root (cons callback waiting) siraben-direnv--pending)
    (unless waiting
      (let ((default-directory root)
            (exec-path (default-value 'exec-path))
            (process-environment (default-value 'process-environment))
            (output ""))
        (cl-labels
            ((finish (success)
               (let ((callbacks (gethash root siraben-direnv--pending))
                     (receipt (and success stamp (equal stamp (siraben-direnv--stamp root))
                                   (siraben-direnv--receipt root output))))
                 (remhash root siraben-direnv--pending)
                 (if receipt
                     (puthash root (cons stamp receipt) siraben-direnv--approvals)
                   (remhash root siraben-direnv--approvals))
                 (dolist (fn callbacks)
                   (run-at-time 0 nil fn (and receipt t))))))
          (condition-case nil
              (make-process
               :name "direnv-approval" :command '("direnv" "status")
               :connection-type 'pipe :noquery t :coding 'utf-8-unix
               :filter (lambda (_proc chunk) (setq output (concat output chunk)))
               :sentinel (lambda (proc _event)
                           (when (memq (process-status proc) '(exit signal))
                             (finish (and (eq (process-status proc) 'exit)
                                          (zerop (process-exit-status proc)))))))
            (file-error (finish nil))))))))

(provide 'siraben-direnv-trust)
;;; siraben-direnv-trust.el ends here
