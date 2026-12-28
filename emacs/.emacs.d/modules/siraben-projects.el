;;; siraben-projects.el --- Project environments and Eglot -*- lexical-binding: t; -*-

;;; Commentary:

;; Two checkouts with the same name can have different dependencies.
;; Let direnv set up each buffer's PATH before looking for a language
;; server.  Use C-c e to pick up changes to the development shell.

;;; Code:

(require 'multisession)
(require 'project)
(require 'siraben-capabilities)
(require 'siraben-direnv-trust)

(use-package envrc
  :commands (envrc-mode envrc-reload)
  :init
  (setq envrc-show-summary-in-minibuffer nil)
  :config
  ;; The pinned envrc has no public after-update hook.  Keep its one
  ;; internal callback here and defer tool startup out of the sentinel.
  (when (boundp 'envrc-async)
    (setq envrc-async t)
    (advice-add 'envrc--apply :after #'siraben-project--applied)))

(defun siraben-eglot-workspace-configuration (_server)
  "Return settings for the server's primary mode."
  (pcase major-mode
    ((or 'nix-mode 'nix-ts-mode) '(:nixd (:formatting (:command ["nixfmt"]))))
    ;; HLS rejects JSON null for its workspace/configuration section.
    ('haskell-mode (list :haskell (make-hash-table)))))

(use-package eglot
  :straight nil
  :commands eglot
  :config
  (unless (default-value 'eglot-workspace-configuration)
    (setq-default eglot-workspace-configuration #'siraben-eglot-workspace-configuration))
  (setq eglot-autoshutdown t
        eglot-sync-connect nil
        ;; Turn event logging back on temporarily when debugging servers.
        eglot-events-buffer-config '(:size 0 :format short)
        eldoc-idle-delay 0.75
        flymake-no-changes-timeout 0.5)
  ;; Interactive and automatic connections share the same mode groups.
  (dolist (entry siraben-lsp-servers)
    (let ((group entry))
      (push (cons (mapcar (lambda (pair)
                            (list (car pair) :language-id (cdr pair)))
                          (car group))
                  (lambda (&rest _) (siraben-eglot-contact group)))
            eglot-server-programs))))

;; ---------------------------------------------------------------------------
;; Project roots and editor trust

(define-multisession-variable siraben-project-roots nil
  "Canonical local project directories approved for automatic tools."
  :package "siraben" :synchronized t)

(define-multisession-variable siraben-project-blocked-roots nil
  "Roots explicitly excluded from automatic editor trust, including via direnv."
  :package "siraben" :synchronized t)

(defun siraben-project--blocked-p (root)
  (member root (multisession-value siraben-project-blocked-roots)))

(defun siraben-project--known-roots ()
  "Include session direnv grants without turning them into permanent trust."
  (delete-dups (append (multisession-value siraben-project-roots)
                       (hash-table-keys siraben-direnv--approvals))))

(cl-defmethod project-name :around ((project (head vc)))
  "Disambiguate registered checkouts that share a directory name.
Eglot and JSONRPC use this name for process buffers.  A collision
can terminate one project's server when shutting down the other."
  (let* ((name (cl-call-next-method))
         (dir (directory-file-name (project-root project)))
         (basename (file-name-nondirectory dir)))
    (if (and (equal name basename)
             (not (file-remote-p dir))
             (cl-some (lambda (other)
                        (and (equal basename (file-name-nondirectory
                                              (directory-file-name other)))
                             (not (file-equal-p dir other))))
                      (siraben-project--known-roots)))
        (abbreviate-file-name dir)
      name)))

(defvar siraben-project-tools-hook nil
  "Run after the buffer has its project environment, including on refresh.")

(defvar-local siraben-project--waiting nil
  "Environment directory pending on this visit.")
(defvar-local siraben-project--registering nil
  "Pending (ACTION . ROOT) for a user-requested registration or refresh.")
(defvar-local siraben-project--checking nil)
(defvar-local siraben-project--directory nil)
(defvar-local siraben-project--label nil)
(defvar-local siraben-project--no-server nil)
(defvar-local siraben-project--environment-ok nil)
(defvar-local siraben-project--registered nil)
(defvar-local siraben-project--added-trust nil)
(defvar-local siraben-project--ready nil)

(defun siraben-project--root ()
  "Return a canonical local project root, excluding symlinks that escape it."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (when-let* ((project (project-current nil default-directory))
                (root (file-name-as-directory (file-truename (project-root project)))))
      (and (file-in-directory-p buffer-file-name root) root))))

;; ---------------------------------------------------------------------------
;; Loading the project environment

(defun siraben-project--env-dir ()
  "Find the nearest environment boundary, as envrc does."
  (locate-dominating-file
   default-directory
   (lambda (dir)
     (or (file-exists-p (expand-file-name ".envrc" dir))
         (file-exists-p (expand-file-name ".env" dir))))))

(defun siraben-project--environment (dir &optional reload)
  "Return t, :pending or nil for DIR, optionally forcing RELOAD."
  (if (not dir)
      t
    (when (or (bound-and-true-p envrc-mode) (executable-find "direnv"))
      (if (bound-and-true-p envrc-mode)
          (when (and reload (not (bound-and-true-p envrc--running)))
            (envrc-reload))
        (envrc-mode 1))
      (cond
       ((bound-and-true-p envrc--running) :pending)
       ((getenv "NIX_DIRENV_DID_FALLBACK") nil)
       ((eq (bound-and-true-p envrc--status) 'on) t)
       ;; direnv can return no diff inside its own active shell.
       ((eq (bound-and-true-p envrc--status) 'none)
        (when-let* ((from (getenv "DIRENV_DIR")))
          (file-equal-p (string-remove-prefix "-" from) dir)))))))

(defun siraben-project--applied (buffer result)
  "Resume pending visits and notice envrc-allow or envrc-deny in BUFFER."
  (with-current-buffer buffer
    (cond
     ((eq result 'running)
      ;; A previously denied environment may now be allowed from another
      ;; buffer.  The initial visit is handled by --prepare itself.
      (when (and (eq (bound-and-true-p envrc--status) 'denied)
                 buffer-file-name (siraben-lsp-group)
                 (not (file-remote-p default-directory)))
        (setq siraben-project--waiting (siraben-project--env-dir))))
     ((or siraben-project--waiting
          (and siraben-project--registered
               (or (memq result '(denied error)) (getenv "NIX_DIRENV_DID_FALLBACK"))))
      (unless siraben-project--waiting
        (setq siraben-project--waiting siraben-project--registered))
      (run-at-time 0 nil #'siraben-project--resume buffer)))))

(defun siraben-project--resume (buffer)
  "Finish loading BUFFER after direnv, unless it changed or disappeared."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and siraben-project--waiting (not (bound-and-true-p envrc--running)))
        (let ((dir siraben-project--waiting)
              (action (car siraben-project--registering))
              (root (cdr siraben-project--registering)))
          (setq siraben-project--waiting nil siraben-project--registering nil)
          (cond
           ((not (and (bound-and-true-p envrc-mode)
                      (not (file-remote-p default-directory))
                      (equal dir (siraben-project--env-dir))
                      (eq t (siraben-project--environment dir))))
            (setq siraben-project--environment-ok nil)
            (when siraben-project--registered
              (siraben-project--suspend siraben-project--registered))
            (message "Project tools paused in %s. Check M-x envrc-show-log" dir))
           ((eq action 'refresh)
            (if (or (member root (multisession-value siraben-project-roots))
                    (siraben-direnv-approved-p root))
                (siraben-project--finish-registration root t)
              (siraben-project--suspend root)
              (siraben-project--activate dir)))
           (root (siraben-project--finish-registration root))
           (t (siraben-project--activate dir)
              (siraben-project--start)))
          (force-mode-line-update))))))

;; ---------------------------------------------------------------------------
;; Checking approval before starting tools

(defun siraben-project--authorize (root)
  "Grant buffer-local trust at ROOT for a saved or current direnv approval."
  (setq siraben-project--directory root
        siraben-project--label (file-name-nondirectory (directory-file-name root)))
  (unless (or (bound-and-true-p untrusted-content) (siraben-project--blocked-p root))
    (when (or (member root (multisession-value siraben-project-roots))
              (and (bound-and-true-p envrc-mode)
                   (siraben-direnv-approved-p root)))
      (setq siraben-project--registered root)
      ;; Emacs 31 checks file trust before starting Flymake backends.
      (when (and (fboundp 'trusted-content-p) (not (trusted-content-p))
                 buffer-file-truename)
        (setq siraben-project--added-trust (abbreviate-file-name buffer-file-truename))
        (setq-local trusted-content (cons siraben-project--added-trust trusted-content))))
    (setq siraben-project--ready
          (if (fboundp 'trusted-content-p) (trusted-content-p)
            siraben-project--registered))))

(defun siraben-project--confirm (root)
  "Ask before enabling automatic tools at ROOT."
  (let ((use-short-answers nil))
    (yes-or-no-p (format "Trust %s for automatic language servers and Flymake? " root))))

(defun siraben-project--checked (buffer root token approved)
  "Finish a direnv check if BUFFER is still visiting ROOT under TOKEN."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq token siraben-project--checking)
        (setq siraben-project--checking nil)
        (when (and (not (bound-and-true-p untrusted-content))
                   (equal root (siraben-project--root))
                   (not siraben-project--waiting)
                   (bound-and-true-p envrc-mode))
          (when-let* ((dir (siraben-project--env-dir))
                      (_ (file-equal-p root dir))
                      (_ (eq t (siraben-project--environment dir))))
            (when (and approved (siraben-direnv-approved-p root)
                       (not (siraben-project--blocked-p root)))
              (project-remember-project (project-current nil)))
            (siraben-project--activate dir t)
            (siraben-project--start)
            (force-mode-line-update)))))))

(defun siraben-project--expired-p (root)
  "Has the .envrc or its individual approval changed since the last visit?"
  (and (gethash root siraben-direnv--approvals)
       (not (siraben-direnv-approved-p root))))

(defun siraben-project--recheck (root dir)
  "Discard a stale grant and refresh envrc's cached export for DIR."
  (siraben-project--suspend root)
  (setq siraben-project--environment-ok nil)
  (pcase (siraben-project--environment dir t)
    (:pending (setq siraben-project--waiting dir))
    ('t (siraben-project--activate dir)
        (siraben-project--start))))

(defun siraben-project--activate (dir &optional checked)
  "Configure eligible tools after DIR's export and any approval check."
  (setq siraben-project--environment-ok t)
  (let ((root (and (siraben-lsp-group) (siraben-project--root))))
    (when (and root (or (not dir) (file-equal-p dir root))
               (not (bound-and-true-p untrusted-content)))
      (cond
       ((siraben-project--expired-p root)
        (siraben-project--recheck root dir))
       ((and dir (not checked) siraben-project-trust-direnv
             (not (siraben-project--blocked-p root))
             (not (member root (multisession-value siraben-project-roots)))
             (not (siraben-direnv-approved-p root))
             (siraben-direnv--stamp root))
        (let ((buffer (current-buffer))
              (token (setq siraben-project--checking (make-symbol "checking"))))
          (siraben-direnv-check
           root (lambda (ok) (siraben-project--checked buffer root token ok)))))
       (t (siraben-project--authorize root))))
    (when (and (not (bound-and-true-p untrusted-content))
               (or (not (siraben-lsp-group)) siraben-project--ready))
      (run-hooks 'siraben-project-tools-hook))))

(defun siraben-project--prepare ()
  "Apply cached environments immediately and queue cold visits."
  (when (and (not (bound-and-true-p untrusted-content))
             (not (file-remote-p default-directory))
             (or buffer-file-name (derived-mode-p 'dired-mode 'eshell-mode 'shell-mode)))
    (let ((dir (siraben-project--env-dir)))
      (pcase (siraben-project--environment dir)
        (:pending (setq siraben-project--waiting dir))
        ('t (siraben-project--activate dir))))))

;; ---------------------------------------------------------------------------
;; Eglot connections

(defvar siraben-project--servers (make-hash-table :test #'equal :weakness 'value)
  "Connections keyed by project and mode group, including pending handshakes.")

(defvar eglot-server-initialized-hook)
(defvar eglot-connect-timeout)

(defun siraben-project--server (project group)
  "Return a live server even during the initial handshake for PROJECT and GROUP."
  (when (featurep 'eglot)
    (or (eglot-current-server)
        (when-let* ((server (gethash (cons project group) siraben-project--servers)))
          (and (jsonrpc-running-p server) server)))))

(defun siraben-project--connect (project group)
  "Start one asynchronous connection per PROJECT and language GROUP."
  (if-let* ((command (siraben-eglot-contact group))
            (modes (car group)))
      (progn
        (setq siraben-project--no-server nil)
        (require 'eglot)
        ;; Eglot only publishes servers after initialization.  Remember the
        ;; process earlier so rapidly opening sibling files cannot launch two.
        (let (;; A cold macOS HLS can spend over 30 seconds in dyld before
              ;; it reads initialize.  Keep the handshake asynchronous.
              (eglot-connect-timeout
               (if (and (eq system-type 'darwin) (assq 'haskell-mode modes)
                        (numberp eglot-connect-timeout))
                   (max 90 eglot-connect-timeout)
                 eglot-connect-timeout))
              (eglot-server-initialized-hook
               (cons (lambda (server)
                       (puthash (cons project group) server siraben-project--servers))
                     eglot-server-initialized-hook)))
          (eglot (mapcar #'car modes) project 'eglot-lsp-server
                 command (mapcar #'cdr modes))))
    (setq siraben-project--no-server t)))

(defun siraben-project--start ()
  "Start tools as the visit finishes, without waiting for the next command."
  (when-let* ((_ (not siraben-project--waiting))
              (_ siraben-project--ready)
              (_ (not (bound-and-true-p untrusted-content)))
              (group (siraben-lsp-group))
              (project (project-current nil)))
    (if (siraben-project--server project group)
        ;; A sibling may have connected while this file waited for direnv.
        (eglot--maybe-activate-editing-mode)
      (siraben-project--connect project group))))

(defun siraben-project--can-attach-p ()
  "Keep automatic servers from adopting excluded or still-loading files.
Leave explicitly started Eglot sessions under Eglot's control."
  (and (not (bound-and-true-p untrusted-content))
       (or siraben-project--ready
           (not (and buffer-file-name (siraben-lsp-group)
                     (not (file-remote-p default-directory))
                     (gethash (cons (project-current nil) (siraben-lsp-group))
                              siraben-project--servers))))))

(with-eval-after-load 'eglot
  (advice-add 'eglot--maybe-activate-editing-mode :before-while
              #'siraben-project--can-attach-p))

(add-hook 'after-change-major-mode-hook #'siraben-project--prepare -50)
(add-hook 'find-file-hook #'siraben-project--start 90)

;; ---------------------------------------------------------------------------
;; Refreshing and forgetting projects

(defun siraben-project--refresh (project root)
  "Re-resolve every open server group in PROJECT after refreshing ROOT."
  (let (groups)
    ;; Apply trust to all files before a new server announces itself.
    (dolist (buffer (project-buffers project))
      (with-current-buffer buffer
        (when-let* ((group (siraben-lsp-group))
                    (_ (equal root (siraben-project--root)))
                    (dir (or (siraben-project--env-dir) root))
                    (_ (file-equal-p root dir))
                    (_ (not (bound-and-true-p envrc--running))))
          (setq siraben-project--environment-ok t)
          (siraben-project--authorize root)
          (when siraben-project--ready
            (run-hooks 'siraben-project-tools-hook)
            (cl-pushnew (cons group buffer) groups :key #'car)))))
    (dolist (entry groups)
      (with-current-buffer (cdr entry)
        ;; Reconnect would reuse an absolute path from the old shell.
        (when-let* ((server (siraben-project--server project (car entry))))
          (eglot-shutdown server))
        (siraben-project--connect project (car entry))))))

(defun siraben-project-review-envrc ()
  "Open the nearest local direnv file for review without approving it."
  (interactive)
  (when (file-remote-p default-directory) (user-error "Review remote files manually"))
  (let* ((dir (or (siraben-project--env-dir) (user-error "No local direnv file")))
         (rc (expand-file-name ".envrc" dir)))
    (find-file (if (file-exists-p rc) rc (expand-file-name ".env" dir)))
    (message "Review this file. If trusted, run direnv allow . then C-c e in the source file")))

(defun siraben-register-project ()
  "Register a reviewed project, refresh its tools or review blocked direnv."
  (interactive)
  (let* ((root (or (siraben-project--root) (user-error "Visit a local project file")))
         (dir (siraben-project--env-dir))
         (known (and (not (siraben-project--blocked-p root))
                     (or (member root (multisession-value siraben-project-roots))
                         (and dir (siraben-direnv-approved-p root))))))
    (when (or (bound-and-true-p untrusted-content)
              (and dir (not (file-equal-p dir root))))
      (user-error "Check file trust and make the environment match the project root"))
    (cond
     ((or siraben-project--checking siraben-project--waiting)
      (message "Checking the project environment in the background"))
     ((siraben-project--expired-p root)
      (siraben-project--recheck root dir)
      (when (eq (bound-and-true-p envrc--status) 'denied)
        (siraben-project-review-envrc)))
     ((and dir (eq (bound-and-true-p envrc--status) 'denied))
      (pcase (siraben-project--environment dir t)
        (:pending (setq siraben-project--waiting dir))
        ('t (siraben-project--activate dir) (siraben-project--start))
        (_ (siraben-project-review-envrc))))
     (t
      (unless (or known (siraben-project--confirm root))
        (user-error "Registration cancelled"))
      (pcase (siraben-project--environment
              dir (or known (eq (bound-and-true-p envrc--status) 'error)))
        (:pending
         (setq siraben-project--waiting dir
               siraben-project--registering (cons (if known 'refresh 'register) root))
         (message "Loading %s in the background" root))
        ('t (siraben-project--finish-registration root known))
        (_ (when known (siraben-project--suspend root))
           (if (eq (bound-and-true-p envrc--status) 'denied)
               (siraben-project-review-envrc)
             (user-error "Check M-x envrc-show-log and review .envrc"))))))))

(defun siraben-project--finish-registration (root &optional refresh)
  "Save explicit approval for ROOT.  A REFRESH preserves its trust source."
  (let ((dir (siraben-project--env-dir)))
    (unless (and (not (bound-and-true-p untrusted-content))
                 (equal root (siraben-project--root))
                 (or (not dir) (file-equal-p dir root)))
      (user-error "Project changed while loading. Review it again")))
  (unless refresh
    (setf (multisession-value siraben-project-blocked-roots)
          (remove root (multisession-value siraben-project-blocked-roots)))
    (unless (member root (multisession-value siraben-project-roots))
      (push root (multisession-value siraben-project-roots))))
  (let ((project (project-current nil)))
    (project-remember-project project)
    (siraben-project--refresh project root))
  (message "Project tools for %s — %s" root
           (or (car (siraben-eglot-contact (siraben-lsp-group))) "no server for this buffer")))

(defun siraben-forget-project (root)
  "Forget automatic tools for ROOT, leaving direnv and project history alone."
  (interactive (list (completing-read "Forget project: "
                                      (siraben-project--known-roots) nil t)))
  (setf (multisession-value siraben-project-roots)
        (remove root (multisession-value siraben-project-roots)))
  (unless (siraben-project--blocked-p root)
    (push root (multisession-value siraben-project-blocked-roots)))
  (siraben-project--suspend root))

(defun siraben-project--suspend (root)
  "Withdraw buffer-local grants and stop automatic servers for ROOT."
  (remhash root siraben-direnv--approvals)
  ;; Shutdown kills JSONRPC buffers, so finish enumerating buffers first.
  (let (servers)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (equal (cdr siraben-project--registering) root)
          (setq siraben-project--registering nil))
        (when (equal siraben-project--directory root)
          (setq siraben-project--registered nil
                siraben-project--no-server nil
                siraben-project--ready nil)
          (when siraben-project--added-trust
            (setq-local trusted-content (remq siraben-project--added-trust trusted-content))
            (setq siraben-project--added-trust nil)
            (when (equal trusted-content (default-value 'trusted-content))
              (kill-local-variable 'trusted-content)))
          (when-let* ((project (project-current nil))
                      (server (siraben-project--server project (siraben-lsp-group))))
            (cl-pushnew server servers)))))
    (mapc #'eglot-shutdown servers)
    (force-mode-line-update t)))

(keymap-global-set "C-c e" #'siraben-register-project)

(provide 'siraben-projects)
;;; siraben-projects.el ends here
