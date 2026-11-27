;;; sbw-snapshot-runner.el --- Load init.el headlessly and write a behaviour snapshot  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run only inside a throwaway copy of the repository (see the snapshot
;; targets in the makefile).  Refuses to run unless SBW_SNAPSHOT_SANDBOX is set.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'server)

(defconst sbw/snapshot-runner--root
  (file-name-as-directory
   (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name)))))

(defun sbw/snapshot-runner--forbid (&rest args)
  (error "Snapshot runner blocked: %S" args))

(defun sbw/snapshot-runner--install-guards ()
  (unless (getenv "SBW_SNAPSHOT_SANDBOX")
    (error "Refusing to run outside a sandbox copy: SBW_SNAPSHOT_SANDBOX is not set"))
  (setq straight-check-for-modifications nil
        server-name "sbw-snapshot-runner")
  (advice-add 'server-start :override #'ignore)
  (advice-add 'url-retrieve-synchronously :override #'sbw/snapshot-runner--forbid)
  (advice-add 'url-retrieve :override #'sbw/snapshot-runner--forbid)
  (with-eval-after-load 'straight
    (dolist (fn '(straight-vc-clone straight-vc-fetch-from-remote
                  straight-vc-pull-from-remote straight-vc-push-to-remote))
      (when (fboundp fn) (advice-add fn :override #'sbw/snapshot-runner--forbid)))))

(defun sbw/snapshot-runner--symbols (predicate)
  (let ((found nil))
    (mapatoms (lambda (sym) (when (funcall predicate sym) (push sym found))))
    (sort found (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun sbw/snapshot-runner--named-p (suffix sym)
  (string-suffix-p suffix (symbol-name sym)))

(defun sbw/snapshot-runner--mode-map-lines ()
  (seq-mapcat
   (lambda (sym)
     (mapcar (lambda (line) (format "%s: %s" sym line))
             (sbw/snapshot-render-keymap (symbol-value sym))))
   (sbw/snapshot-runner--symbols
    (lambda (sym) (and (sbw/snapshot-runner--named-p "-mode-map" sym)
                       (boundp sym)
                       (keymapp (symbol-value sym)))))))

(defun sbw/snapshot-runner--hook-lines ()
  (mapcar (lambda (sym) (sbw/snapshot-render-hook sym (symbol-value sym)))
          (sbw/snapshot-runner--symbols
           (lambda (sym) (and (sbw/snapshot-runner--named-p "-hook" sym)
                              (boundp sym)
                              (symbol-value sym))))))

(defconst sbw/snapshot-runner--volatile-variables '(archive-tmpdir exec-path))

(defun sbw/snapshot-runner--customised-p (sym)
  (and (custom-variable-p sym)
       (not (memq sym sbw/snapshot-runner--volatile-variables))
       (boundp sym)
       (get sym 'standard-value)
       (condition-case nil
           (not (equal (default-value sym) (eval (car (get sym 'standard-value)) t)))
         (error t))))

(defun sbw/snapshot-runner--customised-variable-lines ()
  (mapcar (lambda (sym) (sbw/snapshot-render-variable sym (default-value sym)))
          (sbw/snapshot-runner--symbols #'sbw/snapshot-runner--customised-p)))

(defun sbw/snapshot-runner--enabled-minor-mode-lines ()
  (mapcar #'symbol-name
          (sbw/snapshot-runner--symbols
           (lambda (sym) (and (memq sym minor-mode-list) (boundp sym) (symbol-value sym))))))

(defun sbw/snapshot-runner--auto-mode-lines ()
  (mapcar (lambda (entry)
            (format "%s -> %s" (car entry) (sbw/snapshot-render-binding (cdr entry))))
          auto-mode-alist))

(defun sbw/snapshot-runner--render ()
  (sbw/snapshot-normalise-paths
   (concat
    (sbw/snapshot-render-section "global-map" (sbw/snapshot-render-keymap global-map))
    (sbw/snapshot-render-section "mode-maps" (sbw/snapshot-runner--mode-map-lines))
    (sbw/snapshot-render-section "hooks" (sbw/snapshot-runner--hook-lines))
    (sbw/snapshot-render-section "customised-variables" (sbw/snapshot-runner--customised-variable-lines))
    (sbw/snapshot-render-section "enabled-minor-modes" (sbw/snapshot-runner--enabled-minor-mode-lines))
    (sbw/snapshot-render-section "auto-mode-alist" (sbw/snapshot-runner--auto-mode-lines)))
   sbw/snapshot-runner--root))

(defun sbw/snapshot-runner-write (output-file)
  (sbw/snapshot-runner--install-guards)
  (load (concat sbw/snapshot-runner--root "init.el") nil t)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (sbw/snapshot-runner--render) nil output-file nil 'silent))
  (message "Snapshot written to %s" output-file))

(provide 'sbw-snapshot-runner)
;;; sbw-snapshot-runner.el ends here
