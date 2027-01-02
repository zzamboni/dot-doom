;;; test-helper.el --- Shared helpers for configuration tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'org)
(require 'org-id)
(defvar org-export-use-babel)

(defconst zz/test-repo-root
  (expand-file-name "../" (file-name-directory load-file-name)))

(defun zz/test-load-config-definitions (names)
  "Load the named top-level definitions from config.el without starting Doom.
Fail if any definition is missing, rather than silently testing stale code."
  (let ((remaining (copy-sequence names)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "config.el" zz/test-repo-root))
      (goto-char (point-min))
      (while remaining
        (let ((form (condition-case nil
                        (read (current-buffer))
                      (end-of-file
                       (error "Missing config definitions: %S" remaining)))))
          (when (and (consp form) (memq (car form) '(defun defcustom defvar))
                     (memq (cadr form) remaining))
            (eval form t)
            (setq remaining (delq (cadr form) remaining))))))))

(defmacro zz/test-with-temp-buffer (&rest body)
  "Run BODY in a disposable buffer, discarding edits on cleanup.
Tests that assign `buffer-file-name' must not prompt to save fixture data."
  (declare (indent 0))
  (let ((buffer (make-symbol "buffer")))
    `(with-temp-buffer
       (let ((,buffer (current-buffer)))
         (unwind-protect
             (progn ,@body)
           (when (buffer-live-p ,buffer)
             (with-current-buffer ,buffer
               (set-buffer-modified-p nil))))))))

(defmacro zz/test-with-directory (binding &rest body)
  "Bind a temporary directory via (NAME PREFIX) while evaluating BODY.
Keep it on failure, remove it on success, and isolate the Org ID cache."
  (declare (indent 1))
  (let ((root (car binding))
        (prefix (cadr binding))
        (success (make-symbol "success")))
    `(let* ((,root (file-name-as-directory (make-temp-file ,prefix t)))
            (org-id-locations-file (expand-file-name "org-id-locations" ,root))
            (org-id-locations (make-hash-table :test #'equal))
            (org-id-files nil)
            (org-id-extra-files nil)
            (org-agenda-files nil)
            (enable-local-variables nil)
            (enable-local-eval nil)
            (org-export-use-babel nil)
            (,success nil))
       (unwind-protect
           (prog1 (progn ,@body) (setq ,success t))
         (if ,success
             (delete-directory ,root t)
           (message "Failed test artifacts: %s" ,root))))))

(provide 'zz/test-helper)
