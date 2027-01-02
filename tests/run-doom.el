;;; run-doom.el --- Run integration tests after normal Doom startup -*- lexical-binding: t; -*-

;; This is a fresh-process entry point, not a library to load interactively.
(require 'ert)
(defvar zz/test-session-root nil)
(let* ((directory (file-name-directory load-file-name))
       (suite (getenv "DOT_DOOM_TEST_SUITE")))
  (unless (member suite '("hugo" "completion"))
    (user-error "Use tests/run.sh hugo or tests/run.sh completion"))
  ;; Prevent the test session from saving desktops, history, or other state
  ;; through the normal shutdown hooks in the user's configuration.
  (setq desktop-save nil kill-emacs-hook nil)
  (condition-case err
      (progn
        (load (expand-file-name "test-helper.el" directory) nil t)
        (unless (and (bound-and-true-p doom-user-dir)
                     (file-equal-p doom-user-dir zz/test-repo-root))
          (error "Start Doom with this checkout as doom-user-dir (%s)" zz/test-repo-root))
        (let* ((zz/test-session-root (make-temp-file "doom-test-session-" t))
               (org-id-locations-file (expand-file-name "ids" zz/test-session-root))
               (org-id-locations (make-hash-table :test #'equal))
               (org-id-files nil)
               (org-id-extra-files nil)
               (org-agenda-files nil)
               (enable-local-variables nil)
               (enable-local-eval nil)
               (selector (pcase suite
                           ("hugo" "^zz/\\(heading-link-\\|hugo-\\)")
                           ("completion" "^zz/modern-"))))
          (message "Test session artifacts: %s" zz/test-session-root)
          (pcase suite
            ("hugo"
             (load (expand-file-name "heading-links.el" directory) nil t)
             (load (expand-file-name "hugo-bundle-layout.el" directory) nil t)
             (load (expand-file-name "hugo-article-overview.el" directory) nil t))
            ("completion"
             (load (expand-file-name "modern-completion.el" directory) nil t)))
          (unless (ert-select-tests selector t)
            (error "No ERT tests matched %s" selector))
          (let* ((noninteractive t)
                 (stats (ert-run-tests-batch selector))
                 (failures (ert-stats-completed-unexpected stats)))
            (when (zerop failures) (delete-directory zz/test-session-root t))
            (kill-emacs (if (zerop failures) 0 1)))))
    (error
     (let ((noninteractive t))
       (message "Test setup failed: %s" (error-message-string err)))
     (kill-emacs 1))))
