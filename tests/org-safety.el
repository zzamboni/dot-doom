;;; org-safety.el --- Org editing safety regression tests -*- lexical-binding: t; -*-
;; Run with: emacs -Q --batch -l tests/org-safety.el -f ert-run-tests-batch-and-exit
;; Requires only Emacs and Org; loads the relevant generated definitions, not Doom.

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-id)

(load (expand-file-name "test-helper.el" (file-name-directory load-file-name)) nil t)
(zz/test-load-config-definitions
 '(zz/make-id-for-title zz/org-custom-id-create
   zz/org-custom-id-get-create zz/org-reformat-buffer))

(ert-deftest zz/test-fixture-buffer-discards-edits ()
  ;; A modified file-visiting fixture must be clean before it is killed,
  ;; including when a test fails and unwinds.  Observe kill-buffer directly
  ;; because with-temp-buffer deliberately inhibits kill-buffer-hook.
  (zz/test-with-directory (root "zz-test-buffer-")
    (dolist (fail '(nil t))
      (let (fixture
            (modified-at-kill 'not-observed)
            (original-kill-buffer (symbol-function 'kill-buffer)))
        (cl-letf (((symbol-function 'kill-buffer)
                   (lambda (&optional buffer-or-name)
                     (when (and fixture
                                (eq fixture (if buffer-or-name
                                                (get-buffer buffer-or-name)
                                              (current-buffer))))
                       (setq modified-at-kill (buffer-modified-p fixture)))
                     (funcall original-kill-buffer buffer-or-name))))
          (cl-flet ((exercise ()
                      (zz/test-with-temp-buffer
                        (setq fixture (current-buffer)
                              buffer-file-name (expand-file-name "fixture.org" root))
                        (insert "Unsaved fixture data")
                        (should (buffer-modified-p))
                        (when fail (error "Fixture failure")))))
            (if fail (should-error (exercise)) (exercise))))
        (should-not (buffer-live-p fixture))
        (should-not modified-at-kill)
        (should-not (file-exists-p (expand-file-name "fixture.org" root)))))))

(ert-deftest zz/org-custom-id-unique-across-narrowing ()
  (with-temp-buffer
    (org-mode)
    (insert "* Existing\n:PROPERTIES:\n:CUSTOM_ID: installation\n:END:\n"
            "* Other\n:PROPERTIES:\n:CUSTOM_ID: installation-2\n:END:\n"
            "* Installation\nFirst.\n* Installation\nSecond.\n")
    (goto-char (point-min))
    (re-search-forward "^\\* Installation$")
    (beginning-of-line)
    (org-narrow-to-subtree)
    (should (equal (zz/org-custom-id-get-create) "installation-3"))
    (should (equal (org-entry-get nil "CUSTOM_ID") "installation-3"))
    (should (buffer-narrowed-p))
    (widen)
    (forward-line 1)
    (re-search-forward "^\\* Installation$")
    (beginning-of-line)
    (should (equal (zz/org-custom-id-get-create) "installation-4"))))

(ert-deftest zz/org-custom-id-title-collision ()
  (with-temp-buffer
    (org-mode)
    (insert "* A+B\n* A B\n")
    (goto-char (point-min))
    (should (equal (zz/org-custom-id-get-create) "a-b"))
    (re-search-forward "^\\* A B$")
    (should (equal (zz/org-custom-id-get-create) "a-b-2"))))

(ert-deftest zz/org-custom-id-preserves-existing-anchor ()
  (with-temp-buffer
    (org-mode)
    (insert "* Renamed title\n:PROPERTIES:\n:CUSTOM_ID: old-title\n:END:\n")
    (goto-char (point-min))
    (let ((before (buffer-string)))
      (should (equal (zz/org-custom-id-get-create) "old-title"))
      (should (equal (buffer-string) before)))))

(ert-deftest zz/org-custom-id-rejects-existing-duplicates ()
  (with-temp-buffer
    (org-mode)
    (insert "* First\n:PROPERTIES:\n:CUSTOM_ID: existing\n:END:\n"
            "* Second\n:PROPERTIES:\n:CUSTOM_ID: existing\n:END:\n")
    (goto-char (point-min))
    (let ((before (buffer-string)))
      (should-error (zz/org-custom-id-get-create) :type 'user-error)
      (should (equal (buffer-string) before)))))

(ert-deftest zz/org-custom-id-leaves-global-id-database-alone ()
  (with-temp-buffer
    (org-mode)
    (insert "* Local anchor\n")
    (goto-char (point-min))
    (let ((org-id-locations (make-hash-table :test 'equal))
          (org-id-track-globally t)
          (org-id-files nil))
      (puthash "local-anchor" "/some/other/file.org" org-id-locations)
      ;; This also exercises a buffer that isn't visiting a file.
      (should (equal (zz/org-custom-id-get-create) "local-anchor"))
      (should (equal (gethash "local-anchor" org-id-locations)
                     "/some/other/file.org"))
      (should (= (hash-table-count org-id-locations) 1))
      (should-not org-id-files))))

(ert-deftest zz/org-reformat-refuses-narrowing ()
  (with-temp-buffer
    (org-mode)
    (insert "* First\nKeep this.\n* Second\nAnd this.\n")
    (let ((before (buffer-string)))
      (goto-char (point-min))
      (org-narrow-to-subtree)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (ert-fail "Should reject before prompting"))))
        (should-error (zz/org-reformat-buffer) :type 'user-error))
      (should (buffer-narrowed-p))
      (widen)
      (should (equal (buffer-string) before)))))

(ert-deftest zz/org-reformat-refuses-non-org-buffers ()
  (with-temp-buffer
    (text-mode)
    (insert "Keep this.")
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Should reject before prompting"))))
      (should-error (zz/org-reformat-buffer) :type 'user-error))
    (should (equal (buffer-string) "Keep this."))))

(ert-deftest zz/org-reformat-cancellation-preserves-buffer ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\nUnchanged.\n")
    (let ((before (buffer-string)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (zz/org-reformat-buffer))
      (should (equal (buffer-string) before)))))

(ert-deftest zz/org-reformat-is-undoable ()
  (with-temp-buffer
    (org-mode)
    (insert "* Before\nOriginal.\n")
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (let ((before (buffer-string)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'org-element-interpret-data)
                 (lambda (&rest _) "* After\nReformatted.\n")))
        (zz/org-reformat-buffer))
      (should (equal (buffer-string) "* After\nReformatted.\n"))
      (undo-boundary)
      (undo-only 1)
      (should (equal (buffer-string) before)))))

(ert-deftest zz/org-reformat-rolls-back-on-error ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\nKeep this.\n")
    (let ((before (buffer-string))
          (failed nil))
      (add-hook 'after-change-functions
                (lambda (&rest _)
                  (unless failed
                    (setq failed t)
                    (error "Simulated write failure")))
                nil t)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (should-error (zz/org-reformat-buffer)))
      (should failed)
      (should (equal (buffer-string) before)))))
