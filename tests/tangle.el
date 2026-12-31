;;; tangle.el --- Verify that doom.org reproduces the generated Lisp -*- lexical-binding: t; -*-

(require 'ert)
(require 'ob-tangle)
(load (expand-file-name "test-helper.el" (file-name-directory load-file-name)) nil t)

(defun zz/test-file-hash (file)
  "Return the SHA-256 of FILE's exact bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(ert-deftest zz/tangle-matches-generated-files ()
  (zz/test-with-directory (root "doom-tangle-test-")
    (let ((source (expand-file-name "doom.org" root))
          (outputs '("config.el" "init.el" "packages.el")))
      (copy-file (expand-file-name "doom.org" zz/test-repo-root) source)
      ;; Run real Babel tangling in a disposable copy, never in the checkout.
      (let ((default-directory root))
        (org-babel-tangle-file source))
      (should (equal (sort (directory-files root nil "^[^.]") #'string-lessp)
                     (sort (cons "doom.org" (copy-sequence outputs)) #'string-lessp)))
      (dolist (name outputs)
        (ert-info ((format "Generated file: %s (tangled copy: %s)" name root))
          (should (equal (zz/test-file-hash (expand-file-name name root))
                         (zz/test-file-hash (expand-file-name name zz/test-repo-root)))))))))
