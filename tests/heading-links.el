;;; heading-links.el --- Heading link regression tests -*- lexical-binding: t; -*-

;; Run with tests/run.sh hugo, or in batch Emacs with ox-hugo on load-path.
(require 'ert)
(require 'org)
(require 'org-archive)
(require 'ox-hugo)
(require 'json)
(require 'seq)
(load (expand-file-name "test-helper.el" (file-name-directory load-file-name)) nil t)

;; In a standalone Emacs, load only the relevant generated configuration.
;; Under Doom, exercise the actual functions and link registration from startup.
(unless (bound-and-true-p doom-user-dir)
  (zz/test-load-config-definitions
   '(zz/make-id-for-title zz/org-custom-id-create zz/org-custom-id-get-create
     zz/org-hugo-ref-export zz/org-included-heading-reference
     zz/org-heading-link-candidates zz/org-insert-heading-link))
  (org-link-set-parameters "hugo-ref" :export #'zz/org-hugo-ref-export))

(defun zz/heading-test-release (items)
  "Release the source markers in ITEMS."
  (dolist (item items)
    (when (nth 2 item)
      (set-marker (nth 2 item) nil))))

(ert-deftest zz/heading-link-export-registration ()
  (should (eq (org-link-get-parameter "hugo-ref" :export)
              #'zz/org-hugo-ref-export)))

(ert-deftest zz/heading-link-included-full-export ()
  (unless (executable-find "hugo")
    (error "Install Hugo to run the full heading-link export test"))
  (zz/test-with-directory (root "zz-link-export-test-")
    (let* ((default-directory root)
           (include (expand-file-name "include.org" root))
           (main (expand-file-name "main.org" root)))
      (make-directory "content" t)
      (with-temp-file include
        (insert "* Organization and Productivity\nText.\n"
                "* Other applications\n:PROPERTIES:\n:CUSTOM_ID: explicit-apps\n:END:\nText.\n"))
      (with-temp-file main
        (insert (format "#+auto_tangle: nil\n#+hugo_base_dir: %s\n" root)
                "* Home\n:PROPERTIES:\n:EXPORT_HUGO_SECTION: /\n:EXPORT_FILE_NAME: _index\n:END:\nWelcome.\n"
                "* Source\n:PROPERTIES:\n:EXPORT_HUGO_SECTION: post\n:EXPORT_FILE_NAME: source\n:END:\n"
                "[[https://old.example/][Keep *my* description]]\n"
                "* Target\n:PROPERTIES:\n:EXPORT_HUGO_SECTION: post\n:EXPORT_HUGO_BUNDLE: target\n:EXPORT_FILE_NAME: index\n:END:\n"
                "#+include: \"include.org\"\n"))
      (let ((buffer (find-file-noselect main)))
        (unwind-protect
            (with-current-buffer buffer
              (let* ((items (zz/org-heading-link-candidates))
                     (choice (seq-find (lambda (x) (equal (nth 1 x) "Organization and Productivity")) items))
                     (explicit (seq-find (lambda (x) (equal (nth 1 x) "Other applications")) items)))
                (unwind-protect
                    (progn
                      (should (equal (nth 3 choice) "hugo-ref:/post/target/index.md#organization-and-productivity"))
                      (should (equal (nth 3 explicit) "hugo-ref:/post/target/index.md#explicit-apps"))
                      (goto-char (point-min))
                      (search-forward "Keep")
                      (cl-letf (((symbol-function 'completing-read)
                                 (lambda (&rest _) (car choice))))
                        (zz/org-insert-heading-link t))
                      (should (string-match-p
                               (regexp-quote "[[hugo-ref:/post/target/index.md#organization-and-productivity][Keep *my* description]]")
                               (buffer-string)))
                      (save-buffer)
                      (org-hugo-export-wim-to-md :all))
                  (zz/heading-test-release items))))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (with-temp-buffer
        (insert-file-contents "content/post/source.md")
        (should (search-forward "relref \"/post/target/index.md#organization-and-productivity\"" nil t)))
      (make-directory "layouts/_default" t)
      (with-temp-file "layouts/_default/single.html" (insert "{{ .Content }}"))
      (with-temp-file "layouts/_default/list.html" (insert "{{ .Content }}"))
      (with-temp-file "hugo.toml"
        (insert "baseURL='https://example.org/'\n[permalinks]\npost='/post/:slug'\n"))
      (with-temp-buffer
        (unless (eq 0 (call-process "hugo" nil t nil "--source" root))
          (ert-fail (buffer-string))))
      (with-temp-buffer
        (insert-file-contents "public/post/source/index.html")
        (should (search-forward "href=\"/post/target/#organization-and-productivity\"" nil t))
        (should (search-forward "Keep <strong>my</strong> description" nil t))))))

(ert-deftest zz/heading-link-replace-local-link-and-plain-url ()
  (dolist (old '("[[https://old/][My *text*]]" "[[https://old/]]"))
    (with-temp-buffer
      (org-mode)
      (insert "* Target\n:PROPERTIES:\n:CUSTOM_ID: target\n:END:\n" old "  trailing\n")
      (goto-char (point-min))
      (search-forward "https://")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ choices &rest _) (caar choices))))
        (zz/org-insert-heading-link t))
      (should (string-match-p
               (regexp-quote (if (string-match-p "My" old)
                                 "[[#target][My *text*]]  trailing"
                               "[[#target][https://old/]]  trailing"))
               (buffer-string))))))

(ert-deftest zz/heading-link-replace-requires-link ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\nText")
    (should-error (zz/org-insert-heading-link t) :type 'user-error)))

(ert-deftest zz/heading-link-non-bundle-owner ()
  ;; Reproduce a literate-configuration post without requiring the real blog checkout.
  (zz/test-with-directory (root "zz-link-owner-test-")
    (let ((default-directory root)
          (source (expand-file-name "posts.org" root)))
      (with-temp-file (expand-file-name "config.org" root)
        (insert "* Organization and Productivity\nText.\n"))
      (with-temp-file source
        (insert (format "#+hugo_base_dir: %s\n#+hugo_section: post\n" root)
                "* Configuration post\n:PROPERTIES:\n"
                ":EXPORT_FILE_NAME: 2018-01-08-my-hammerspoon-configuration-with-commentary\n:END:\n"
                "#+include: \"config.org\"\n"))
      (zz/test-with-temp-buffer
        (insert-file-contents source)
        (setq buffer-file-name source)
        (org-mode)
        (let* ((items (zz/org-heading-link-candidates))
               (entry (seq-find (lambda (x)
                                  (and (equal (nth 1 x) "Organization and Productivity")
                                       (nth 3 x)))
                                items)))
          (unwind-protect
              (should (equal (nth 3 entry)
                             "hugo-ref:/post/2018-01-08-my-hammerspoon-configuration-with-commentary.md#organization-and-productivity"))
            (zz/heading-test-release items)))))))

(ert-deftest zz/heading-link-selected-text-becomes-description ()
  (dolist (backward '(nil t))
    (with-temp-buffer
      (org-mode)
      ;; Creating the target's ID shifts the selected text's position.
      (insert "* Target\nBefore My *chosen* words after.\n")
      (search-backward "My *chosen* words")
      (let ((start (point))
            (finish (+ (point) (length "My *chosen* words")))
            (transient-mark-mode t))
        (goto-char (if backward start finish))
        (set-mark (if backward finish start))
        (setq mark-active t)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_ choices &rest _) (caar choices))))
          (zz/org-insert-heading-link))
        (should (string-match-p
                 (regexp-quote "Before [[#target][My *chosen* words]] after.")
                 (buffer-string)))
        (should-not mark-active)))))

(ert-deftest zz/heading-link-cancellation-keeps-selection ()
  (with-temp-buffer
    (org-mode)
    (insert "* Target\nSelected text")
    (let ((before (buffer-string))
          (transient-mark-mode t))
      (set-mark (- (point) (length "Selected text")))
      (setq mark-active t)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (signal 'quit nil))))
        (condition-case nil (zz/org-insert-heading-link) (quit nil)))
      (should (equal before (buffer-string))))))
