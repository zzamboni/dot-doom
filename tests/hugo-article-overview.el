;;; hugo-article-overview.el --- Article overview regression tests -*- lexical-binding: t; -*-

;; Run with tests/run.sh hugo in a fresh Doom session.
;; The series and overview helpers are defined after Org loads.

(require 'ert)
(require 'cl-lib)
(require 'org)

(defun zz/hugo-article-test-fixture ()
  "Populate the current buffer with synthetic Hugo post headings."
  (insert "#+TODO: TODO DRAFT | DONE\n"
          "* Posts\n:PROPERTIES:\n:EXPORT_HUGO_SECTION: post\n:END:\n"
          "** DONE Later series part\n"
          "CLOSED: [2020-01-01 Wed 10:00] SCHEDULED: <2099-01-03 Sat 15:00>\n"
          ":PROPERTIES:\n:EXPORT_FILE_NAME: index\n"
          ":EXPORT_HUGO_PUBLISHDATE: 2099-01-02T12:00:00Z\n"
          ":EXPORT_DATE: <2019-03-04 Mon>\n"
          ":EXPORT_HUGO_BUNDLE: 2001-05-06-later\n"
          ":EXPORT_HUGO_CUSTOM_FRONT_MATTER: :series '(\"Example\")' :series_order 2\n:END:\n"
          "** DONE Earlier series part\nCLOSED: [2020-02-03 Mon 10:00]\n"
          ":PROPERTIES:\n:EXPORT_FILE_NAME: index\n:EXPORT_DATE: <2019-03-04 Mon>\n"
          ":EXPORT_HUGO_CUSTOM_FRONT_MATTER: :series '(\"Example\")' :series_order 1\n:END:\n"
          "** DONE Morning post\nSCHEDULED: <2099-01-03 Sat 10:00>\n"
          ":PROPERTIES:\n:EXPORT_FILE_NAME: morning\n:END:\n"
          "** DONE Explicit publish date\nCLOSED: [2020-01-01 Wed 10:00]\n"
          ":PROPERTIES:\n:EXPORT_FILE_NAME: explicit\n"
          ":EXPORT_HUGO_PUBLISHDATE: 2099-01-04T15:00:00+02:00\n:END:\n"
          "** DRAFT Draft post\nSCHEDULED: <2099-01-05 Mon 15:00>\n"
          ":PROPERTIES:\n:EXPORT_FILE_NAME: draft\n:END:\n"
          "** DONE Export date\n:PROPERTIES:\n:EXPORT_FILE_NAME: dated\n"
          ":EXPORT_DATE: <2019-03-04 Mon>\n:END:\n"
          "** DONE Bundle date\n:PROPERTIES:\n:EXPORT_FILE_NAME: index\n"
          ":EXPORT_HUGO_BUNDLE: 2001-05-06-bundle\n:END:\n"
          "** Undated\n:PROPERTIES:\n:EXPORT_FILE_NAME: undated\n:END:\n"
          "** Not a post\n:PROPERTIES:\n:EXPORT_FILE_NAME: page\n"
          ":EXPORT_HUGO_SECTION: page\n:END:\n")
  (org-mode)
  (goto-char (point-min)))

(ert-deftest zz/hugo-article-overview-date-precedence ()
  (with-temp-buffer
    (zz/hugo-article-test-fixture)
    ;; Check both sides of today's publication time with a fixed local clock.
    (let* ((now (encode-time 0 0 12 3 1 2099))
           (records (zz/org-hugo--article-records now)))
      (should (= (length records) 8))
      (dolist (expected '(("Later series part" "2099-01-03 15:00" "scheduled")
                          ("Earlier series part" "2020-02-03 10:00" nil)
                          ("Morning post" "2099-01-03 10:00" nil)
                          ("Draft post" "2099-01-05 15:00" "DRAFT")
                          ("Export date" "2019-03-04 00:00" nil)
                          ("Bundle date" "2001-05-06 00:00" nil)
                          ("Undated" nil nil)))
        (pcase-let* ((`(,title ,date ,status) expected)
                     (record (cl-find title records
                                      :key (lambda (r) (plist-get r :title))
                                      :test #'equal))
                     (time (plist-get record :date)))
          (ert-info ((format "Article: %s" title))
            (should record)
            (should (equal (and time (format-time-string "%Y-%m-%d %H:%M" time)) date))
            (should (equal (plist-get record :status) status)))))
      (let ((explicit (cl-find "Explicit publish date" records
                               :key (lambda (r) (plist-get r :title))
                               :test #'equal)))
        (should explicit)
        (should (equal (format-time-string "%Y-%m-%d %H:%M" (plist-get explicit :date) t)
                       "2099-01-04 13:00"))
        (should (equal (plist-get explicit :status) "scheduled"))))))

(ert-deftest zz/hugo-article-overview-rendering ()
  (with-temp-buffer
    (zz/hugo-article-test-fixture)
    (let ((buffer nil))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'display-buffer)
                       (lambda (value &rest _) (setq buffer value))))
              (zz/org-hugo-show-articles))
            (with-current-buffer buffer
              (goto-char (point-min))
              (should (search-forward "Earlier series part" nil t))
              (should (search-forward "Later series part [scheduled]" nil t))
              (should (search-forward "Other articles" nil t))
              (should (search-forward "Draft post [DRAFT]" nil t))
              (should (search-forward "Explicit publish date [scheduled]" nil t))
              (should (search-forward "Morning post [scheduled]" nil t))
              (should (search-forward "Export date" nil t))
              (should (search-forward "Bundle date" nil t))
              (should (search-forward "Undated" nil t))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))
