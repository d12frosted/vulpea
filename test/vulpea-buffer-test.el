;;; vulpea-buffer-test.el --- Tests for vulpea-buffer -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2020-2026 Boris Buliga
;;
;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;;
;; Created: 13 May 2021
;;
;; URL: https://github.com/d12frosted/vulpea
;;
;; License: GPLv3
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Test `vulpea-buffer' module (v2).
;;
;;; Code:

(require 'ert)
(require 'vulpea-buffer)
(require 'vulpea-db)
(require 'vulpea-db-extract)
(require 'vulpea-db-query)
(require 'vulpea-utils)

;;; Test Helpers

(defun vulpea-buffer-test--create-temp-file (id content)
  "Create temporary org file with ID and CONTENT.
Returns the file path."
  (let ((file (make-temp-file "vulpea-buffer-test-" nil ".org")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n%s" id content)))
    file))

(defmacro vulpea-buffer-test--with-temp-db-and-file (id content &rest body)
  "Execute BODY with temporary database and file.
Creates a temp file with ID and CONTENT, adds it to temp DB, then executes BODY."
  (declare (indent 2))
  `(let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
          (vulpea-db-location temp-db-file)
          (vulpea-db--connection nil)
          (temp-org-file (vulpea-buffer-test--create-temp-file ,id ,content)))
    (unwind-protect
        (progn
          (vulpea-db)
          (vulpea-db-update-file temp-org-file)
          ,@body)
      (when vulpea-db--connection
       (vulpea-db-close))
      (when (file-exists-p temp-db-file)
       (delete-file temp-db-file))
      (when (file-exists-p temp-org-file)
       (delete-file temp-org-file)))))

;;; vulpea-buffer-title-set Tests

(ert-deftest vulpea-buffer-title-set-in-note-without-title ()
  "Test setting title in note without title."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (vulpea-buffer-title-set "Some title")
        (save-buffer)
        (vulpea-db-update-file (vulpea-note-path (vulpea-db-get-by-id id))))
      (should (equal (vulpea-note-title (vulpea-db-get-by-id id))
                     "Some title")))))

(ert-deftest vulpea-buffer-title-set-at-min-point ()
  "Test setting title when point is at beginning of buffer."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Original Title\n\nContent.\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-min))
        (vulpea-buffer-title-set "Changed title")
        (save-buffer)
        (vulpea-db-update-file (vulpea-note-path (vulpea-db-get-by-id id))))
      (should (equal (vulpea-note-title (vulpea-db-get-by-id id))
                     "Changed title")))))

(ert-deftest vulpea-buffer-title-set-at-max-point ()
  "Test setting title when point is at end of buffer."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Original Title\n\nContent.\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))
        (vulpea-buffer-title-set "Changed title")
        (save-buffer)
        (vulpea-db-update-file (vulpea-note-path (vulpea-db-get-by-id id))))
      (should (equal (vulpea-note-title (vulpea-db-get-by-id id))
                     "Changed title")))))

(ert-deftest vulpea-buffer-title-set-in-heading ()
  "Test setting title in file from heading context."
  (let ((file-id "eeec8f05-927f-4c61-b39e-2fb8228cf484")
        (heading-id "cfc39858-351d-4f1e-8f98-10d16d71f49e"))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil)
           (temp-org-file (vulpea-buffer-test--create-temp-file
                           file-id
                           (format "#+title: Original\n\n* Heading 1\n:PROPERTIES:\n:ID: %s\n:END:\n" heading-id))))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file temp-org-file)
            (vulpea-utils-with-note (vulpea-db-get-by-id heading-id)
              (goto-char (point-max))
              (vulpea-buffer-title-set "Changed title")
              (save-buffer))
            (vulpea-db-update-file temp-org-file)
            (should (equal (vulpea-note-title (vulpea-db-get-by-id file-id))
                           "Changed title")))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p temp-org-file)
          (delete-file temp-org-file))))))

;;; vulpea-buffer-tags-* Tests

(ert-deftest vulpea-buffer-tags-get-empty ()
  "Test getting empty tags list."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-get))
                     nil)))))

(ert-deftest vulpea-buffer-tags-set-multiple ()
  "Test setting multiple tags at once."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-set "super_tag_1" "super_tag_2")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("super_tag_1" "super_tag_2"))))))

(ert-deftest vulpea-buffer-tags-clear ()
  "Test clearing tags."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :tag1:tag2:tag3:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-set)
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     nil)))))

(ert-deftest vulpea-buffer-tags-add-first ()
  "Test adding first tag."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-add "super_tag_1")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("super_tag_1"))))))

(ert-deftest vulpea-buffer-tags-add-another ()
  "Test adding one more tag."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :tag1:tag2:tag3:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-add "super_tag_1")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("tag1" "tag2" "tag3" "super_tag_1"))))))

(ert-deftest vulpea-buffer-tags-remove-one ()
  "Test removing one tag."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :tag1:tag2:tag3:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-remove "tag1")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("tag2" "tag3"))))))

(ert-deftest vulpea-buffer-tags-remove-all ()
  "Test removing all tags one by one."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :tag1:tag2:tag3:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-remove "tag1")
                       (vulpea-buffer-tags-remove "tag2")
                       (vulpea-buffer-tags-remove "tag3")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     nil)))))

(ert-deftest vulpea-buffer-tags-set-removes-duplicates ()
  "Test that setting tags removes duplicates."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-set "tag1" "tag2" "tag1" "tag3" "tag2")
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("tag1" "tag2" "tag3"))))))

(ert-deftest vulpea-buffer-tags-add-multiple ()
  "Test adding multiple tags at once."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :existing:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-add '("new1" "new2"))
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("existing" "new1" "new2"))))))

(ert-deftest vulpea-buffer-tags-remove-multiple ()
  "Test removing multiple tags at once."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n#+filetags: :tag1:tag2:tag3:tag4:\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-tags-remove '("tag1" "tag3"))
                       (save-buffer)
                       (vulpea-buffer-tags-get))
                     '("tag2" "tag4"))))))

(ert-deftest vulpea-buffer-tags-heading-get ()
  "Test getting tags from heading-level note."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n\n* Heading :tag1:tag2:\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))
        (org-back-to-heading)
        (should (equal (vulpea-buffer-tags-get) '("tag1" "tag2")))))))

(ert-deftest vulpea-buffer-tags-heading-set ()
  "Test setting tags on heading-level note."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n\n* Heading\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))
        (org-back-to-heading)
        (vulpea-buffer-tags-set "newtag1" "newtag2")
        (should (equal (vulpea-buffer-tags-get) '("newtag1" "newtag2")))))))

(ert-deftest vulpea-buffer-tags-heading-add ()
  "Test adding tag to heading-level note."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n\n* Heading :existing:\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))
        (org-back-to-heading)
        (vulpea-buffer-tags-add "newtag")
        (should (equal (vulpea-buffer-tags-get) '("existing" "newtag")))))))

(ert-deftest vulpea-buffer-tags-heading-remove ()
  "Test removing tag from heading-level note."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n\n* Heading :tag1:tag2:tag3:\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))
        (org-back-to-heading)
        (vulpea-buffer-tags-remove "tag2")
        (should (equal (vulpea-buffer-tags-get) '("tag1" "tag3")))))))

(ert-deftest vulpea-buffer-tags-heading-set-from-body ()
  "Test setting tags when point is in heading body, not on heading line."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n\n* Heading\nSome body text\n"
      (vulpea-utils-with-note (vulpea-db-get-by-id id)
        (goto-char (point-max))  ; point is after body text
        (vulpea-buffer-tags-set "newtag")
        (org-back-to-heading)
        (should (equal (vulpea-buffer-tags-get) '("newtag")))))))

;;; vulpea-buffer-alias-* Tests

(ert-deftest vulpea-buffer-alias-get-empty ()
  "Test getting empty aliases list."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-alias-get))
                     nil)))))

(ert-deftest vulpea-buffer-alias-get-single ()
  "Test getting single alias."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-get))
                           '("Alias1"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-get-multiple ()
  "Test getting multiple aliases."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2 Alias3\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-get))
                           '("Alias1" "Alias2" "Alias3"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-get-with-spaces ()
  "Test getting alias with spaces (quoted)."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: \"Alias With Spaces\"\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-get))
                           '("Alias With Spaces"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-add-first ()
  "Test adding first alias."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-alias-add "FirstAlias")
                       (save-buffer)
                       (vulpea-buffer-alias-get))
                     '("FirstAlias"))))))

(ert-deftest vulpea-buffer-alias-add-another ()
  "Test adding another alias."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-add "Alias3")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           '("Alias1" "Alias2" "Alias3"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-add-with-spaces ()
  "Test adding alias containing spaces (auto-quoted)."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-alias-add "Alias With Spaces")
                       (save-buffer)
                       (vulpea-buffer-alias-get))
                     '("Alias With Spaces"))))))

(ert-deftest vulpea-buffer-alias-add-duplicate ()
  "Test that adding duplicate alias is ignored."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-add "Alias1")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           '("Alias1" "Alias2"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-remove-one ()
  "Test removing one alias."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2 Alias3\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-remove "Alias1")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           '("Alias2" "Alias3"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-remove-last ()
  "Test that removing last alias removes property entirely."
  (let* ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: OnlyAlias\n:END:\n#+title: Test\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-remove "OnlyAlias")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           nil)))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-remove-with-spaces ()
  "Test removing alias containing spaces."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Simple \"Alias With Spaces\" Another\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-remove "Alias With Spaces")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           '("Simple" "Another"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-set-new ()
  "Test setting aliases on note without existing aliases."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-alias-set "First" "Second" "Third")
                       (save-buffer)
                       (vulpea-buffer-alias-get))
                     '("First" "Second" "Third"))))))

(ert-deftest vulpea-buffer-alias-set-replace ()
  "Test replacing existing aliases."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Old1 Old2\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-set "New1" "New2" "New3")
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           '("New1" "New2" "New3"))))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-buffer-alias-set-with-spaces ()
  "Test setting aliases with spaces (auto-quoted)."
  (let ((id "eeec8f05-927f-4c61-b39e-2fb8228cf484"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Test\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-alias-set "Simple" "Alias With Spaces")
                       (save-buffer)
                       (vulpea-buffer-alias-get))
                     '("Simple" "Alias With Spaces"))))))

(ert-deftest vulpea-buffer-alias-set-empty ()
  "Test setting empty list removes the property."
  (let* ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7")
         (file (vulpea-buffer-test--create-temp-file id "")))
    (with-temp-file file
      (insert (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2\n:END:\n#+title: Reference\n" id)))
    (let* ((temp-db-file (make-temp-file "vulpea-buffer-test-" nil ".db"))
           (vulpea-db-location temp-db-file)
           (vulpea-db--connection nil))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                             (vulpea-buffer-alias-set)
                             (save-buffer)
                             (vulpea-buffer-alias-get))
                           nil)))
        (when vulpea-db--connection
          (vulpea-db-close))
        (when (file-exists-p temp-db-file)
          (delete-file temp-db-file))
        (when (file-exists-p file)
          (delete-file file))))))

;;; vulpea-buffer-prop-* Tests

(ert-deftest vulpea-buffer-prop-downcase-name ()
  "Test that property names are downcased."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-set "TITLE" "Title 1")
                       (save-buffer)
                       (vulpea-buffer-prop-get "title"))
                     "Title 1")))))

(ert-deftest vulpea-buffer-prop-get-ignore-case ()
  "Test that property retrieval is case-insensitive."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-set "TITLE" "Title 1")
                       (save-buffer)
                       (vulpea-buffer-prop-get "TiTle"))
                     "Title 1")))))

(ert-deftest vulpea-buffer-prop-replace-existing ()
  "Test replacing existing property."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-set "TITLE" "Title 1")
                       (vulpea-buffer-prop-set "TiTlE" "Title 2")
                       (save-buffer)
                       (vulpea-buffer-prop-get "title"))
                     "Title 2")))))

(ert-deftest vulpea-buffer-prop-set-preserves-backslashes ()
  "A property value with backslashes must be stored verbatim.
Without a literal replacement, a sequence like \\1 in the value is
interpreted by `replace-match' as a match-group backreference and
corrupts the stored value."
  (with-temp-buffer
    (org-mode)
    (insert "#+title: old value\n")
    (vulpea-buffer-prop-set "title" "a\\1b")
    (should (equal (vulpea-buffer-prop-get "title") "a\\1b"))))

(ert-deftest vulpea-buffer-prop-get-case-insensitive-when-fold-disabled ()
  "prop-get must find a property regardless of ambient `case-fold-search'.
Its sibling readers bind `case-fold-search' to t; prop-get must too."
  (with-temp-buffer
    (org-mode)
    (insert "#+TITLE: Hello\n")
    (let ((case-fold-search nil))
      (should (equal (vulpea-buffer-prop-get "title") "Hello")))))

(ert-deftest vulpea-buffer-prop-get-quotes-regexp-special-name ()
  "A property NAME with regexp specials must be matched literally.
An unquoted name would let \".\" match a different property line."
  (with-temp-buffer
    (org-mode)
    (insert "#+myXprop: wrong\n#+my.prop: value-a\n")
    (should (equal (vulpea-buffer-prop-get "my.prop") "value-a"))))

(ert-deftest vulpea-buffer-prop-get-skips-src-block ()
  "A #+KEYWORD: line inside a src block is not a real document keyword.
prop-get must skip it, even when it appears before the genuine one."
  (with-temp-buffer
    (org-mode)
    (insert "#+begin_src org\n#+title: Quoted\n#+end_src\n#+title: Real\n")
    (should (equal (vulpea-buffer-prop-get "title") "Real"))))

(ert-deftest vulpea-buffer-prop-get-all-skips-blocks ()
  "prop-get-all must collect only genuine keywords, not quoted markup.
Lines inside src/example blocks must be ignored."
  (with-temp-buffer
    (org-mode)
    (insert "#+filetags: :real:\n"
            "#+begin_src org\n#+filetags: :quoted:\n#+end_src\n"
            "#+begin_example\n#+filetags: :alsoquoted:\n#+end_example\n")
    (should (equal (vulpea-buffer-prop-get-all "filetags") '(":real:")))))

(ert-deftest vulpea-buffer-prop-set-skips-src-block ()
  "prop-set must replace the genuine keyword, not one quoted in a block.
Even when the quoted line comes first, it is block content."
  (with-temp-buffer
    (org-mode)
    (insert "#+begin_src org\n#+title: Quoted\n#+end_src\n#+title: Real\n")
    (vulpea-buffer-prop-set "title" "Updated")
    (should (string-match-p "#\\+title: Quoted" (buffer-string)))
    (should (string-match-p "#\\+title: Updated" (buffer-string)))
    (should-not (string-match-p "#\\+title: Real" (buffer-string)))))

(ert-deftest vulpea-buffer-prop-set-inserts-when-only-block-match ()
  "When the only #+KEY: lives inside a block, prop-set inserts a fresh
line and leaves the block content untouched."
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Note\n\n#+begin_src org\n#+filetags: :quoted:\n#+end_src\n")
    (vulpea-buffer-prop-set "filetags" ":real:")
    (should (string-match-p "#\\+filetags: :quoted:" (buffer-string)))
    (should (equal (vulpea-buffer-prop-get "filetags") ":real:"))))

(ert-deftest vulpea-buffer-prop-remove-skips-src-block ()
  "prop-remove must not delete a #+KEY: line quoted inside a block."
  (with-temp-buffer
    (org-mode)
    (insert "#+begin_src org\n#+title: Quoted\n#+end_src\n#+title: Real\n")
    (vulpea-buffer-prop-remove "title")
    (should (string-match-p "#\\+title: Quoted" (buffer-string)))
    (should-not (string-match-p "#\\+title: Real" (buffer-string)))))

(ert-deftest vulpea-buffer-prop-remove-all-skips-blocks ()
  "prop-remove-all must keep #+KEY: lines quoted inside verbatim blocks."
  (with-temp-buffer
    (org-mode)
    (insert "#+filetags: :real:\n"
            "#+begin_src org\n#+filetags: :quoted:\n#+end_src\n"
            "#+begin_example\n#+filetags: :alsoquoted:\n#+end_example\n")
    (vulpea-buffer-prop-remove-all "filetags")
    (should-not (string-match-p "#\\+filetags: :real:" (buffer-string)))
    (should (string-match-p "#\\+filetags: :quoted:" (buffer-string)))
    (should (string-match-p "#\\+filetags: :alsoquoted:" (buffer-string)))))

(ert-deftest vulpea-buffer-prop-remove ()
  "Test removing existing property."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-get "title"))
                     "Reference"))
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-remove "title")
                       (save-buffer)
                       (vulpea-buffer-prop-get "title"))
                     nil)))))

(ert-deftest vulpea-buffer-prop-list-values ()
  "Test list property values."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-set-list "values" '("value 1" "value 2" "single"))
                       (save-buffer)
                       (vulpea-buffer-prop-get-list "values"))
                     '("value 1" "value 2" "single"))))))

(ert-deftest vulpea-buffer-prop-ignore-trailing-spaces ()
  "Test that trailing spaces are ignored."
  (let ((id "2c3bd05d-b3d1-40bc-bd42-f019d441592c"))
    (vulpea-buffer-test--with-temp-db-and-file id "\n\nSome body.\n"
      (should (equal (vulpea-utils-with-note (vulpea-db-get-by-id id)
                       (vulpea-buffer-prop-set "value" "             ")
                       (save-buffer)
                       (vulpea-buffer-prop-get "value"))
                     nil)))))

;;; vulpea-buffer-meta-format Tests

(ert-deftest vulpea-buffer-meta-format-url ()
  "Test formatting a URL."
  (should (equal (vulpea-buffer-meta-format "https://www.wikipedia.org/")
                 "[[https://www.wikipedia.org/][wikipedia.org]]")))

(ert-deftest vulpea-buffer-meta-format-note-id ()
  "Test formatting a note ID as link."
  (let ((id "5093fc4e-8c63-4e60-a1da-83fc7ecd5db7"))
    (vulpea-buffer-test--with-temp-db-and-file id "#+title: Reference\n"
      (should (equal (vulpea-buffer-meta-format id)
                     "[[id:5093fc4e-8c63-4e60-a1da-83fc7ecd5db7][Reference]]")))))

(ert-deftest vulpea-buffer-meta-format-attachment ()
  "Test formatting attachment with UUID in name."
  (should (equal (vulpea-buffer-meta-format "[[attachment:5093fc4e-8c63-4e60-a1da-83fc7ecd5db7.png]]")
                 "[[attachment:5093fc4e-8c63-4e60-a1da-83fc7ecd5db7.png]]")))

(ert-deftest vulpea-buffer-meta-format-string ()
  "Test formatting regular string."
  (should (equal (vulpea-buffer-meta-format "hello")
                 "hello")))

(ert-deftest vulpea-buffer-meta-format-unknown-note-error ()
  "Test user-error for unknown note ID."
  (should-error (vulpea-buffer-meta-format "d36125b3-39e1-4bc3-8f7d-126159d8d60e")
                :type 'user-error))

(ert-deftest vulpea-buffer-meta-format-unsupported-type-error ()
  "Test user-error for unsupported resource type."
  (should-error (vulpea-buffer-meta-format '(1 2 3))
                :type 'user-error))

(ert-deftest vulpea-buffer-meta-get-timestamp-types ()
  "The buffer-level meta reader supports the date types."
  (with-temp-buffer
    (org-mode)
    (insert "#+title: T\n\n"
            "- published :: [2026-08-05 Wed]\n"
            "- scheduled :: <2026-08-05 Wed 14:30>\n"
            "- garbage :: today\n")
    (let ((date (vulpea-buffer-meta-get "published" 'date))
          (datetime (vulpea-buffer-meta-get "scheduled" 'datetime)))
      (should (vulpea-timestamp-p date))
      (should-not (vulpea-timestamp-active date))
      (should-not (vulpea-timestamp-with-time date))
      (should (vulpea-timestamp-p datetime))
      (should (vulpea-timestamp-active datetime))
      (should (vulpea-timestamp-with-time datetime))
      (should (time-equal-p (vulpea-timestamp-time datetime)
                            (encode-time (list 0 30 14 5 8 2026 nil -1 nil))))
      (should-not (vulpea-buffer-meta-get "garbage" 'date)))))

(ert-deftest vulpea-buffer-meta-format-timestamp ()
  "A `vulpea-timestamp' serializes preserving activeness and time."
  (let ((system-time-locale "C"))
    (should (equal (vulpea-buffer-meta-format
                    (vulpea-timestamp-parse "<2026-08-05 Wed>"))
                   "<2026-08-05 Wed>"))
    (should (equal (vulpea-buffer-meta-format
                    (vulpea-timestamp-parse "[2026-08-05 Wed 14:30]"))
                   "[2026-08-05 Wed 14:30]"))))

(ert-deftest vulpea-buffer-meta-set-timestamp ()
  "Setting a `vulpea-timestamp' value writes an org timestamp."
  (let ((system-time-locale "C"))
    (with-temp-buffer
      (org-mode)
      (insert ":PROPERTIES:\n:ID: x\n:END:\n#+title: T\n")
      (vulpea-buffer-meta-set
       "published" (vulpea-timestamp-parse "[2026-08-05 Wed]") 'append)
      (should (string-match-p "- published :: \\[2026-08-05 Wed\\]"
                              (buffer-string))))))

;;; vulpea-buffer-meta with bound parameter Tests

(defmacro vulpea-buffer-test--with-temp-buffer (content &rest body)
  "Execute BODY with a temp buffer containing CONTENT in org-mode."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (org-mode)
     ,@body))

(ert-deftest vulpea-buffer-meta-bound-nil-searches-whole-buffer ()
  "Test that bound=nil searches the entire buffer."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- heading-prop :: heading-value
"
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta nil)))
     ;; Should find file-level meta (first descriptive list in buffer)
     (should (vulpea-buffer-meta-get! meta "file-prop" 'string))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value")))))

(ert-deftest vulpea-buffer-meta-bound-buffer-searches-whole-buffer ()
  "Test that bound='buffer searches the entire buffer."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading

- heading-prop :: heading-value
"
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta 'buffer)))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value")))))

(ert-deftest vulpea-buffer-meta-bound-heading-at-file-level ()
  "Test bound='heading when point is before first heading."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading

- heading-prop :: heading-value
"
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta 'heading)))
     ;; Should find file-level meta only
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value"))
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-bound-heading-at-heading ()
  "Test bound='heading when point is at a heading."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- heading-prop :: heading-value
"
   ;; Move to the heading
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (let ((meta (vulpea-buffer-meta 'heading)))
     ;; Should find heading-level meta only
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) "heading-value"))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-bound-heading-in-heading-body ()
  "Test bound='heading when point is in heading body."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- heading-prop :: heading-value

Some body content here.
"
   ;; Move into the heading body
   (goto-char (point-min))
   (re-search-forward "body content")
   (let ((meta (vulpea-buffer-meta 'heading)))
     ;; Should find heading-level meta
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) "heading-value"))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-bound-position-at-file-level ()
  "Test bound=<position> when position is before first heading."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading

- heading-prop :: heading-value
"
   (let ((meta (vulpea-buffer-meta 1)))  ; Position 1 is before any heading
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value"))
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-bound-position-at-heading ()
  "Test bound=<position> when position is at a heading."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- heading-prop :: heading-value
"
   ;; Find the heading position
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (let ((heading-pos (point))
         meta)
     (goto-char (point-min))  ; Move away from heading
     (setq meta (vulpea-buffer-meta heading-pos))
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) "heading-value"))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-bound-nested-heading ()
  "Test that nested headings are properly isolated."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Parent
:PROPERTIES:
:ID: parent-id
:END:

- parent-prop :: parent-value

** Child
:PROPERTIES:
:ID: child-id
:END:

- child-prop :: child-value
"
   ;; At parent heading - should not see child meta
   (goto-char (point-min))
   (re-search-forward "^\\* Parent")
   (beginning-of-line)
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "parent-prop" 'string) "parent-value"))
     (should (equal (vulpea-buffer-meta-get! meta "child-prop" 'string) nil)))

   ;; At child heading - should not see parent meta
   (re-search-forward "^\\*\\* Child")
   (beginning-of-line)
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "child-prop" 'string) "child-value"))
     (should (equal (vulpea-buffer-meta-get! meta "parent-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-set-with-bound-heading ()
  "Test setting meta with bound='heading."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

Some content.
"
   ;; Move to heading
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   ;; Set meta at heading level
   (vulpea-buffer-meta-set "new-prop" "new-value" nil 'heading)
   ;; Verify heading got the meta
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "new-prop" 'string) "new-value")))
   ;; Verify file-level still has original and not new prop
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value"))
     (should (equal (vulpea-buffer-meta-get! meta "new-prop" 'string) nil)))))

(ert-deftest vulpea-buffer-meta-set-batch-with-bound ()
  "Test batch setting meta with bound parameter."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- existing :: old-value
"
   ;; Move to heading
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   ;; Batch set at heading level
   (vulpea-buffer-meta-set-batch '(("existing" . "new-value")
                                    ("added" . "added-value"))
                                  'heading)
   ;; Verify changes
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "existing" 'string) "new-value"))
     (should (equal (vulpea-buffer-meta-get! meta "added" 'string) "added-value")))))

(ert-deftest vulpea-buffer-meta-remove-with-bound ()
  "Test removing meta with bound parameter."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- heading-prop :: heading-value
- other-prop :: other-value
"
   ;; Move to heading
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   ;; Remove at heading level
   (vulpea-buffer-meta-remove "heading-prop" 'heading)
   ;; Verify removal
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "heading-prop" 'string) nil))
     (should (equal (vulpea-buffer-meta-get! meta "other-prop" 'string) "other-value")))
   ;; Verify file-level unaffected
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value")))))

(ert-deftest vulpea-buffer-meta-clean-with-bound ()
  "Test cleaning all meta with bound parameter."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- file-prop :: file-value

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- prop1 :: value1
- prop2 :: value2
"
   ;; Move to heading
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   ;; Clean at heading level
   (vulpea-buffer-meta-clean 'heading)
   ;; Verify cleaning
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "prop1" 'string) nil))
     (should (equal (vulpea-buffer-meta-get! meta "prop2" 'string) nil)))
   ;; Verify file-level unaffected
   (goto-char (point-min))
   (let ((meta (vulpea-buffer-meta 'heading)))
     (should (equal (vulpea-buffer-meta-get! meta "file-prop" 'string) "file-value")))))

(ert-deftest vulpea-buffer-meta-insertion-point-after-property-drawer ()
  "Test that new meta is inserted after property drawer."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

* Heading
:PROPERTIES:
:ID: heading-id
:END:

Content after property drawer.
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (vulpea-buffer-meta-set "new-prop" "new-value" nil 'heading)
   ;; Check buffer content
   (let ((content (buffer-string)))
     ;; Meta should be after property drawer, before content
     (should (string-match-p ":END:\n\n- new-prop :: new-value" content))
     (should (string-match-p "new-value\n\nContent" content)))))

(ert-deftest vulpea-buffer-meta-heading-without-property-drawer ()
  "Test setting meta on heading without property drawer."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

* Heading Without Props

Some content.
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (vulpea-buffer-meta-set "new-prop" "new-value" nil 'heading)
   ;; Check buffer content - should be after heading line
   (let ((content (buffer-string)))
     ;; Meta is inserted right after heading line
     (should (string-match-p "\\* Heading Without Props\n- new-prop :: new-value" content)))))

(ert-deftest vulpea-buffer-meta-get-list-with-bound ()
  "Test getting list of values with bound parameter."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- tags :: alpha
- tags :: beta
- tags :: gamma
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (should (equal (vulpea-buffer-meta-get-list "tags" 'string 'heading)
                  '("alpha" "beta" "gamma")))))

;;; vulpea-buffer-meta-get-list and id link search options

;; Org writes the option after "::" when the link points below the
;; target's heading (`org-id-link-use-context').  The option is a
;; search inside the note, not part of the note id.

(ert-deftest vulpea-buffer-meta-get-list-note-with-search-option ()
  "Test that `note' resolves an id link that carries a search option.
The link references the note its id names, so it is not dangling and
comes back as a `vulpea-note'."
  (vulpea-buffer-test--with-temp-db-and-file
      "grape1" "#+title: Cabernet Sauvignon\n\n* Sub heading\n"
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Wine

- grapes :: [[id:grape1::*Sub heading][Sub heading]]
"
     (let ((grapes (vulpea-buffer-meta-get-list "grapes" 'note)))
       (should (= (length grapes) 1))
       (should (equal (vulpea-note-id (car grapes)) "grape1"))
       (should (equal (vulpea-note-title (car grapes))
                      "Cabernet Sauvignon"))))))

(ert-deftest vulpea-buffer-meta-get-list-link-with-search-option ()
  "Test that `link' returns the id without the search option.
The option points inside the note; it is not part of the note id."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: Wine

- grapes :: [[id:grape1::*Cabernet Sauvignon][Cabernet Sauvignon]]
"
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'link)
                  '("grape1")))))

;;; Tag Inheritance Tests

(ert-deftest vulpea-buffer-tags-heading-get-with-filetags ()
  "Test that heading-level tags-get includes inherited filetags."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag1:ftag2:

* Heading :htag:
:PROPERTIES:
:ID: heading-id
:END:
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (let ((tags (vulpea-buffer-tags-get)))
     (should (member "ftag1" tags))
     (should (member "ftag2" tags))
     (should (member "htag" tags)))))

(ert-deftest vulpea-buffer-tags-heading-get-local-only ()
  "Test that heading-level tags-get with LOCAL returns only own tags."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag1:ftag2:

* Heading :htag:
:PROPERTIES:
:ID: heading-id
:END:
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (let ((tags (vulpea-buffer-tags-get t)))
     (should-not (member "ftag1" tags))
     (should-not (member "ftag2" tags))
     (should (member "htag" tags)))))

(ert-deftest vulpea-buffer-tags-heading-add-no-inherit-duplication ()
  "Test that adding tags to heading doesn't duplicate inherited tags."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag:

* Heading :existing:
:PROPERTIES:
:ID: heading-id
:END:
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (vulpea-buffer-tags-add "newtag")
   ;; Local tags should be existing + newtag, NOT ftag
   (let ((local-tags (vulpea-buffer-tags-get t)))
     (should (member "existing" local-tags))
     (should (member "newtag" local-tags))
     (should-not (member "ftag" local-tags)))))

(ert-deftest vulpea-buffer-tags-heading-remove-does-not-add-inherited ()
  "Test that removing a local tag doesn't add inherited tags as local."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag:

* Heading :tag1:tag2:
:PROPERTIES:
:ID: heading-id
:END:
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (vulpea-buffer-tags-remove "tag1")
   ;; Local tags should only have tag2, not ftag
   (let ((local-tags (vulpea-buffer-tags-get t)))
     (should (equal local-tags '("tag2"))))))

(ert-deftest vulpea-buffer-tags-heading-no-inheritance-when-disabled ()
  "Test that heading tags-get respects org-use-tag-inheritance = nil."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag1:ftag2:

* Heading :htag:
:PROPERTIES:
:ID: heading-id
:END:
"
   (let ((org-use-tag-inheritance nil))
     (goto-char (point-min))
     (re-search-forward "^\\* Heading")
     (beginning-of-line)
     (should (equal (vulpea-buffer-tags-get) '("htag"))))))

(ert-deftest vulpea-buffer-tags-heading-remove-inherited-only-error ()
  "Test that removing tags from heading with only inherited tags
gives a descriptive error."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :ftag:

* Heading
:PROPERTIES:
:ID: heading-id
:END:
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (beginning-of-line)
   (should-error (vulpea-buffer-tags-remove "ftag")
                 :type 'user-error)))

;;; Multiple filetags tests

(ert-deftest vulpea-buffer-tags-get-multiple-filetags ()
  "Test that tags-get collects tags from ALL #+filetags lines."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :tag1:tag2:
#+filetags: :tag3:
"
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get)
                  '("tag1" "tag2" "tag3")))))

(ert-deftest vulpea-buffer-tags-set-consolidates-multiple-filetags ()
  "Test that tags-set consolidates multiple #+filetags into one line."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :tag1:tag2:
#+filetags: :tag3:
"
   (goto-char (point-min))
   (vulpea-buffer-tags-set "x" "y" "z")
   ;; Should have exactly one filetags line
   (goto-char (point-min))
   (let ((count 0))
     (while (re-search-forward "^#\\+filetags:" nil t)
       (setq count (1+ count)))
     (should (= count 1)))
   ;; Should contain correct tags
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get)
                  '("x" "y" "z")))))

(ert-deftest vulpea-buffer-tags-add-with-multiple-filetags ()
  "Test that tags-add reads all filetags and consolidates into one line."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test
#+filetags: :tag1:tag2:
#+filetags: :tag3:
"
   (goto-char (point-min))
   (vulpea-buffer-tags-add '("tag4"))
   ;; Should have exactly one filetags line
   (goto-char (point-min))
   (let ((count 0))
     (while (re-search-forward "^#\\+filetags:" nil t)
       (setq count (1+ count)))
     (should (= count 1)))
   ;; Should have all tags
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get)
                  '("tag1" "tag2" "tag3" "tag4")))))

;;; Filetags inside blocks tests

(ert-deftest vulpea-buffer-tags-get-ignores-src-block-filetags ()
  "File-level tags-get must not read #+filetags quoted in a src block.
A note that merely quotes org markup should expose no tags."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: PARA, not GTD

#+begin_src org
#+filetags: :agenda:area:
#+end_src
"
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get) nil))))

(ert-deftest vulpea-buffer-tags-get-keeps-real-drops-quoted ()
  "Genuine filetags are kept; ones quoted inside blocks are ignored."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: Mixed
#+filetags: :realtag:

#+begin_example
#+filetags: :agenda:area:
#+end_example
"
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get) '("realtag")))))

(ert-deftest vulpea-buffer-tags-set-preserves-block-filetags ()
  "tags-set must not corrupt a #+filetags quoted inside a block.
It rewrites the genuine filetags and leaves the quoted example alone."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: PARA, not GTD
#+filetags: :realtag:

#+begin_src org
#+filetags: :agenda:area:
#+end_src
"
   (goto-char (point-min))
   (vulpea-buffer-tags-set "newtag")
   (should (string-match-p "#\\+filetags: :agenda:area:" (buffer-string)))
   (goto-char (point-min))
   (should (equal (vulpea-buffer-tags-get) '("newtag")))))

;;; Tag sorting tests
;; https://github.com/d12frosted/vulpea/issues/607

(ert-deftest vulpea-buffer-tags-set-file-keeps-order-without-sort-function ()
  "With `org-tags-sort-function' nil, filetags keep the given order.
This matches `org-set-tags', which does not sort by default."
  (let ((org-tags-sort-function nil))
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Test\n"
     (goto-char (point-min))
     (vulpea-buffer-tags-set "beta" "alpha" "gamma")
     (should (string-match-p "#\\+filetags: :beta:alpha:gamma:"
                             (buffer-string))))))

(ert-deftest vulpea-buffer-tags-set-file-respects-sort-function ()
  "Filetags are sorted by `org-tags-sort-function' when it is set."
  (let ((org-tags-sort-function #'org-string<))
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Test\n"
     (goto-char (point-min))
     (vulpea-buffer-tags-set "beta" "alpha" "gamma")
     (should (string-match-p "#\\+filetags: :alpha:beta:gamma:"
                             (buffer-string))))))

(ert-deftest vulpea-buffer-tags-add-file-respects-sort-function ()
  "Adding a filetag re-sorts the whole list."
  (let ((org-tags-sort-function #'org-string<))
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Test\n#+filetags: :beta:delta:\n"
     (goto-char (point-min))
     (vulpea-buffer-tags-add '("alpha" "gamma"))
     (should (string-match-p "#\\+filetags: :alpha:beta:delta:gamma:"
                             (buffer-string))))))

(ert-deftest vulpea-buffer-tags-set-file-respects-sort-function-list ()
  "A list of sort functions is honoured, as in Org 9.8 and later."
  (skip-unless (fboundp 'org-tags-sort))
  (let ((org-tags-sort-function (list #'org-string>)))
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Test\n"
     (goto-char (point-min))
     (vulpea-buffer-tags-set "beta" "alpha" "gamma")
     (should (string-match-p "#\\+filetags: :gamma:beta:alpha:"
                             (buffer-string))))))

(ert-deftest vulpea-buffer-sort-tags-without-org-tags-sort ()
  "Before Org 9.8 the sort function is used as the comparator directly."
  (let ((org-tags-sort-function #'org-string<))
    (cl-letf (((symbol-function 'org-tags-sort) nil))
      (should-not (fboundp 'org-tags-sort))
      (should (equal (vulpea-buffer--sort-tags '("beta" "alpha" "gamma"))
                     '("alpha" "beta" "gamma"))))))

(ert-deftest vulpea-buffer-tags-set-heading-respects-sort-function ()
  "Heading tags are sorted the same way as filetags."
  (let ((org-tags-sort-function #'org-string<))
    (vulpea-buffer-test--with-temp-buffer
     "#+title: Test\n\n* Heading\n"
     (goto-char (point-max))
     (org-back-to-heading)
     (vulpea-buffer-tags-set "beta" "alpha" "gamma")
     (should (equal (vulpea-buffer-tags-get t) '("alpha" "beta" "gamma"))))))

;;; vulpea-buffer-meta-add Tests

(ert-deftest vulpea-buffer-meta-add-appends-after-existing ()
  "The value lands right after the key's existing items, inside the list."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
- grapes :: X
- b :: 2
"
   (vulpea-buffer-meta-add "grapes" "Y")
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'string) '("X" "Y")))
   (should (string-match-p "- grapes :: X\n- grapes :: Y\n- b :: 2"
                           (buffer-string)))))

(ert-deftest vulpea-buffer-meta-add-existing-values-untouched ()
  "Existing values are not re-formatted on the way."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- links :: https://example.com/page
"
   (vulpea-buffer-meta-add "links" "second")
   (let ((s (buffer-string)))
     ;; a hand-written plain URL is not rewritten into a bracket link
     (should (string-match-p
              (regexp-quote "- links :: https://example.com/page\n") s))
     (should (string-match-p "- links :: second" s)))))

(ert-deftest vulpea-buffer-meta-add-dangling-ref-untouched ()
  "A bare-uuid value pointing at a missing note neither errors nor is lost."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- refs :: 2b2354a0-90f2-4b0e-8dd1-1c2b2354a090
- refs :: keepme
"
   (vulpea-buffer-meta-add "refs" "new")
   (should (equal (vulpea-buffer-meta-get-list "refs" 'string)
                  '("2b2354a0-90f2-4b0e-8dd1-1c2b2354a090" "keepme" "new")))))

(ert-deftest vulpea-buffer-meta-add-absent-key ()
  "When the key is not present, the value is appended to the meta list."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (vulpea-buffer-meta-add "b" "2")
   (should (equal (vulpea-buffer-meta-get-list "b" 'string) '("2")))
   (should (string-match-p "- a :: 1\n- b :: 2" (buffer-string)))))

(ert-deftest vulpea-buffer-meta-add-list-value ()
  "A list value adds each element, in order."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- grapes :: a
"
   (vulpea-buffer-meta-add "grapes" '("x" "y"))
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'string)
                  '("a" "x" "y")))))

(ert-deftest vulpea-buffer-meta-add-keeps-blank-line-before-body ()
  "Adding to the only key does not eat the blank line before the body."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- grapes :: a

Body text.
"
   (vulpea-buffer-meta-add "grapes" "b")
   (should (string-match-p "- grapes :: a\n- grapes :: b\n\nBody text."
                           (buffer-string)))))

(ert-deftest vulpea-buffer-meta-add-note-value ()
  "A `vulpea-note' value is formatted as a link, existing links intact."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- executes :: [[id:x1][One]]
"
   (vulpea-buffer-meta-add "executes" (make-vulpea-note :id "x2" :title "Two"))
   (let ((s (buffer-string)))
     (should (string-match-p (regexp-quote "- executes :: [[id:x1][One]]") s))
     (should (string-match-p (regexp-quote "- executes :: [[id:x2][Two]]") s)))))

(ert-deftest vulpea-buffer-meta-add-with-bound-heading ()
  "With bound \\='heading the value is added in the heading's scope only."
  (vulpea-buffer-test--with-temp-buffer
   ":PROPERTIES:
:ID: file-id
:END:
#+title: Test

- grapes :: file

* Heading
:PROPERTIES:
:ID: heading-id
:END:

- grapes :: h1
"
   (goto-char (point-min))
   (re-search-forward "^\\* Heading")
   (vulpea-buffer-meta-add "grapes" "h2" 'heading)
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'string 'heading)
                  '("h1" "h2")))
   (goto-char (point-min))
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'string 'heading)
                  '("file")))))

(ert-deftest vulpea-buffer-meta-add-after-value-with-nested-list ()
  "The value lands after the key's whole item, not inside its nested content."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- grapes :: X
  - origin :: N
- b :: 2
"
   (vulpea-buffer-meta-add "grapes" "Y")
   (let ((s (buffer-string)))
     ;; the nested sub-list stays attached to X, Y comes after it
     (should (string-match-p "- grapes :: X\n  - origin :: N\n- grapes :: Y\n- b :: 2" s)))))

(ert-deftest vulpea-buffer-meta-change-add-fires-once ()
  "Adding a value fires the change hook once, with full OLD and NEW."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-add "a" "2")
     (should (equal (nreverse events)
                    '(("a" ("1") ("1" "2"))))))))

;;; Appending after the last list item - regression tests

(ert-deftest vulpea-buffer-meta-set-append-no-final-newline ()
  "Appending a new key glues nothing when the list ends at EOF sans newline."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- grapes :: a"
   (vulpea-buffer-meta-set "new" "v" 'append)
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- grapes :: a\n- new :: v\n"))))

(ert-deftest vulpea-buffer-meta-add-no-final-newline ()
  "Adding a value glues nothing when the list ends at EOF sans newline."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- grapes :: a"
   (vulpea-buffer-meta-add "grapes" "b")
   (should (equal (vulpea-buffer-meta-get-list "grapes" 'string) '("a" "b")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- grapes :: a\n- grapes :: b\n"))))

(ert-deftest vulpea-buffer-meta-set-append-whitespace-blank-line ()
  "Appending a new key is not fooled by whitespace on the blank line.

:post-blank counts blank lines, not characters, so a blank line
carrying whitespace used to pull the insertion point inside that
whitespace, producing an indented (hence nested) item."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- grapes :: a\n   \nBody\n"
   (vulpea-buffer-meta-set "new" "v" 'append)
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- grapes :: a\n- new :: v\n   \nBody\n"))))

(ert-deftest vulpea-buffer-meta-add-whitespace-blank-line ()
  "Adding a value is not fooled by whitespace on the blank line."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- grapes :: a\n   \nBody\n"
   (vulpea-buffer-meta-add "grapes" "b")
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- grapes :: a\n- grapes :: b\n   \nBody\n"))))

;;; vulpea-buffer-meta-set-batch keeps order - regression tests

(ert-deftest vulpea-buffer-meta-set-batch-keeps-existing-in-place ()
  "An existing property is rewritten where it is."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("b" . "9")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 1\n- b :: 9\n- c :: 3\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-keeps-order-of-several ()
  "Several existing properties keep their relative order."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("c" . "7") ("a" . "8")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 8\n- b :: 2\n- c :: 7\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-all-props-keep-order ()
  "Rewriting every property keeps the list and its trailing blank line."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("c" . "9") ("a" . "8") ("b" . "7")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 8\n- b :: 7\n- c :: 9\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-new-props-go-first ()
  "New properties are inserted at the top, in alist order."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("d" . "4") ("b" . "9") ("e" . "5")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- d :: 4\n- e :: 5\n- a :: 1\n- b :: 9\n- c :: 3\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-list-value-in-place ()
  "A list value expands where the property was."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("b" . ("x" "y"))))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 1\n- b :: x\n- b :: y\n- c :: 3\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-duplicates-collapse-to-first ()
  "Repeated occurrences collapse into the position of the first one."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- b :: 2\n- a :: 3\n- c :: 4\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("a" . "9")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 9\n- b :: 2\n- c :: 4\n\nBody\n"))))

(ert-deftest vulpea-buffer-meta-set-batch-last-item-keeps-blank-line ()
  "Rewriting the last item keeps the blank line after the list."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T\n\n- a :: 1\n- c :: 3\n\nBody\n"
   (vulpea-buffer-meta-set-batch '(("c" . "9")))
   (should (equal (substring-no-properties (buffer-string))
                  "#+title: T\n\n- a :: 1\n- c :: 9\n\nBody\n"))))

;;; vulpea-buffer-meta-change-functions Tests

(ert-deftest vulpea-buffer-meta-change-set-new-prop ()
  "Setting a brand new prop fires the hook with empty OLD."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set "b" "2")
     (should (equal (nreverse events)
                    '(("b" nil ("2"))))))))

(ert-deftest vulpea-buffer-meta-change-set-existing-prop ()
  "Changing an existing prop fires the hook with OLD and NEW."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set "a" "2")
     (should (equal (nreverse events)
                    '(("a" ("1") ("2"))))))))

(ert-deftest vulpea-buffer-meta-change-set-multi-value ()
  "Setting a list value reports OLD and NEW as lists of strings."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set "a" '("x" "y"))
     (should (equal (nreverse events)
                    '(("a" ("1") ("x" "y"))))))))

(ert-deftest vulpea-buffer-meta-change-set-no-op-silent ()
  "Setting a prop to its current value fires nothing."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set "a" "1")
     (should (null events)))))

(ert-deftest vulpea-buffer-meta-change-set-existing-fires-once ()
  "Changing an existing prop fires exactly once.

`vulpea-buffer-meta-set' removes the prop internally before
re-inserting it; that nested removal must not produce a second
event."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set "a" "2")
     (should (= (length events) 1)))))

(ert-deftest vulpea-buffer-meta-change-remove ()
  "Removing a prop fires the hook with empty NEW."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: x
- a :: y
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-remove "a")
     (should (equal (nreverse events)
                    '(("a" ("x" "y") nil)))))))

(ert-deftest vulpea-buffer-meta-change-clean ()
  "Cleaning fires one event per existing prop, in document order."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
- b :: 2
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-clean)
     (should (equal (nreverse events)
                    '(("a" ("1") nil)
                      ("b" ("2") nil)))))))

(ert-deftest vulpea-buffer-meta-change-sort-silent ()
  "Sorting reorders props without firing any change event."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
- b :: 2
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-sort '("b" "a"))
     (should (null events)))))

(ert-deftest vulpea-buffer-meta-change-batch ()
  "Batch set fires one event per changed prop."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (vulpea-buffer-meta-set-batch '(("a" . "2") ("c" . "new")))
     (should (equal (nreverse events)
                    '(("a" ("1") ("2"))
                      ("c" nil ("new"))))))))

(ert-deftest vulpea-buffer-meta-change-no-hook-no-error ()
  "Mutations work normally when no hook function is registered."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let ((vulpea-buffer-meta-change-functions nil))
     (vulpea-buffer-meta-set "a" "2")
     (should (equal (vulpea-buffer-meta-get "a" 'string) "2")))))

(ert-deftest vulpea-buffer-meta-change-inhibit ()
  "Binding the inhibit flag suppresses events."
  (vulpea-buffer-test--with-temp-buffer
   "#+title: T

- a :: 1
"
   (let* ((events nil)
          (vulpea-buffer-meta-change-functions
           (list (lambda (prop old new) (push (list prop old new) events)))))
     (let ((vulpea-buffer-meta--inhibit-change t))
       (vulpea-buffer-meta-set "a" "2"))
     (should (null events)))))

(provide 'vulpea-buffer-test)
;;; vulpea-buffer-test.el ends here
