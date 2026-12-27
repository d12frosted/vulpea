;;; vulpea-db-extract-test.el --- Tests for vulpea-db-extract -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2015-2026 Boris Buliga <boris@d12frosted.io>
;;
;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;;
;; Created: 16 Nov 2025
;;
;; URL: https://github.com/d12frosted/vulpea
;;
;; License: GPLv3
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Tests for vulpea-db-extract.el
;;
;;; Code:

(require 'ert)
(require 'vulpea-db)
(require 'vulpea-db-query)
(require 'vulpea-db-extract)
(require 'vulpea-note)
(require 'vulpea-test-helpers)

(defvar org-persist-directory)
(defvar org-persist--index)
(defvar org-persist--index-hash)
(defvar org-element-cache-persistent)

;;; Parse Context Tests

(ert-deftest vulpea-db-extract-parse-context ()
  "Test parse context creation."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test Note\n\n* Heading\n")))
    (unwind-protect
        (let ((ctx (vulpea-db--parse-file path)))
          (should (vulpea-parse-ctx-p ctx))
          (should (equal (vulpea-parse-ctx-path ctx) path))
          (should (vulpea-parse-ctx-ast ctx))
          (should (vulpea-parse-ctx-file-node ctx))
          (should (vulpea-parse-ctx-hash ctx))
          (should (vulpea-parse-ctx-mtime ctx))
          (should (vulpea-parse-ctx-size ctx)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-basic ()
  "Test basic file-level node extraction."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: wine-db-id\n:END:\n#+TITLE: Wine Database\n#+FILETAGS: :wine:database:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :id) "wine-db-id"))
          (should (equal (plist-get node :title) "Wine Database"))
          (should (member "wine" (plist-get node :tags)))
          (should (member "database" (plist-get node :tags))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-no-id ()
  "Test file node without ID returns nil."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: No ID Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (null node)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-ignore ()
  "Test file node with VULPEA_IGNORE returns nil."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:VULPEA_IGNORE: t\n:END:\n#+TITLE: Ignored Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (null node)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-ignore-nil ()
  "Test file node with exclusion property set to nil is not excluded."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:VULPEA_IGNORE: nil\n:END:\n#+TITLE: Kept Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should node)
          (should (equal (plist-get node :id) "test-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-ignore-reason ()
  "Test file node with a non-nil exclusion reason is still excluded."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:VULPEA_IGNORE: private, keep out\n:END:\n#+TITLE: Ignored Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (null node)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-ignore-custom-property ()
  "Test file node honors a custom `vulpea-db-exclude-property'.
The configured property excludes, and the default VULPEA_IGNORE no
longer does."
  (let ((excluded (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: excluded-id\n:ROAM_EXCLUDE: t\n:END:\n#+TITLE: Excluded\n"))
        (kept (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: kept-id\n:VULPEA_IGNORE: t\n:END:\n#+TITLE: Kept\n")))
    (unwind-protect
        (let ((vulpea-db-exclude-property "ROAM_EXCLUDE"))
          (should (null (vulpea-parse-ctx-file-node (vulpea-db--parse-file excluded))))
          (let ((node (vulpea-parse-ctx-file-node (vulpea-db--parse-file kept))))
            (should node)
            (should (equal (plist-get node :id) "kept-id"))))
      (delete-file excluded)
      (delete-file kept))))

(ert-deftest vulpea-db-extract-file-node-ignore-property-name-case ()
  "Test file node honors a lowercase `vulpea-db-exclude-property'.
Property keys are stored upcased, so the configured name must be
matched case-insensitively."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: excluded-id\n:roam_exclude: t\n:END:\n#+TITLE: Excluded\n")))
    (unwind-protect
        (let ((vulpea-db-exclude-property "roam_exclude"))
          (should (null (vulpea-parse-ctx-file-node (vulpea-db--parse-file path)))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-auto-title ()
  "Test file node uses filename as title if missing."
  (let ((path (vulpea-test--create-temp-org-file ":PROPERTIES:\n:ID: test-id\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (title (plist-get node :title)))
          (should (equal title (file-name-base path))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-title-source-keyword ()
  "File-level note with #+TITLE has title-source `keyword'.
https://github.com/d12frosted/vulpea/issues/399"
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Explicit Title\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (eq (plist-get node :title-source) 'keyword)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-title-source-filename ()
  "File-level note without #+TITLE has title-source `filename'.
https://github.com/d12frosted/vulpea/issues/399"
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :title) (file-name-base path)))
          (should (eq (plist-get node :title-source) 'filename)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-title-source-heading ()
  "Heading-level notes always have title-source `heading'.
https://github.com/d12frosted/vulpea/issues/399"
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (eq (plist-get node :title-source) 'heading)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-title-source-indexed-in-db ()
  "Title source survives the full extract-insert-query cycle.
https://github.com/d12frosted/vulpea/issues/399"
  (vulpea-test--with-temp-db-and-file "file-id"
      "#+title: Titled File\n\n* Some Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n"
    (let ((file-note (vulpea-db-get-by-id "file-id"))
          (heading-note (vulpea-db-get-by-id "heading-id")))
      (should (eq (vulpea-note-title-source file-note) 'keyword))
      (should (eq (vulpea-note-title-source heading-note) 'heading))))
  ;; Same cycle for a file without #+title
  (vulpea-test--with-temp-db-and-file "file-id-2" ""
    (let ((note (vulpea-db-get-by-id "file-id-2")))
      (should (equal (vulpea-note-title note)
                     (file-name-base (vulpea-note-path note))))
      (should (eq (vulpea-note-title-source note) 'filename)))))

(ert-deftest vulpea-db-extract-parse-with-readonly-buffer ()
  "Test that parsing succeeds when parse buffer has read-only text properties.
This simulates the scenario where org-transclusion (or similar packages)
mark regions as read-only during org-mode hooks."
  (let* ((path1 (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: readonly-test-1\n:END:\n#+TITLE: First\n"))
         (path2 (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: readonly-test-2\n:END:\n#+TITLE: Second\n")))
    (unwind-protect
        (progn
          ;; Parse first file to initialize the shared buffer
          (vulpea-db--parse-file path1)
          ;; Simulate org-transclusion: add read-only text properties
          ;; to the shared parse buffer
          (when (and vulpea-db--parse-buffer
                     (buffer-live-p vulpea-db--parse-buffer))
            (with-current-buffer vulpea-db--parse-buffer
              (add-text-properties (point-min) (point-max)
                                   '(read-only t))))
          ;; Parsing second file should still succeed
          (let ((ctx (vulpea-db--parse-file path2)))
            (should (vulpea-parse-ctx-p ctx))
            (should (equal (plist-get (vulpea-parse-ctx-file-node ctx) :title)
                           "Second"))))
      (delete-file path1)
      (delete-file path2))))

;;; org-persist Tests

(ert-deftest vulpea-db-extract-parse-skips-org-persist ()
  "Parsing never touches org-persist, whatever the parse method.
The reused parse buffer carries each file's `buffer-file-name', so
without a guard org registers every parsed file with org-persist:
its index grows by one entry per file, which makes each cache reset
slower (a full sync turns quadratic) and makes org write a cache
entry for every note on exit."
  (require 'org-persist)
  (let* ((paths (cl-loop for i from 1 to 3
                         collect (vulpea-test--create-temp-org-file
                                  (format ":PROPERTIES:\n:ID: persist-test-%d\n:END:\n#+TITLE: Persist %d\n* Heading\n" i i))))
         (calls 0)
         (count (lambda (&rest _) (setq calls (1+ calls))))
         ;; Throwaway storage and index, so a failing run neither
         ;; reads the real cache nor leaves entries for org to write
         ;; out on exit
         (org-persist-directory (make-temp-file "vulpea-persist-" t))
         (org-persist--index nil)
         (org-persist--index-hash nil)
         (org-element-cache-persistent t))
    (advice-add 'org-persist-register :before count)
    (advice-add 'org-persist-load :before count)
    (unwind-protect
        (dolist (method '(single-temp-buffer temp-buffer find-file))
          (let ((vulpea-db-parse-method method))
            (dolist (path paths)
              (should (vulpea-parse-ctx-p (vulpea-db--parse-file path))))
            (should (equal (list method 0) (list method calls)))
            (should-not
             (cl-find-if (lambda (collection)
                           (member (plist-get (plist-get collection :associated) :file)
                                   paths))
                         org-persist--index))))
      (advice-remove 'org-persist-register count)
      (advice-remove 'org-persist-load count)
      (mapc #'delete-file paths)
      (delete-directory org-persist-directory t))))

;;; Drawer Case Sensitivity Tests
;; https://github.com/d12frosted/vulpea/issues/277

(ert-deftest vulpea-db-extract-file-node-lowercase-drawer ()
  "Test file node extraction with lowercase :properties: drawer.
Org treats drawer names case-insensitively, so vulpea must too.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (let ((path (vulpea-test--create-temp-org-file
               ":properties:\n:ID: lowercase-drawer-id\n:end:\n#+TITLE: Lowercase Drawer\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should node)
          (should (equal (plist-get node :id) "lowercase-drawer-id"))
          (should (equal (plist-get node :title) "Lowercase Drawer")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-lowercase-drawer-all-methods ()
  "Test lowercase :properties: drawer across all parse methods.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (let ((path (vulpea-test--create-temp-org-file
               ":properties:\n:ID: lowercase-methods-id\n:end:\n#+TITLE: Lowercase Methods\n")))
    (unwind-protect
        (dolist (method '(single-temp-buffer temp-buffer find-file))
          (let* ((vulpea-db-parse-method method)
                 (ctx (vulpea-db--parse-file path))
                 (node (vulpea-parse-ctx-file-node ctx)))
            (should node)
            (should (equal (plist-get node :id) "lowercase-methods-id"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-lowercase-id-key ()
  "Test file node extraction with lowercase :id: property key.
Org treats property names case-insensitively, so vulpea must too.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:id: lowercase-key-id\n:END:\n#+TITLE: Lowercase Key\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should node)
          (should (equal (plist-get node :id) "lowercase-key-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-mixed-case-drawer ()
  "Test file node extraction with mixed-case :Properties: drawer.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (let ((path (vulpea-test--create-temp-org-file
               ":Properties:\n:ID: mixed-case-drawer-id\n:End:\n#+TITLE: Mixed Case Drawer\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should node)
          (should (equal (plist-get node :id) "mixed-case-drawer-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-lowercase-drawer ()
  "Test heading node extraction with lowercase :properties: drawer.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Heading\n:properties:\n:ID: lowercase-heading-id\n:end:\n\nBody.\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "lowercase-heading-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-lowercase-drawer-indexed-in-db ()
  "Test end-to-end indexing of a file with lowercase :properties: drawer.
Regression test for https://github.com/d12frosted/vulpea/issues/277."
  (vulpea-test--with-temp-db
    (let ((path (vulpea-test--create-temp-org-file
                 ":properties:\n:ID: lowercase-db-id\n:end:\n#+TITLE: Lowercase In DB\n")))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file path)
            (let ((note (vulpea-db-get-by-id "lowercase-db-id")))
              (should note)
              (should (equal (vulpea-note-title note) "Lowercase In DB"))))
        (delete-file path)))))

;;; Heading Node Tests

(ert-deftest vulpea-db-extract-heading-nodes ()
  "Test heading-level node extraction."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n#+ID: file-id\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1-id\n:END:\n\n* Heading 2\n:PROPERTIES:\n:ID: heading-2-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 2))
          (should (member "heading-1-id" (mapcar (lambda (n) (plist-get n :id)) nodes)))
          (should (member "heading-2-id" (mapcar (lambda (n) (plist-get n :id)) nodes))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-no-file-id ()
  "Test that all headings are extracted when file has no ID.
Regression test for https://github.com/d12frosted/vulpea/issues/260."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: Testing File\n\n* First Heading\n:PROPERTIES:\n:ID: first-heading-id\n:END:\n\n* Second Heading\n:PROPERTIES:\n:ID: second-heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 2))
          (should (member "first-heading-id" (mapcar (lambda (n) (plist-get n :id)) nodes)))
          (should (member "second-heading-id" (mapcar (lambda (n) (plist-get n :id)) nodes))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-disabled ()
  "Test heading extraction respects index setting."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level nil)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (null nodes)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-todo ()
  "Test heading extraction captures TODO state."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* TODO Task\n:PROPERTIES:\n:ID: task-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :todo) "TODO")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-closed-planning ()
  "Test heading extraction reads CLOSED from the planning line."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* DONE Task\nCLOSED: [2024-08-13 Tue 09:41]\n:PROPERTIES:\n:ID: task-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :closed) "[2024-08-13 Tue 09:41]")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-closed-from-logbook ()
  "Test CLOSED falls back to the LOGBOOK State \"DONE\" entry.

Most org tasks record completion in the LOGBOOK drawer (via
`org-log-done' state logging) rather than on a CLOSED planning
line.  Such notes must still get a populated `:closed'."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* DONE Task\n:PROPERTIES:\n:ID: task-id\n:END:\n:LOGBOOK:\n- State \"DONE\"       from \"TODO\"       [2024-08-13 Tue 09:41]\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :closed) "[2024-08-13 Tue 09:41]")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-closed-logbook-most-recent ()
  "Test CLOSED uses the most recent LOGBOOK State \"DONE\" entry.

A task reopened and completed again has several State \"DONE\"
entries; the latest one is the effective completion time."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* DONE Task\n:PROPERTIES:\n:ID: task-id\n:END:\n:LOGBOOK:\n- State \"DONE\"       from \"TODO\"       [2024-08-15 Thu 10:00]\n- State \"TODO\"       from \"DONE\"       [2024-08-14 Wed 12:00]\n- State \"DONE\"       from \"TODO\"       [2024-08-13 Tue 09:41]\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :closed) "[2024-08-15 Thu 10:00]")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-closed-planning-precedence ()
  "Test the CLOSED planning line wins over the LOGBOOK fallback."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* DONE Task\nCLOSED: [2024-08-20 Tue 09:41]\n:PROPERTIES:\n:ID: task-id\n:END:\n:LOGBOOK:\n- State \"DONE\"       from \"TODO\"       [2024-08-13 Tue 09:41]\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :closed) "[2024-08-20 Tue 09:41]")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-closed-not-done-no-fallback ()
  "Test the LOGBOOK fallback is skipped for non-done headings.

A task that was completed and then reopened keeps the old State
\"DONE\" entry in its LOGBOOK, but org removes its CLOSED planning
line.  The extractor must mirror that: a TODO heading has no
`:closed', even with a stale State \"DONE\" log entry."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* TODO Task\n:PROPERTIES:\n:ID: task-id\n:END:\n:LOGBOOK:\n- State \"TODO\"       from \"DONE\"       [2024-08-14 Wed 12:00]\n- State \"DONE\"       from \"TODO\"       [2024-08-13 Tue 09:41]\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (null (plist-get node :closed))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-closed-logbook-db-roundtrip ()
  "Test the LOGBOOK-derived CLOSED reaches the DB and `vulpea-note-closed'.

Exercises the full path the recipe relies on: index a DONE note
whose completion is recorded only in its LOGBOOK, then read it back
from the database."
  (vulpea-test--with-temp-db-and-file "file-id"
      "#+TITLE: File\n\n* DONE Task\n:PROPERTIES:\n:ID: e2e-task-id\n:END:\n:LOGBOOK:\n- State \"DONE\"       from \"TODO\"       [2024-08-13 Tue 09:41]\n:END:\n"
    (let ((note (vulpea-db-get-by-id "e2e-task-id")))
      (should note)
      (should (equal (vulpea-note-closed note) "[2024-08-13 Tue 09:41]")))))

(ert-deftest vulpea-db-extract-heading-nodes-ignore ()
  "Test heading with VULPEA_IGNORE is not extracted."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: File\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1\n:END:\n\n* Heading 2\n:PROPERTIES:\n:ID: heading-2\n:VULPEA_IGNORE: t\n:END:\n" (org-id-new)))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "heading-1")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-ignore-nil ()
  "Test heading with exclusion property set to nil is not excluded."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: File\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1\n:VULPEA_IGNORE: nil\n:END:\n" (org-id-new)))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "heading-1")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-ignore-custom-property ()
  "Test heading honors a custom `vulpea-db-exclude-property'.
The configured property excludes its heading, and the default
VULPEA_IGNORE no longer does."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: File\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1\n:ROAM_EXCLUDE: t\n:END:\n\n* Heading 2\n:PROPERTIES:\n:ID: heading-2\n:VULPEA_IGNORE: t\n:END:\n" (org-id-new)))))
    (unwind-protect
        (let* ((vulpea-db-exclude-property "ROAM_EXCLUDE")
               (vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "heading-2")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-nodes-ignore-property-name-case ()
  "Test heading honors a lowercase `vulpea-db-exclude-property'.
Property keys are stored upcased, so the configured name must be
matched case-insensitively."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: File\n\n* Heading 1\n:PROPERTIES:\n:ID: heading-1\n:roam_exclude: t\n:END:\n\n* Heading 2\n:PROPERTIES:\n:ID: heading-2\n:END:\n" (org-id-new)))))
    (unwind-protect
        (let* ((vulpea-db-exclude-property "roam_exclude")
               (vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "heading-2")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-with-timestamp ()
  "Test heading extraction when title contains timestamp."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Meetings\n:PROPERTIES:\n:ID: meetings-id\n:END:\n\n** [2020-08-07 Fri]\n:PROPERTIES:\n:ID: meeting-id\n:END:\n\nMeeting notes here.\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (meeting-node (seq-find (lambda (n) (equal (plist-get n :id) "meeting-id")) nodes)))
          ;; Should extract timestamp in title as string, not fail
          (should meeting-node)
          (should (equal (plist-get meeting-node :title) "[2020-08-07 Fri]"))
          ;; Outline path should also handle timestamp correctly
          (should (equal (plist-get meeting-node :outline-path) '("Meetings"))))
      (delete-file path))))

;;; Extractor Tests

(ert-deftest vulpea-db-extract-aliases ()
  "Test alias extraction."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:ALIASES: Alias1 Alias2\n:END:\n#+TITLE: Main Title\n" (org-id-new)))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (aliases (plist-get node :aliases)))
          (should (member "Alias1" aliases))
          (should (member "Alias2" aliases)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-aliases-mixed-quoted ()
  "Test alias extraction with mixed quoted and unquoted aliases.

Quoted aliases (with spaces) and unquoted aliases should be
handled correctly when mixed together."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:ALIASES: \"Pinot Nero\" \"Rulandské modré\" Spätburgunder Blauburgunder\n:END:\n#+TITLE: Pinot Noir\n" (org-id-new)))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (aliases (plist-get node :aliases)))
          (should (= (length aliases) 4))
          (should (member "Pinot Nero" aliases))
          (should (member "Rulandské modré" aliases))
          (should (member "Spätburgunder" aliases))
          (should (member "Blauburgunder" aliases)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-aliases-lowercase-property-name ()
  "Test alias extraction when `vulpea-buffer-alias-property' is lowercase.

Property keys are upcased during extraction, so the lookup must
upcase the configured property name too, otherwise aliases silently
fail to extract. Regression test for
https://github.com/d12frosted/vulpea/issues/277."
  (let ((vulpea-buffer-alias-property "roam_aliases")
        (path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:ROAM_ALIASES: Alias1 Alias2\n:END:\n#+TITLE: Main Title\n" (org-id-new)))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (aliases (plist-get node :aliases)))
          (should (member "Alias1" aliases))
          (should (member "Alias2" aliases)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-aliases ()
  "Test alias extraction on heading-level notes."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* Main Title\n"
                ":PROPERTIES:\n"
                ":ID: heading-id\n"
                ":ALIASES: Alias1 Alias2\n"
                ":END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes))
               (aliases (plist-get node :aliases)))
          (should (member "Alias1" aliases))
          (should (member "Alias2" aliases)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-aliases-round-trip ()
  "Test heading-level aliases survive database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 (concat
                  ":PROPERTIES:\n:ID: file-id\n:END:\n"
                  "#+TITLE: File\n\n"
                  "* Main Title\n"
                  ":PROPERTIES:\n"
                  ":ID: heading-alias-rt\n"
                  ":ALIASES: \"Some Alias\" Another\n"
                  ":END:\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)
            (let* ((note (vulpea-db-get-by-id "heading-alias-rt"))
                   (aliases (vulpea-note-aliases note)))
              (should (member "Some Alias" aliases))
              (should (member "Another" aliases))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-links ()
  "Test link extraction."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: Test\n\nSome [[id:note-1][link]] and [[id:note-2][another]].\n" (org-id-new)))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links)))
          (should (= (length links) 2))
          (should (member "note-1" (mapcar (lambda (l) (plist-get l :dest)) links)))
          (should (member "note-2" (mapcar (lambda (l) (plist-get l :dest)) links)))
          ;; All links should have position
          (should (cl-every (lambda (l) (plist-get l :pos)) links)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-all-types ()
  "Test extraction of all link types."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: Test\n\n- [[id:note-1][Note link]]\n- [[file:test.org][File link]]\n- [[https://example.com][Web link]]\n- [[attachment:image.png][Attachment]]\n- [[elisp:(message \"hi\")][Elisp]]\n" (org-id-new)))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links))
               (types (mapcar (lambda (l) (plist-get l :type)) links)))
          (should (= (length links) 5))
          ;; Check all link types are present
          (should (member "id" types))
          (should (member "file" types))
          (should (member "https" types))
          ;; attachment: can be parsed as either "attachment" or "fuzzy" depending on org-mode version
          (should (or (member "attachment" types) (member "fuzzy" types)))
          (should (member "elisp" types))
          ;; Check specific destinations
          (should (member "note-1" (mapcar (lambda (l) (plist-get l :dest)) links)))
          (should (member "test.org" (mapcar (lambda (l) (plist-get l :dest)) links)))
          (should (member "//example.com" (mapcar (lambda (l) (plist-get l :dest)) links))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-positions ()
  "Test that link positions are correctly extracted."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n\nFirst [[id:link-1][link]] then [[id:link-2][second]].\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links))
               (link-1 (seq-find (lambda (l) (equal (plist-get l :dest) "link-1")) links))
               (link-2 (seq-find (lambda (l) (equal (plist-get l :dest) "link-2")) links)))
          (should (= (length links) 2))
          ;; Both links should have positions
          (should (plist-get link-1 :pos))
          (should (plist-get link-2 :pos))
          ;; First link should have smaller position than second
          (should (< (plist-get link-1 :pos) (plist-get link-2 :pos))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-positions-round-trip ()
  "Test link positions survive database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: test-links-pos\n:END:\n#+TITLE: Test\n\nFirst [[id:link-1][link]] then [[id:link-2][second]].\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let* ((note (vulpea-db-get-by-id "test-links-pos"))
                   (links (vulpea-note-links note))
                   (link-1 (seq-find (lambda (l) (equal (plist-get l :dest) "link-1")) links))
                   (link-2 (seq-find (lambda (l) (equal (plist-get l :dest) "link-2")) links)))
              (should (= (length links) 2))
              ;; Both links should have positions
              (should (plist-get link-1 :pos))
              (should (plist-get link-2 :pos))
              ;; Positions should be numbers
              (should (numberp (plist-get link-1 :pos)))
              (should (numberp (plist-get link-2 :pos)))
              ;; First link should have smaller position than second
              (should (< (plist-get link-1 :pos) (plist-get link-2 :pos)))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-links-non-note-subtree-round-trip ()
  "Test that non-note subtree links survive database round-trip."
  (vulpea-test--with-temp-db
    (let ((path (vulpea-test--create-temp-org-file
                 (concat
                  ":PROPERTIES:\n:ID: file-id\n:END:\n"
                  "#+TITLE: Test\n\n"
                  "* Parent\n"
                  ":PROPERTIES:\n"
                  ":ID: parent-id\n"
                  ":END:\n\n"
                  "Parent link [[id:link-1][One]].\n\n"
                  "** Note Child\n"
                  ":PROPERTIES:\n"
                  ":ID: child-id\n"
                  ":END:\n\n"
                  "Note child link [[id:link-2][Two]].\n\n"
                  "** Non-note Child\n\n"
                  "Non-note link [[id:link-3][Three]].\n"))))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file path)
            (let* ((parent (vulpea-db-get-by-id "parent-id"))
                   (child (vulpea-db-get-by-id "child-id"))
                   (parent-links (vulpea-note-links parent))
                   (child-links (vulpea-note-links child))
                   (parent-dests (mapcar (lambda (l) (plist-get l :dest)) parent-links))
                   (child-dests (mapcar (lambda (l) (plist-get l :dest)) child-links)))
              ;; Parent should have link-1 and link-3 but NOT link-2
              (should (= (length parent-links) 2))
              (should (member "link-1" parent-dests))
              (should (member "link-3" parent-dests))
              (should-not (member "link-2" parent-dests))
              ;; Child should have only link-2
              (should (= (length child-links) 1))
              (should (member "link-2" child-dests))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-links-file-vs-heading ()
  "Test that file-level links don't include heading links."
  (let ((path (vulpea-test--create-temp-org-file
               (format ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: Test File\n\nFile-level [[https://file-link.com][link]].\n\n* Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n\nHeading-level [[https://heading-link.com][link]].\n"))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (file-links (plist-get file-node :links))
               (heading-links (plist-get (car heading-nodes) :links)))
          ;; File-level node should only have file-level link
          (should (= (length file-links) 1))
          (should (equal (plist-get (car file-links) :dest) "//file-link.com"))
          ;; Heading node should only have heading-level link
          (should (= (length heading-links) 1))
          (should (equal (plist-get (car heading-links) :dest) "//heading-link.com")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-nested-headings ()
  "Test that parent heading links don't include child heading links."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test File\n\n"
                "* Parent Heading\n"
                ":PROPERTIES:\n"
                ":ID: parent-id\n"
                ":END:\n\n"
                "Parent-level [[https://parent-link.com][link]].\n\n"
                "** Child Heading\n"
                ":PROPERTIES:\n"
                ":ID: child-id\n"
                ":END:\n\n"
                "Child-level [[https://child-link.com][link]].\n"
                "Child attachment [[attachment:child-image.png]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (parent-node (seq-find (lambda (n) (equal (plist-get n :id) "parent-id")) heading-nodes))
               (child-node (seq-find (lambda (n) (equal (plist-get n :id) "child-id")) heading-nodes))
               (parent-links (plist-get parent-node :links))
               (child-links (plist-get child-node :links))
               (parent-dests (mapcar (lambda (l) (plist-get l :dest)) parent-links))
               (child-dests (mapcar (lambda (l) (plist-get l :dest)) child-links)))
          ;; Parent node should only have its own link, not child's links
          (should (= (length parent-links) 1))
          (should (member "//parent-link.com" parent-dests))
          (should-not (member "//child-link.com" parent-dests))
          (should-not (member "child-image.png" parent-dests))
          ;; Child node should have its own links
          (should (= (length child-links) 2))
          (should (member "//child-link.com" child-dests))
          (should (or (member "child-image.png" child-dests)
                      ;; attachment: can be parsed as fuzzy in some org versions
                      (member "attachment:child-image.png" child-dests))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-non-note-subtree-file-level ()
  "Test that file note collects links from non-note subtrees."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test\n\n"
                "File link [[id:link-1][One]].\n\n"
                "* Heading\n\n"
                "Subtree link [[id:link-2][Two]].\n"))))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (file-links (plist-get file-node :links))
               (file-dests (mapcar (lambda (l) (plist-get l :dest)) file-links)))
          (should (= (length file-links) 2))
          (should (member "link-1" file-dests))
          (should (member "link-2" file-dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-non-note-subtree-heading-level ()
  "Test that heading note collects links from non-note child headings."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test\n\n"
                "* Parent\n"
                ":PROPERTIES:\n"
                ":ID: parent-id\n"
                ":END:\n\n"
                "Parent link [[id:link-1][One]].\n\n"
                "** Child\n\n"
                "Child link [[id:link-2][Two]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (parent-node (seq-find (lambda (n) (equal (plist-get n :id) "parent-id")) heading-nodes))
               (parent-links (plist-get parent-node :links))
               (parent-dests (mapcar (lambda (l) (plist-get l :dest)) parent-links))
               (file-links (plist-get file-node :links)))
          ;; Parent should have both links
          (should (= (length parent-links) 2))
          (should (member "link-1" parent-dests))
          (should (member "link-2" parent-dests))
          ;; File node should have no links
          (should (= (length file-links) 0)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-non-note-subtree-under-note-heading ()
  "Test that note heading collects links from non-note grandchild."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test\n\n"
                "* Heading\n"
                ":PROPERTIES:\n"
                ":ID: heading-id\n"
                ":END:\n\n"
                "Heading link [[id:link-1][One]].\n\n"
                "** Sub\n\n"
                "Sub link [[id:link-2][Two]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (heading-node (seq-find (lambda (n) (equal (plist-get n :id) "heading-id")) heading-nodes))
               (heading-links (plist-get heading-node :links))
               (heading-dests (mapcar (lambda (l) (plist-get l :dest)) heading-links))
               (file-links (plist-get file-node :links)))
          ;; Heading should have both links
          (should (= (length heading-links) 2))
          (should (member "link-1" heading-dests))
          (should (member "link-2" heading-dests))
          ;; File node should have no links
          (should (= (length file-links) 0)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-mixed-note-and-non-note-siblings ()
  "Test that parent collects non-note child links but not note child links."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test\n\n"
                "* Parent\n"
                ":PROPERTIES:\n"
                ":ID: parent-id\n"
                ":END:\n\n"
                "Parent link [[id:link-1][One]].\n\n"
                "** Note Child\n"
                ":PROPERTIES:\n"
                ":ID: child-id\n"
                ":END:\n\n"
                "Note child link [[id:link-2][Two]].\n\n"
                "** Non-note Child\n\n"
                "Non-note link [[id:link-3][Three]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (parent-node (seq-find (lambda (n) (equal (plist-get n :id) "parent-id")) heading-nodes))
               (child-node (seq-find (lambda (n) (equal (plist-get n :id) "child-id")) heading-nodes))
               (parent-links (plist-get parent-node :links))
               (parent-dests (mapcar (lambda (l) (plist-get l :dest)) parent-links))
               (child-links (plist-get child-node :links))
               (child-dests (mapcar (lambda (l) (plist-get l :dest)) child-links)))
          ;; Parent should have link-1 and link-3 but NOT link-2
          (should (= (length parent-links) 2))
          (should (member "link-1" parent-dests))
          (should (member "link-3" parent-dests))
          (should-not (member "link-2" parent-dests))
          ;; Child should have only link-2
          (should (= (length child-links) 1))
          (should (member "link-2" child-dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-links-deeply-nested-non-note-headings ()
  "Test that parent collects links from deeply nested non-note headings."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Test\n\n"
                "* Parent\n"
                ":PROPERTIES:\n"
                ":ID: parent-id\n"
                ":END:\n\n"
                "** Sub1\n\n"
                "Link [[id:link-1][One]].\n\n"
                "*** Sub2\n\n"
                "Link [[id:link-2][Two]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (parent-node (seq-find (lambda (n) (equal (plist-get n :id) "parent-id")) heading-nodes))
               (parent-links (plist-get parent-node :links))
               (parent-dests (mapcar (lambda (l) (plist-get l :dest)) parent-links)))
          ;; Parent should have both links from nested non-note headings
          (should (= (length parent-links) 2))
          (should (member "link-1" parent-dests))
          (should (member "link-2" parent-dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-with-types ()
  "Test metadata extraction stores values as strings."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: wine-id\n:END:\n#+TITLE: Wine\n\n- country :: France\n- price :: 25.50\n- region :: [[id:region-id][Region Name]]\n- url :: https://example.com\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (meta (plist-get node :meta)))
          ;; Check country
          (let ((country-vals (cdr (assoc "country" meta))))
            (should (= (length country-vals) 1))
            (should (equal (car country-vals) "France")))

          ;; Check price
          (let ((price-vals (cdr (assoc "price" meta))))
            (should (= (length price-vals) 1))
            (should (equal (car price-vals) "25.50")))

          ;; Check region - link stored as interpreted string
          (let ((region-vals (cdr (assoc "region" meta))))
            (should (= (length region-vals) 1))
            (should (equal (car region-vals) "[[id:region-id][Region Name]]")))

          ;; Check URL
          (let ((url-vals (cdr (assoc "url" meta))))
            (should (= (length url-vals) 1))
            (should (equal (car url-vals) "https://example.com"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-multiple-values ()
  "Test metadata with multiple values for same key."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: wine-multi-id\n:END:\n#+TITLE: Wine\n\n- grape :: [[id:grape-1][Grape One]]\n- grape :: [[id:grape-2][Grape Two]]\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (meta (plist-get node :meta))
               (grape-vals (cdr (assoc "grape" meta))))
          (should (= (length grape-vals) 2))
          (should (member "[[id:grape-1][Grape One]]" grape-vals))
          (should (member "[[id:grape-2][Grape Two]]" grape-vals)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-key-order ()
  "Test metadata keys are extracted in document order."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: order-id\n:END:\n#+TITLE: Order\n\n- one :: 1\n- two :: 2\n- three :: 3\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (meta (plist-get node :meta)))
          (should (equal meta '(("one" "1") ("two" "2") ("three" "3")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-key-order-repeated-key ()
  "Test a repeated key keeps the position of its first occurrence."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: order-repeat-id\n:END:\n#+TITLE: Order\n\n- grape :: Riesling\n- year :: 2019\n- grape :: Sylvaner\n- price :: 25\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (meta (plist-get node :meta)))
          (should (equal meta '(("grape" "Riesling" "Sylvaner")
                                ("year" "2019")
                                ("price" "25")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-key-order-heading ()
  "Test metadata keys of a heading note are in document order."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: order-file-id\n:END:\n#+TITLE: Order\n\n* Heading\n:PROPERTIES:\n:ID: order-heading-id\n:END:\n\n- one :: 1\n- two :: 2\n- three :: 3\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (seq-find (lambda (n) (equal (plist-get n :id) "order-heading-id"))
                               (vulpea-parse-ctx-heading-nodes ctx)))
               (meta (plist-get node :meta)))
          (should (equal meta '(("one" "1") ("two" "2") ("three" "3")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-meta-key-order-survives-db ()
  "Test key order survives a round trip through the database."
  (vulpea-test--with-temp-db-and-file "order-db-id"
      "#+TITLE: Order\n\n- one :: 1\n- two :: 2\n- three :: 3\n"
    (let ((note (vulpea-db-get-by-id "order-db-id")))
      (should (equal (vulpea-note-meta note)
                     '(("one" "1") ("two" "2") ("three" "3")))))))

;;; Registry Tests

(ert-deftest vulpea-db-extract-registry-basic ()
  "Test extractor registration."
  (let ((vulpea-db--extractors nil))
    (vulpea-db-register-extractor 'test-extractor
                                  (lambda (ctx data) data))
    (should (= (length vulpea-db--extractors) 1))
    (should (eq (vulpea-extractor-name (car vulpea-db--extractors))
                'test-extractor))))

(ert-deftest vulpea-db-extract-registry-unregister ()
  "Test extractor unregistration."
  (let ((vulpea-db--extractors nil))
    (vulpea-db-register-extractor 'test-extractor
                                  (lambda (ctx data) data))
    (should (= (length vulpea-db--extractors) 1))
    (vulpea-db-unregister-extractor 'test-extractor)
    (should (= (length vulpea-db--extractors) 0))))

(ert-deftest vulpea-db-extract-registry-execution ()
  "Test extractors are executed."
  (let ((vulpea-db--extractors nil)
        (executed nil))
    (vulpea-db-register-extractor 'test-extractor
                                  (lambda (ctx data)
                                    (setq executed t)
                                    data))
    (vulpea-db--run-extractors
     (make-vulpea-parse-ctx)
     (list :id "test"))
    (should executed)))

(ert-deftest vulpea-db-extract-registry-data-enrichment ()
  "Test extractors can enrich note data."
  (let ((vulpea-db--extractors nil))
    (vulpea-db-register-extractor 'add-custom-field
                                  (lambda (ctx data)
                                    (plist-put data :custom "enriched")
                                    data))
    (let ((result (vulpea-db--run-extractors
                   (make-vulpea-parse-ctx)
                   (list :id "test"))))
      (should (equal (plist-get result :custom) "enriched")))))

(ert-deftest vulpea-db-extract-extractor-links-persisted ()
  "Links an extractor adds to note-data reach both storage forms.
An extractor contributing to :links through the documented
contract (plist-put + return note-data) must land in the
normalized links table and the materialized notes.links column;
previously the returned note-data was discarded."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-link
       (lambda (_ctx data)
         (plist-put data :links
                    (append (plist-get data :links)
                            (list (list :dest "target-id"
                                        :type "id"
                                        :pos 1
                                        :description "Target"))))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: source-id\n:END:\n#+TITLE: Source\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              ;; Normalized links table
              (should (equal '(("source-id" "target-id" "id"))
                             (emacsql (vulpea-db)
                                      [:select [source dest type] :from links
                                       :where (= source $s1)]
                                      "source-id")))
              ;; Materialized notes.links column, via the note struct
              (let* ((note (vulpea-db-get-by-id "source-id"))
                     (link (car (vulpea-note-links note))))
                (should (= 1 (length (vulpea-note-links note))))
                (should (equal (plist-get link :dest) "target-id"))
                (should (equal (plist-get link :type) "id"))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-links-merge-with-extracted ()
  "Extractor-contributed links coexist with links parsed from content."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-link
       (lambda (_ctx data)
         (plist-put data :links
                    (append (plist-get data :links)
                            (list (list :dest "plugin-dest"
                                        :type "id"
                                        :pos 1
                                        :description nil))))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: merge-id\n:END:\n"
                           "#+TITLE: Merge\n\n"
                           "A [[id:organic-dest][real link]].\n"))))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (let ((dests (mapcar #'car
                                   (emacsql (vulpea-db)
                                            [:select [dest] :from links
                                             :where (= source $s1)
                                             :order-by [(asc dest)]]
                                            "merge-id"))))
                (should (equal dests '("organic-dest" "plugin-dest"))))
              (let ((note (vulpea-db-get-by-id "merge-id")))
                (should (= 2 (length (vulpea-note-links note))))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-tags-persisted ()
  "Tags an extractor adds to note-data reach both storage forms."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-tag
       (lambda (_ctx data)
         (plist-put data :tags
                    (append (plist-get data :tags) (list "plugin-tag")))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: tagged-id\n:END:\n"
                           "#+TITLE: Tagged\n#+FILETAGS: :organic:\n"))))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              ;; Normalized tags table (drives tag queries)
              (let ((notes (vulpea-db-query-by-tags-some '("plugin-tag"))))
                (should (= 1 (length notes)))
                (should (equal (vulpea-note-id (car notes)) "tagged-id")))
              ;; Materialized column keeps organic and contributed tags
              (let ((note (vulpea-db-get-by-id "tagged-id")))
                (should (member "organic" (vulpea-note-tags note)))
                (should (member "plugin-tag" (vulpea-note-tags note)))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-meta-persisted ()
  "Meta an extractor adds to note-data reaches both storage forms."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-meta
       (lambda (_ctx data)
         (plist-put data :meta
                    (append (plist-get data :meta)
                            (list (cons "kind" (list "plugin")))))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: meta-id\n:END:\n#+TITLE: Meta\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              ;; Normalized meta table
              (should (equal '(("kind" "plugin"))
                             (emacsql (vulpea-db)
                                      [:select [key value] :from meta
                                       :where (= note-id $s1)]
                                      "meta-id")))
              ;; Materialized column
              (let ((note (vulpea-db-get-by-id "meta-id")))
                (should (equal (cdr (assoc "kind" (vulpea-note-meta note)))
                               '("plugin")))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-scalar-field-persisted ()
  "A scalar note-data field changed by an extractor is persisted."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-todo
       (lambda (_ctx data)
         (plist-put data :todo "TODO")
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: scalar-id\n:END:\n#+TITLE: Scalar\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (should (equal (vulpea-note-todo
                              (vulpea-db-get-by-id "scalar-id"))
                             "TODO")))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-removal-persisted ()
  "An extractor removing a core value removes it from both forms."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'drop-tag
       (lambda (_ctx data)
         (plist-put data :tags (remove "secret" (plist-get data :tags)))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: removal-id\n:END:\n"
                           "#+TITLE: Removal\n#+FILETAGS: :keep:secret:\n"))))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              ;; Normalized tags table
              (should (equal '(("keep"))
                             (emacsql (vulpea-db)
                                      [:select [tag] :from tags
                                       :where (= note-id $s1)]
                                      "removal-id")))
              ;; Materialized column
              (should (equal (vulpea-note-tags
                              (vulpea-db-get-by-id "removal-id"))
                             '("keep"))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-nil-return-tolerated ()
  "An extractor returning nil leaves note-data unchanged.
Before extractor results were persisted, a nil return was silently
discarded; plugins ending in a `when'-guarded insert relied on that.
A nil return must keep behaving as \"no contribution\", not wipe
every core field."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor 'returns-nil (lambda (_ctx _data) nil))
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: nil-return-id\n:END:\n"
                           "#+TITLE: Untouched\n#+FILETAGS: :tag1:\n"))))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (let ((note (vulpea-db-get-by-id "nil-return-id")))
                (should (equal (vulpea-note-title note) "Untouched"))
                (should (equal (vulpea-note-tags note) '("tag1")))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-created-at-recomputed ()
  "A :properties change recomputes the derived created_at column."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'contribute-created
       (lambda (_ctx data)
         (plist-put data :properties
                    (append (plist-get data :properties)
                            (list (cons "CREATED" "[2020-01-02 Thu]"))))
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: created-id\n:END:\n#+TITLE: Created\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (should (equal '(("2020-01-02"))
                             (emacsql (vulpea-db)
                                      [:select [created-at] :from notes
                                       :where (= id $s1)]
                                      "created-id"))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-id-change-ignored ()
  "Identity stays fixed even when an extractor rewrites :id in place.
The persistence writeback must target the note as inserted; a
misbehaving extractor changing :id must neither redirect the
writeback to a phantom row nor lose sibling contributions."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'rogue-id
       (lambda (_ctx data)
         (plist-put data :tags
                    (append (plist-get data :tags) (list "contributed")))
         (plist-put data :id "phantom-id")
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: real-id\n:END:\n#+TITLE: Rogue\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              ;; The contribution lands on the real note...
              (should (equal '(("contributed"))
                             (emacsql (vulpea-db)
                                      [:select [tag] :from tags
                                       :where (= note-id $s1)]
                                      "real-id")))
              ;; ...and no phantom rows appear anywhere
              (should-not (emacsql (vulpea-db)
                                   [:select [tag] :from tags
                                    :where (= note-id $s1)]
                                   "phantom-id")))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-sees-identity ()
  "Every note-data handed to an extractor carries :path, :level, :pos.
The plugin guide's Note Data section documents these identity fields
on every note: the file-level note carries :level 0 and :pos 0,
heading notes their real level and position.  Plugin code branching
on :level (the guide's aggregate example) or reading :path must see
the same identity the notes table records."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db-index-heading-level t)
          (seen nil))
      (vulpea-db-register-extractor
       'identity-recorder
       (lambda (_ctx data)
         (push (list (plist-get data :id)
                     (plist-get data :path)
                     (plist-get data :level)
                     (plist-get data :pos))
               seen)
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: identity-file\n:END:\n"
                           "#+TITLE: Identity\n\n"
                           "* Section\n"
                           ":PROPERTIES:\n:ID: identity-heading\n:END:\n"))))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (should (= (length seen) 2))
              ;; Identity in note-data agrees with the notes row
              (dolist (record seen)
                (let ((row (car (emacsql (vulpea-db)
                                         [:select [path level pos] :from notes
                                          :where (= id $s1)]
                                         (nth 0 record)))))
                  (should (equal (nth 1 record) (nth 0 row)))
                  (should (equal (nth 2 record) (nth 1 row)))
                  (should (equal (nth 3 record) (nth 2 row)))))
              ;; Concrete values, not just db agreement
              (let ((file-record (assoc "identity-file" seen))
                    (heading-record (assoc "identity-heading" seen)))
                (should file-record)
                (should heading-record)
                (should (file-equal-p (nth 1 file-record) path))
                (should (= 0 (nth 2 file-record)))
                (should (= 0 (nth 3 file-record)))
                (should (file-equal-p (nth 1 heading-record) path))
                (should (= 1 (nth 2 heading-record)))
                (should (> (nth 3 heading-record) 0))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-extractor-identity-change-ignored ()
  "Changes to :path, :level and :pos are ignored on writeback.
Identity is fixed (guide: \"A few rules\"): plugin tables hold
foreign keys against these fields, so a rogue extractor rewriting
them in place must not move the notes row."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      (vulpea-db-register-extractor
       'rogue-identity
       (lambda (_ctx data)
         (plist-put data :path "/phantom/nowhere.org")
         (plist-put data :level 42)
         (plist-put data :pos 4242)
         data))
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: fixed-identity-id\n:END:\n#+TITLE: Fixed\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (let ((row (car (emacsql (vulpea-db)
                                       [:select [path level pos] :from notes
                                        :where (= id $s1)]
                                       "fixed-identity-id"))))
                (should (file-equal-p (nth 0 row) path))
                (should (= 0 (nth 1 row)))
                (should (= 0 (nth 2 row)))))
          (delete-file path))))))

;;; Requires-AST Default and Determinism
;; https://github.com/d12frosted/vulpea/issues/362

(ert-deftest vulpea-db-extract-requires-ast-defaults-to-unset ()
  "The :requires-ast default is the `unset' sentinel, not t.
Fast by default: a plugin author who forgets the declaration must not
silently degrade parsing for every user.  The sentinel (rather than
plain nil) lets `vulpea-doctor' nudge authors to declare explicitly."
  (let ((extractor (make-vulpea-extractor :name 'x :extract-fn #'ignore)))
    (should (eq 'unset (vulpea-extractor-requires-ast extractor)))
    (should-not (vulpea-extractor-requires-ast-p extractor))))

(ert-deftest vulpea-db-extract-requires-ast-p-only-on-explicit-t ()
  "Only an explicit :requires-ast t counts as an AST reader."
  (should (vulpea-extractor-requires-ast-p
           (make-vulpea-extractor
            :name 'x :extract-fn #'ignore :requires-ast t)))
  (should-not (vulpea-extractor-requires-ast-p
               (make-vulpea-extractor
                :name 'x :extract-fn #'ignore :requires-ast nil))))

(ert-deftest vulpea-db-extract-reads-dir-locals-defaults-to-unset ()
  "The :reads-dir-locals default is the `unset' sentinel, not t.
Mirrors :requires-ast: declaring intent is opt-in, and the sentinel
keeps room for a `vulpea-doctor' nudge about undeclared extractors."
  (let ((extractor (make-vulpea-extractor :name 'x :extract-fn #'ignore)))
    (should (eq 'unset (vulpea-extractor-reads-dir-locals extractor)))
    (should-not (vulpea-extractor-reads-dir-locals-p extractor))))

(ert-deftest vulpea-db-extract-reads-dir-locals-p-only-on-explicit-t ()
  "Only an explicit :reads-dir-locals t counts as a dir-locals reader."
  (should (vulpea-extractor-reads-dir-locals-p
           (make-vulpea-extractor
            :name 'x :extract-fn #'ignore :reads-dir-locals t)))
  (should-not (vulpea-extractor-reads-dir-locals-p
               (make-vulpea-extractor
                :name 'x :extract-fn #'ignore :reads-dir-locals nil))))

(ert-deftest vulpea-db-extract-reads-dir-locals-p-tolerates-old-records ()
  "Extractor records one slot short must count as nil, not signal.
Plugin bytecode compiled against the pre-slot struct layout inlines
the constructor and builds 9-element records; the reaction gate runs
this predicate over all registered extractors on every dir-locals
change, so a signal here would crash watchers."
  (let ((old-record (record 'vulpea-extractor
                            'legacy 1 nil 100 #'ignore 'unset nil nil)))
    (should-not (vulpea-extractor-reads-dir-locals-p old-record))))

(ert-deftest vulpea-db-extract-undeclared-extractor-keeps-element-granularity ()
  "An extractor without a :requires-ast declaration keeps 'element parsing."
  (let ((vulpea-db-parse-granularity 'element)
        (vulpea-db--extractors
         (list (make-vulpea-extractor :name 'undeclared
                                      :extract-fn #'ignore))))
    (should (eq 'element (vulpea-db--effective-granularity)))))

(ert-deftest vulpea-db-extract-declared-ast-extractor-forces-object ()
  "An extractor declaring :requires-ast t forces the full 'object parse."
  (let ((vulpea-db-parse-granularity 'element)
        (vulpea-db--extractors
         (list (make-vulpea-extractor :name 'reader
                                      :requires-ast t
                                      :extract-fn #'ignore))))
    (should (eq 'object (vulpea-db--effective-granularity)))))

(ert-deftest vulpea-db-extract-undeclared-extractor-receives-nil-ast ()
  "Extractors that do not declare :requires-ast t always get a nil AST.
Deterministic failure: an AST-reading extractor missing the
declaration visibly extracts nothing on first test, instead of
subtly missing inline objects in the sometimes-degraded
element-granularity tree."
  (let ((vulpea-db--extractors nil)
        (seen-undeclared 'not-called)
        (seen-nil 'not-called))
    (vulpea-db-register-extractor
     (make-vulpea-extractor
      :name 'undeclared
      :extract-fn (lambda (ctx data)
                    (setq seen-undeclared (vulpea-parse-ctx-ast ctx))
                    data)))
    (vulpea-db-register-extractor
     (make-vulpea-extractor
      :name 'declared-nil
      :requires-ast nil
      :extract-fn (lambda (ctx data)
                    (setq seen-nil (vulpea-parse-ctx-ast ctx))
                    data)))
    (vulpea-db--run-extractors
     (make-vulpea-parse-ctx :path "/tmp/x.org" :ast '(org-data nil))
     (list :id "test"))
    (should (null seen-undeclared))
    (should (null seen-nil))))

(ert-deftest vulpea-db-extract-mixed-extractors-ast-isolation ()
  "Stripping the AST for one extractor must not affect the others.
A declared AST reader still receives the full tree even when it runs
after an AST-free extractor, and the original context is untouched."
  (let ((vulpea-db--extractors nil)
        (ast '(org-data nil))
        (seen-free 'not-called)
        (seen-reader 'not-called))
    (vulpea-db-register-extractor
     (make-vulpea-extractor
      :name 'ast-free
      :priority 10
      :requires-ast nil
      :extract-fn (lambda (ctx data)
                    (setq seen-free (vulpea-parse-ctx-ast ctx))
                    data)))
    (vulpea-db-register-extractor
     (make-vulpea-extractor
      :name 'ast-reader
      :priority 20
      :requires-ast t
      :extract-fn (lambda (ctx data)
                    (setq seen-reader (vulpea-parse-ctx-ast ctx))
                    data)))
    (let ((ctx (make-vulpea-parse-ctx :path "/tmp/x.org" :ast ast)))
      (vulpea-db--run-extractors ctx (list :id "test"))
      (should (null seen-free))
      (should (eq ast seen-reader))
      (should (eq ast (vulpea-parse-ctx-ast ctx))))))

(ert-deftest vulpea-db-extract-nil-ast-end-to-end ()
  "Through a real file index, an undeclared extractor sees a nil AST
while a declared one still receives the parsed tree."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: nil-ast-e2e\n:END:\n#+TITLE: X\n"))
          (vulpea-db--extractors nil)
          (seen-undeclared 'not-called)
          (seen-reader 'not-called))
      (unwind-protect
          (progn
            (vulpea-db-register-extractor
             (make-vulpea-extractor
              :name 'undeclared
              :extract-fn (lambda (ctx data)
                            (setq seen-undeclared (vulpea-parse-ctx-ast ctx))
                            data)))
            (vulpea-db-register-extractor
             (make-vulpea-extractor
              :name 'reader
              :requires-ast t
              :extract-fn (lambda (ctx data)
                            (setq seen-reader (vulpea-parse-ctx-ast ctx))
                            data)))
            (vulpea-db-update-file path)
            (should (null seen-undeclared))
            (should seen-reader)
            (should (eq 'org-data (org-element-type seen-reader))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-schema-registration ()
  "Test plugin schema is applied when extractor is registered."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      ;; Register extractor with schema
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-citations
        :version 1
        :schema '((citations
                   [(note-id :not-null)
                    (citekey :not-null)]
                   (:foreign-key [note-id] :references notes [id]
                    :on-delete :cascade)))
        :extract-fn (lambda (ctx data) data)))

      ;; Verify table was created
      (should (vulpea-db--table-exists-p 'citations))

      ;; Verify schema version was registered
      (let ((row (car (emacsql (vulpea-db)
                               [:select [version] :from schema-registry
                                :where (= name $s1)]
                               "test-citations"))))
        (should (equal (car row) 1))))))

(ert-deftest vulpea-db-extract-schema-versioning ()
  "Test schema versioning prevents re-application."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      ;; Register extractor v1
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-versioned
        :version 1
        :schema '((test-table [(id :not-null)]))
        :extract-fn (lambda (ctx data) data)))

      ;; Verify version 1 registered
      (let ((v1 (caar (emacsql (vulpea-db)
                               [:select [version] :from schema-registry
                                :where (= name $s1)]
                               "test-versioned"))))
        (should (= v1 1)))

      ;; Re-register same version (should not error)
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-versioned
        :version 1
        :schema '((test-table [(id :not-null)]))
        :extract-fn (lambda (ctx data) data)))

      ;; Register higher version
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-versioned
        :version 2
        :schema '((test-table [(id :not-null) (name)]))
        :extract-fn (lambda (ctx data) data)))

      ;; Verify version updated to 2
      (let ((v2 (caar (emacsql (vulpea-db)
                               [:select [version] :from schema-registry
                                :where (= name $s1)]
                               "test-versioned"))))
        (should (= v2 2))))))

;;; Plugin Schema Migration on Version Bump
;; https://github.com/d12frosted/vulpea/issues/390

(ert-deftest vulpea-db-extract-schema-version-bump-migrates ()
  "A version increase drops and recreates the extractor's declared
tables and clears the files cache, while preserving the notes table."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db--plugin-schema-changed nil))
      ;; v1 with a single-column table, holding soon-stale data
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-migrate
        :version 1
        :schema '((test-migrate-table [(id :not-null)]))
        :extract-fn (lambda (_ctx data) data)))
      (emacsql (vulpea-db) [:insert :into test-migrate-table :values $v1]
               (list (vector 1)))
      ;; A note that must survive and a cached file that must not
      (vulpea-db--insert-note
       :id "migrate-id" :path "/tmp/migrate.org" :level 0 :pos 0
       :title "Migrate Note" :properties nil
       :modified-at "2025-11-16 10:00:00")
      (emacsql (vulpea-db) [:insert :into files :values $v1]
               (list (vector "/tmp/migrate.org" "hash" "2025-01-01" 100)))

      ;; Bump to v2 with a changed table definition
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-migrate
        :version 2
        :schema '((test-migrate-table [(id :not-null) (label)]))
        :extract-fn (lambda (_ctx data) data)))

      ;; Old rows are gone (table was dropped and recreated)
      (should-not (emacsql (vulpea-db) [:select * :from test-migrate-table]))
      ;; New column is usable
      (emacsql (vulpea-db) [:insert :into test-migrate-table :values $v1]
               (list (vector 2 "fresh")))
      (should (equal (emacsql (vulpea-db)
                              [:select [id label] :from test-migrate-table])
                     '((2 "fresh"))))
      ;; Files cache cleared so every file is re-extracted
      (should-not (emacsql (vulpea-db) [:select * :from files]))
      ;; Flag set so an active sync triggers a forced re-index
      (should vulpea-db--plugin-schema-changed)
      ;; Notes are preserved (no full rebuild)
      (should (emacsql (vulpea-db)
                       [:select * :from notes :where (= id $s1)] "migrate-id"))
      ;; Registry records the new version
      (should (= (caar (emacsql (vulpea-db)
                                [:select [version] :from schema-registry
                                 :where (= name $s1)]
                                "test-migrate"))
                 2)))))

(ert-deftest vulpea-db-extract-schema-same-version-keeps-data ()
  "Re-registering the same version leaves plugin tables and the files
cache untouched."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db--plugin-schema-changed nil)
          (extractor (make-vulpea-extractor
                      :name 'test-same
                      :version 1
                      :schema '((test-same-table [(id :not-null)]))
                      :extract-fn (lambda (_ctx data) data))))
      (vulpea-db-register-extractor extractor)
      (emacsql (vulpea-db) [:insert :into test-same-table :values $v1]
               (list (vector 1)))
      (emacsql (vulpea-db) [:insert :into files :values $v1]
               (list (vector "/tmp/same.org" "hash" "2025-01-01" 100)))

      (vulpea-db-register-extractor extractor)

      (should (emacsql (vulpea-db) [:select * :from test-same-table]))
      (should (emacsql (vulpea-db) [:select * :from files]))
      (should-not vulpea-db--plugin-schema-changed))))

(ert-deftest vulpea-db-extract-schema-lower-version-keeps-data ()
  "Registering a lower version than the stored one is a no-op."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db--plugin-schema-changed nil))
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-lower
        :version 2
        :schema '((test-lower-table [(id :not-null)]))
        :extract-fn (lambda (_ctx data) data)))
      (emacsql (vulpea-db) [:insert :into test-lower-table :values $v1]
               (list (vector 1)))
      (emacsql (vulpea-db) [:insert :into files :values $v1]
               (list (vector "/tmp/lower.org" "hash" "2025-01-01" 100)))

      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-lower
        :version 1
        :schema '((test-lower-table [(id :not-null)]))
        :extract-fn (lambda (_ctx data) data)))

      (should (emacsql (vulpea-db) [:select * :from test-lower-table]))
      (should (emacsql (vulpea-db) [:select * :from files]))
      (should-not vulpea-db--plugin-schema-changed)
      (should (= (caar (emacsql (vulpea-db)
                                [:select [version] :from schema-registry
                                 :where (= name $s1)]
                                "test-lower"))
                 2)))))

(ert-deftest vulpea-db-extract-schema-first-registration-keeps-cache ()
  "First registration of an extractor creates its tables but does not
invalidate the files cache."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db--plugin-schema-changed nil))
      (emacsql (vulpea-db) [:insert :into files :values $v1]
               (list (vector "/tmp/first.org" "hash" "2025-01-01" 100)))

      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'test-first
        :version 1
        :schema '((test-first-table [(id :not-null)]))
        :extract-fn (lambda (_ctx data) data)))

      (should (vulpea-db--table-exists-p 'test-first-table))
      (should (emacsql (vulpea-db) [:select * :from files]))
      (should-not vulpea-db--plugin-schema-changed))))

(ert-deftest vulpea-db-extract-schema-version-bump-reextracts ()
  "After a version bump the cleared files cache makes the next scan
re-extract unchanged files, repopulating the recreated plugin tables."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil)
          (vulpea-db--plugin-schema-changed nil)
          (path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: reex-id\n:END:\n#+TITLE: Reex\n")))
      (unwind-protect
          (progn
            (vulpea-db-register-extractor
             (make-vulpea-extractor
              :name 'test-reex
              :version 1
              :schema '((test-reex-table
                         [(note-id :not-null) (val :not-null)]))
              :extract-fn (lambda (_ctx data)
                            (emacsql (vulpea-db)
                                     [:insert :into test-reex-table :values $v1]
                                     (list (vector (plist-get data :id) "v1")))
                            data)))
            (vulpea-db-update-file path)
            (should (equal (emacsql (vulpea-db)
                                    [:select [val] :from test-reex-table
                                     :where (= note-id $s1)]
                                    "reex-id")
                           '(("v1"))))

            ;; v2 changes both the table shape and what is stored
            (vulpea-db-register-extractor
             (make-vulpea-extractor
              :name 'test-reex
              :version 2
              :schema '((test-reex-table
                         [(note-id :not-null) (val :not-null) (extra)]))
              :extract-fn (lambda (_ctx data)
                            (emacsql (vulpea-db)
                                     [:insert :into test-reex-table :values $v1]
                                     (list (vector (plist-get data :id) "v2" "x")))
                            data)))

            ;; Table was recreated empty; stale v1 rows are gone
            (should-not (emacsql (vulpea-db) [:select * :from test-reex-table]))
            ;; Files cache is empty, so a scan re-extracts the unchanged
            ;; file; vulpea-db-update-file stands in for that scan here
            (should-not (emacsql (vulpea-db) [:select * :from files]))
            (vulpea-db-update-file path)
            (should (equal (emacsql (vulpea-db)
                                    [:select [val extra] :from test-reex-table
                                     :where (= note-id $s1)]
                                    "reex-id")
                           '(("v2" "x")))))
        (delete-file path)))))

;;; Plugin Example: Citation Extractor

(defun vulpea-test--extract-citations (ctx note-data)
  "Example citation extractor for demonstration.

Extracts citations from org content in format [@citekey].
This is a complete working example showing how to write a plugin.

The extractor:
1. Extracts citations from the AST
2. Stores them in the custom citations table
3. Adds them to note-data (optional, for completeness)"
  (let* ((ast (vulpea-parse-ctx-ast ctx))
         (note-id (plist-get note-data :id))
         ;; Extract citations from the AST
         ;; Simple regex-based extraction for demonstration
         (citations
          (apply #'append
                 (org-element-map ast 'paragraph
                   (lambda (para)
                     (let ((content (org-element-interpret-data para))
                           (result nil)
                           (pos 0))
                       (while (string-match "\\[@\\([^]]+\\)\\]" content pos)
                         (push (substring-no-properties (match-string 1 content)) result)
                         (setq pos (match-end 0)))
                       result))))))

    ;; Insert citations into custom table
    (when citations
      (let ((unique-citations (delete-dups (nreverse citations))))
        (emacsql (vulpea-db)
                 [:insert :into citations :values $v1]
                 (mapcar (lambda (citekey)
                           (vector note-id citekey))
                         unique-citations))

        ;; Optionally add to note-data for other extractors
        (plist-put note-data :citations unique-citations)))

    note-data))

(ert-deftest vulpea-db-extract-plugin-example-citations ()
  "Complete example: citation extractor plugin with schema and queries.

This test demonstrates a complete working plugin that:
1. Defines a custom schema for citations table
2. Extracts citation data from notes
3. Stores citations in the database
4. Queries citation data

This serves as documentation for plugin authors."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db--extractors nil))
      ;; Step 1: Register the citation extractor with schema
      (vulpea-db-register-extractor
       (make-vulpea-extractor
        :name 'citations
        :version 1
        :priority 50
        ;; The extract-fn reads (vulpea-parse-ctx-ast ctx), so it
        ;; must declare it - undeclared extractors get a nil AST
        :requires-ast t
        :schema '((citations
                   [(note-id :not-null)
                    (citekey :not-null)]
                   (:primary-key [note-id citekey])
                   (:foreign-key [note-id] :references notes [id]
                    :on-delete :cascade)))
        :extract-fn #'vulpea-test--extract-citations))

      ;; Verify schema was created
      (should (vulpea-db--table-exists-p 'citations))

      ;; Step 2: Create a test note with citations
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: paper-id\n:END:\n#+TITLE: Research Paper\n\nThis work builds on [@smith2020] and [@jones2019].\n")))
        (unwind-protect
            (progn
              ;; Step 3: Update file (triggers extractor)
              (vulpea-db-update-file path)

              ;; Step 4: Verify citations were extracted and stored
              (let ((citations (emacsql (vulpea-db)
                                        [:select [citekey] :from citations
                                         :where (= note-id $s1)
                                         :order-by [(asc citekey)]]
                                        "paper-id")))
                (should (= (length citations) 2))
                (should (equal (caar citations) "jones2019"))
                (should (equal (caadr citations) "smith2020")))

              ;; Step 5: Query notes by citation (demonstrates plugin queries)
              (let* ((citing-notes
                      (emacsql (vulpea-db)
                               [:select [notes:id notes:title]
                                :from notes
                                :inner :join citations
                                :on (= notes:id citations:note-id)
                                :where (= citations:citekey $s1)]
                               "smith2020")))
                (should (= (length citing-notes) 1))
                (should (equal (caar citing-notes) "paper-id"))
                (should (equal (cadar citing-notes) "Research Paper"))))
          (delete-file path))))))

;;; Integration Tests

(ert-deftest vulpea-db-extract-update-file-basic ()
  "Test updating database from file."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test Note\n#+FILETAGS: :wine:\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)

            ;; Verify note in database
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [id title] :from notes
                                      :where (= id $s1)]
                                     "test-id"))))
              (should (equal (elt row 0) "test-id"))
              (should (equal (elt row 1) "Test Note")))

            ;; Verify tag in database
            (let ((tags (emacsql (vulpea-db)
                                 [:select [tag] :from tags
                                  :where (= note-id $s1)]
                                 "test-id")))
              (should (member '("wine") tags))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-update-file-with-headings ()
  "Test updating file with heading-level notes."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (let ((count (vulpea-db-update-file path)))
              (should (= count 2))  ; File + 1 heading

              ;; Verify both notes exist
              (should (emacsql (vulpea-db)
                               [:select * :from notes :where (= id $s1)]
                               "file-id"))
              (should (emacsql (vulpea-db)
                               [:select * :from notes :where (= id $s1)]
                               "heading-id"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-update-file-no-file-id ()
  "Test updating file without file-level ID indexes all headings.
Regression test for https://github.com/d12frosted/vulpea/issues/260."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 "#+TITLE: Testing File\n\n* First Heading\n:PROPERTIES:\n:ID: B691D184-1003-47E7-A3E3-FDE51AF99A07\n:END:\n\n* Second Heading\n:PROPERTIES:\n:ID: B7FB938B-02DA-489D-8AB9-4F3D23B1C5D1\n:END:\n")))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)

            ;; Verify both heading notes exist
            (let ((note1 (vulpea-db-get-by-id "B691D184-1003-47E7-A3E3-FDE51AF99A07"))
                  (note2 (vulpea-db-get-by-id "B7FB938B-02DA-489D-8AB9-4F3D23B1C5D1")))
              (should note1)
              (should note2)

              ;; Verify titles - first heading should be "First Heading",
              ;; not the file title "Testing File"
              (should (equal (vulpea-note-title note1) "First Heading"))
              (should (equal (vulpea-note-title note2) "Second Heading"))

              ;; Verify both are heading-level notes (level > 0)
              (should (= (vulpea-note-level note1) 1))
              (should (= (vulpea-note-level note2) 1))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-update-file-replaces-existing ()
  "Test updating file replaces existing notes."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 1\n")))
      (unwind-protect
          (progn
            ;; First update
            (vulpea-db-update-file path)
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [title] :from notes
                                      :where (= id $s1)]
                                     "test-id"))))
              (should (equal (elt row 0) "Version 1")))

            ;; Update file content
            (with-temp-file path
              (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 2\n"))

            ;; Second update
            (vulpea-db-update-file path)
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [title] :from notes
                                      :where (= id $s1)]
                                     "test-id"))))
              (should (equal (elt row 0) "Version 2"))))
        (delete-file path)))))

;;; Parse Granularity Tests

(defconst vulpea-db-extract-test--granularity-corpus
  ":PROPERTIES:
:ID: corpus-file-id
:ROAM_REFS: [[https://drawer.example.com][drawer link]]
:END:
#+TITLE: Title with [[id:title-target][title link]]
#+DESCRIPTION: keyword [[id:kw-target][kw link]]
#+FILETAGS: :corpus:
#+CATEGORY: shadowed-cat
#+CATEGORY: corpus-cat

Paragraph with [[id:para-target][bracket]], plain https://plain.example.com
and <https://angle.example.com> angle link.
A fuzzy [[Some Heading]] and a [[file:other.org::*Section][file search link]].
A nested description [[id:outer][desc with https://inner.example.com]].

- category :: wine
- link :: [[id:meta-target][meta desc]]
- multi :: value one
- multi :: *bold* value
- when :: <2026-08-01 sat 10:00>
- [[id:tag-target][tagged key]] :: tagged value

Inline markup hides links from org: ~[[id:in-code][code]]~ and
=[[id:in-verbatim][verb]]= and {{{m([[id:in-macro][arg]])}}} stay out.

| cell | [[id:table-target][table link]] |

Unbalanced [[bracket text that never closes

Followed by a real [[id:after-unbalanced][link after unbalanced]].

#+begin_src org
[[id:src-target][src link should NOT be indexed]]
#+end_src

#+begin_example
[[id:example-target][example link should NOT be indexed]]
#+end_example

# comment [[id:comment-target][comment link should NOT be indexed]]

#+begin_quote
Quote with [[id:quote-target][quote link]].
#+end_quote

#+begin_verse
Verse with [[id:verse-target][verse link]]
#+end_verse

: fixed-width [[id:fixed-target][fixed link NOT indexed]]

#+BEGIN: some-dblock
- [[id:dblock-target][dblock link NOT indexed]]
#+END:

#+RESULTS:
:RESULTS:
[[id:results-target][results link NOT indexed]]
:END:

* TODO [#A] Heading with [[id:h-title-target][h title link]] :htag:
SCHEDULED: <2026-08-01 Sat> DEADLINE: <2026-09-01 Tue>
:PROPERTIES:
:ID: corpus-heading-id
:CUSTOM: custom value
:CATEGORY: heading-cat
:END:
- rating :: 10

Heading body [[id:h-body-target][h body link]].

** Plain subheading without id
Sub body [[id:sub-target][sub link]] belongs to parent note.

* DONE Task heading
CLOSED: [2026-06-01 Mon 10:00]
:PROPERTIES:
:ID: corpus-task-id
:END:
:LOGBOOK:
- State \"DONE\"       from \"TODO\"       [2026-06-01 Mon 10:00]
:END:

Task body.
"
  "Adversarial org content exercising every extraction feature.")

(ert-deftest vulpea-db-extract-corpus-is-adversarial ()
  "Validate the corpus exercises what the equivalence test relies on.
Uses the object-granularity pipeline as reference: links in
paragraphs, tables, quotes, verses, and meta values are indexed;
links in src/example blocks, comments, fixed-width areas, property
drawers, non-title keywords, dynamic blocks, and babel results are
not."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--granularity-corpus)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (vulpea-db-parse-granularity 'object)
               (ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (dests (mapcar (lambda (l) (plist-get l :dest))
                              (plist-get file-node :links))))
          (dolist (dest '("para-target" "//plain.example.com"
                          "//angle.example.com" "meta-target"
                          "table-target" "quote-target" "verse-target"
                          "title-target" "outer" "after-unbalanced"))
            (should (member dest dests)))
          (dolist (dest '("src-target" "example-target" "comment-target"
                          "fixed-target" "kw-target" "//drawer.example.com"
                          "dblock-target" "results-target"
                          "//inner.example.com"
                          "in-code" "in-verbatim" "in-macro"))
            (should-not (member dest dests)))
          ;; Timestamp day names are normalized, as org interprets them
          (should (equal (cdr (assoc "when" (plist-get file-node :meta)))
                         '("<2026-08-01 Sat 10:00>"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-element-granularity-equivalence ()
  "Element-granularity parsing produces identical extraction output.
Parses the adversarial corpus with both granularities and requires
the file node and every heading node to be plist-equal.  This is the
contract that lets the cheaper element-granularity parse replace the
full object parse without a behavior change."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--granularity-corpus)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx-object (let ((vulpea-db-parse-granularity 'object))
                             (vulpea-db--parse-file path)))
               (ctx-element (let ((vulpea-db-parse-granularity 'element))
                              (vulpea-db--parse-file path))))
          (should (equal (vulpea-parse-ctx-file-node ctx-object)
                         (vulpea-parse-ctx-file-node ctx-element)))
          (should (equal (length (vulpea-parse-ctx-heading-nodes ctx-object))
                         (length (vulpea-parse-ctx-heading-nodes ctx-element))))
          (cl-loop for obj-node in (vulpea-parse-ctx-heading-nodes ctx-object)
                   for el-node in (vulpea-parse-ctx-heading-nodes ctx-element)
                   do (should (equal obj-node el-node))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-region-links-skips-link-free-text ()
  "Text that cannot hold a link costs no link or markup scan.
Every link org recognizes contains \"[[\" or a \"TYPE:\" colon, so a
region with neither is skipped before the link regexp and the
verbatim/macro exclusion scan run.  A region with a candidate still
gets both, and its links come out as before."
  (dolist (plain '(t nil))
    (let ((vulpea-db-index-plain-links plain)
          (exclusion-scans 0))
      (cl-letf* ((orig (symbol-function 'vulpea-db--region-link-exclusions))
                 ((symbol-function 'vulpea-db--region-link-exclusions)
                  (lambda (start end)
                    (cl-incf exclusion-scans)
                    (funcall orig start end))))
        (with-temp-buffer
          (org-mode)
          (insert "Plain words, *bold* and =verbatim= text only.\n")
          (let (links)
            (vulpea-db--region-links (point-min) (point-max)
                                     (lambda (l) (push l links)))
            (should-not links)
            (should (= exclusion-scans 0)))
          (erase-buffer)
          (insert "See [[id:target][desc]] and =[[id:hidden]]= here.\n")
          (let (links)
            (vulpea-db--region-links (point-min) (point-max)
                                     (lambda (l) (push l links)))
            (should (equal (mapcar (lambda (l) (plist-get l :dest)) links)
                           '("target")))
            (should (= exclusion-scans 1))))))))

(ert-deftest vulpea-db-extract-bracket-only-links ()
  "With `vulpea-db-index-plain-links' nil, only bracket links index.
Plain (https://...) and angle (<https://...>) links disappear from
the corpus output while every bracketed link stays, and both
granularities agree on that reduced output."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--granularity-corpus))
        (vulpea-db-index-plain-links nil))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx-object (let ((vulpea-db-parse-granularity 'object))
                             (vulpea-db--parse-file path)))
               (ctx-element (let ((vulpea-db-parse-granularity 'element))
                              (vulpea-db--parse-file path)))
               (node (vulpea-parse-ctx-file-node ctx-element))
               (dests (mapcar (lambda (l) (plist-get l :dest))
                              (plist-get node :links))))
          ;; Bracketed links stay
          (dolist (dest '("title-target" "para-target" "meta-target"
                          "table-target" "quote-target" "verse-target"
                          "after-unbalanced" "outer" "Some Heading"
                          "other.org"))
            (should (member dest dests)))
          ;; Plain and angle links are gone
          (dolist (dest '("//plain.example.com" "//angle.example.com"))
            (should-not (member dest dests)))
          ;; Both granularities agree on the reduced output
          (should (equal (vulpea-parse-ctx-file-node ctx-object)
                         (vulpea-parse-ctx-file-node ctx-element)))
          (cl-loop for obj-node in (vulpea-parse-ctx-heading-nodes ctx-object)
                   for el-node in (vulpea-parse-ctx-heading-nodes ctx-element)
                   do (should (equal obj-node el-node))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-element-granularity-equivalence-single-temp-buffer ()
  "Granularity equivalence also holds under \\='single-temp-buffer.
That parse method reuses one buffer and never re-runs `org-mode',
so buffer-state assumptions of the element-granularity link scan and
the attach-dir buffer scan get no per-file re-initialization to hide
behind."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--granularity-corpus))
        (vulpea-db-parse-method 'single-temp-buffer))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx-object (let ((vulpea-db-parse-granularity 'object))
                             (vulpea-db--parse-file path)))
               (ctx-element (let ((vulpea-db-parse-granularity 'element))
                              (vulpea-db--parse-file path))))
          (should (equal (vulpea-parse-ctx-file-node ctx-object)
                         (vulpea-parse-ctx-file-node ctx-element)))
          (cl-loop for obj-node in (vulpea-parse-ctx-heading-nodes ctx-object)
                   for el-node in (vulpea-parse-ctx-heading-nodes ctx-element)
                   do (should (equal obj-node el-node))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-single-temp-buffer-no-state-leak ()
  "Reused parse buffer must not leak one file's state into the next.
Parses a DIR- and link-heavy file, then a plain file, in
\\='single-temp-buffer mode: the plain file must take the ID-derived
attach-dir fast path (previous file's DIR property must not linger)
and carry none of the previous file's links or meta."
  (let ((rich (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: rich-id\n:DIR: /abs/rich/attachments\n:END:\n#+TITLE: Rich\n\nBody [[id:rich-target][rich link]].\n\n- key :: value\n"))
        (plain (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: plain-id\n:END:\n#+TITLE: Plain\n\nNo links here.\n"))
        (vulpea-db-parse-method 'single-temp-buffer))
    (unwind-protect
        (progn
          ;; Parse the rich file first to poison the reused buffer
          (let ((node (vulpea-parse-ctx-file-node (vulpea-db--parse-file rich))))
            (should (equal (plist-get node :attach-dir) "/abs/rich/attachments"))
            (should (equal (mapcar (lambda (l) (plist-get l :dest))
                                   (plist-get node :links))
                           '("rich-target")))
            (should (equal (plist-get node :meta) '(("key" "value")))))
          ;; The plain file parsed right after must be unaffected
          (let ((node (vulpea-parse-ctx-file-node (vulpea-db--parse-file plain))))
            (require 'org-attach)
            (should (equal (plist-get node :attach-dir)
                           (let ((default-directory (file-name-directory plain)))
                             (org-attach-dir-from-id "plain-id" 'existing))))
            (should (null (plist-get node :links)))
            (should (null (plist-get node :meta)))))
      (delete-file rich)
      (delete-file plain))))

;;; Org-id Registration Tests

(ert-deftest vulpea-db-extract-registers-ids-with-org-id ()
  "Indexing a file registers every note ID in `org-id-locations'.
Locks the org-id contract: after an update, each ID maps to the
file's abbreviated path and the file is listed in `org-id-files',
exactly as per-ID `org-id-add-location' calls would have done."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: org-id-file-id\n:END:\n#+TITLE: F\n\n* H\n:PROPERTIES:\n:ID: org-id-heading-id\n:END:\n")))
        (unwind-protect
            (let ((vulpea-db-index-heading-level t))
              (vulpea-db-update-file path)
              (let ((afile (abbreviate-file-name path)))
                (should (equal (gethash "org-id-file-id" org-id-locations) afile))
                (should (equal (gethash "org-id-heading-id" org-id-locations) afile))
                (should (member afile org-id-files))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-no-org-id-registration-when-tracking-off ()
  "With `org-id-track-globally' nil, indexing must not touch org-id."
  (let ((org-id-track-globally nil)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: no-track-id\n:END:\n#+TITLE: F\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (should (zerop (hash-table-count org-id-locations)))
              (should (null org-id-files)))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-org-id-registration-learns-loaded-files ()
  "Registration takes `org-id-files' as org loaded it, without scanning it.
`org-id-locations-load' fills `org-id-files' with every known path
before vulpea registers anything, so the session shadow starts empty
while the list does not.  Registering a path already on that list
must not push it again, and registering a new one must append it."
  (let* ((org-id-track-globally t)
         (org-id-locations (make-hash-table :test #'equal))
         (loaded (mapcar (lambda (i) (format "~/vault/loaded-%d.org" i))
                         (number-sequence 1 5)))
         (org-id-files (copy-sequence loaded))
         (vulpea-db--org-id-files-seen (make-hash-table :test #'equal)))
    ;; A path org already listed: registered, not pushed twice.
    (vulpea-db--register-id-locations
     '("loaded-3-id") (expand-file-name "~/vault/loaded-3.org"))
    (should (equal (gethash "loaded-3-id" org-id-locations)
                   "~/vault/loaded-3.org"))
    (should (= (length org-id-files) 5))
    ;; A new path: appended once.
    (vulpea-db--register-id-locations
     '("new-id") (expand-file-name "~/vault/new.org"))
    (vulpea-db--register-id-locations
     '("new-id") (expand-file-name "~/vault/new.org"))
    (should (= (length org-id-files) 6))
    (should (member "~/vault/new.org" org-id-files))
    ;; The shadow now knows every listed path, loaded ones included.
    (dolist (f org-id-files)
      (should (gethash f vulpea-db--org-id-files-seen)))))

(defun vulpea-test--org-id-scan-interrupted-by (where fn)
  "Run `org-id-update-id-locations' over two notes, calling FN inside.
FN runs the way a timer or a process filter does when the scan waits
on something.  WHERE is `prelude' for the start of the scan, while
`org-id-locations' still holds the old table, or N to run right
before org reads the Nth file: nil before the first, the alist of
what was found so far before the second.  Returns the two scanned
paths, as true names, the way org registers them."
  (let* ((a (file-truename
             (vulpea-test--create-temp-org-file
              ":PROPERTIES:\n:ID: scan-a\n:END:\n#+TITLE: A\n")))
         (b (file-truename
             (vulpea-test--create-temp-org-file
              ":PROPERTIES:\n:ID: scan-b\n:END:\n#+TITLE: B\n")))
         (org-agenda-files nil)
         (org-id-extra-files (list a b))
         (calls 0)
         (target (if (eq where 'prelude) 'org-agenda-files
                   'insert-file-contents))
         (nth (if (eq where 'prelude) 1 where))
         (hook (lambda (&rest _)
                 (when (= (cl-incf calls) nth)
                   (funcall fn)))))
    (advice-add target :before hook)
    (unwind-protect
        (org-id-update-id-locations nil t)
      (advice-remove target hook))
    (list a b)))

(defmacro vulpea-test--with-org-id-sandbox (&rest body)
  "Run BODY with org-id state of its own and a scratch locations file."
  (declare (indent 0))
  `(let* ((locations-file (make-temp-file "vulpea-org-id-"))
          (org-id-track-globally t)
          (org-id-locations-file locations-file)
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil)
          (org-id--locations-checksum nil)
          (vulpea-db--org-id-files-seen (make-hash-table :test #'equal))
          (vulpea-db--org-id-pending nil))
     (unwind-protect
         (progn ,@body)
       (delete-file locations-file))))

(ert-deftest vulpea-db-extract-org-id-registration-waits-for-org-scan ()
  "Registering ids while org scans for them leaves the scan intact.
`org-id-update-id-locations' rebuilds `org-id-locations' as an alist
and converts it to a hash table at the end.  Making it a hash table
earlier, or loading it from disk while the scan has it set to nil,
let org push onto the table, which broke the scan and every
registration after it with =Wrong type argument: listp= (vulpea#583).
Writing into the old table before org resets it was lost.  The
registration is applied as soon as the scan returns."
  (dolist (where '(prelude 1 2))
    (vulpea-test--with-org-id-sandbox
      (let* ((late (expand-file-name "late.org" temporary-file-directory))
             (files (vulpea-test--org-id-scan-interrupted-by
                     where (lambda ()
                             (vulpea-db--register-id-locations
                              '("late-id") late)))))
        (unwind-protect
            (progn
              (should (hash-table-p org-id-locations))
              (should (equal (gethash "scan-a" org-id-locations)
                             (abbreviate-file-name (nth 0 files))))
              (should (equal (gethash "scan-b" org-id-locations)
                             (abbreviate-file-name (nth 1 files))))
              (should (equal (gethash "late-id" org-id-locations)
                             (abbreviate-file-name late)))
              (should (member (abbreviate-file-name late) org-id-files))
              (should (= (length org-id-files) 3))
              (should-not vulpea-db--org-id-pending))
          (mapc #'delete-file files))))))

(ert-deftest vulpea-db-extract-org-id-unregistration-waits-for-org-scan ()
  "Dropping ids while org scans for them leaves the scan intact.
Held changes apply in order, so ids registered and then dropped during
the scan end up unregistered, and the ids of a file org had already
read when its note was deleted are dropped once the scan returns."
  (dolist (where '(prelude 1 2))
    (vulpea-test--with-org-id-sandbox
      (let* ((gone (expand-file-name "gone.org" temporary-file-directory))
             (files (vulpea-test--org-id-scan-interrupted-by
                     where (lambda ()
                             (vulpea-db--register-id-locations
                              '("gone-id" "kept-id") gone)
                             (vulpea-db--unregister-id-locations
                              '("gone-id") gone)))))
        (unwind-protect
            (progn
              (should (hash-table-p org-id-locations))
              (should (gethash "scan-a" org-id-locations))
              (should (gethash "scan-b" org-id-locations))
              (should-not (gethash "gone-id" org-id-locations))
              (should (equal (gethash "kept-id" org-id-locations)
                             (abbreviate-file-name gone))))
          (mapc #'delete-file files)))))
  (vulpea-test--with-org-id-sandbox
    (let ((files (vulpea-test--org-id-scan-interrupted-by
                  2 (lambda ()
                      ;; Org read the first file already.
                      (vulpea-db--unregister-id-locations
                       '("scan-a") (car org-id-extra-files))))))
      (unwind-protect
          (progn
            (should-not (gethash "scan-a" org-id-locations))
            (should (gethash "scan-b" org-id-locations)))
        (mapc #'delete-file files)))))

(ert-deftest vulpea-db-extract-org-id-registration-converts-left-alist ()
  "An alist left by a scan that did not finish is converted.
A quit or an error inside `org-id-update-id-locations' leaves
`org-id-locations' as the alist it was building.  With no scan
running, nothing else will convert it, so registration does."
  (vulpea-test--with-org-id-sandbox
    (setq org-id-locations (list (list "~/vault/old.org" "old-id")))
    (vulpea-db--register-id-locations
     '("new-id") (expand-file-name "~/vault/new.org"))
    (should (hash-table-p org-id-locations))
    (should (equal (gethash "old-id" org-id-locations) "~/vault/old.org"))
    (should (equal (gethash "new-id" org-id-locations) "~/vault/new.org"))))

(ert-deftest vulpea-db-extract-org-id-abbreviation-matches-org ()
  "The per-directory abbreviation spells a path exactly as org does.
`org-id' stores the `abbreviate-file-name' form and vulpea must store
the same string, whether the directory was seen before or not, and
whether `directory-abbrev-alist' changed since it was cached."
  (let* ((vulpea-db--org-id-abbrev-cache (make-hash-table :test #'equal))
         (vulpea-db--org-id-abbrev-key nil)
         (home (expand-file-name "~/"))
         (nested (concat home "vault/a/b.org")))
    (dolist (path (list (concat home "note.org")
                        nested
                        (concat home "vault/a/c.org")
                        "/tmp/elsewhere/x.org"
                        (concat home "vault/")))
      (should (equal (vulpea-db--org-id-abbreviate path)
                     (abbreviate-file-name path)))
      ;; Second call is served from the cache and still agrees.
      (should (equal (vulpea-db--org-id-abbreviate path)
                     (abbreviate-file-name path))))
    ;; A changed `directory-abbrev-alist' is honored, not served stale.
    (let ((directory-abbrev-alist
           (list (cons (concat "\\`" (regexp-quote (concat home "vault/")))
                       "/v/"))))
      (should (equal (vulpea-db--org-id-abbreviate nested) "/v/a/b.org"))
      (should (equal (vulpea-db--org-id-abbreviate nested)
                     (abbreviate-file-name nested))))
    (should (equal (vulpea-db--org-id-abbreviate nested)
                   (abbreviate-file-name nested)))))

(ert-deftest vulpea-db-extract-org-id-registration-is-linear-in-files ()
  "Registering many files stays linear when `org-id-files' is large.
A fresh session has a loaded `org-id-files' and an empty shadow; a
membership scan of the list per registered file would make a full
rebuild quadratic (minutes at 100k files).  Sized so that the
quadratic path takes several times the bound on any machine."
  (let* ((n 20000)
         (org-id-track-globally t)
         (org-id-locations (make-hash-table :test #'equal))
         (org-id-files (mapcar (lambda (i) (format "~/vault/old/note-%06d.org" i))
                               (number-sequence 1 n)))
         (vulpea-db--org-id-files-seen (make-hash-table :test #'equal))
         (paths (mapcar (lambda (i) (expand-file-name
                                     (format "~/vault/new/note-%06d.org" i)))
                        (number-sequence 1 n)))
         (start (float-time)))
    (dolist (path paths)
      (vulpea-db--register-id-locations (list (concat "id-" path)) path))
    (should (< (- (float-time) start) 4.0))
    (should (= (length org-id-files) (* 2 n)))
    (should (= (hash-table-count org-id-locations) n))))

(ert-deftest vulpea-db-extract-id-difference ()
  "Ids of PREVIOUS missing from CURRENT, in PREVIOUS order."
  (should (equal (vulpea-db--id-difference '("a" "b" "c" "d") '("d" "b" "x"))
                 '("a" "c")))
  (should (equal (vulpea-db--id-difference '("a" "b") nil) '("a" "b")))
  (should-not (vulpea-db--id-difference nil '("a")))
  (should-not (vulpea-db--id-difference '("a" "b") '("b" "a")))
  ;; Ids are compared by content, not identity: the previous ids come
  ;; from the database and the current ones from a fresh parse.
  (should-not (vulpea-db--id-difference (list (copy-sequence "a"))
                                        (list (copy-sequence "a")))))

(ert-deftest vulpea-db-extract-id-difference-is-linear ()
  "Diffing the ids of a large file stays linear.
Re-indexing a file compares the ids it held against the ids the new
parse found; a membership scan per id made saving a 100MB file with
36k notes take minutes.  Sized so that the quadratic path takes
several times the bound on any machine."
  (let* ((n 40000)
         (previous (mapcar (lambda (i) (format "%08x-0000-4000-8000-%012d" i i))
                           (number-sequence 1 n)))
         ;; Same ids as fresh strings, in the opposite order, minus
         ;; every tenth one.
         (current (seq-remove #'null
                              (seq-map-indexed
                               (lambda (id i)
                                 (unless (zerop (% i 10)) (copy-sequence id)))
                               (reverse previous))))
         (start (float-time))
         (released (vulpea-db--id-difference previous current)))
    (should (< (- (float-time) start) 2.0))
    (should (= (length released) (/ n 10)))))

(ert-deftest vulpea-db-extract-unregisters-released-ids-with-org-id ()
  "An id a re-parse no longer finds is dropped from `org-id-locations'.
The heading is deleted from a file that stays tracked; its id must
leave the table while the file-level id stays registered."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil)
        (vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: released-file-id\n:END:\n#+TITLE: F\n\n* H\n:PROPERTIES:\n:ID: released-heading-id\n:END:\n")))
        (unwind-protect
            (let ((afile (abbreviate-file-name path)))
              (vulpea-db-update-file path)
              (should (equal (gethash "released-heading-id" org-id-locations) afile))
              (with-temp-file path
                (insert ":PROPERTIES:\n:ID: released-file-id\n:END:\n#+TITLE: F\n"))
              (vulpea-db-update-file path)
              (should-not (gethash "released-heading-id" org-id-locations))
              (should (equal (gethash "released-file-id" org-id-locations) afile)))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-unregister-keeps-refiled-id ()
  "Releasing an id leaves a registration that names another file.
A heading refiled from A to B: when B is indexed first, the id is
registered at B; re-indexing A then releases it, and that must not
erase the newer registration."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil)
        (vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((a (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: refile-a\n:END:\n#+TITLE: A\n\n* H\n:PROPERTIES:\n:ID: refile-heading\n:END:\n"))
            (b (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: refile-b\n:END:\n#+TITLE: B\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file a)
              (vulpea-db-update-file b)
              (with-temp-file b
                (insert ":PROPERTIES:\n:ID: refile-b\n:END:\n#+TITLE: B\n\n* H\n:PROPERTIES:\n:ID: refile-heading\n:END:\n"))
              (with-temp-file a
                (insert ":PROPERTIES:\n:ID: refile-a\n:END:\n#+TITLE: A\n"))
              (vulpea-db-update-file b)
              (vulpea-db-update-file a)
              (should (equal (gethash "refile-heading" org-id-locations)
                             (abbreviate-file-name b))))
          (delete-file a)
          (delete-file b))))))

(ert-deftest vulpea-db-extract-forget-file-unregisters-ids ()
  "Forgetting a file drops its ids from `org-id-locations' and no others."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((gone (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: forget-gone\n:END:\n#+TITLE: Gone\n"))
            (kept (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: forget-kept\n:END:\n#+TITLE: Kept\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file gone)
              (vulpea-db-update-file kept)
              (delete-file gone)
              (vulpea-db--forget-file gone)
              (should-not (gethash "forget-gone" org-id-locations))
              (should (equal (gethash "forget-kept" org-id-locations)
                             (abbreviate-file-name kept))))
          (when (file-exists-p gone) (delete-file gone))
          (delete-file kept))))))

;;; Content Hash Tests

(ert-deftest vulpea-db-extract-hash-matches-string-hash ()
  "Parse ctx hash equals the sha256 of the file content as a string.
Locks compatibility with hashes stored in existing databases (computed
via `buffer-string'), so a hash implementation change cannot silently
force a full re-index or, worse, miss real changes."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: hash-id\n:END:\n#+TITLE: Ünïcode — привіт 🦊\n\nBody with ünïcode and\ttabs.\n")))
    (unwind-protect
        (let ((ctx (vulpea-db--parse-file path)))
          (should (equal (vulpea-parse-ctx-hash ctx)
                         (with-temp-buffer
                           (insert-file-contents path)
                           (secure-hash 'sha256 (buffer-string))))))
      (delete-file path))))

;;; Attachment Directory Tests

(ert-deftest vulpea-db-extract-attach-dir-file-level ()
  "Test ATTACH_DIR property extraction at file level."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-with-attachments\n:ATTACH_DIR: data/attachments/file-id\n:END:\n#+TITLE: File With Attachments\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :attach-dir) "data/attachments/file-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-heading-level ()
  "Test ATTACH_DIR property extraction at heading level."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: heading-with-attachments\n:ATTACH_DIR: data/attachments/heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :attach-dir) "data/attachments/heading-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-defaults-to-id-derived ()
  "Without DIR/ATTACH_DIR properties, attach-dir derives from the ID.
Locks equivalence with `org-attach-dir': for a note carrying only an
ID, the attachment directory is what `org-attach-dir-from-id'
computes for that ID relative to the note's file."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: plain-file-id\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: plain-heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-node (car (vulpea-parse-ctx-heading-nodes ctx)))
               (default-directory (file-name-directory path)))
          (require 'org-attach)
          (should (equal (plist-get file-node :attach-dir)
                         (org-attach-dir-from-id "plain-file-id" 'existing)))
          (should (equal (plist-get heading-node :attach-dir)
                         (org-attach-dir-from-id "plain-heading-id" 'existing))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-no-root-skips-fs ()
  "Without an attachment root on disk, no candidate directory is checked.
With the default id-to-path functions every candidate lives under
`org-attach-id-dir' (or org's data/ fallback); when neither exists,
`org-attach-dir-from-id' can only return its first candidate, so
extraction computes that without a filesystem check per note."
  (let* ((dir (make-temp-file "vulpea-attach-" t))
         (path (expand-file-name "note.org" dir))
         (checked nil))
    (write-region ":PROPERTIES:\n:ID: root-file-id\n:END:\n#+TITLE: File\n\n* A\n:PROPERTIES:\n:ID: root-heading-a\n:END:\n* B\n:PROPERTIES:\n:ID: root-heading-b\n:END:\n"
                  nil path nil 'silent)
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (cl-letf* ((orig (symbol-function 'file-directory-p))
                               ((symbol-function 'file-directory-p)
                                (lambda (file)
                                  (push file checked)
                                  (funcall orig file))))
                      (vulpea-db--parse-file path)))
               (default-directory (file-name-directory path)))
          (require 'org-attach)
          (dolist (node (cons (vulpea-parse-ctx-file-node ctx)
                              (vulpea-parse-ctx-heading-nodes ctx)))
            (should (equal (plist-get node :attach-dir)
                           (org-attach-dir-from-id (plist-get node :id)
                                                   'existing))))
          (should-not (seq-find (lambda (file) (string-match-p "root-" file))
                                checked)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-extract-attach-dir-existing-candidate-wins ()
  "An existing attachment directory is found, not just the first guess.
When the root exists, candidates are checked on disk as org does: a
directory matching the second id-to-path function beats the first
function's (missing) one."
  (let* ((dir (make-temp-file "vulpea-attach-" t))
         (path (expand-file-name "note.org" dir))
         ;; org-attach-id-ts-folder-format, the second default function
         (existing (expand-file-name "data/202609/23T101010" dir)))
    (write-region "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: 20260923T101010\n:END:\n"
                  nil path nil 'silent)
    (make-directory existing t)
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir) existing)))
      (delete-directory dir t))))

(defvar org-attach-id-dir)

(ert-deftest vulpea-db-extract-attach-dir-default-root-fallback ()
  "A custom root that is missing still leaves org's data/ fallback.
org checks candidates under data/ too when `org-attach-id-dir' points
elsewhere, so a missing custom root alone does not skip the check."
  (let* ((dir (make-temp-file "vulpea-attach-" t))
         (path (expand-file-name "note.org" dir))
         (org-attach-id-dir "attachments/")
         ;; org-attach-id-uuid-folder-format under the fallback root
         (existing (expand-file-name "data/fa/llback-id" dir)))
    (write-region "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: fallback-id\n:END:\n"
                  nil path nil 'silent)
    (make-directory existing t)
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir) existing)))
      (delete-directory dir t))))

(defvar org-attach-id-to-path-function-list)

(ert-deftest vulpea-db-extract-attach-dir-custom-function-checks-fs ()
  "Custom id-to-path functions keep the filesystem check.
They may place candidates outside the attachment root, so a missing
root proves nothing about them."
  (let* ((target (make-temp-file "vulpea-attach-" t))
         (org-attach-id-to-path-function-list
          (list (lambda (_id) (expand-file-name "missing" target))
                (lambda (_id) target)))
         (path (vulpea-test--create-temp-org-file
                "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: custom-fn-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir) target)))
      (delete-directory target t)
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-dir-property ()
  "The modern DIR property sets attach-dir, same as ATTACH_DIR."
  (let ((path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: dir-heading-id\n:DIR: /abs/attachments/dir\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir)
                         "/abs/attachments/dir")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-inherited-dir ()
  "A parent heading's DIR is inherited when property inheritance is on."
  (let ((org-use-property-inheritance t)
        (path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* Parent\n:PROPERTIES:\n:DIR: /abs/parent/attachments\n:END:\n** Child\n:PROPERTIES:\n:ID: child-heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir)
                         "/abs/parent/attachments")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-file-property-keyword ()
  "A file-wide #+PROPERTY: DIR keyword sets attach-dir when inherited."
  (let ((org-use-property-inheritance t)
        (path (vulpea-test--create-temp-org-file
               "#+PROPERTY: DIR /abs/keyword/attachments\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: kw-heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :attach-dir)
                         "/abs/keyword/attachments")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-round-trip ()
  "Test attach-dir full round-trip: extract → database → query."
  (let* ((temp-db-file (make-temp-file "vulpea-test-" nil ".db"))
         (vulpea-db-location temp-db-file)
         (vulpea-db--connection nil)
         (path (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: note-with-attach\n:ATTACH_DIR: /path/to/attachments\n:END:\n#+TITLE: Note With Attachments\n")))
    (unwind-protect
        (progn
          (vulpea-db)
          (vulpea-db-update-file path)
          (let ((note (vulpea-db-get-by-id "note-with-attach")))
            (should (equal (vulpea-note-attach-dir note) "/path/to/attachments"))))
      (when vulpea-db--connection
        (vulpea-db-close))
      (when (file-exists-p temp-db-file)
        (delete-file temp-db-file))
      (delete-file path))))

;;; Archive Exclusion Tests

(ert-deftest vulpea-db-extract-archive-file-by-tag ()
  "Test file-level node with archive tag is excluded."
  (let ((org-archive-tag "Archive")
        (vulpea-db-exclude-archived t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: archived-file\n:END:\n#+TITLE: Archived File\n#+FILETAGS: :Archive:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (null node)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-file-by-property ()
  "Test file-level node with ARCHIVE_TIME property is excluded."
  (let ((vulpea-db-exclude-archived t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: archived-file\n:ARCHIVE_TIME: 2025-12-07 Sun 11:30\n:END:\n#+TITLE: Archived File\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (null node)))
      (delete-file path))))

;;; Attachment root set to nil

(ert-deftest vulpea-db-extract-attach-dir-nil-root ()
  "A nil `org-attach-id-dir' means no attach dir, not a failed file.
Doom Emacs keeps it nil until org-attach is loaded.  See issue #498."
  (let ((org-attach-id-dir nil)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: nil-root-file\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: nil-root-heading\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (nodes (cons (vulpea-parse-ctx-file-node ctx)
                            (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (mapcar (lambda (node) (plist-get node :id)) nodes)
                         '("nil-root-file" "nil-root-heading")))
          (dolist (node nodes)
            (should-not (plist-get node :attach-dir))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-attach-dir-nil-root-keeps-dir-property ()
  "With a nil `org-attach-id-dir' an explicit DIR still counts.
The other notes of the same file have only their ID, which gives no
directory."
  (let ((org-attach-id-dir nil)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               "#+TITLE: File\n\n* With dir\n:PROPERTIES:\n:ID: nil-root-dir\n:DIR: /abs/files\n:END:\n\n* Without\n:PROPERTIES:\n:ID: nil-root-plain\n:END:\n")))
    (unwind-protect
        (let ((nodes (vulpea-parse-ctx-heading-nodes
                      (vulpea-db--parse-file path))))
          (should (equal (mapcar (lambda (node)
                                   (cons (plist-get node :id)
                                         (plist-get node :attach-dir)))
                                 nodes)
                         '(("nil-root-dir" . "/abs/files")
                           ("nil-root-plain")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-heading-direct-tag ()
  "Test heading with direct archive tag is excluded."
  (let ((org-archive-tag "Archive")
        (vulpea-db-exclude-archived t)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Normal Heading\n:PROPERTIES:\n:ID: normal-id\n:END:\n\n* Archived Heading :Archive:\n:PROPERTIES:\n:ID: archived-id\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "normal-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-heading-inherited-tag ()
  "Test heading with inherited archive tag is excluded."
  (let ((org-archive-tag "Archive")
        (vulpea-db-exclude-archived t)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Normal Heading\n:PROPERTIES:\n:ID: normal-id\n:END:\n\n* Archive :Archive:\n\n** Nested Archived Heading\n:PROPERTIES:\n:ID: nested-archived-id\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          ;; Only normal-id should be present, nested-archived-id excluded
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "normal-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-heading-by-property ()
  "Test heading with ARCHIVE_TIME property is excluded."
  (let ((vulpea-db-exclude-archived t)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Normal Heading\n:PROPERTIES:\n:ID: normal-id\n:END:\n\n* Archived Heading\n:PROPERTIES:\n:ID: archived-id\n:ARCHIVE_TIME: 2025-12-07 Sun 11:30\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          (should (= (length nodes) 1))
          (should (equal (plist-get (car nodes) :id) "normal-id")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-heading-filetag ()
  "Test heading is excluded when file has archive filetag."
  (let ((org-archive-tag "Archive")
        (vulpea-db-exclude-archived t)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n#+FILETAGS: :Archive:\n\n* Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx)))
          ;; Both file and heading should be excluded
          (should (null file-node))
          (should (null heading-nodes)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-archive-disabled ()
  "Test archived entries are included when exclusion is disabled."
  (let ((org-archive-tag "Archive")
        (vulpea-db-exclude-archived nil)
        (vulpea-db-index-heading-level t)
        (path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n#+FILETAGS: :Archive:\n\n* Archived Heading :Archive:\n:PROPERTIES:\n:ID: archived-id\n:ARCHIVE_TIME: 2025-12-07 Sun 11:30\n:END:\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx)))
          ;; Both should be present when exclusion is disabled
          (should file-node)
          (should (= (length heading-nodes) 1)))
      (delete-file path))))

;;; Created-At Extraction Tests

(ert-deftest vulpea-db-extract-created-at-from-property ()
  "Test created-at is populated from CREATED property."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: note-with-created\n:CREATED: [2025-12-08 Sun 14:30]\n:END:\n#+TITLE: Note With Created\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            ;; Verify created-at was stored
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [created-at] :from notes
                                      :where (= id $s1)]
                                     "note-with-created"))))
              (should row)
              (should (equal (car row) "2025-12-08"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-created-at-iso-format ()
  "Test created-at extraction from ISO date format."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: note-iso-date\n:CREATED: 2025-12-08\n:END:\n#+TITLE: Note ISO Date\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [created-at] :from notes
                                      :where (= id $s1)]
                                     "note-iso-date"))))
              (should row)
              (should (equal (car row) "2025-12-08"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-created-at-heading-level ()
  "Test created-at extraction at heading level."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: heading-with-created\n:CREATED: [2025-12-09]\n:END:\n")))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [created-at] :from notes
                                      :where (= id $s1)]
                                     "heading-with-created"))))
              (should row)
              (should (equal (car row) "2025-12-09"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-created-at-missing ()
  "Test created-at is null when CREATED property is missing."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: note-no-created\n:END:\n#+TITLE: Note Without Created\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [created-at] :from notes
                                      :where (= id $s1)]
                                     "note-no-created"))))
              (should row)
              (should (null (car row)))))
        (delete-file path)))))

;;; File-Title Tests

(ert-deftest vulpea-db-extract-file-title-file-level ()
  "Test file-level note has file-title equal to its title."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: My File Title\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :title) "My File Title"))
          (should (equal (plist-get node :file-title) "My File Title")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-heading-level ()
  "Test heading-level note has file-title from file."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: Parent File\n\n* Child Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :title) "Child Heading"))
          (should (equal (plist-get node :file-title) "Parent File")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-fallback-to-filename ()
  "Test file-title falls back to filename when no #+TITLE."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n\n* Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (file-node (vulpea-parse-ctx-file-node ctx))
               (heading-nodes (vulpea-parse-ctx-heading-nodes ctx))
               (expected-title (file-name-base path)))
          ;; File-level note should use filename as title and file-title
          (should (equal (plist-get file-node :title) expected-title))
          (should (equal (plist-get file-node :file-title) expected-title))
          ;; Heading-level note should have file-title from filename
          (should (equal (plist-get (car heading-nodes) :file-title) expected-title)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-round-trip ()
  "Test file-title survives database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: Parent File\n\n* Child Heading\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)
            ;; Check file-level note
            (let ((file-note (vulpea-db-get-by-id "file-id")))
              (should (equal (vulpea-note-title file-note) "Parent File"))
              (should (equal (vulpea-note-file-title file-note) "Parent File")))
            ;; Check heading-level note
            (let ((heading-note (vulpea-db-get-by-id "heading-id")))
              (should (equal (vulpea-note-title heading-note) "Child Heading"))
              (should (equal (vulpea-note-file-title heading-note) "Parent File"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-file-title-nested-headings ()
  "Test file-title is consistent for deeply nested headings."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: Root File\n\n* Level 1\n:PROPERTIES:\n:ID: level1-id\n:END:\n\n** Level 2\n:PROPERTIES:\n:ID: level2-id\n:END:\n\n*** Level 3\n:PROPERTIES:\n:ID: level3-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx)))
          ;; All heading nodes should have the same file-title
          (should (= (length nodes) 3))
          (dolist (node nodes)
            (should (equal (plist-get node :file-title) "Root File"))))
      (delete-file path))))

;;; Properties Table Tests

(ert-deftest vulpea-db-extract-properties-table-populated ()
  "Test properties table is populated during extraction."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: note-with-props\n:CREATED: [2025-12-08]\n:CATEGORY: journal\n:END:\n#+TITLE: Note With Properties\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            ;; Verify properties were stored in normalized table
            (let ((props (emacsql (vulpea-db)
                                  [:select [key value] :from properties
                                   :where (= note-id $s1)
                                   :order-by [(asc key)]]
                                  "note-with-props")))
              (should (>= (length props) 2))
              (should (member '("CATEGORY" "journal") props))
              (should (member '("CREATED" "[2025-12-08]") props))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-properties-table-heading ()
  "Test properties table is populated for headings."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: heading-props\n:CUSTOM_PROP: custom-value\n:END:\n")))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)
            (let ((props (emacsql (vulpea-db)
                                  [:select [key value] :from properties
                                   :where (= note-id $s1)]
                                  "heading-props")))
              (should props)
              (should (member '("CUSTOM_PROP" "custom-value") props))))
        (delete-file path)))))

;;; Category Resolution Tests
;; https://github.com/d12frosted/vulpea/issues/389
;;
;; Categories mirror org's own resolution order per entry: own drawer
;; property, ancestor drawers, file-level drawer, last #+CATEGORY
;; keyword in the file, buffer-local `org-category', file base name.

(ert-deftest vulpea-db-extract-category-from-file-drawer ()
  "File-level CATEGORY drawer property resolves the file note's category."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-drawer-id\n:CATEGORY: from-drawer\n:END:\n#+TITLE: Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :category) "from-drawer"))
          ;; The drawer property stays literal property content
          (should (equal (cdr (assoc "CATEGORY" (plist-get node :properties)))
                         "from-drawer")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-keyword-not-folded-into-properties ()
  "#+CATEGORY keyword resolves the category but is not a property.

Properties mean literally what is in the drawer; the keyword only
feeds the computed category (previously it was folded into the
file-level properties, see vulpea#257 and vulpea#389)."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: category-kw-note\n:END:\n#+TITLE: Note With Category Keyword\n#+CATEGORY: journal\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let ((note (vulpea-db-get-by-id "category-kw-note")))
              (should (equal (vulpea-note-category note) "journal"))
              (should-not (assoc "CATEGORY" (vulpea-note-properties note))))
            ;; Normalized properties table has no CATEGORY row either
            (should-not (emacsql (vulpea-db)
                                 [:select [key value] :from properties
                                  :where (and (= note-id $s1)
                                              (= key "CATEGORY"))]
                                 "category-kw-note")))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-category-drawer-beats-keyword ()
  "CATEGORY in the property drawer takes precedence over #+CATEGORY."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: category-both-note\n:CATEGORY: from-drawer\n:END:\n#+TITLE: Note With Both\n#+CATEGORY: from-keyword\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :category) "from-drawer")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-last-keyword-wins ()
  "The last #+CATEGORY keyword in the file wins.

Org searches backwards from the end of the buffer, so a later
keyword shadows an earlier one - even one sitting inside a subtree.
Keyword names are case-insensitive."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-last-kw-id\n:END:\n#+TITLE: Note\n#+category: first-cat\n\n* Plain heading\n\nSome text.\n\n#+CATEGORY: last-cat\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :category) "last-cat")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-file-name-fallback ()
  "Without any category source, the file base name is the category."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-fallback-id\n:END:\n#+TITLE: Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :category)
                         (file-name-base path))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-org-category-variable ()
  "`org-category' resolves the category before the file name fallback.

A #+CATEGORY keyword still beats it, and a symbol value is
converted to its name, mirroring org."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-var-id\n:END:\n#+TITLE: Note\n")))
    (unwind-protect
        (progn
          (let ((org-category "from-variable"))
            (let* ((ctx (vulpea-db--parse-file path))
                   (node (vulpea-parse-ctx-file-node ctx)))
              (should (equal (plist-get node :category) "from-variable"))))
          (let ((org-category 'symbol-cat))
            (let* ((ctx (vulpea-db--parse-file path))
                   (node (vulpea-parse-ctx-file-node ctx)))
              (should (equal (plist-get node :category) "symbol-cat")))))
      (delete-file path)))
  ;; Keyword beats the variable
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-var-kw-id\n:END:\n#+TITLE: Note\n#+CATEGORY: from-keyword\n")))
    (unwind-protect
        (let ((org-category "from-variable"))
          (let* ((ctx (vulpea-db--parse-file path))
                 (node (vulpea-parse-ctx-file-node ctx)))
            (should (equal (plist-get node :category) "from-keyword"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-dir-locals ()
  "Dir-locals feed `org-category' under find-file and temp-buffer.

find-file applies them through `find-file-noselect'; temp-buffer
applies them because the per-file `org-mode' rerun triggers
`run-mode-hooks', which hacks file- and dir-local variables (Emacs
26+).  single-temp-buffer never reruns `org-mode', so there the
file name fallback applies.

The parse buffer is reset between methods, mirroring the session
restart through which a method change takes effect (it is part of
the settings fingerprint)."
  (let* ((dir (make-temp-file "vulpea-cat-dir-" t))
         (path (expand-file-name "dirnote.org" dir))
         (reset-parse-buffer
          (lambda ()
            (when (buffer-live-p vulpea-db--parse-buffer)
              (kill-buffer vulpea-db--parse-buffer)
              (setq vulpea-db--parse-buffer nil)))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (insert "((org-mode . ((org-category . \"from-dir-locals\"))))\n"))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: cat-dir-id\n:END:\n#+TITLE: Note\n"))
          (pcase-dolist (`(,method . ,expected)
                         '((find-file . "from-dir-locals")
                           (temp-buffer . "from-dir-locals")
                           (single-temp-buffer . "dirnote")))
            (funcall reset-parse-buffer)
            (let ((vulpea-db-parse-method method))
              (let* ((ctx (vulpea-db--parse-file path))
                     (node (vulpea-parse-ctx-file-node ctx)))
                (should (equal (list method (plist-get node :category))
                               (list method expected)))))))
      (funcall reset-parse-buffer)
      (delete-directory dir t))))

(ert-deftest vulpea-db-extract-category-heading-own-drawer ()
  "A heading's own CATEGORY drawer property wins, case-insensitively."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:CATEGORY: file-cat\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: cat-own-id\n:category: own-cat\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :category) "own-cat")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-heading-nearest-ancestor ()
  "A heading inherits CATEGORY from the nearest ancestor drawer.

Ancestors count whether or not they are notes themselves (an
ancestor without an ID still contributes its category)."
  (let ((path (vulpea-test--create-temp-org-file
               (concat ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n"
                       "* Grand\n:PROPERTIES:\n:CATEGORY: grand-cat\n:END:\n"
                       "** Mid\n:PROPERTIES:\n:CATEGORY: mid-cat\n:END:\n"
                       "*** Leaf\n:PROPERTIES:\n:ID: cat-leaf-id\n:END:\n"
                       "** Sibling\n:PROPERTIES:\n:ID: cat-sibling-id\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (leaf (seq-find (lambda (n) (equal (plist-get n :id) "cat-leaf-id"))
                               nodes))
               (sibling (seq-find (lambda (n) (equal (plist-get n :id) "cat-sibling-id"))
                                  nodes)))
          ;; Nearest ancestor (Mid) wins over Grand
          (should (equal (plist-get leaf :category) "mid-cat"))
          ;; Sibling of Mid is under Grand only
          (should (equal (plist-get sibling :category) "grand-cat")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-heading-file-fallbacks ()
  "A heading without drawer categories falls back like the file note.

File-level drawer first, then the last #+CATEGORY keyword, then the
file base name."
  ;; File drawer
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:CATEGORY: file-cat\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: cat-h-drawer-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :category) "file-cat")))
      (delete-file path)))
  ;; Keyword
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n#+CATEGORY: kw-cat\n\n* Heading\n:PROPERTIES:\n:ID: cat-h-kw-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :category) "kw-cat")))
      (delete-file path)))
  ;; File name
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Heading\n:PROPERTIES:\n:ID: cat-h-name-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (node (car (vulpea-parse-ctx-heading-nodes ctx))))
          (should (equal (plist-get node :category)
                         (file-name-base path))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-all-parse-methods ()
  "Category resolution produces the same result across parse methods."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: cat-methods-id\n:END:\n#+TITLE: Note\n#+CATEGORY: methodical\n\n* Heading\n:PROPERTIES:\n:ID: cat-methods-h-id\n:END:\n")))
    (unwind-protect
        (dolist (method '(single-temp-buffer temp-buffer find-file))
          (let* ((vulpea-db-parse-method method)
                 (vulpea-db-index-heading-level t)
                 (ctx (vulpea-db--parse-file path))
                 (file-node (vulpea-parse-ctx-file-node ctx))
                 (heading (car (vulpea-parse-ctx-heading-nodes ctx))))
            (should (equal (plist-get file-node :category) "methodical"))
            (should (equal (plist-get heading :category) "methodical"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-end-to-end ()
  "Categories land in the notes table and survive the decode round trip."
  (let ((vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db-and-file "cat-e2e-id"
      "#+TITLE: E2E\n#+CATEGORY: e2e-cat\n\n* Heading\n:PROPERTIES:\n:ID: cat-e2e-h-id\n:CATEGORY: heading-cat\n:END:\n"
      (should (equal (vulpea-note-category (vulpea-db-get-by-id "cat-e2e-id"))
                     "e2e-cat"))
      (should (equal (vulpea-note-category (vulpea-db-get-by-id "cat-e2e-h-id"))
                     "heading-cat")))))

;; https://github.com/d12frosted/vulpea/issues/501
;;
;; Extraction resolves the category itself, so it knows which branch
;; won.  :category-source keeps that: `property' (own, ancestor or
;; file drawer), `keyword' (last #+CATEGORY), `variable'
;; (`org-category'), `filename' (file base name fallback).

(defun vulpea-db-extract-test--category-matrix (fixtures)
  "Parse each of FIXTURES under every parse method.

FIXTURES is a list of (LABEL PATH ORG-CATEGORY) - ORG-CATEGORY is
bound around the parse when non-nil.  Returns a list of
\(LABEL METHOD FILE-CATEGORY FILE-SOURCE HEADING-CATEGORY
HEADING-SOURCE), one per fixture and method, the first heading node
standing for the heading side.  The parse buffer is reset between
methods, mirroring the session restart a method change goes through."
  (let ((reset (lambda ()
                 (when (buffer-live-p vulpea-db--parse-buffer)
                   (kill-buffer vulpea-db--parse-buffer)
                   (setq vulpea-db--parse-buffer nil))))
        (rows nil))
    (unwind-protect
        (pcase-dolist (`(,label ,path ,var) fixtures)
          (dolist (method '(single-temp-buffer temp-buffer find-file))
            (funcall reset)
            (let* ((vulpea-db-parse-method method)
                   (vulpea-db-index-heading-level t)
                   (ctx (if var
                            (let ((org-category var))
                              (vulpea-db--parse-file path))
                          (vulpea-db--parse-file path)))
                   (f (vulpea-parse-ctx-file-node ctx))
                   (h (car (vulpea-parse-ctx-heading-nodes ctx))))
              (push (list label method
                          (plist-get f :category)
                          (plist-get f :category-source)
                          (plist-get h :category)
                          (plist-get h :category-source))
                    rows))))
      (funcall reset))
    (nreverse rows)))

(ert-deftest vulpea-db-extract-category-source-matrix ()
  "Every category source is recorded, under every parse method.

The matrix crosses the resolution branches (file drawer, keyword,
`org-category' set globally, `org-category' from dir-locals, file
name) with the three parse methods, on both the file note and a
heading inheriting from it.  The only cell that differs by method
is the dir-local one: single-temp-buffer never applies dir-locals,
so there the file name wins and the source says so."
  (let* ((plain (make-temp-file "vulpea-cat-src-" t))
         (dl (make-temp-file "vulpea-cat-src-dl-" t))
         (heading "\n* Heading\n:PROPERTIES:\n:ID: h-%s\n:END:\n")
         (write (lambda (dir name head)
                  (let ((p (expand-file-name name dir)))
                    (with-temp-file p
                      (insert head (format heading name)))
                    p))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dl)
            (insert "((org-mode . ((org-category . \"dl-cat\"))))\n"))
          (let ((rows (vulpea-db-extract-test--category-matrix
                       (list
                        (list 'drawer
                              (funcall write plain "drawer.org"
                                       ":PROPERTIES:\n:ID: drawer\n:CATEGORY: drawer-cat\n:END:\n#+TITLE: T\n")
                              nil)
                        (list 'keyword
                              (funcall write plain "keyword.org"
                                       ":PROPERTIES:\n:ID: keyword\n:END:\n#+TITLE: T\n#+CATEGORY: kw-cat\n")
                              nil)
                        (list 'global
                              (funcall write plain "global.org"
                                       ":PROPERTIES:\n:ID: global\n:END:\n#+TITLE: T\n")
                              "global-cat")
                        (list 'dir-local
                              (funcall write dl "dirlocal.org"
                                       ":PROPERTIES:\n:ID: dirlocal\n:END:\n#+TITLE: T\n")
                              nil)
                        (list 'nothing
                              (funcall write plain "nothing.org"
                                       ":PROPERTIES:\n:ID: nothing\n:END:\n#+TITLE: T\n")
                              nil)))))
            (dolist (method '(single-temp-buffer temp-buffer find-file))
              (pcase-dolist (`(,label ,expected-cat ,expected-src)
                             `((drawer "drawer-cat" property)
                               (keyword "kw-cat" keyword)
                               (global "global-cat" variable)
                               (dir-local
                                ,@(if (eq method 'single-temp-buffer)
                                      '("dirlocal" filename)
                                    '("dl-cat" variable)))
                               (nothing "nothing" filename)))
                (let ((row (seq-find (lambda (r) (and (eq (nth 0 r) label)
                                                      (eq (nth 1 r) method)))
                                     rows)))
                  ;; Same category and source on the file note and on
                  ;; the heading that inherits from it.
                  (should (equal (list label method
                                       expected-cat expected-src
                                       expected-cat expected-src)
                                 row)))))))
      (delete-directory plain t)
      (delete-directory dl t))))

(ert-deftest vulpea-db-extract-category-source-heading-drawers ()
  "A heading's own or ancestor drawer records the `property' source.

The file itself falls back to its name here, so the heading's
source is visibly its own, not inherited from the file."
  (let ((path (vulpea-test--create-temp-org-file
               (concat ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n"
                       "* Own\n:PROPERTIES:\n:ID: own-id\n:CATEGORY: own-cat\n:END:\n"
                       "* Anc\n:PROPERTIES:\n:CATEGORY: anc-cat\n:END:\n"
                       "** Leaf\n:PROPERTIES:\n:ID: leaf-id\n:END:\n"
                       "* Bare\n:PROPERTIES:\n:ID: bare-id\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (by-id (lambda (id)
                        (seq-find (lambda (n) (equal (plist-get n :id) id))
                                  (vulpea-parse-ctx-heading-nodes ctx)))))
          (should (eq 'filename
                      (plist-get (vulpea-parse-ctx-file-node ctx) :category-source)))
          (should (equal '("own-cat" property)
                         (let ((n (funcall by-id "own-id")))
                           (list (plist-get n :category)
                                 (plist-get n :category-source)))))
          (should (equal '("anc-cat" property)
                         (let ((n (funcall by-id "leaf-id")))
                           (list (plist-get n :category)
                                 (plist-get n :category-source)))))
          (should (equal (list (file-name-base path) 'filename)
                         (let ((n (funcall by-id "bare-id")))
                           (list (plist-get n :category)
                                 (plist-get n :category-source))))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-category-source-end-to-end ()
  "Category source lands in the notes table and decodes back."
  (let ((vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db-and-file "cs-e2e-id"
      "#+TITLE: E2E\n#+CATEGORY: e2e-cat\n\n* Heading\n:PROPERTIES:\n:ID: cs-e2e-h-id\n:CATEGORY: heading-cat\n:END:\n\n* Plain\n:PROPERTIES:\n:ID: cs-e2e-p-id\n:END:\n"
      (should (eq 'keyword
                  (vulpea-note-category-source (vulpea-db-get-by-id "cs-e2e-id"))))
      (should (eq 'property
                  (vulpea-note-category-source (vulpea-db-get-by-id "cs-e2e-h-id"))))
      (should (eq 'keyword
                  (vulpea-note-category-source (vulpea-db-get-by-id "cs-e2e-p-id")))))))

;;; Title Link Stripping Tests

(ert-deftest vulpea-db-extract-file-title-strips-links ()
  "Test file-level title with org links has markup stripped."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: linked-title-id\n:END:\n#+TITLE: The Memory Illusion [[id:book-id][book]] by Dr. [[id:julia-id][Julia Shaw]]\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :title)
                         "The Memory Illusion book by Dr. Julia Shaw")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-strips-links ()
  "Test heading-level title with org links has markup stripped."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* The Memory Illusion [[id:book-id][book]] by Dr. [[id:julia-id][Julia Shaw]]\n"
                ":PROPERTIES:\n"
                ":ID: heading-linked-id\n"
                ":END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes)))
          (should (equal (plist-get node :title)
                         "The Memory Illusion book by Dr. Julia Shaw")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-strips-statistics-cookies ()
  "Heading titles lose statistics cookies, like they lose priority.

Cookies ([3/5], [50%], [/], [%]) reflect transient subtask state,
not the note's name; a link description or completion candidate
built from the title must not carry them.  Plain bracketed text
that is not a cookie stays."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* TODO [#A] [22/22] IR-23: Block properties\n"
                ":PROPERTIES:\n:ID: h1\n:END:\n"
                "* Tasks [50%] for today\n"
                ":PROPERTIES:\n:ID: h2\n:END:\n"
                "* Empty cookies [/] and [%]\n"
                ":PROPERTIES:\n:ID: h3\n:END:\n"
                "* Retro [2025] notes\n"
                ":PROPERTIES:\n:ID: h4\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (title-of (lambda (id)
                           (plist-get
                            (seq-find (lambda (n) (equal (plist-get n :id) id))
                                      nodes)
                            :title))))
          (should (equal (funcall title-of "h1")
                         "IR-23: Block properties"))
          (should (equal (funcall title-of "h2") "Tasks for today"))
          (should (equal (funcall title-of "h3") "Empty cookies and"))
          (should (equal (funcall title-of "h4") "Retro [2025] notes")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-strips-glued-statistics-cookies ()
  "A cookie glued to a word is still a cookie.

Org keeps such a cookie updated all the same, so stripping
follows it - at either end of the title and in the middle of it,
where the words it separated stay apart."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* Tasks[2/3]\n"
                ":PROPERTIES:\n:ID: h1\n:END:\n"
                "* [2/3]Tasks\n"
                ":PROPERTIES:\n:ID: h2\n:END:\n"
                "* Sprint[50%]review\n"
                ":PROPERTIES:\n:ID: h3\n:END:\n"
                "* Sprint [50%]review\n"
                ":PROPERTIES:\n:ID: h4\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (title-of (lambda (id)
                           (plist-get
                            (seq-find (lambda (n) (equal (plist-get n :id) id))
                                      nodes)
                            :title))))
          (should (equal (funcall title-of "h1") "Tasks"))
          (should (equal (funcall title-of "h2") "Tasks"))
          (should (equal (funcall title-of "h3") "Sprintreview"))
          (should (equal (funcall title-of "h4") "Sprint review")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-of-cookie-only-heading ()
  "A heading that is nothing but a cookie keeps it.

Stripping would leave a nameless note, and an empty completion
candidate is worse than a stale one."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* TODO [2/3]\n"
                ":PROPERTIES:\n:ID: h1\n:END:\n"
                "* [/] [%]\n"
                ":PROPERTIES:\n:ID: h2\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (title-of (lambda (id)
                           (plist-get
                            (seq-find (lambda (n) (equal (plist-get n :id) id))
                                      nodes)
                            :title))))
          (should (equal (funcall title-of "h1") "[2/3]"))
          (should (equal (funcall title-of "h2") "[/] [%]")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-outline-path-strips-statistics-cookies ()
  "Outline path components lose statistics cookies too."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* Projects [1/3]\n"
                "** Child\n"
                ":PROPERTIES:\n:ID: child-id\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (seq-find (lambda (n) (equal (plist-get n :id) "child-id"))
                               nodes)))
          (should (equal (plist-get node :outline-path) '("Projects"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-links-preserved ()
  "Test that links in heading titles are still extracted as links."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* Review of [[id:book-id][the book]]\n"
                ":PROPERTIES:\n"
                ":ID: review-id\n"
                ":END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (node (car nodes))
               (links (plist-get node :links))
               (dests (mapcar (lambda (l) (plist-get l :dest)) links)))
          ;; Title should be clean
          (should (equal (plist-get node :title) "Review of the book"))
          ;; Link should still be extracted
          (should (member "book-id" dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-links-preserved ()
  "Test that links in file-level titles are still extracted as links."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-linked-id\n:END:\n#+TITLE: Review of [[id:book-id][the book]]\n\nSome body text.\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links))
               (dests (mapcar (lambda (l) (plist-get l :dest)) links)))
          ;; Title should be clean
          (should (equal (plist-get node :title) "Review of the book"))
          ;; Link from title should be in links list
          (should (member "book-id" dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-outline-path-strips-links ()
  "Test outline path strips link markup from parent headings."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: File\n\n"
                "* Books about [[id:topic-id][AI]]\n"
                ":PROPERTIES:\n"
                ":ID: parent-id\n"
                ":END:\n\n"
                "** Child Note\n"
                ":PROPERTIES:\n"
                ":ID: child-id\n"
                ":END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (child (seq-find (lambda (n) (equal (plist-get n :id) "child-id")) nodes)))
          (should (equal (plist-get child :outline-path)
                         '("Books about AI"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-links-round-trip ()
  "Test that links in file-level titles survive database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: file-title-link-rt\n:END:\n#+TITLE: Review of [[id:book-rt][the book]]\n\nBody text.\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let* ((note (vulpea-db-get-by-id "file-title-link-rt"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links)))
              ;; Title should be clean
              (should (equal (vulpea-note-title note) "Review of the book"))
              ;; Link from title should be in DB
              (should (member "book-rt" dests))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-heading-title-links-round-trip ()
  "Test that links in heading titles survive database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 (concat
                  ":PROPERTIES:\n:ID: file-id\n:END:\n"
                  "#+TITLE: File\n\n"
                  "* Review of [[id:book-rt][the book]]\n"
                  ":PROPERTIES:\n"
                  ":ID: heading-title-link-rt\n"
                  ":END:\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file path)
            (let* ((note (vulpea-db-get-by-id "heading-title-link-rt"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links)))
              ;; Title should be clean
              (should (equal (vulpea-note-title note) "Review of the book"))
              ;; Link from title should be in DB
              (should (member "book-rt" dests))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-heading-title-link-pos-accounts-for-cookies ()
  "A title link's stored :pos is exact regardless of TODO/priority cookies.

The heading offset must count the trailing space after both the TODO
keyword and the priority cookie; a priority cookie is written as \"[#X] \"
\(five characters).  A stored position that is off by one lands on the
space before the link and silently breaks `vulpea-propagate-title-change'."
  (dolist (head '("* Review of [[id:bk][t]]"
                  "* TODO Review of [[id:bk][t]]"
                  "* [#A] Review of [[id:bk][t]]"
                  "* TODO [#A] Review of [[id:bk][t]]"))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n"
                           head "\n:PROPERTIES:\n:ID: h-cookie-pos\n:END:\n"))))
        (unwind-protect
            (let ((vulpea-db-index-heading-level t))
              (vulpea-db-update-file path)
              (let* ((link (car (vulpea-db-query-links-to "bk")))
                     (db-pos (plist-get link :pos))
                     (actual (with-temp-buffer
                               (insert-file-contents path)
                               (goto-char (point-min))
                               (search-forward "[[id:bk")
                               (match-beginning 0))))
                (should link)
                ;; the stored position must land exactly on the link
                (should (= db-pos actual))))
          (delete-file path))))))

;;; Case-insensitive Property Key Tests

(ert-deftest vulpea-db-extract-file-node-lowercase-id ()
  "Test file-level node with lowercase :id: property is extracted."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:id: lowercase-id\n:END:\n#+TITLE: Lowercase ID Note\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should node)
          (should (equal (plist-get node :id) "lowercase-id"))
          (should (equal (plist-get node :title) "Lowercase ID Note")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-node-lowercase-id-round-trip ()
  "Test file-level node with lowercase :id: survives database round-trip."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:id: lowercase-rt\n:END:\n#+TITLE: Lowercase RT\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (let ((note (vulpea-db-get-by-id "lowercase-rt")))
              (should note)
              (should (equal (vulpea-note-title note) "Lowercase RT"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-properties-case-insensitive ()
  "Test that property keys are normalized to uppercase."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:id: test-id\n:Custom_Prop: value\n:END:\n#+TITLE: Test\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (properties (plist-get node :properties)))
          (should (cdr (assoc "ID" properties)))
          (should (cdr (assoc "CUSTOM_PROP" properties))))
      (delete-file path))))

;;; Title Link Backlink Scenarios
;;
;; These tests verify that links in heading/file titles are persisted
;; in both the notes JSON column AND the normalized links table, so
;; that vulpea-db-query-by-links-some (used by vulpea-find-backlink)
;; can find them.

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-1 ()
  "Scenario 1: non-note heading with title link -> file note.
File abc / * Mention [[id:foo][person]] (no ID) -> abc -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Mention [[id:foo][person]]\n"))))
      (unwind-protect
          (progn
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "abc"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              ;; Link should be in notes JSON
              (should (member "foo" dests))
              ;; Link should be in links table (backlink query)
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "abc"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-2 ()
  "Scenario 2: note heading with title link.
File abc / * Mention [[id:foo][person]] :ID: xyz -> xyz -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Mention [[id:foo][person]]\n"
                      ":PROPERTIES:\n"
                      ":ID: xyz\n"
                      ":END:\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "xyz"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              ;; Link should be in notes JSON
              (should (member "foo" dests))
              ;; Link should be in links table (backlink query)
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "xyz"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-3 ()
  "Scenario 3: nested note heading with title link under note parent.
File abc / * Parent :ID: jkl / ** Mention [[id:foo][person]] :ID: xyz -> xyz -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Parent header\n"
                      ":PROPERTIES:\n"
                      ":ID: jkl\n"
                      ":END:\n\n"
                      "** Mention [[id:foo][person]]\n"
                      ":PROPERTIES:\n"
                      ":ID: xyz\n"
                      ":END:\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "xyz"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              (should (member "foo" dests))
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "xyz"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-4 ()
  "Scenario 4: note heading with title link under non-note parent.
File abc / * Parent (no ID) / ** Mention [[id:foo][person]] :ID: xyz -> xyz -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Parent header\n\n"
                      "** Mention [[id:foo][person]]\n"
                      ":PROPERTIES:\n"
                      ":ID: xyz\n"
                      ":END:\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "xyz"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              (should (member "foo" dests))
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "xyz"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-5 ()
  "Scenario 5: non-note heading with title link under note parent.
File abc / * Parent :ID: jkl / ** Mention [[id:foo][person]] (no ID) -> jkl -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Parent header\n"
                      ":PROPERTIES:\n"
                      ":ID: jkl\n"
                      ":END:\n\n"
                      "** Mention [[id:foo][person]]\n"))))
      (unwind-protect
          (let ((vulpea-db-index-heading-level t))
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "jkl"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              (should (member "foo" dests))
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "jkl"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

(ert-deftest vulpea-db-extract-title-link-backlink-scenario-6 ()
  "Scenario 6: non-note heading with title link under non-note parent.
File abc / * Parent (no ID) / ** Mention [[id:foo][person]] (no ID) -> abc -> foo."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((foo-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: foo\n:END:\n#+TITLE: Person\n"))
          (src-path (vulpea-test--create-temp-org-file
                     (concat
                      ":PROPERTIES:\n:ID: abc\n:END:\n"
                      "#+TITLE: file-level note\n\n"
                      "* Parent header\n\n"
                      "** Mention [[id:foo][person]]\n"))))
      (unwind-protect
          (progn
            (vulpea-db-update-file foo-path)
            (vulpea-db-update-file src-path)
            (let* ((note (vulpea-db-get-by-id "abc"))
                   (links (vulpea-note-links note))
                   (dests (mapcar (lambda (l) (plist-get l :dest)) links))
                   (backlinks (vulpea-db-query-by-links-some
                               (list (cons "id" "foo")))))
              (should (member "foo" dests))
              (should (seq-find (lambda (n) (equal (vulpea-note-id n) "abc"))
                                backlinks))))
        (delete-file foo-path)
        (delete-file src-path)))))

;;; Id Link Search Option Tests

;; Since Org 9.7, `org-id-store-link' appends a search option to an id
;; link that points below the entry holding the id, as in
;; [[id:UUID::*Sub heading][Sub heading]] (`org-id-link-use-context').
;; `org-id-open' resolves the id as everything before the first "::",
;; so the option is not part of the target note.

(ert-deftest vulpea-db-extract-id-link-search-option-dest ()
  "An id link that carries a search option stores just the id.
Both the link in a body and the link in a title (a different extractor)
must drop the option, in either parse granularity."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: ctx-file-id\n:END:\n"
                "#+TITLE: Context\n\n"
                "Body [[id:ctx-target::*Sub heading][Sub heading]].\n\n"
                "* Mention [[id:ctx-target::*Sub heading][Sub heading]]\n"))))
    (unwind-protect
        (dolist (granularity '(object element))
          (let* ((vulpea-db-parse-granularity granularity)
                 (dests (vulpea-db-extract-test--file-link-dests path)))
            (should (equal dests '("ctx-target" "ctx-target")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-id-link-search-option-backlink ()
  "A link with a search option gives its target a backlink.
The links table is what `vulpea-db-query-links-to' and the backlink
queries read, and they match the destination exactly, so a destination
that still carries \"::*Sub heading\" reaches no note."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((target (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: ctx-target\n:END:\n"
                           "#+TITLE: Target\n\n* Sub heading\n")))
          (source (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: ctx-source\n:END:\n"
                           "#+TITLE: Source\n\n"
                           "See [[id:ctx-target::*Sub heading][Sub heading]].\n"))))
      (unwind-protect
          (progn
            (vulpea-db-update-file target)
            (vulpea-db-update-file source)
            (let ((links (vulpea-db-query-links-to "ctx-target")))
              (should (= (length links) 1))
              (should (equal (plist-get (car links) :source) "ctx-source")))
            (should (equal (mapcar (lambda (l) (plist-get l :dest))
                                   (vulpea-note-links
                                    (vulpea-db-get-by-id "ctx-source")))
                           '("ctx-target"))))
        (delete-file target)
        (delete-file source)))))

(ert-deftest vulpea-db-extract-file-link-search-option-kept ()
  "Only id links are split at \"::\"; a file link is left alone.
A file link's path is the file, not a note id, so whatever the
extractor saw stays in the destination.  Org's own parser hands the
path and the search option over separately, while a link written in a
title reaches the string extractor with the option still attached."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-link-id\n:END:\n"
                "#+TITLE: Notes on [[file:notes.org::*Heading][Notes]]\n\n"
                "Body [[file:notes.org::*Heading][Notes]].\n"))))
    (unwind-protect
        (dolist (granularity '(object element))
          (let* ((vulpea-db-parse-granularity granularity)
                 (dests (vulpea-db-extract-test--file-link-dests path)))
            (should (equal dests '("notes.org::*Heading" "notes.org")))))
      (delete-file path))))

;;; Link Description Extraction Tests

(ert-deftest vulpea-db-extract-link-description-basic ()
  "Test that link descriptions are extracted from org-element links."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test Note\n\nSee [[id:target][My Description]] for details.\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links)))
          (should (= (length links) 1))
          (should (equal (plist-get (car links) :dest) "target"))
          (should (equal (plist-get (car links) :type) "id"))
          (should (equal (plist-get (car links) :description) "My Description")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-link-description-nil ()
  "Test that links without descriptions have nil description."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test Note\n\nSee [[id:target]] for details.\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links)))
          (should (= (length links) 1))
          (should (equal (plist-get (car links) :dest) "target"))
          (should (null (plist-get (car links) :description))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-link-description-with-markup ()
  "Test that link descriptions preserve org markup."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test Note\n\nSee [[id:target][*bold* text]] for details.\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx))
               (links (plist-get node :links)))
          (should (= (length links) 1))
          (should (equal (plist-get (car links) :description) "*bold* text")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-link-description-from-string ()
  "Test description extraction from raw string (e.g., title)."
  (let ((links (vulpea-db--extract-links-from-string
                "Hello [[id:foo][Foo Link]] world [[id:bar]] end")))
    (should (= (length links) 2))
    (should (equal (plist-get (car links) :dest) "foo"))
    (should (equal (plist-get (car links) :description) "Foo Link"))
    (should (equal (plist-get (cadr links) :dest) "bar"))
    (should (null (plist-get (cadr links) :description)))))

(ert-deftest vulpea-db-extract-link-description-round-trip ()
  "Test full round-trip: extract → database → query."
  (vulpea-test--with-temp-db
    (vulpea-db)
    ;; Insert a note with a link that has a description
    (vulpea-test--insert-test-note
     "src-note" "Source"
     :links '((:dest "target-note" :type "id" :pos 100 :description "Target Title")))
    ;; Check note's links field
    (let* ((note (vulpea-db-get-by-id "src-note"))
           (links (vulpea-note-links note)))
      (should (= (length links) 1))
      (should (equal (plist-get (car links) :description) "Target Title")))
    ;; Check normalized links table via query
    (let ((links (vulpea-db-query-links-from "src-note")))
      (should (= (length links) 1))
      (should (equal (plist-get (car links) :description) "Target Title")))))

;;; Emphasis Stripping Tests

(ert-deftest vulpea-db-extract-strip-emphasis-basic ()
  "Test basic emphasis marker stripping."
  ;; Bold
  (should (equal (vulpea-db--strip-emphasis "*bold*") "bold"))
  ;; Italic
  (should (equal (vulpea-db--strip-emphasis "/italic/") "italic"))
  ;; Underline
  (should (equal (vulpea-db--strip-emphasis "_underline_") "underline"))
  ;; Strikethrough
  (should (equal (vulpea-db--strip-emphasis "+strike+") "strike"))
  ;; Code/verbatim
  (should (equal (vulpea-db--strip-emphasis "=code=") "code"))
  (should (equal (vulpea-db--strip-emphasis "~verbatim~") "verbatim"))
  ;; No emphasis
  (should (equal (vulpea-db--strip-emphasis "plain text") "plain text")))

(ert-deftest vulpea-db-extract-strip-emphasis-mixed ()
  "Test stripping multiple emphasis markers in one string."
  (should (equal (vulpea-db--strip-emphasis "This has *bold* and /italic/ text")
                 "This has bold and italic text"))
  (should (equal (vulpea-db--strip-emphasis "=code= with ~verbatim~")
                 "code with verbatim")))

(ert-deftest vulpea-db-extract-strip-emphasis-nested ()
  "Test that nested/adjacent markers are handled correctly."
  ;; Adjacent markers without space - Org doesn't recognize these
  ;; because post-marker must be space/punctuation, not another marker
  (should (equal (vulpea-db--strip-emphasis "*bold*/italic/")
                 "*bold*/italic/"))
  ;; Adjacent markers with space - both are recognized
  (should (equal (vulpea-db--strip-emphasis "*bold* /italic/")
                 "bold italic"))
  ;; Word boundaries required - emphasis in middle of word not recognized
  (should (equal (vulpea-db--strip-emphasis "not*bold*here")
                 "not*bold*here")))

(ert-deftest vulpea-db-extract-strip-emphasis-multiword ()
  "Test emphasis spanning multiple words."
  (should (equal (vulpea-db--strip-emphasis "*bold text here*")
                 "bold text here"))
  (should (equal (vulpea-db--strip-emphasis "=code with spaces=")
                 "code with spaces")))

(ert-deftest vulpea-db-extract-strip-emphasis-nil ()
  "Test that nil input returns nil."
  (should (null (vulpea-db--strip-emphasis nil))))

(ert-deftest vulpea-db-extract-file-title-with-emphasis ()
  "Test that emphasis is stripped from file titles."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: My =code= Project\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :title) "My code Project")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-file-title-with-multiple-emphasis ()
  "Test that multiple emphasis markers are stripped from file titles."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: *Bold* and /italic/ title\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (equal (plist-get node :title) "Bold and italic title")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-heading-title-with-emphasis ()
  "Test that emphasis is stripped from heading titles."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Heading with =code=\n:PROPERTIES:\n:ID: heading-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (heading (car nodes)))
          (should (equal (plist-get heading :title) "Heading with code")))
      (delete-file path))))

(ert-deftest vulpea-db-extract-outline-path-with-emphasis ()
  "Test that emphasis is stripped from outline path."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: file-id\n:END:\n#+TITLE: File\n\n* Parent with *bold*\n** Child heading\n:PROPERTIES:\n:ID: child-id\n:END:\n")))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (child (car nodes)))
          (should (equal (plist-get child :outline-path) '("Parent with bold"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-alias-with-emphasis ()
  "Test that emphasis is stripped from aliases."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: test-id\n:ALIASES: \"=Code= Alias\" /italic/\n:END:\n#+TITLE: Test\n")))
    (unwind-protect
        (let* ((ctx (vulpea-db--parse-file path))
               (node (vulpea-parse-ctx-file-node ctx)))
          (should (member "Code Alias" (plist-get node :aliases)))
          (should (member "italic" (plist-get node :aliases))))
      (delete-file path))))

;;; Parse Method Override Tests

(ert-deftest vulpea-db-extract-non-org-uses-find-file ()
  "Non-.org files are parsed via find-file even when parse-method is temp-buffer."
  (let* ((vulpea-db-parse-method 'temp-buffer)
         (base (make-temp-file "vulpea-test-" nil ".org"))
         (path (concat base ".age")))
    (rename-file base path)
    (with-temp-file path
      (insert ":PROPERTIES:\n:ID: enc-id\n:END:\n#+TITLE: Encrypted\n"))
    (unwind-protect
        (let ((ctx (vulpea-db--parse-file path)))
          (should (vulpea-parse-ctx-p ctx))
          (should (equal (vulpea-parse-ctx-path ctx) path))
          (should (vulpea-parse-ctx-file-node ctx))
          (should (equal (plist-get (vulpea-parse-ctx-file-node ctx) :id) "enc-id")))
      (delete-file path))))

(ert-deftest vulpea-db--parse-with-temp-buffer-clears-state-on-error ()
  "A parse error must not leave the reused buffer associated with the file.
Otherwise the shared parse buffer keeps a stale `buffer-file-name' that
could be picked up by file-change tracking on a later save."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: parse-err\n:END:\n#+title: T\n")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'vulpea-db--extract-file-node)
                     (lambda (&rest _) (error "boom"))))
            (should-error (vulpea-db--parse-with-temp-buffer path t)))
          (when (buffer-live-p vulpea-db--parse-buffer)
            (should (null (buffer-local-value 'buffer-file-name
                                              vulpea-db--parse-buffer)))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-parse-buffer-init-no-let-bound-warning ()
  "Initializing the parse buffer must not warn about `delay-mode-hooks'.
Let-binding `delay-mode-hooks' around `org-mode' triggers a \"Making
delay-mode-hooks buffer-local while locally let-bound!\" warning.
Regression test for https://github.com/d12frosted/vulpea/issues/301."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: issue-301\n:END:\n#+title: T\n")))
    (unwind-protect
        (progn
          ;; Force a fresh parse buffer so init runs during this test.
          (when (buffer-live-p vulpea-db--parse-buffer)
            (kill-buffer vulpea-db--parse-buffer))
          (setq vulpea-db--parse-buffer nil)
          ;; The C-level warning is written to *Messages*, so watch how
          ;; many matching lines exist before and after init.
          (let ((count (lambda ()
                         (with-current-buffer (get-buffer-create "*Messages*")
                           (count-matches "locally let-bound"
                                          (point-min) (point-max))))))
            (let ((before (funcall count)))
              ;; `single-temp-buffer' takes the delay-mode-hooks branch.
              (let ((vulpea-db-parse-method 'single-temp-buffer))
                (vulpea-db--parse-file path))
              (should (= before (funcall count))))))
      (delete-file path))))

;;; Index Filter Payload Tests

(ert-deftest vulpea-db-extract-index-filter-sees-outline-path ()
  "Notes handed to the index filter carry their outline path.
Without it a handler cannot express \"anything under this heading\".
See https://github.com/d12frosted/vulpea/issues/438."
  (vulpea-test--with-temp-db
    (let ((path (vulpea-test--create-temp-org-file
                 (concat
                  ":PROPERTIES:\n:ID: file-id\n:END:\n"
                  "#+TITLE: Area\n\n"
                  "* Lead Meetings\n"
                  ":PROPERTIES:\n:ID: parent-id\n:END:\n\n"
                  "** Weekly sync\n"
                  ":PROPERTIES:\n:ID: child-id\n:END:\n")))
          (seen nil))
      (unwind-protect
          (let ((vulpea-db-note-index-filter-functions
                 (list (lambda (note)
                         (push (cons (vulpea-note-id note)
                                     (vulpea-note-outline-path note))
                               seen)
                         t))))
            (vulpea-db)
            (vulpea-db-update-file path)
            ;; File-level notes have no outline path.
            (should (equal (assoc "file-id" seen) '("file-id")))
            ;; A top-level heading is not nested under anything.
            (should (equal (assoc "parent-id" seen) '("parent-id")))
            (should (equal (assoc "child-id" seen)
                           '("child-id" "Lead Meetings"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-index-filter-can-veto-by-outline-path ()
  "A filter can keep a container note and drop everything under it."
  (vulpea-test--with-temp-db
    (let ((path (vulpea-test--create-temp-org-file
                 (concat
                  ":PROPERTIES:\n:ID: file-id-2\n:END:\n"
                  "#+TITLE: Area\n\n"
                  "* Lead Meetings\n"
                  ":PROPERTIES:\n:ID: parent-id-2\n:END:\n\n"
                  "** Weekly sync\n"
                  ":PROPERTIES:\n:ID: child-id-2\n:END:\n")))
          (vulpea-db-note-index-filter-functions
           (list (lambda (note)
                   (not (member "Lead Meetings"
                                (vulpea-note-outline-path note)))))))
      (unwind-protect
          (progn
            (vulpea-db)
            (vulpea-db-update-file path)
            (should (vulpea-db-get-by-id "file-id-2"))
            (should (vulpea-db-get-by-id "parent-id-2"))
            (should-not (vulpea-db-get-by-id "child-id-2")))
        (delete-file path)))))

;;; Subtree Exclusion Tests

(defconst vulpea-db-extract-test--ignore-children-file
  (concat
   ":PROPERTIES:\n:ID: file-id\n:END:\n"
   "#+TITLE: Area\n\n"
   "* Lead Meetings\n"
   ":PROPERTIES:\n:ID: container-id\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
   "Container body with [[id:container-target][a link]].\n\n"
   "** Weekly sync\n"
   ":PROPERTIES:\n:ID: child-id\n:END:\n\n"
   "Child body with [[id:child-target][another link]].\n\n"
   "*** Action items\n"
   ":PROPERTIES:\n:ID: grandchild-id\n:END:\n\n"
   "* Notes\n"
   ":PROPERTIES:\n:ID: sibling-id\n:END:\n")
  "A container heading excluding its children, plus an unrelated sibling.")

(defun vulpea-db-extract-test--heading-ids (path)
  "Return the ids of every heading node extracted from PATH."
  (let* ((vulpea-db-index-heading-level t)
         (ctx (vulpea-db--parse-file path)))
    (mapcar (lambda (n) (plist-get n :id))
            (vulpea-parse-ctx-heading-nodes ctx))))

(ert-deftest vulpea-db-extract-ignore-children-keeps-container ()
  "The marked heading is indexed while its whole subtree is skipped."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--ignore-children-file)))
    (unwind-protect
        (let ((ids (vulpea-db-extract-test--heading-ids path)))
          (should (member "container-id" ids))
          (should (member "sibling-id" ids))
          ;; The whole subtree goes, not just the direct children.
          (should-not (member "child-id" ids))
          (should-not (member "grandchild-id" ids)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-link-ownership ()
  "Where a skipped descendant's links end up depends on its ID.
Link extraction stops at headings carrying an ID, and that rule is
unchanged by exclusion: a skipped descendant that has an ID keeps its
links (they leave the database with it), while one without an ID was
never a boundary, so its links belong to the nearest indexed ancestor -
the container.  Both halves are documented behavior."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Meetings\n"
                ":PROPERTIES:\n:ID: container-id\n"
                ":VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
                "Own [[id:container-target][x]].\n\n"
                "** Identified meeting\n"
                ":PROPERTIES:\n:ID: child-id\n:END:\n\n"
                "Links [[id:child-target][y]].\n\n"
                "** Meeting without an id\n\n"
                "Links [[id:idless-target][z]].\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path))
               (nodes (vulpea-parse-ctx-heading-nodes ctx))
               (container (seq-find
                           (lambda (n) (equal (plist-get n :id) "container-id"))
                           nodes))
               (dests (mapcar (lambda (l) (plist-get l :dest))
                              (plist-get container :links)))
               ;; every link the file still contributes, from any note
               (all-dests
                (mapcar (lambda (l) (plist-get l :dest))
                        (append (plist-get (vulpea-parse-ctx-file-node ctx) :links)
                                (mapcan (lambda (n)
                                          (copy-sequence (plist-get n :links)))
                                        nodes)))))
          ;; the premise: the ID'd descendant really was skipped
          (should-not (member "child-id" (mapcar (lambda (n) (plist-get n :id))
                                                 nodes)))
          (should (member "container-target" dests))
          ;; ID'd descendant is a boundary, so its link leaves with it
          ;; rather than moving to the container
          (should-not (member "child-target" dests))
          (should-not (member "child-target" all-dests))
          ;; ID-less descendant never was a boundary: its link rolls up
          (should (member "idless-target" dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-file-level ()
  "In a file-level drawer the property drops every heading in the file."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n"
                "#+TITLE: Area\n\n"
                "* One\n:PROPERTIES:\n:ID: h1\n:END:\n\n"
                "* Two\n:PROPERTIES:\n:ID: h2\n:END:\n"))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (ctx (vulpea-db--parse-file path)))
          (should (vulpea-parse-ctx-file-node ctx))
          (should-not (vulpea-db-extract-test--heading-ids path)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-reads-org-not-nil ()
  "An explicit nil does not exclude, matching `vulpea-db-exclude-property'.
The excluding container in the same file is what makes this
discriminating: without it the test would also pass with subtree
exclusion switched off entirely."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Explicit nil\n"
                ":PROPERTIES:\n:ID: c1\n:VULPEA_IGNORE_CHILDREN: nil\n:END:\n\n"
                "** Child of nil\n:PROPERTIES:\n:ID: c2\n:END:\n\n"
                "* Excluding\n"
                ":PROPERTIES:\n:ID: c3\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
                "** Child of t\n:PROPERTIES:\n:ID: c4\n:END:\n"))))
    (unwind-protect
        (let ((ids (vulpea-db-extract-test--heading-ids path)))
          (should (member "c1" ids))
          (should (member "c2" ids))
          (should (member "c3" ids))
          (should-not (member "c4" ids)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-property-name-case ()
  "A lowercase or mixed-case property name works at both levels.
Property keys are compared upcased, so a configured name has to be
normalized the same way for the file-level lookup and the ancestor
walk - otherwise one half silently does nothing."
  (let ((heading-path (vulpea-test--create-temp-org-file
                       (concat
                        ":PROPERTIES:\n:ID: file-id\n:END:\n"
                        "#+TITLE: Area\n\n"
                        "* Container\n"
                        ":PROPERTIES:\n:ID: c1\n:no_kids: t\n:END:\n\n"
                        "** Child\n:PROPERTIES:\n:ID: c2\n:END:\n")))
        (file-path (vulpea-test--create-temp-org-file
                    (concat
                     ":PROPERTIES:\n:ID: file-id-2\n:no_kids: t\n:END:\n"
                     "#+TITLE: Area\n\n"
                     "* Heading\n:PROPERTIES:\n:ID: h1\n:END:\n"))))
    (unwind-protect
        (let ((vulpea-db-exclude-children-property "no_kids"))
          (let ((ids (vulpea-db-extract-test--heading-ids heading-path)))
            (should (member "c1" ids))
            (should-not (member "c2" ids)))
          (should-not (vulpea-db-extract-test--heading-ids file-path)))
      (delete-file heading-path)
      (delete-file file-path))))

(ert-deftest vulpea-db-extract-ignore-children-unset-property-name ()
  "An unset property name turns the feature off instead of erroring.
Nil is a plausible way to try to switch this off, and the failure it
used to cause was per-file during sync rather than at configuration
time."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Container\n"
                ":PROPERTIES:\n:ID: c1\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
                "** Child\n:PROPERTIES:\n:ID: c2\n:END:\n"))))
    (unwind-protect
        (dolist (name '(nil ""))
          (let* ((vulpea-db-exclude-children-property name)
                 (ids (vulpea-db-extract-test--heading-ids path)))
            (should (member "c1" ids))
            (should (member "c2" ids))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-carries-a-reason ()
  "Any non-nil value excludes, so it can double as a note to self."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Container\n"
                ":PROPERTIES:\n:ID: c1\n"
                ":VULPEA_IGNORE_CHILDREN: too many meetings\n:END:\n\n"
                "** Child\n:PROPERTIES:\n:ID: c2\n:END:\n"))))
    (unwind-protect
        (let ((ids (vulpea-db-extract-test--heading-ids path)))
          (should (member "c1" ids))
          (should-not (member "c2" ids)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-custom-property ()
  "The property name honours `vulpea-db-exclude-children-property'."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Container\n"
                ":PROPERTIES:\n:ID: c1\n:NO_KIDS: t\n:END:\n\n"
                "** Child\n:PROPERTIES:\n:ID: c2\n:END:\n"))))
    (unwind-protect
        (let ((vulpea-db-exclude-children-property "NO_KIDS"))
          (let ((ids (vulpea-db-extract-test--heading-ids path)))
            (should (member "c1" ids))
            (should-not (member "c2" ids))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-independent-of-own-exclusion ()
  "Excluding children does not exclude the heading, and vice versa."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                ;; carries both: itself out, subtree out
                "* Both\n"
                ":PROPERTIES:\n:ID: b1\n:VULPEA_IGNORE: t\n"
                ":VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
                "** Under both\n:PROPERTIES:\n:ID: b2\n:END:\n\n"
                ;; carries only its own exclusion: children survive
                "* Self only\n"
                ":PROPERTIES:\n:ID: s1\n:VULPEA_IGNORE: t\n:END:\n\n"
                "** Under self only\n:PROPERTIES:\n:ID: s2\n:END:\n"))))
    (unwind-protect
        (let ((ids (vulpea-db-extract-test--heading-ids path)))
          (should-not (member "b1" ids))
          (should-not (member "b2" ids))
          (should-not (member "s1" ids))
          (should (member "s2" ids)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-container-without-id ()
  "The marker works on a heading that is not a note itself.
It means \"nothing below me\", which does not depend on the heading
carrying an ID - and a container with no ID is how such a heading looks
before it is given one."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: Area\n\n"
                "* Meetings\n"
                ":PROPERTIES:\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
                "** Weekly\n:PROPERTIES:\n:ID: under-idless\n:END:\n\n"
                "* Notes\n:PROPERTIES:\n:ID: elsewhere\n:END:\n"))))
    (unwind-protect
        (let ((ids (vulpea-db-extract-test--heading-ids path)))
          (should (member "elsewhere" ids))
          (should-not (member "under-idless" ids)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-all-parse-methods ()
  "Subtree exclusion holds across parse methods and granularities.
The ancestor walk reads the marker with `org-element-property' rather
than through a property-drawer scan, so it has to survive however the
AST was produced."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--ignore-children-file)))
    (unwind-protect
        (dolist (method '(single-temp-buffer temp-buffer find-file))
          (dolist (granularity '(object element))
            (let* ((vulpea-db-parse-method method)
                   (vulpea-db-parse-granularity granularity)
                   (ids (vulpea-db-extract-test--heading-ids path)))
              (should (member "container-id" ids))
              (should (member "sibling-id" ids))
              (should-not (member "child-id" ids))
              (should-not (member "grandchild-id" ids)))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-end-to-end ()
  "Excluded descendants are absent from the database, container present."
  (let ((vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db-and-file "ic-e2e-file"
        (concat
         "#+TITLE: Area\n\n"
         "* Meetings\n"
         ":PROPERTIES:\n:ID: ic-e2e-container\n"
         ":VULPEA_IGNORE_CHILDREN: t\n:END:\n\n"
         "** Weekly\n:PROPERTIES:\n:ID: ic-e2e-child\n:END:\n")
      (should (vulpea-db-get-by-id "ic-e2e-file"))
      (should (vulpea-db-get-by-id "ic-e2e-container"))
      (should-not (vulpea-db-get-by-id "ic-e2e-child")))))

;;; Heading Notes Off: Link Ownership Tests

(defconst vulpea-db-extract-test--headings-off-file
  (concat
   ":PROPERTIES:\n:ID: off-file-id\n:END:\n"
   "#+TITLE: F\n\n"
   "Top [[id:top-target][a]].\n\n"
   "* H [[id:h-title-target][t]]\n"
   ":PROPERTIES:\n:ID: off-heading-id\n:END:\n"
   "- rating :: 10\n\n"
   "Inside [[id:h-body-target][b]].\n\n"
   "** Nested\n"
   ":PROPERTIES:\n:ID: off-nested-id\n:END:\n"
   "Deep [[id:nested-target][c]].\n\n"
   "* Plain\n"
   "Plain [[id:plain-target][d]].\n")
  "A file whose ID headings are notes only when headings are indexed.")

(defun vulpea-db-extract-test--file-link-dests (path)
  "Return the link destinations of PATH's file-level note."
  (mapcar (lambda (l) (plist-get l :dest))
          (plist-get (vulpea-parse-ctx-file-node (vulpea-db--parse-file path))
                     :links)))

(ert-deftest vulpea-db-extract-headings-off-links-belong-to-file ()
  "With heading notes off, an ID heading's links belong to the file note.
The heading is not a note, so it is not a boundary: its title and body
links, and those of its descendants, are the file note's.  Otherwise
they belong to no note at all and their targets lose the backlinks."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--headings-off-file)))
    (unwind-protect
        (dolist (granularity '(object element))
          (let* ((vulpea-db-index-heading-level nil)
                 (vulpea-db-parse-granularity granularity)
                 (dests (vulpea-db-extract-test--file-link-dests path)))
            (should (equal dests '("top-target" "h-title-target"
                                   "h-body-target" "nested-target"
                                   "plain-target")))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-folded-title-link-pos ()
  "A title link of a heading that is not a note has an exact position.
The priority cookie counts with its trailing space, as it does for
heading notes; otherwise the position is one short and title-change
propagation misses the link."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:END:\n"
                "#+TITLE: F\n\n"
                "* TODO [#A] With id [[id:id-target][x]]\n"
                ":PROPERTIES:\n:ID: h1\n:END:\n"
                "* TODO [#B] Without id [[id:plain-target][y]]\n"))))
    (unwind-protect
        (dolist (heading-level '(nil t))
          (let* ((vulpea-db-index-heading-level heading-level)
                 (links (plist-get (vulpea-parse-ctx-file-node
                                    (vulpea-db--parse-file path))
                                   :links)))
            (should links)
            (with-temp-buffer
              (insert-file-contents path)
              (dolist (link links)
                (goto-char (plist-get link :pos))
                (should (looking-at-p
                         (regexp-quote
                          (format "[[id:%s]" (plist-get link :dest)))))))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-headings-off-by-predicate ()
  "A predicate declining a file folds its headings like nil does."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--headings-off-file)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level (lambda (_path) nil))
               (dests (vulpea-db-extract-test--file-link-dests path)))
          (should (member "h-body-target" dests))
          (should (member "nested-target" dests)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-headings-on-keeps-boundaries ()
  "With heading notes on, ID headings stay boundaries of the file note."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--headings-off-file)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (dests (vulpea-db-extract-test--file-link-dests path)))
          (should (equal dests '("top-target" "plain-target"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-headings-off-meta-unchanged ()
  "Heading notes off does not move a heading's metadata to the file.
The file note's metadata is its first description list before any
heading, whether or not headings are indexed."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--headings-off-file)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level nil)
               (ctx (vulpea-db--parse-file path)))
          (should-not (plist-get (vulpea-parse-ctx-file-node ctx) :meta)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-headings-off-granularity-equivalence ()
  "Both granularities agree on the corpus with heading notes off."
  (let ((path (vulpea-test--create-temp-org-file
               vulpea-db-extract-test--granularity-corpus)))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level nil)
               (ctx-object (let ((vulpea-db-parse-granularity 'object))
                             (vulpea-db--parse-file path)))
               (ctx-element (let ((vulpea-db-parse-granularity 'element))
                              (vulpea-db--parse-file path)))
               (dests (mapcar (lambda (l) (plist-get l :dest))
                              (plist-get (vulpea-parse-ctx-file-node ctx-object)
                                         :links))))
          (dolist (dest '("h-title-target" "h-body-target" "sub-target"))
            (should (member dest dests)))
          (should (equal (vulpea-parse-ctx-file-node ctx-object)
                         (vulpea-parse-ctx-file-node ctx-element))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-ignore-children-file-level-drops-links ()
  "The file-level marker is an exclusion, not heading notes off.
Headings it skips leave the graph with their links, as the marker does
on a heading, instead of folding into the file note."
  (let ((path (vulpea-test--create-temp-org-file
               (concat
                ":PROPERTIES:\n:ID: file-id\n:VULPEA_IGNORE_CHILDREN: t\n:END:\n"
                "#+TITLE: Area\n\n"
                "Top [[id:top-target][a]].\n\n"
                "* One\n:PROPERTIES:\n:ID: h1\n:END:\n"
                "Inside [[id:h1-target][b]].\n"))))
    (unwind-protect
        (let ((vulpea-db-index-heading-level t))
          (should (equal (vulpea-db-extract-test--file-link-dests path)
                         '("top-target"))))
      (delete-file path))))

(ert-deftest vulpea-db-extract-headings-off-backlinks-end-to-end ()
  "A link inside an ID heading is a backlink of the file note."
  (let ((vulpea-db-index-heading-level nil))
    (vulpea-test--with-temp-db-and-file "off-e2e-file"
        (concat
         "#+TITLE: F\n\n"
         "* H\n:PROPERTIES:\n:ID: off-e2e-heading\n:END:\n"
         "Inside [[id:off-e2e-target][b]].\n")
      (should-not (vulpea-db-get-by-id "off-e2e-heading"))
      (should (equal (mapcar (lambda (l) (plist-get l :source))
                             (vulpea-db-query-links-to "off-e2e-target"))
                     '("off-e2e-file"))))))

;;; Updated Hook Tests

(ert-deftest vulpea-db-extract-updated-hook-fires-on-sync-update ()
  "`vulpea-db-updated-functions' announces a synchronous update.
One `vulpea-db-update-file' produces exactly one call, with the file
path and the number of notes written."
  (let ((vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   (concat ":PROPERTIES:\n:ID: updated-hook-file\n:END:\n"
                           "#+TITLE: F\n\n"
                           "* Heading\n"
                           ":PROPERTIES:\n:ID: updated-hook-heading\n:END:\n")))
            calls)
        (unwind-protect
            (progn
              (let ((vulpea-db-updated-functions
                     (list (lambda (p count) (push (list p count) calls)))))
                (vulpea-db-update-file path))
              (should (equal calls (list (list path 2)))))
          (delete-file path))))))

(ert-deftest vulpea-db-extract-updated-hook-runs-after-commit ()
  "Handlers of `vulpea-db-updated-functions' read committed data.
The hook runs after the write transaction commits, so a handler
querying the database sees the content that was just written, not
the previous state."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: updated-hook-commit\n:END:\n#+TITLE: Old\n"))
          seen-title)
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (with-temp-file path
              (insert ":PROPERTIES:\n:ID: updated-hook-commit\n:END:\n#+TITLE: New\n"))
            (let ((vulpea-db-updated-functions
                   (list (lambda (_p _count)
                           (setq seen-title
                                 (vulpea-note-title
                                  (vulpea-db-get-by-id "updated-hook-commit")))))))
              (vulpea-db-update-file path))
            (should (equal seen-title "New")))
        (delete-file path)))))

;;; Generated Content Tests

(defconst vulpea-db-extract-test--generated-body
  "#+BEGIN: vulpea-collection :filter \"anything\"
- dblock key :: [[id:dblock-target][Dblock]]
#+END:

#+RESULTS: named-results
:RESULTS:
- drawer key :: [[id:results-drawer-target][Drawer]]
:END:

#+RESULTS:
- list key :: [[id:results-list-target][List]]

#+RESULTS:
| [[id:results-table-target][Table]] |

#+RESULTS:
Paragraph [[id:results-para-target][Para]].

- real :: value

Authored [[id:authored-target][link]].
"
  "Note body mixing generated containers with authored content.
Every generated container precedes the real description list, so a
meta extractor that looks at generated content picks the wrong one.")

(defconst vulpea-db-extract-test--generated-targets
  '("dblock-target" "results-drawer-target" "results-list-target"
    "results-table-target" "results-para-target")
  "Link destinations that live only inside generated content.")

(defun vulpea-db-extract-test--generated-nodes (granularity)
  "Parse a file with generated content at GRANULARITY.
Return a list of the file node and the heading node, both carrying
`vulpea-db-extract-test--generated-body'."
  (let ((path (vulpea-test--create-temp-org-file
               (concat ":PROPERTIES:\n:ID: generated-file\n:END:\n"
                       "#+TITLE: Generated\n\n"
                       vulpea-db-extract-test--generated-body
                       "\n* Heading\n"
                       ":PROPERTIES:\n:ID: generated-heading\n:END:\n\n"
                       vulpea-db-extract-test--generated-body))))
    (unwind-protect
        (let* ((vulpea-db-index-heading-level t)
               (vulpea-db-parse-granularity granularity)
               (ctx (vulpea-db--parse-file path)))
          (cons (vulpea-parse-ctx-file-node ctx)
                (vulpea-parse-ctx-heading-nodes ctx)))
      (delete-file path))))

(ert-deftest vulpea-db-extract-generated-content-links ()
  "Links inside dynamic blocks and babel results are not indexed.
Both are regenerated views rather than statements the note makes.
Holds for file and heading notes at both parse granularities."
  (dolist (granularity '(object element))
    (let ((nodes (vulpea-db-extract-test--generated-nodes granularity)))
      (should (= (length nodes) 2))
      (dolist (node nodes)
        (let ((dests (mapcar (lambda (l) (plist-get l :dest))
                             (plist-get node :links))))
          (should (equal dests '("authored-target")))
          (dolist (dest vulpea-db-extract-test--generated-targets)
            (should-not (member dest dests))))))))

(ert-deftest vulpea-db-extract-generated-content-links-full-walk ()
  "The unrestricted link walk skips generated content too."
  (with-temp-buffer
    (org-mode)
    (insert vulpea-db-extract-test--generated-body)
    (should (equal (mapcar (lambda (l) (plist-get l :dest))
                           (vulpea-db--extract-links
                            (org-element-parse-buffer)))
                   '("authored-target")))))

(ert-deftest vulpea-db-extract-generated-content-meta ()
  "A description list inside generated content is never the meta list.
Metadata comes from the first authored description list, even when
a dynamic block or babel results print one above it."
  (dolist (granularity '(object element))
    (dolist (node (vulpea-db-extract-test--generated-nodes granularity))
      (should (equal (plist-get node :meta) '(("real" "value")))))))

(ert-deftest vulpea-db-extract-generated-content-no-backlinks ()
  "A note does not become a backlink of what its generated content lists."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 (concat ":PROPERTIES:\n:ID: generated-source\n:END:\n"
                         "#+TITLE: Source\n\n"
                         vulpea-db-extract-test--generated-body))))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (dolist (dest vulpea-db-extract-test--generated-targets)
              (should-not (vulpea-db-query-by-links-some (list dest))))
            (should (equal (mapcar #'vulpea-note-id
                                   (vulpea-db-query-by-links-some
                                    '("authored-target")))
                           '("generated-source"))))
        (delete-file path)))))

(ert-deftest vulpea-db-extract-find-file-leaves-open-buffers-alone ()
  "The find-file parse method never kills or reads a buffer you have open.
It used to reuse the visiting buffer, index its unsaved contents and
kill it, losing the edits without a prompt."
  (let* ((vulpea-db-parse-method 'find-file)
         (path (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: open-buffer\n:END:\n#+title: Saved\n"))
         (buffer (find-file-noselect path)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "unsaved edit\n")
            (goto-char (point-min))
            (re-search-forward "Saved")
            (replace-match "Edited"))
          (let ((ctx (vulpea-db--parse-file path)))
            (should (equal (plist-get (vulpea-parse-ctx-file-node ctx) :title)
                           "Saved")))
          (should (buffer-live-p buffer))
          (with-current-buffer buffer
            (should (buffer-modified-p))
            (should (string-match-p "unsaved edit" (buffer-string)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file path))))

(ert-deftest vulpea-db-extract-find-file-open-file-leaves-no-text-behind ()
  "Parsing an open file with find-file leaves no copy of its text.
The file is read into the reused parse buffer instead of its own
visiting one; for an encrypted file that is decrypted text, which the
find-file method promises not to keep around."
  (let* ((vulpea-db-parse-method 'find-file)
         (path (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: open-secret\n:END:\n#+title: SECRET PLAINTEXT\n"))
         (buffer (find-file-noselect path)))
    (unwind-protect
        (progn
          (vulpea-db--parse-file path)
          (should-not (and (buffer-live-p vulpea-db--parse-buffer)
                           (with-current-buffer vulpea-db--parse-buffer
                             (string-match-p "SECRET PLAINTEXT"
                                             (buffer-string))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file path))))

(ert-deftest vulpea-db-extract-find-file-open-file-leaves-no-settings-behind ()
  "An open file's keywords do not outlive its find-file parse.
The parse runs `org-mode' in the shared parse buffer, which then
holds the file's TODO keywords, tags and other buffer-local state;
a later `single-temp-buffer' parse, which never re-runs `org-mode',
would inherit them."
  (let* ((open-path (vulpea-test--create-temp-org-file
                     ":PROPERTIES:\n:ID: open-kw\n:END:\n#+title: O\n#+TODO: SECRETKW | DONE\n#+filetags: :secrettag:\n"))
         (other-path (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: other-kw\n:END:\n#+title: B\n\n* SECRETKW heading\n:PROPERTIES:\n:ID: other-kw-h\n:END:\n"))
         (buffer (find-file-noselect open-path)))
    (unwind-protect
        (progn
          (let ((vulpea-db-parse-method 'find-file))
            (vulpea-db--parse-file open-path))
          (should-not (and (buffer-live-p vulpea-db--parse-buffer)
                           (member "SECRETKW"
                                   (buffer-local-value 'org-todo-keywords-1
                                                       vulpea-db--parse-buffer))))
          (let* ((vulpea-db-parse-method 'single-temp-buffer)
                 (heading (car (vulpea-parse-ctx-heading-nodes
                                (vulpea-db--parse-file other-path)))))
            (should-not (plist-get heading :todo))
            (should (equal (plist-get heading :title) "SECRETKW heading"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-file open-path)
      (delete-file other-path))))

;;; Concurrent writers

(ert-deftest vulpea-db-extract-update-survives-a-concurrent-commit ()
  "A write transaction survives another connection committing mid-way.
In full-write mode the extraction worker commits through its own
connection while the session writes through another.  A transaction
opened with a plain BEGIN that has read and then tries to write after
such a commit is refused at once, whatever the busy timeout, so the
session's write failed with \"database is locked\".  Taking the write
lock when the transaction starts makes the other side wait instead."
  (vulpea-test--with-temp-db
    (let* ((db (vulpea-db))
           (path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: concurrent-commit\n:END:\n#+title: C\n"))
           (other nil)
           (interfered nil))
      (sqlite-pragma (oref db handle) "journal_mode=WAL")
      (setq other (sqlite-open vulpea-db-location))
      (sqlite-pragma other "busy_timeout=0")
      (unwind-protect
          (cl-letf* ((get-ids (symbol-function 'vulpea-db--get-file-note-ids))
                     ((symbol-function 'vulpea-db--get-file-note-ids)
                      (lambda (&rest args)
                        (prog1 (apply get-ids args)
                          ;; The worker commits between the session's
                          ;; read of the old ids and its first write
                          (when (and (not interfered)
                                     (> emacsql--transaction-level 0))
                            (setq interfered t)
                            (ignore-errors
                              (sqlite-execute
                               other
                               "INSERT INTO files VALUES ('/elsewhere.org', 'h', 1, 1)")))))))
            (vulpea-db-update-file path)
            (should interfered)
            (should (vulpea-db-get-by-id "concurrent-commit")))
        (sqlite-close other)
        (delete-file path)))))

(provide 'vulpea-db-extract-test)
;;; vulpea-db-extract-test.el ends here
